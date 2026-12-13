-- | PROPOSAL, not wired to the server.
--
-- 'Query' is how every rule in this language asks the graph a
-- question. It is the herald library's 'Skg.Herald.Query', rebuilt
-- with two changes:
--
-- 1. Questions are TYPED. The herald library sends s-expressions and
--    parses each answer by hand ('nodesAnswer', 'boolAnswer', ...), so
--    a question and the reader of its answer could disagree. Here a
--    question is a value of 'Question a' (defined in 'Skg.Core.Graph'),
--    and its answer has type 'a'; the engine that answers it is a
--    function @forall a. Question a -> IO a@ (a "natural
--    transformation"), so it cannot answer a title with a list.
--
-- 2. Questions say WHICH GRAPH they ask ('Graph'): the graph as it
--    stands, the same without the skgrepo restriction, the graph the
--    save would leave, or the baseline the buffer was drawn from. The
--    validation draft found it needed all four (its gap E). A rule
--    picks one with 'within', for every question inside:
--
--    > unrestricted = within Unrestricted
--    > ok <- unrestricted (isMine n)
--
-- WHY A MONAD THAT BATCHES. A view has hundreds of headlines; each
-- headline's rules ask a few questions. Asked one at a time, that is
-- hundreds of round trips. 'Query' collects every question that does
-- not depend on another's answer, and the engine answers them as one
-- batch. Questions combined with '<*>', 'traverse', 'liftA2' and the
-- like are independent, so they batch; '>>=' must wait for an answer
-- before it knows its next question, so it starts a new round.
--
-- STANDARD EQUIVALENTS. This is exactly the design of Facebook's
-- @haxl@ library ("There is no Fork: an Abstraction for Efficient,
-- Concurrent, and Concise Data Access", Marlow et al., ICFP 2014):
-- its @GenHaxl@ is our 'Query', its data sources are our engine, its
-- @Result = Done | Blocked@ is ours. We do not depend on @haxl@: it
-- brings caching, exceptions, IO and statistics we do not want in a
-- user's script. The inner 'Batch' is the free applicative functor
-- (@Control.Applicative.Free.Ap@ in Kmett's @free@ package, which we
-- use); 'Query' as a whole is the free monad over it, with '<*>'
-- overridden so that it batches instead of sequencing (which @free@'s
-- own @Free@ monad would not do, so 'Query' is written out below).
module Skg.Core.Query
  ( -- * Asking
    Query (..)
  , ask
  , within
  , Graph (..)
    -- * Combinators that keep questions together
  , anyM
  , allM
  , filterM
  , countM
  , concatMapM
    -- * For the engine
  , Batch
  , Asked (..)
  , runQuery
  , runBatch
  ) where

import Control.Applicative.Free (Ap, hoistAp, liftAp, runAp)
import Control.Monad (filterM)

-- | Which graph a question asks.
data Graph
  = Current
    -- ^ The graph as it stands after the last save, under the view's
    -- skgrepo restriction. A herald asks this one.
  | Unrestricted
    -- ^ The same graph, every skgrepo shown.
  | AfterTheSave
    -- ^ The graph the save under judgment would leave. Only the
    -- validation of a save may ask it ('Skg.Lang.SaveMayNot').
  | Baseline
    -- ^ The graph as it stood when the buffer being saved was last
    -- drawn. (The engine need not keep old graphs: it records what
    -- the view read, as the server's 'ChangedSinceRendered' check
    -- already does. A question the record cannot answer is an error.)
  | AtHead
    -- ^ The graph as the last commit has it: each owned skgrepo read
    -- at HEAD, each foreign one at its worktree. The diff view asks
    -- it ('Skg.Lang.Diff').
  deriving (Eq, Show)

-- | A question, and the graph it asks.
data Asked q x = Asked Graph (q x)

-- | A batch of questions, and what to do with their answers: the free
-- applicative functor over asked questions. Think of it as a list of
-- questions in which each link also holds the function that will
-- receive its answer, so that the answers keep their types.
type Batch q = Ap (Asked q)

-- | A computation that may ask questions (of type 'q a' for any 'a')
-- before it returns its answer. Rules use it with 'q' set to
-- 'Skg.Core.Graph.Question'; 'Skg.Core.Graph' exports that as 'Q'.
data Query q a
  = Done a
    -- ^ No more questions: here is the answer.
  | Blocked (Batch q (Query q a))
    -- ^ Waiting on a batch of questions; once they are answered, go
    -- on with the 'Query' the batch builds from the answers.

-- | Ask one question of the current graph ('within' changes which).
ask :: q a -> Query q a
ask question = Blocked (Done <$> liftAp (Asked Current question))

-- | Run QUERY with each of its questions asking GRAPH instead.
within :: Graph -> Query q a -> Query q a
within _ (Done a) = Done a
within g (Blocked batch) = Blocked (within g <$> hoistAp rehome batch)
  where
    rehome :: Asked q x -> Asked q x
    rehome (Asked _ question) = Asked g question

instance Functor (Query q) where
  fmap :: (a -> b) -> Query q a -> Query q b
  fmap f (Done a) = Done (f a)
  fmap f (Blocked batch) = Blocked (fmap (fmap f) batch)

-- | Independent queries ask their questions in one batch: this is the
-- whole point of 'Query'. (A lawful 'Applicative' for a monad would
-- have to wait for the left side's answers before asking the right
-- side's; ours does not, and the answers are the same, since a
-- question's answer does not depend on when it is asked.)
instance Applicative (Query q) where
  pure :: a -> Query q a
  pure = Done
  (<*>) :: Query q (a -> b) -> Query q a -> Query q b
  Done f <*> x = fmap f x
  Blocked bf <*> Done x = Blocked (fmap (fmap ($ x)) bf)
  Blocked bf <*> Blocked bx = Blocked ((<*>) <$> bf <*> bx)

instance Monad (Query q) where
  (>>=) :: Query q a -> (a -> Query q b) -> Query q b
  Done a >>= k = k a
  Blocked batch >>= k = Blocked (fmap (>>= k) batch)

-- | Whether P holds for any of XS; their questions asked together.
anyM :: (a -> Query q Bool) -> [a] -> Query q Bool
anyM p xs = or <$> traverse p xs

-- | Whether P holds for all of XS; their questions asked together.
allM :: (a -> Query q Bool) -> [a] -> Query q Bool
allM p xs = and <$> traverse p xs

-- | How many of XS satisfy P: the "set cardinality" of Jeff's list of
-- what a graph-property language needs.
countM :: (a -> Query q Bool) -> [a] -> Query q Int
countM p xs = length <$> filterM p xs

-- | 'concatMap' in 'Query', the questions asked together.
concatMapM :: (a -> Query q [b]) -> [a] -> Query q [b]
concatMapM f xs = concat <$> traverse f xs

-- | Answer one batch. 'runAp' interprets the free applicative in any
-- applicative M: for an engine whose M sends questions before it waits
-- on answers, the batch costs one round trip.
runBatch :: Applicative m => (forall x. Graph -> q x -> m x) -> Batch q a -> m a
runBatch answer = runAp (\(Asked g question) -> answer g question)

-- | Answer every question QUERY asks with ANSWER, one batch per round:
-- 'runBatch' sees each round's questions all at once, so an engine can
-- answer them with one request to the server.
runQuery :: Monad m => (forall x. Graph -> q x -> m x) -> Query q a -> m a
runQuery _ (Done a) = pure a
runQuery answer (Blocked batch) = runBatch answer batch >>= runQuery answer
