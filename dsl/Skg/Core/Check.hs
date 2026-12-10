-- | PROPOSAL, not wired to the server.
--
-- 'Check' is the monad every judging rule is written in: buffer
-- validation, the checks of a save's instructions, the invariants of
-- the graph. A rule reads what it judges (an environment: the saved
-- buffer and its baseline, or the save's instructions, or nothing),
-- asks the graph, and reports 'Problem's.
--
-- STANDARD EQUIVALENT. The validation draft wrote this monad by hand
-- (@newtype Check a = Check (Save -> Query ([Problem], a))@, with its
-- own Functor, Applicative and Monad instances: 25 lines). It is
-- exactly the standard stack
--
-- > ReaderT env (Writer [Problem] over Query)
--
-- from @transformers@/@mtl@: 'ReaderT' supplies the environment
-- ('asks'), 'WriterT' collects the problems ('tell'), and the base
-- monad, 'Query', asks the graph ('lift'). So it is a type synonym
-- here, and every instance is the library's. Both transformers define
-- '<*>' by the base monad's '<*>', so a rule's independent questions
-- still batch (see 'Skg.Core.Query').
--
-- (A strict 'Writer' leaks space on long runs, and @mtl@ recommends
-- @Control.Monad.Writer.CPS@ for that. A save's problems are few, so
-- the plain one is used for its readability.)
module Skg.Core.Check
  ( -- * Rules
    Check
  , Rule (..)
  , rule
  , Problem (..)
  , Severity (..)
  , runRule
  , runRules
    -- * Reading what is judged, and asking the graph
  , judged
  , askGraph
    -- * Reporting
  , refuse
  , warn
  , confirm
  , report
  , refuseIf
  , warnIf
  , unless'
    -- * The shapes most rules take
  , forEach
  , forEachWhere
  , forEachGroup
  , atMostOne
  , noTwoDisagree
  ) where

import Control.Monad (when)
import Control.Monad.Reader (ReaderT, asks, runReaderT)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Writer (WriterT, execWriterT, tell)
import Data.Foldable (traverse_)
import qualified Data.Map as Map
import Skg.Core.Graph (Q)

-- | Reads an ENV, asks the graph, reports problems.
type Check env = ReaderT env (WriterT [Problem] Q)

-- | A named rule. The name is the server's name for the error it
-- raises ('BufferValidationError' variants and the like), so the two
-- can be compared one to one while both exist.
data Rule env = Rule
  { ruleName :: String
  , ruleCheck :: Check env ()
  }

rule :: String -> Check env () -> Rule env
rule = Rule

-- | What a rule found.
data Problem = Problem
  { problemRule :: String     -- ^ Filled in by 'runRules'.
  , severity :: Severity
  , problemAt :: [String]     -- ^ Where: the headlines' or notes' names.
  , problemSays :: String
  } deriving (Eq, Show)

-- | What a problem does to the save (or to startup).
data Severity
  = Refuse   -- ^ Nothing is written.
  | Confirm  -- ^ The user must confirm before anything is written.
  | Warn     -- ^ Written, with a warning.
  deriving (Eq, Ord, Show)

-- | The problems of all the rules, every rule's questions asked
-- together (one batch per round for the whole set, not per rule).
runRules :: env -> [Rule env] -> Q [Problem]
runRules env rs = concat <$> traverse (runRule env) rs

-- | The problems RULE finds in ENV.
runRule :: env -> Rule env -> Q [Problem]
runRule env (Rule name check) =
  map (\p -> p { problemRule = name }) <$> execWriterT (runReaderT check env)

-- | Something of what is judged: @judged saved@.
judged :: (env -> a) -> Check env a
judged = asks

-- | Ask the graph.
askGraph :: Q a -> Check env a
askGraph = lift . lift

refuseIf :: Bool -> [String] -> String -> Check env ()
refuseIf c at says = when c (refuse at says)

warnIf :: Bool -> [String] -> String -> Check env ()
warnIf c at says = when c (warn at says)

-- | Run the check unless the condition holds.
unless' :: Bool -> Check env () -> Check env ()
unless' c k = if c then pure () else k

-- | Check each that passes the test: "for every x in XS such that
-- P x, ...".
forEachWhere :: [a] -> (a -> Bool) -> (a -> Check env ()) -> Check env ()
forEachWhere xs p = forEach (filter p xs)

-- | Check each group of XS that share a key: Jeff's "for the
-- collection C of saves with the same gnid, some property holds".
forEachGroup :: Ord k => (a -> k) -> [a] -> (k -> [a] -> Check env ()) -> Check env ()
forEachGroup key xs f =
  forEach (Map.toList (Map.fromListWith (flip (++)) [(key x, [x]) | x <- xs]))
          (uncurry f)

-- | Check each, their questions asked together: "for every x in
-- XS, ...".
forEach :: [a] -> (a -> Check env ()) -> Check env ()
forEach xs f = traverse_ f xs

-- | Jeff's "if any save satisfies P, no other save should": refuse
-- when P holds of one of XS and another of XS exists. NAME names each.
atMostOne :: (a -> String) -> (a -> Bool) -> [a] -> String -> Check env ()
atMostOne name p xs says = case filter p xs of
  (x : _) | length xs > 1 -> refuse (map name xs) (name x ++ ": " ++ says)
  _ -> pure ()

-- | Refuse when two of XS give different values for the same field
-- (Nothing meaning "no opinion"): "they don't contradict each other on
-- any field".
noTwoDisagree :: Eq v => (a -> String) -> (a -> Maybe v) -> [a] -> String -> Check env ()
noTwoDisagree name field xs says =
  case [ (a, b) | (i, a) <- numbered, (j, b) <- numbered, i < j
                , Just va <- [field a], Just vb <- [field b], va /= vb ] of
    ((a, b) : _) -> refuse [name a, name b] says
    [] -> pure ()
  where numbered = zip [0 :: Int ..] xs

refuse, warn, confirm :: [String] -> String -> Check env ()
refuse = report Refuse
warn = report Warn
confirm = report Confirm

report :: Severity -> [String] -> String -> Check env ()
report s at says = tell [Problem "" s at says]
