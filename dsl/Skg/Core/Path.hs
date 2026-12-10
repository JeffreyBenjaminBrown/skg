{-# LANGUAGE GADTs #-}

-- | PROPOSAL, not wired to the server.
--
-- GRAPH TRAVERSALS, as an algebra of paths.
--
-- A 'Path' leads from a note to a set of notes: one step along a
-- relation, or paths combined. Jeff's note asked for "a (query +
-- Kleisli?) monad so that (forkers . containers) can be applied to
-- either". Here it is literally that:
--
-- > import Prelude hiding ((.), id)
-- > import Control.Category
-- >
-- > containerwardFollowers :: Path Node Node
-- > containerwardFollowers = followersP . containersP
-- >
-- > walk containerwardFollowers n   -- :: Q [Node]
--
-- Paths compose with '.' (right to left, like functions) or '>>>'
-- (left to right, like a pipeline): 'Path' is an instance of
-- 'Control.Category.Category', so both come from the standard
-- library. They unite with '<>' ('Semigroup'), so
-- @containersP <> mentionersP@ leads to both. And because a path is a
-- VALUE describing the walk, not a function doing it, three things
-- come for free that a function would not give:
--
-- * 'inverse': every path can be walked backwards (the inverse of
--   @followers . containers@ is @content . follows@). The diff view's
--   containerward chains, the hide floor's chains, and the "which
--   views does a save touch" question all need the inverse of a walk
--   they already know.
-- * The engine can see that a path asks only index lookups from its
--   start, so it never scans the graph (a question Claude put to Jeff
--   on 2026-12-04: "a goal that would scan the graph").
-- * A path can be shown to the user, as the text of a folder's
--   definition ('describe').
--
-- STANDARD EQUIVALENTS. A function @a -> Q [b]@ is a Kleisli arrow
-- (@Control.Arrow.Kleisli@) of "lists inside Q", but "lists inside a
-- monad" is not a monad in general (that is why @transformers@ dropped
-- its @ListT@); @logict@'s @LogicT Q@ would be the lawful version.
-- Kleisli arrows also cannot be inverted or inspected, which is why
-- 'Path' is a small syntax tree ("initial encoding") with an
-- interpreter ('walk'), in the style of a free category. Relation
-- algebra (Tarski; Codd's relational algebra) is the theory: '.' is
-- relational composition, '<>' union, 'inverse' converse, 'closure'
-- the reflexive-transitive closure, 'whereP' a test.
module Skg.Core.Path
  ( -- * Paths
    Path
  , walk
  , walkAll
  , inverse
  , describe
    -- * Building them
  , step
  , whereP
  , closure
  , upTo
  , hopsEitherWay
    -- * The relations as one-step paths
  , containersP
  , contentP
  , mentionsP
  , mentionersP
  , hidesP
  , hidersP
  , followsP
  , followersP
  ) where

import Prelude hiding (id, (.))
import Control.Category
import Data.List (nub)
import qualified Data.Set as Set
import Skg.Core.Graph
import Skg.Core.Query (concatMapM)

-- | The notes PATH leads to from N, each once, in the order first
-- reached.
walk :: Path Node Node -> Node -> Q [Node]
walk p n = nub <$> go p n
  where
    go :: Path a b -> a -> Q [b]
    go Id x = pure [x]
    go (Step r d) x = related r d x
    go (Then g f) x = go f x >>= concatMapM (go g)
    go (Union f g) x = (++) <$> go f x <*> go g x
    go (Where t) x = (\ok -> [x | ok]) <$> t x
    go (Closure limit f) x = reach limit (Set.singleton x) [x] [x]
      where
        -- Breadth first: each round walks F from every note reached
        -- in the last round, all at once (so the questions of a round
        -- are asked together), until nothing new is reached or the
        -- limit is spent. Cycles end it, since a note is visited once.
        reach (Just 0) _ _ found = pure found
        reach budget seen frontier found = do
          next <- concatMapM (go f) frontier
          let new = nub (filter (`Set.notMember` seen) next)
          if null new
            then pure found
            else reach (subtract 1 <$> budget)
                       (foldr Set.insert seen new) new (found ++ new)

-- | 'walk' from each of several notes, the questions asked together.
walkAll :: Path Node Node -> [Node] -> Q [Node]
walkAll p ns = nub <$> concatMapM (walk p) ns

-- | The path that leads back: if 'walk' P leads from A to B, 'walk'
-- (inverse P) leads from B to A. (A test is its own inverse; it is
-- checked at the same note either way.)
inverse :: Path a b -> Path b a
inverse Id = Id
inverse (Step r d) = Step r (flipDir d)
  where flipDir Out = In
        flipDir In = Out
inverse (Then g f) = Then (inverse f) (inverse g)
inverse (Union f g) = Union (inverse f) (inverse g)
inverse (Where t) = Where t
inverse (Closure limit f) = Closure limit (inverse f)

-- | The path in words, for a folder's documentation or an error.
describe :: Path a b -> String
describe Id = "itself"
describe (Step r d) = stepName r d
describe (Then g f) = describe g ++ " of " ++ describe f
describe (Union f g) = describe f ++ " and " ++ describe g
describe (Where _) = "(those that pass a test)"
describe (Closure Nothing f) = "all " ++ describe f ++ ", repeatedly"
describe (Closure (Just k) f) = describe f ++ ", up to " ++ show k ++ " times"

stepName :: Relation -> Direction -> String
stepName Contains Out = "content"
stepName Contains In = "containers"
stepName LinksTo Out = "mentions"
stepName LinksTo In = "mentioners"
stepName Hides Out = "hidden notes"
stepName Hides In = "hiders"
stepName Follows Out = "followees"
stepName Follows In = "followers"

-- | One step along a relation.
step :: Relation -> Direction -> Path Node Node
step = Step

-- | Keep only the notes that pass the test: XPath's @[...]@.
--
-- > ownedContainers = whereP isMine . containersP
whereP :: (Node -> Q Bool) -> Path Node Node
whereP = Where

-- | Zero or more steps of P: every note P reaches, and what P reaches
-- from those, and so on, the start included. Cycles are safe.
closure :: Path Node Node -> Path Node Node
closure = Closure Nothing

-- | Zero to K steps of P.
upTo :: Int -> Path Node Node -> Path Node Node
upTo k = Closure (Just k)

-- | Every note within K hops along the given relations, in either
-- direction, the start included: Jeff's example of a graph-aware search
-- ("for every node n with 'skg', find all nodes within 1 hop in either
-- direction") is
--
-- > hopsEitherWay 1 allRelations
hopsEitherWay :: Int -> [Relation] -> Path Node Node
hopsEitherWay k rs = upTo k (foldr1 (<>) [step r d | r <- rs, d <- [Out, In]])

containersP, contentP, mentionsP, mentionersP, hidesP, hidersP, followsP, followersP
  :: Path Node Node
containersP = step Contains In
contentP = step Contains Out
mentionsP = step LinksTo Out
mentionersP = step LinksTo In
hidesP = step Hides Out
hidersP = step Hides In
followsP = step Follows Out
followersP = step Follows In

-- | A path from an A to a set of Bs. In this language A and B are
-- always 'Node'; the type parameters exist so that 'Path' can be a
-- 'Category' (whose '.' needs them), not for generality.
data Path a b where
  Id :: Path a a
  Step :: Relation -> Direction -> Path Node Node
  Then :: Path b c -> Path a b -> Path a c
    -- ^ 'Then' G F: first F, then G (the order of '.').
  Union :: Path a b -> Path a b -> Path a b
  Where :: (Node -> Q Bool) -> Path Node Node
  Closure :: Maybe Int -> Path Node Node -> Path Node Node

instance Category Path where
  id = Id
  (.) = Then

instance Semigroup (Path a b) where
  (<>) = Union
