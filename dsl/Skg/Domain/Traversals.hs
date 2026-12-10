-- | PROPOSAL, not wired to the server.
--
-- GRAPH TRAVERSALS: the walks over the graph that the server writes by
-- hand, each as a 'Path' (a relation algebra: compose with '.',
-- unite with '<>', repeat with 'closure' or 'upTo', filter with
-- 'whereP', reverse with 'inverse').
--
-- Each walk in the server is "a join from a seed through one index"
-- (catalog B, section 6): from a set of notes, follow some relations
-- some number of hops, keep some of what is reached. That is exactly
-- what a 'Path' is, so each walk is one line, and the shape of the
-- walk is visible in its definition instead of being spread over a
-- loop, an index lookup and a filter.
--
-- Paths are first-class values: a user can name one and use it as a
-- folder's goal ('Skg.Domain.Grammar.pathGoal'), or as a search's
-- neighbourhood ('nearSearchHits').
module Skg.Domain.Traversals
  ( -- * Searching
    nearSearchHits
    -- * Follows
  , flock
  , followersContainers
    -- * Containment
  , containerwardChain
  , ancestry
  , descendants
    -- * What a change reaches
  , updateNeighbourhood
  , deletePropagation
  , collateralRedraw
    -- * Naming a walk
  , explain
  ) where

import Prelude hiding ((.))
import Control.Category ((.))
import Skg.Core.Graph
import Skg.Core.Path
import Skg.Core.Query (Graph (..), within)

-- | Jeff's example of a graph-aware search (914b6c61): "for every node
-- n with 'skg', find all nodes within 1 hop in either direction". The
-- hits are the search's; the neighbourhood is this.
nearSearchHits :: Int -> [Node] -> Q [Node]
nearSearchHits k = walkAll (hopsEitherWay k allRelations)

-- | Jeff's example of a user-defined folder's goal: the containers of a
-- note's followers ("(forkers . containers)", now that forkers are
-- followers). Composition reads right to left, as functions do: first
-- the followers, then their containers.
followersContainers :: Path Node Node
followersContainers = containersP . followersP

-- | Every note this one contains at any depth: the inverse.
descendants :: Path Node Node
descendants = inverse ancestry

-- | Every note that contains this one at any depth: the same walk as
-- 'containerwardChain'. Two names for one path, because the view and
-- the save use it for different reasons; the definition shows they
-- cannot drift apart.
ancestry :: Path Node Node
ancestry = containerwardChain

-- | The containerward chain the view draws above a note: its
-- containers, theirs, and so on, until none. Not the note itself:
-- 'closure' is zero or more hops (it includes where it starts), so the
-- chain is one hop and then the closure: "one or more".
containerwardChain :: Path Node Node
containerwardChain = closure containersP . containersP

-- | The update-relevant neighbourhood of a save (catalog B, section
-- 6): the notes it touches, one hop along every relation but links
-- (a link holds no copy of its target), either way, and their whole
-- flocks. Computed in the graph before the save and after it; a view
-- is dirty if it shows anything in either.
updateNeighbourhood :: [Node] -> Q [Node]
updateNeighbourhood seeds = do
  before <- within Baseline (walkAll near seeds)
  after <- within AfterTheSave (walkAll near seeds)
  pure (before ++ filter (`notElem` before) after)
  where near = hopsEitherWay 1 [Contains, Follows, Hides] <> flock

-- | The notes a deletion reaches: whatever records the deleted note as
-- content, follows it or hides it, and is owned. ('mentioners' are
-- not reached: a link to a deleted note is left dangling.)
deletePropagation :: Path Node Node
deletePropagation = whereP isMine . (containersP <> followersP <> hidersP)

-- | The views to redraw after a save: as 'updateNeighbourhood', links
-- included (a view of a mentioner shows the link's text).
collateralRedraw :: [Node] -> Q [Node]
collateralRedraw seeds = do
  before <- within Baseline (walkAll near seeds)
  after <- within AfterTheSave (walkAll near seeds)
  pure (before ++ filter (`notElem` before) after)
  where near = hopsEitherWay 1 allRelations <> flock

-- | A note's flock: the notes it follows or is followed by, and theirs,
-- up to three hops (the server's bound, so that a long chain of
-- follows does not draw the whole graph).
flock :: Path Node Node
flock = upTo 3 (followsP <> followersP)

-- | A walk, in words, for an error message or a folder's herald.
explain :: Path Node Node -> String
explain = describe
