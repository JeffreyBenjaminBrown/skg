-- | PROPOSAL. A graph held in memory, that answers the language's
-- questions: for tests, and to show that the language runs. (The
-- server would answer the same questions from its own graph; see
-- 'Skg.Core.Query.runQuery'.)
--
-- One 'World' per version of the graph ('Graph': the current graph,
-- the baseline, the graph after the save). A test that does not care
-- gives one world for all of them ('sameEverywhere').
module Skg.Core.Memory
  ( World (..)
  , NoteRecord (..)
  , blankNote
  , world
  , sameEverywhere
  , answerIn
  , runIn
  , roundsIn
  ) where

import Data.Functor.Identity (Identity (..))
import qualified Data.Map as Map
import Data.Char (toLower)
import Data.List (elemIndex, isInfixOf)
import Data.Maybe (fromMaybe)
import Skg.Core.Graph
import Skg.Core.Query

-- | One note, as stored.
data NoteRecord = NoteRecord
  { recTitle :: String
  , recBody :: Maybe String
  , recHome :: String
  , recContains, recFollows, recHides, recLinks :: [Gnid]
  , recAliases :: [String]
  , recExtraIds :: [Gnid]
  , recFlags :: [String]
  , recSections :: [Section]
    -- ^ Its files besides the home's, illegal ones included.
  , recRelRepos :: [(Gnid, String)]
    -- ^ The members whose membership it records in a skgrepo other than
    -- its home, and that skgrepo.
  , recAliasRepos :: [(String, String)]
    -- ^ The aliases it records in a skgrepo other than its home, and
    -- that skgrepo.
  }

-- | A note titled T, homed in R, related to nothing.
blankNote :: String -> String -> NoteRecord
blankNote t r = NoteRecord t Nothing r [] [] [] [] [] [] [] [] [] []

-- | One version of the graph, with the configuration.
data World = World
  { notes :: Map.Map Gnid NoteRecord
  , ownedLadder :: [String]    -- ^ The owned skgrepos, most public first.
  , foreignRepos :: [String]
  , restrictedOut :: [String]  -- ^ Skgrepos the restriction hides now.
  , changedFiles :: [Gnid]     -- ^ The notes whose files differ from HEAD's.
  }

world :: [(Gnid, NoteRecord)] -> [String] -> [String] -> World
world ns owned' foreign' = World (Map.fromList ns) owned' foreign' [] []

-- | The same world as every version of the graph.
sameEverywhere :: World -> Graph -> World
sameEverywhere w _ = w

-- | Answer one question in one world.
answerIn :: World -> Question a -> a
answerIn w q = case q of
  Related r Out n -> map Gnode (outOf r (recordOf n))
  Related r In n -> [ Gnode g | (g, rec) <- Map.toList (notes w), gnid n `elem` outOf r (Just rec) ]
  Memberships n ->
    [ Membership n r m (Skgrepo (maybe "" (\rec -> fromMaybe (recHome rec) (lookup m (recRelRepos rec))) (recordOf n)))
    | r <- [Contains, Follows, Hides], m <- outOf r (recordOf n) ]
  Exists g -> isJust' (resolveIn g)
  Resolve g -> Gnode <$> resolveIn g
  Title n -> maybe "" recTitle (recordOf n)
  Body n -> recordOf n >>= recBody
  Aliases n -> maybe [] recAliases (recordOf n)
  AliasRepos n -> maybe [] (\rec -> [ (a, Skgrepo (fromMaybe (recHome rec) (lookup a (recAliasRepos rec))))
                                    | a <- recAliases rec ]) (recordOf n)
  ExtraIds n -> maybe [] recExtraIds (recordOf n)
  Flags n -> maybe [] recFlags (recordOf n)
  Home n -> Skgrepo (maybe "" recHome (recordOf n))
  AttributionOf _ -> Nothing
  Echoes _ -> []
  Sections n -> case recordOf n of
    Nothing -> []
    Just rec -> Section (Skgrepo (recHome rec)) (Just (recTitle rec)) (recBody rec) (recContains rec)
                : recSections rec
  -- In memory, no ranking: each note whose title (or body) holds every
  -- word, else whose alias does, in ID order.
  Matching ws bodies ->
    [ Hit (Gnode g) (not inTitle)
    | (g, rec) <- Map.toList (notes w)
    , let inTitle = holdsAll (recTitle rec) || (bodies && maybe False holdsAll (recBody rec))
    , inTitle || any holdsAll (recAliases rec) ]
    where holdsAll text = all (\x -> map toLower x `isInfixOf` map toLower text) ws
  Configured (Skgrepo r) -> r `elem` ownedLadder w ++ foreignRepos w
  -- In memory the config is declared owned first, then foreign.
  Declared -> map Skgrepo (ownedLadder w ++ foreignRepos w)
  ChangedSinceHead -> map Gnode (changedFiles w)
  Owned (Skgrepo r) -> r `elem` ownedLadder w
  MorePublicThan (Skgrepo a) (Skgrepo b) ->
    case (elemIndex a (ownedLadder w), elemIndex b (ownedLadder w)) of
      (Just i, Just j) -> i < j
      _ -> False
  ShownNow (Skgrepo r) -> r `notElem` restrictedOut w
  where
    recordOf n = Map.lookup (gnid n) (notes w)
    known g = isJust' (resolveIn g)
    resolveIn g
      | Map.member g (notes w) = Just g
      | otherwise = case [ p | (p, rec) <- Map.toList (notes w), g `elem` recExtraIds rec ] of
          (p : _) -> Just p
          [] -> Nothing
    outOf r = maybe [] $ \rec -> case r of
      Contains -> recContains rec
      Follows -> recFollows rec
      Hides -> recHides rec
      LinksTo -> recLinks rec
    isJust' = maybe False (const True)

-- | Run a computation against the worlds, one per version.
runIn :: (Graph -> World) -> Q a -> a
runIn ws q = runIdentity (runQuery (\g question -> Identity (answerIn (ws g) question)) q)

-- | Run it, and count its rounds: how many times it had to wait on the
-- graph. Independent questions share a round ('Skg.Core.Query').
roundsIn :: (Graph -> World) -> Q a -> (a, Int)
roundsIn ws = go 0
  where
    go k (Done a) = (a, k)
    go k (Blocked batch) =
      go (k + 1) (runIdentity (runBatch (\g question -> Identity (answerIn (ws g) question)) batch))
