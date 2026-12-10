-- | The domains, run against a small graph held in memory. Each check
-- states one property in a line or two; most are properties the
-- server's own tests check case by case (see README.org, "Tests this
-- makes superfluous").
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Data.Tree (Tree, flatten, rootLabel, subForest)
import qualified Data.Tree as T
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Skg.Core.Buffer
import Skg.Core.Check (Problem (..), Severity (..))
import Skg.Core.Graph
import Skg.Core.Instruction
import Skg.Core.Memory
import Skg.Core.Path (walk)
import Skg.Domain.Grammar (Mode (..))
import Skg.Domain.Heralds
import Skg.Domain.NodeProperties
import Skg.Domain.Save
import Skg.Domain.Traversals
import Skg.Domain.Validation
import Skg.Domain.View

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  results <- sequence checks
  let failed = [ n | (n, False) <- results ]
  mapM_ (\(n, ok) -> putStrLn ((if ok then "ok    " else "FAIL  ") ++ n)) results
  unless (null failed) exitFailure

checks :: [IO (String, Bool)]
checks =
  [ check "a fresh draw shows the root's content, in order" $
      map headlineTitle (subForestLabels (head drawn)) == ["two", "three"]
  , check "a fresh draw numbers its viewnodes" $
      all (/= Nothing) (map (vnid . meta) (concatMap flatten drawn))
    -- This one found a bug: the flock folder drew 2's follower 5
    -- claiming, so the save read it back as a note 2 follows.
  , check "saving a buffer as drawn changes nothing (draw, then save, is the identity)" $
      changes (planOf drawn drawn) == []
  , check "removing a child from an editable note removes it from the note's content" $
      Members "1" (ListOf Contains) [("2", Nothing)] `elem` changes (planOf withoutThree drawn)
  , check "a typed headline is a new note, homed with its parent, and joins the content" $
      let is = changes (planOf withTyped drawn)
      in Create "new:typed" (Skgrepo "pub") `elem` is
         && Members "1" (ListOf Contains) [("2", Nothing), ("3", Nothing), ("new:typed", Nothing)] `elem` is
  , check "two editable occurrences of one note are refused" $
      any ((== "oneEditableOccurrence") . problemRule) (validated twoEditable)
  , check "a buffer as drawn has no problems" $
      validated drawn == []
  , check "the grammar refuses a note filed in an alias folder" $
      any (\p -> problemRule p == "grammar" && "aliasFolder" `isInfixOf` problemSays p) (validated misfiled)
  , check "independent questions cost one round" $
      snd (roundsIn (sameEverywhere small) (traverse title (map Node ["1", "2", "3", "4", "5"]))) == 1
  , check "dependent questions cost one round each" $
      snd (roundsIn (sameEverywhere small) (title (Node "1") >>= \_ -> title (Node "2"))) == 2
  , check "a refresh of a fresh draw changes nothing (CE1's fixpoint)" $
      shape (runIn (sameEverywhere small) (refresh ContentView drawn)) == shape drawn
  , check "a refresh reinstates content the buffer lacks" $
      shape (runIn (sameEverywhere small) (refresh ContentView withoutThree)) == shape drawn
  , check "ancestry walks every container up" $
      runIn (sameEverywhere small) (walk ancestry (Node "4")) == [Node "2", Node "1"]
  , check "followers' containers, the user's example folder goal" $
      runIn (sameEverywhere cyclic) (walk followersContainers (Node "2")) == [Node "2"]
  , check "a note's relation counts herald" $
      heraldText "2" == "1/1C 1/0F"
  , check "B10 refuses at startup when both notes are owned" $
      severities cyclic == [Refuse]
  , check "B10 only warns at startup when one note is foreign (one rule, not three)" $
      severities cyclicForeign == [Warn]
  ]
  where
    check n ok = pure (n, ok)

--------------------------------------------------------------------------
-- The graph.

-- | 1 contains 2 and 3; 2 contains 4; 5 follows 2.
small :: World
small = world
  [ ("1", (blankNote "root" "pub") { recContains = ["2", "3"] })
  , ("2", (blankNote "two" "pub") { recContains = ["4"] })
  , ("3", blankNote "three" "pub")
  , ("4", blankNote "four" "pub")
  , ("5", (blankNote "five" "pub") { recFollows = ["2"] }) ]
  ["pub", "priv"] ["theirs"]

-- | As 'small', but 2 also contains 5, which follows it (B10).
cyclic :: World
cyclic = withRecord "2" (\r -> r { recContains = ["4", "5"] }) small

-- | As 'cyclic', with 5 homed in a foreign skgrepo.
cyclicForeign :: World
cyclicForeign = withRecord "5" (\r -> r { recHome = "theirs" }) cyclic

withRecord :: Gnid -> (NoteRecord -> NoteRecord) -> World -> World
withRecord g f w = w { notes = Map.adjust f g (notes w) }

--------------------------------------------------------------------------
-- Buffers.

drawn :: Buffer
drawn = runIn (sameEverywhere small) (drawFresh 10 (Node "1"))

-- | The drawn buffer with "three" deleted by the user.
withoutThree :: Buffer
withoutThree = [ t { subForest = filter ((/= "three") . headlineTitle . rootLabel) (subForest t) } | t <- drawn ]

-- | The drawn buffer with a headline typed under the root.
withTyped :: Buffer
withTyped = [ t { subForest = subForest t ++ [T.Node typed []] } | t <- drawn ]
  where typed = Headline (plainMeta Occurrence) "typed" Nothing

-- | The drawn buffer with note 2's subtree pasted twice.
twoEditable :: Buffer
twoEditable = [ t { subForest = subForest t ++ take 1 (subForest t) } | t <- drawn ]

-- | Note 3 filed under an alias folder of the root.
misfiled :: Buffer
misfiled = [ t { subForest = [T.Node folder [three]] } | t <- drawn ]
  where
    folder = Headline (plainMeta (Folder (FolderKind "aliasFolder"))) "" Nothing
    three = head [ s | s <- subForest (head drawn), headlineTitle (rootLabel s) == "three" ]

--------------------------------------------------------------------------
-- Running.

planOf :: Buffer -> Buffer -> Plan
planOf saved' baseline' = runIn (sameEverywhere small) (savePlan saved' baseline')

-- | The plan's changes: everything but the signals.
changes :: Plan -> [Instruction]
changes = filter (not . signal) . instructions
  where
    signal i = case i of
      Shown {} -> True
      _ -> False

validated :: Buffer -> [Problem]
validated b = runIn (sameEverywhere small) (validate (Saving b drawn (planOf b drawn) [] []))

severities :: World -> [Severity]
severities w = map severity (runIn (sameEverywhere w) (checkGraph (Judging Startup (map Node ["1", "2", "3", "4", "5"]))))

heraldText :: Gnid -> String
heraldText g = joinTokens (runIn (sameEverywhere small) (heraldOf defaultScheme c))
  where c = head [ x | x <- everyHeadline drawn, standsFor (meta (here x)) == Just g ]

-- | A buffer's titles, as a tree: what a reader sees.
shape :: Buffer -> [Tree String]
shape = map (fmap headlineTitle)

subForestLabels :: Tree a -> [a]
subForestLabels = map rootLabel . subForest
