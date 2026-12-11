{-# LANGUAGE GADTs #-}
-- | The domains, run against a small graph held in memory. Each check
-- states one property in a line or two; most are properties the
-- server's own tests check case by case (see README.org, "Tests this
-- makes superfluous").
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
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
import qualified Skg.Lang.Ask as A
import qualified Skg.Lang.Draw as V
import qualified Skg.Lang.Language as L
import qualified Skg.Lang.Rules as R
import qualified Skg.Lang.Save as LS
import qualified Skg.Lang.Search as S
import Skg.Lang.MyFolders (myView)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  results <- sequence checks
  let failed = [ n | (n, False) <- results ]
  mapM_ (\(n, ok) -> putStrLn ((if ok then "ok    " else "FAIL  ") ++ n)) results
  unless (null failed) exitFailure

checks :: [IO (String, Bool)]
checks =
  [ check "the view language: the content view, drawn afresh, nothing asked for" $
      viewOutline [] == languageDrawn
  , check "the view language: folders asked for, and a user's folder in context" $
      viewOutline [ ("2", "mirrored content"), ("4", "containers")
                  , ("1", "unacknowledged") ]
        == languageAsked
  , check "search: each hit a root, write-protected, with its containers up to the roots" $
      searchOutline (S.search "four") Nothing == searchDrawn
  , check "search: narrowed to what the note at point contains, at any depth" $
      fst (runIn (const viewWorld) (S.answer (S.search "e" `L.within` L.recursively L.content)
                                             (Just (Node "3"))))
        == map Node ["7", "8", "9"]
  , check "search: the interactive search asks for the threshold only after option n" $
      let s = answering ["heron", "rn", "3"] S.interactiveSearch
          s' = answering ["heron", "b"] S.interactiveSearch
      in S.reading s == S.AsPatterns False && S.longTitles s == 3
         && S.inBodies s' && S.longTitles s' == 8
  , check "the graph rules: none broken in the example; a note containing itself is refused" $
      brokenGraphRules viewWorld == []
        && brokenGraphRules (withRecord "1" (\r -> r { recContains = "1" : recContains r }) viewWorld)
             == ["A note contains itself."]
  , check "a save is right when the view, redrawn, shows what the user left in it" $
      let d = runIn (const viewWorld) (V.draw myView [] 20 [Node "1"])
          withoutTwo = [ V.Drawn l (drop 1 kids) | V.Drawn l kids <- d ]
      in LS.savedAsShown d d && not (LS.savedAsShown withoutTwo d)
  , check "a fresh draw shows the root's content, in order" $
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
    -- The walks' orders (Skg.Domain.View, "THE WALKS, AND THEIR ORDERS").
  , check "a fresh draw spends its budget nearest the root first (level order)" $
      let d = runIn (sameEverywhere deep) (drawFresh 3 (Node "1"))
          at g = head [ h | h <- concatMap flatten d, standsFor (meta h) == Just g ]
          under g = head [ t | t <- concatMap subtrees d, standsFor (meta (rootLabel t)) == Just g ]
      in not (writeProtected (meta (at "3")))
         && writeProtected (meta (at "4")) && null (subForest (under "4"))
  , check "a fresh draw asks no more rounds of a wide tree than of a narrow one (a level is one batch)" $
      snd (roundsIn (sameEverywhere wide) (drawFresh 10 (Node "1")))
        == snd (roundsIn (sameEverywhere narrow) (drawFresh 10 (Node "1")))
  , check "a fresh draw of a containment cycle ends, the note's second occurrence write-protected and marked a cycle" $
      let d = runIn (sameEverywhere loop) (drawFresh 10 (Node "1"))
      in case d of
           [T.Node _ [T.Node _ [T.Node again []]]] ->
             standsFor (meta again) == Just "1" && writeProtected (meta again)
             && cycleFact (viewFacts (meta again))
           _ -> False
  , check "of two editable occurrences of a note, the shallower keeps it, though later in the text" $
      let held = holdEditability [occ "1" False [occ "3" False [occ "2" False []], occ "2" False []]]
      in case held of
           [T.Node _ [T.Node _ [deep2], shallow2]] ->
             writeProtected (meta (rootLabel deep2)) && not (writeProtected (meta (rootLabel shallow2)))
           _ -> False
  , check "pruning is postorder: a tombstone emptied by the pruning goes too, and its focus goes up" $
      let pruned = pruneTombstones [occ "1" False [tomb False [tomb True []]]]
      in case pruned of
           [T.Node r []] -> focused (meta r)
           _ -> False
  , check "the containerward chain shows a note met before once more, as a leaf" $
      map (fmap (fromMaybe "" . standsFor . meta)) (runIn (sameEverywhere diamond) (drawChain 10 (Node "4")))
        == [T.Node "2" [T.Node "1" [T.Node "0" []]], T.Node "3" [T.Node "1" []]]
  , check "hits in context: the minimal spanning forest, built from the leaves" $
      map (fmap gnid) (runIn (sameEverywhere small) (spanningForestOf [Node "4", Node "3"]))
        == [T.Node "1" [T.Node "2" [T.Node "4" []], T.Node "3" []]]
  , check "the spanning forest is the trie of the paths" $
      spanningForest [[1, 2, 4], [1, 3], [1, 2, 5 :: Int]]
        == [T.Node 1 [T.Node 2 [T.Node 4 [], T.Node 5 []], T.Node 3 []]]
  ]
  where
    check n ok = pure (n, ok)

--------------------------------------------------------------------------
-- Running.

-- | The plan's changes: everything but the signals.
changes :: Plan -> [Instruction]
changes = filter (not . signal) . instructions
  where
    signal i = case i of
      Shown {} -> True
      _ -> False

validated :: Buffer -> [Problem]
validated b = runIn (sameEverywhere small) (validate (Saving b drawn (planOf b drawn) [] []))

planOf :: Buffer -> Buffer -> Plan
planOf saved' baseline' = runIn (sameEverywhere small) (savePlan saved' baseline')

severities :: World -> [Severity]
severities w = map severity (runIn (sameEverywhere w) (checkGraph (Judging Startup (map Node ["1", "2", "3", "4", "5"]))))

heraldText :: Gnid -> String
heraldText g = joinTokens (runIn (sameEverywhere small) (heraldOf defaultScheme c))
  where c = head [ x | x <- everyHeadline drawn, standsFor (meta (here x)) == Just g ]

-- | A buffer's titles, as a tree: what a reader sees.
shape :: Buffer -> [Tree String]
shape = map (fmap headlineTitle)

-- | Every subtree, the tree itself first.
subtrees :: Tree a -> [Tree a]
subtrees t = t : concatMap subtrees (subForest t)

-- | An occurrence of G, write-protected or not, over KIDS.
occ :: Gnid -> Bool -> Buffer -> Tree Headline
occ g wp = T.Node (Headline (plainMeta Occurrence) { standsFor = Just g, writeProtected = wp } g Nothing)

-- | A tombstone, focused or not.
tomb :: Bool -> Buffer -> Tree Headline
tomb f = T.Node (Headline (plainMeta Tombstone) { focused = f } "" Nothing)

subForestLabels :: Tree a -> [a]
subForestLabels = map rootLabel . subForest

--------------------------------------------------------------------------
-- Buffers.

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

drawn :: Buffer
drawn = runIn (sameEverywhere small) (drawFresh 10 (Node "1"))

--------------------------------------------------------------------------
-- The graph.

-- | 1 contains 2 and 3; 2 contains 4; 4 contains 6.
deep :: World
deep = world
  [ ("1", (blankNote "root" "pub") { recContains = ["2", "3"] })
  , ("2", (blankNote "two" "pub") { recContains = ["4"] })
  , ("3", blankNote "three" "pub")
  , ("4", (blankNote "four" "pub") { recContains = ["6"] })
  , ("6", blankNote "six" "pub") ]
  ["pub"] []

-- | 1 contains 2, 3 and 4; each of those contains one more.
wide :: World
wide = world
  ([ ("1", (blankNote "root" "pub") { recContains = ["2", "3", "4"] }) ]
   ++ [ (g, (blankNote g "pub") { recContains = [g ++ "x"] }) | g <- ["2", "3", "4"] ]
   ++ [ (g ++ "x", blankNote (g ++ "x") "pub") | g <- ["2", "3", "4"] ])
  ["pub"] []

-- | 1 contains 2, which contains one more.
narrow :: World
narrow = world
  [ ("1", (blankNote "root" "pub") { recContains = ["2"] })
  , ("2", (blankNote "2" "pub") { recContains = ["2x"] })
  , ("2x", blankNote "2x" "pub") ]
  ["pub"] []

-- | 1 contains 2, and 2 contains 1.
loop :: World
loop = world
  [ ("1", (blankNote "one" "pub") { recContains = ["2"] })
  , ("2", (blankNote "two" "pub") { recContains = ["1"] }) ]
  ["pub"] []

-- | 0 contains 1; 1 contains 2 and 3; both contain 4.
diamond :: World
diamond = world
  [ ("0", (blankNote "zero" "pub") { recContains = ["1"] })
  , ("1", (blankNote "one" "pub") { recContains = ["2", "3"] })
  , ("2", (blankNote "two" "pub") { recContains = ["4"] })
  , ("3", (blankNote "three" "pub") { recContains = ["4"] })
  , ("4", blankNote "four" "pub") ]
  ["pub"] []

-- | As 'cyclic', with 5 homed in a foreign skgrepo.
cyclicForeign :: World
cyclicForeign = withRecord "5" (\r -> r { recHome = "theirs" }) cyclic

-- | As 'small', but 2 also contains 5, which follows it (B10).
cyclic :: World
cyclic = withRecord "2" (\r -> r { recContains = ["4", "5"] }) small

-- | 1 contains 2 and 3; 2 contains 4; 5 follows 2.
small :: World
small = world
  [ ("1", (blankNote "root" "pub") { recContains = ["2", "3"] })
  , ("2", (blankNote "two" "pub") { recContains = ["4"] })
  , ("3", blankNote "three" "pub")
  , ("4", blankNote "four" "pub")
  , ("5", (blankNote "five" "pub") { recFollows = ["2"] }) ]
  ["pub", "priv"] ["theirs"]

withRecord :: Gnid -> (NoteRecord -> NoteRecord) -> World -> World
withRecord g f w = w { notes = Map.adjust f g (notes w) }

-- | The content view of the view language ('Skg.Lang.Content', with
-- 'Skg.Lang.MyFolders'), drawn from 1 in 'viewWorld', asking for
-- REQUESTS.
viewOutline :: V.Requests -> [String]
viewOutline requests =
  V.outline (runIn (const viewWorld) (V.draw myView requests 20 [Node "1"]))

-- | The search view, for SEARCH asked at POINT.
searchOutline :: S.Search -> Maybe Node -> [String]
searchOutline s point = runIn (const viewWorld) $ do
  (roots, parts) <- S.answer s point
  V.outline <$> V.draw S.searchView [ (gnid n, p) | (n, p) <- parts ] 20 roots

searchDrawn :: [String]
searchDrawn =
  [ "4 (wp)"
  , "  [containers]"
  , "    2 (wp)"
  , "      1 (wp)"
  , "    3 (wp)"
  , "      1 (wp)" ]

-- | What a command makes of ANSWERS, given in order; nothing is so.
answering :: [String] -> A.Ask a -> a
answering _ (A.Done a) = a
answering as (A.Asking q k) = case q of
  A.Known _ -> answering as (k False)
  A.Text _ -> next k id
  A.Number _ -> next k read
  A.Letters _ _ -> next k id
  A.OneOf _ cs -> next k (\a -> fromMaybe (snd (head cs)) (lookup a cs))
  A.YesNo _ -> next k (== "y")
  where
    next :: (b -> A.Ask a) -> (String -> b) -> a
    next k' f = answering (drop 1 as) (k' (f (head as)))

-- | The graph rules W breaks: what each says.
brokenGraphRules :: World -> [String]
brokenGraphRules w =
  [ R.says r | r <- R.graphRules, R.TheGraphAfter rel <- [R.judges r]
             , any (\g -> not (null (runIn (const w) (L.relate rel (L.Here (Node g) Nothing)))))
                   (Map.keys (notes w)) ]

-- | What the content view shows with nothing asked for. 2 has a flock,
-- since 5 follows it; 5 is drawn one level deep, what it contains that
-- 3 keeps in a folder of its own; what it adds to 2 (6) claims, since
-- placing a child there would add it to 5's content. 4's second
-- occurrence is write-protected, though it claims.
languageDrawn :: [String]
languageDrawn =
  [ "1"
  , "  2 (claims)"
  , "    [flock]"
  , "      5 (wp)"
  , "        [kept elsewhere]"
  , "          7 (wp)"
  , "        6 (wp) (claims)"
  , "    4 (claims)"
  , "  3 (claims)"
  , "    4 (wp) (claims)"
  , "    7 (claims)"
  , "      8 (claims)"
  , "        9 (claims)" ]

-- | The same, asked for 2's mirrored content, 4's containers (each
-- with its chain, up to the root) and 1's unacknowledged notes: only
-- 9, whose one container is another's, drawn where it sits.
languageAsked :: [String]
languageAsked =
  [ "1"
  , "  2 (claims)"
  , "    [flock]"
  , "      5 (wp)"
  , "        [kept elsewhere]"
  , "          7 (wp)"
  , "        6 (wp) (claims)"
  , "    [mirrored content]"
  , "      6 (wp)"
  , "      7 (wp)"
  , "    4 (claims)"
  , "      [containers]"
  , "        2 (wp)"
  , "          1 (wp)"
  , "        3 (wp)"
  , "          1 (wp)"
  , "  3 (claims)"
  , "    4 (wp) (claims)"
  , "      [containers]"
  , "        2 (wp)"
  , "          1 (wp)"
  , "        3 (wp)"
  , "          1 (wp)"
  , "    7 (claims)"
  , "      8 (claims)"
  , "        9 (claims)"
  , "  [unacknowledged]"
  , "    3 (wp)"
  , "      7 (wp)"
  , "        8 (wp)"
  , "          9 (wp)" ]

-- | 1 contains 2 and 3; both contain 4; 3 also contains 7, which
-- contains 8 and it 9, both another's. 5, another's, follows 2 and
-- contains 6 (another's) and 7.
viewWorld :: World
viewWorld = world
  [ ("1", (blankNote "root" "pub") { recContains = ["2", "3"] })
  , ("2", (blankNote "two" "pub") { recContains = ["4"] })
  , ("3", (blankNote "three" "pub") { recContains = ["4", "7"] })
  , ("4", blankNote "four" "pub")
  , ("5", (blankNote "five" "theirs") { recFollows = ["2"], recContains = ["6", "7"] })
  , ("6", blankNote "six" "theirs")
  , ("7", (blankNote "seven" "pub") { recContains = ["8"] })
  , ("8", (blankNote "eight" "theirs") { recContains = ["9"] })
  , ("9", blankNote "nine" "theirs") ]
  ["pub"] ["theirs"]
