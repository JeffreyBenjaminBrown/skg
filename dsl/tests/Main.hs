-- | Checks of skg's language ('Skg.Lang'), each a property in a line
-- or two, run against small graphs held in memory ('Skg.Core.Memory').
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import Data.Maybe (fromMaybe)
import qualified Data.Map as Map
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Skg.Core.Graph
import Skg.Core.Memory
import Skg.Core.Query (Graph (AtHead))
import qualified Skg.Lang.Ask as A
import qualified Skg.Lang.DataProblems as D
import qualified Skg.Lang.Diff as Df
import Skg.Lang.Content (ContentFolder (..), contentView, foldersNamed)
import qualified Skg.Lang.Draw as V
import qualified Skg.Lang.Language as L
import qualified Skg.Lang.Request as Rq
import qualified Skg.Lang.Report as Rp
import qualified Skg.Lang.Refresh as Rf
import Skg.Lang.MyFolders (MyFolder (..), myView)
import qualified Skg.Lang.SaveMayNot as R
import qualified Skg.Lang.Save as LS
import qualified Skg.Lang.Search as S

-- | W, with note G's record changed by F.
withRecord :: Gnid -> (NoteRecord -> NoteRecord) -> World -> World
withRecord g f w = w { notes = Map.adjust f g (notes w) }

-- | a contains b, and hides g. f, another's, follows b, and contains g
-- and h.
hideWorld :: World
hideWorld = world
  [ ("a", (blankNote "a" "pub") { recContains = ["b"], recHides = ["g"] })
  , ("b", blankNote "b" "pub")
  , ("f", (blankNote "f" "theirs") { recFollows = ["b"], recContains = ["g", "h"] })
  , ("g", blankNote "g" "theirs")
  , ("h", blankNote "h" "theirs") ]
  ["pub"] ["theirs"]

-- | The same, and z contains b too: b's containerward path forks.
forkWorld :: World
forkWorld = hideWorld
  { notes = Map.insert "z" ((blankNote "z" "pub") { recContains = ["b"] }) (notes hideWorld) }

-- | The content view of W, drawn from ROOT, asking for REQUESTS
-- ('askedOutline').
outlineIn :: World -> Gnid -> [(Path, Rq.Request)] -> [String]
outlineIn = askedOutline contentView

-- | A headline, as a test names it: by what each headline on the way
-- to it from its root shows.
type Path = [L.Vnode]

-- | View V of W drawn from ROOT, then refreshed answering REQUESTS,
-- each made at the headline its path finds, as a user makes one at a
-- headline they see. A request whose headline is not drawn yet waits
-- for a refresh that draws it.
askedOutline :: L.View -> World -> Gnid -> [(Path, Rq.Request)] -> [String]
askedOutline v w root requests =
  V.outline (Rf.heldDrawn (go (Rf.held (run (V.draw v 20 [Gnode root]))) requests (length requests)))
  where
    run :: Q a -> a
    run = runIn (const w)
    go b [] _ = b
    go b _ 0 = b
    go b rs n =
      let found p = take 1 [ Rf.vnid h | (p', h) <- headlines [] b, p' == p ]
          now = [ (i, q) | (p, q) <- rs, i <- found p ]
          later = [ (p, q) | (p, q) <- rs, null (found p) ]
      in go (run (Rf.refresh v 20 b now)) later (n - 1)

-- | At HEAD: 1 contains 2 and 3; 2 is titled "two"; 3 contains 4. 2
-- contains 6, which contains 7, both unchanged.
headWorld :: World
headWorld = world (
  [ ("1", (blankNote "one" "pub") { recContains = ["2", "3"] })
  , ("2", (blankNote "two" "pub") { recContains = ["6"] })
  , ("3", (blankNote "three" "pub") { recContains = ["4"] })
  , ("4", blankNote "four" "pub") ] ++ unchangedBelow2)
  ["pub"] []

-- | Now: 2 is retitled "TWO", 3 is deleted, and 1 contains a new 5.
nowWorld :: World
nowWorld = (world (
  [ ("1", (blankNote "one" "pub") { recContains = ["2", "5"] })
  , ("2", (blankNote "TWO" "pub") { recContains = ["6"] })
  , ("4", blankNote "four" "pub")
  , ("5", blankNote "five" "pub") ] ++ unchangedBelow2)
  ["pub"] []) { changedFiles = ["1", "2", "3", "5"] }

-- | At HEAD: r contains a, b, h and q; a's body is "one", "two"; s, a
-- root of its own, contains c then d.
movesHead :: World
movesHead = world
  [ ("r", (blankNote "r" "pub") { recContains = ["a", "b", "h", "q"] })
  , ("a", (blankNote "a" "pub") { recBody = Just "one\ntwo" })
  , ("b", blankNote "b" "pub")
  , ("h", blankNote "h" "pub")
  , ("q", blankNote "q" "pub")
  , ("s", (blankNote "s" "pub") { recContains = ["c", "d"] })
  , ("c", blankNote "c" "pub")
  , ("d", blankNote "d" "pub") ]
  ["pub", "priv"] []

-- | Now: a acquired q, and its body's second line is "three"; r
-- records b in priv; h moved home to priv; s holds d before c.
movesNow :: World
movesNow = (world
  [ ("r", (blankNote "r" "pub") { recContains = ["a", "b", "h"], recRelRepos = [("b", "priv")] })
  , ("a", (blankNote "a" "pub") { recBody = Just "one\nthree", recExtraIds = ["q"] })
  , ("b", blankNote "b" "pub")
  , ("h", blankNote "h" "priv")
  , ("s", (blankNote "s" "pub") { recContains = ["d", "c"] })
  , ("c", blankNote "c" "pub")
  , ("d", blankNote "d" "pub") ]
  ["pub", "priv"] []) { changedFiles = ["r", "a", "h", "s", "q"] }

-- | The two, as a straddle.
movesStraddle :: Graph -> World
movesStraddle g = if g == AtHead then movesHead else movesNow

-- | A buffer of the moves worlds: its roots, and what it draws.
bufferOf :: Df.Buffer -> ([Gnode], [String])
bufferOf b = runIn movesStraddle $ do
  rs <- Df.rootsIn b
  drawn <- V.draw (Df.diffViewOf b) 20 rs
  pure (rs, V.outline drawn)

-- | What the buffer of all changes draws in the moves worlds: a's body
-- diff and the ghost it acquired; b's membership, moved; h's home,
-- moved; q's ghost, naming its acquirer; and s's reorder, its
-- unchanged members write-protected in the new order.
allMovesDrawn :: [String]
allMovesDrawn =
  [ "r"
  , "  a Δ (claims)"
  , "    [old title and body]"
  , "      \"a\""
  , "      \"one\ntwo\""
  , "      [body diff]"
  , "        \"  one\""
  , "        \"- two\""
  , "        \"+ three\""
  , "    [it acquired]"
  , "      q ∃- ~+ (wp)"
  , "  b (wp) (claims)"
  , "    [its membership moved]"
  , "      \"from pub to priv\""
  , "  h Δ (claims)"
  , "    [its home moved]"
  , "      \"-pub +priv\""
  , "  q ∃- ~- (wp)"
  , "    [it was acquired by]"
  , "      a Δ ~+ (wp)"
  , "s"
  , "  [its other changes]"
  , "    \"its content was reordered:\""
  , "    \"- c\""
  , "    \"  d\""
  , "    \"+ c\""
  , "  d (wp) (claims)"
  , "  c (wp) (claims)" ]

-- | Whether a leaf is a member gained or lost.
isMember :: Df.Leaf -> Bool
isMember l = case l of
  Df.Member {} -> True
  _ -> False

-- | The notes a drawing makes editable: the note lines without "(wp)".
editableIn :: [String] -> [String]
editableIn o = [ takeWhile (/= ' ') (dropWhile (== ' ') l) | l <- o
               , not ("(wp)" `isInfixOf` l), not ("[" `isPrefixOf` dropWhile (== ' ') l)
               , not ("\"" `isPrefixOf` dropWhile (== ' ') l) ]

-- | The walk through mirrors, from docs/diff-view.org: x is the user's;
-- their xf follows x and contains their y; the user's new yf follows y.
mirrorsHead, mirrorsNow :: World
mirrorsHead = world
  [ ("x", blankNote "x" "pub")
  , ("xf", (blankNote "xf" "theirs") { recFollows = ["x"], recContains = ["y"] })
  , ("y", blankNote "y" "theirs") ]
  ["pub"] ["theirs"]
mirrorsNow = (mirrorsHead
  { notes = Map.insert "yf" ((blankNote "yf" "pub") { recFollows = ["y"] }) (notes mirrorsHead) })
  { changedFiles = ["yf"] }

-- | The two, as a straddle.
mirrorsStraddle :: Graph -> World
mirrorsStraddle g = if g == AtHead then mirrorsHead else mirrorsNow

-- | A straddle in which only the files of CHANGED differ, NOW being
-- the world now and HEAD's the same notes with CHANGED's titles as
-- they were ("old").
retitled :: [(Gnid, NoteRecord)] -> [Gnid] -> Graph -> World
retitled ns changed g
  | g == AtHead = world [ (i, if i `elem` changed then r { recTitle = "old" } else r) | (i, r) <- ns ] ["pub"] []
  | otherwise = (world ns ["pub"] []) { changedFiles = changed }

-- | p contains a and b; a and b both contain m.
diamond :: [(Gnid, NoteRecord)]
diamond =
  [ ("p", (blankNote "p" "pub") { recContains = ["a", "b"] })
  , ("a", (blankNote "a" "pub") { recContains = ["m"] })
  , ("b", (blankNote "b" "pub") { recContains = ["m"] })
  , ("m", blankNote "m" "pub") ]

-- | c1 and c2 contain each other.
cycleOfTwo :: [(Gnid, NoteRecord)]
cycleOfTwo =
  [ ("c1", (blankNote "c1" "pub") { recContains = ["c2"] })
  , ("c2", (blankNote "c2" "pub") { recContains = ["c1"] }) ]

-- | f1 and f2, the user's, uncontained, follow each other.
ringOfTwo :: [(Gnid, NoteRecord)]
ringOfTwo =
  [ ("f1", (blankNote "f1" "pub") { recFollows = ["f2"] })
  , ("f2", (blankNote "f2" "pub") { recFollows = ["f1"] }) ]

-- | 6, under 2, contains 7, in both graphs.
unchangedBelow2 :: [(Gnid, NoteRecord)]
unchangedBelow2 =
  [ ("6", (blankNote "six" "pub") { recContains = ["7"] })
  , ("7", blankNote "seven" "pub") ]

-- | The world at HEAD for the HEAD graph, and now for every other.
straddling :: Graph -> World
straddling g = if g == AtHead then headWorld else nowWorld

-- | What the diff view draws from 1: 2 retitled, with its old title,
-- and 6, outside U, write-protected, its content not drawn; 3 a ghost,
-- claiming nothing, holding its old content; 5 new.
diffDrawn :: [String]
diffDrawn =
  [ "1"
  , "  2 Δ (claims)"
  , "    [old title and body]"
  , "      \"two\""
  , "    6 (wp) (claims)"
  , "  3 ∃- ~- (wp)"
  , "    4 ~- (wp)"
  , "  5 ∃+ ~+ (claims)" ]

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

-- | The headline reached from the root through these notes.
at :: [Gnid] -> Path
at = map (L.GnodeVnode . Gnode)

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
             , any (\g -> not (null (runIn (const w) (L.relate rel (L.rootShowing (Gnode g))))))
                   (Map.keys (notes w)) ]

-- | The content view of the view language ('Skg.Lang.Content', with
-- 'Skg.Lang.MyFolders'), drawn from 1 in 'viewWorld', asking for
-- REQUESTS ('askedOutline').
viewOutline :: [(Path, Rq.Request)] -> [String]
viewOutline = askedOutline myView viewWorld "1"

-- | The content view of 'viewWorld' from 1, as a buffer the user has.
freshBuffer :: [Rf.Held]
freshBuffer = Rf.held (runIn (const viewWorld) (V.draw myView 20 [Gnode "1"]))

-- | X contains y, and p, whose home the skgrepo restriction hides, and
-- "gone", which no note answers to; a and b contain x; z stands
-- apart.
strayWorld :: World
strayWorld = (world
  [ ("x", (blankNote "x" "pub") { recContains = ["y", "p", "gone"] })
  , ("y", blankNote "y" "pub")
  , ("p", blankNote "p" "priv")
  , ("a", (blankNote "a" "pub") { recContains = ["x"] })
  , ("b", (blankNote "b" "pub") { recContains = ["x"] })
  , ("z", blankNote "z" "pub") ]
  ["pub", "priv"] []) { restrictedOut = ["priv"] }

-- | B refreshed in W, answering ASKED.
refreshedIn :: World -> [Rf.Held] -> Rq.Asked -> [Rf.Held]
refreshedIn w b a = runIn (const w) (Rf.refresh contentView 20 b a)

-- | X drawn in 'strayWorld', with its containers folder shown.
withContainers :: [Rf.Held]
withContainers =
  let b0 = Rf.held (runIn (const strayWorld) (V.draw contentView 20 [Gnode "x"]))
  in refreshedIn strayWorld b0 [ (vnidAt b0 (at ["x"]), Rq.ShowFolder (L.Folder ContainersFolder)) ]

-- | B, with F applied to the children of the headline at PATH.
editedAt :: Path -> ([Rf.Held] -> [Rf.Held]) -> [Rf.Held] -> [Rf.Held]
editedAt path f = go []
  where
    go above = map $ \h ->
      let p = above ++ [V.lineShows (Rf.heldLine h)]
          kids = go p (Rf.heldKids h)
      in h { Rf.heldKids = if p == path then f kids else kids }

-- | A headline the user typed: note G, claiming nothing, numbered I.
typed :: Int -> Gnid -> Rf.Held
typed i g = Rf.Held (Rq.Vnid i) (V.NoteLine (Gnode g) False False Nothing []) False [] []

containersAt :: Path
containersAt = at ["x"] ++ [L.FolderVnode (L.Folder ContainersFolder)]

-- | B refreshed, answering ASKED.
refreshed :: [Rf.Held] -> Rq.Asked -> [Rf.Held]
refreshed b a = runIn (const viewWorld) (Rf.refresh myView 20 b a)

-- | The vnid of the headline at PATH in B.
vnidAt :: [Rf.Held] -> Path -> Rq.Vnid
vnidAt b path = head [ Rf.vnid h | (p, h) <- headlines [] b, p == path ]

-- | Every headline of B, with its path.
headlines :: Path -> [Rf.Held] -> [(Path, Rf.Held)]
headlines above = concatMap $ \h ->
  let p = above ++ [V.lineShows (Rf.heldLine h)]
  in (p, h) : headlines p (Rf.heldKids h)

-- | The search view, for SEARCH asked at POINT.
searchOutline :: S.Search -> Maybe Gnode -> [String]
searchOutline s point = runIn (const viewWorld) $ do
  roots <- S.answer s point
  V.outline <$> V.drawAsking S.searchView 20 roots

-- | What a search for "four" draws in 'viewWorld': 4, with its
-- containers, each with its own, up to the root.
searchDrawn :: [String]
searchDrawn =
  [ "4 (wp)"
  , "  [containers]"
  , "    2 (wp)"
  , "      1 (wp)"
  , "    3 (wp)"
  , "      1 (wp)" ]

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

-- | The same, asked for 2's mirrored content, the containers of 4
-- where it stands under 2 (each with its chain, up to the root,
-- leaving out 2, its parent; the request is made at that
-- occurrence, so 4 under 3 shows none) and 1's unacknowledged notes: only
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
  , "      [mirrored content kept elsewhere]"
  , "        7 (wp)"
  , "      6 (wp)"
  , "    4 (claims)"
  , "      [containers]"
  , "        3 (wp)"
  , "          1 (wp)"
  , "  3 (claims)"
  , "    4 (wp) (claims)"
  , "    7 (claims)"
  , "      8 (claims)"
  , "        9 (claims)"
  , "  [unacknowledged]"
  , "    3 (wp)"
  , "      7 (wp)"
  , "        8 (wp)"
  , "          9 (wp)" ]

-- | What the content view shows when 7, where it stands kept elsewhere
-- under the flock's member 5, is asked to be editable: it is editable
-- there, and its content is drawn past the member's depth limit; its
-- occurrence under 3, editable by default, is write-protected.
languageEditableAsked :: [String]
languageEditableAsked =
  [ "1"
  , "  2 (claims)"
  , "    [flock]"
  , "      5 (wp)"
  , "        [kept elsewhere]"
  , "          7"
  , "            8 (claims)"
  , "              9 (claims)"
  , "        6 (wp) (claims)"
  , "    4 (claims)"
  , "  3 (claims)"
  , "    4 (wp) (claims)"
  , "    7 (wp) (claims)"
  , "      8 (wp)"
  , "        9 (wp)" ]

-- | What the content view shows seen from "theirs" at 2, where 5,
-- theirs, follows 2: 5 stands in 2's place (a perspective set at a
-- headline holds there too), editable, with 5's flock listing 2, and
-- 5's content below it. 7, now drawn first under 5, is editable
-- there; under 3, where it was editable, it keeps the content it
-- showed, write-protected.
languageSeenFromTheirs :: [String]
languageSeenFromTheirs =
  [ "1"
  , "  5 (in place of 2) (claims)"
  , "    [flock]"
  , "      2 (wp) (claims)"
  , "        [kept elsewhere]"
  , "          4 (wp)"
  , "    6 (claims)"
  , "    7 (claims)"
  , "      8 (claims)"
  , "        9 (claims)"
  , "  3 (claims)"
  , "    4 (claims)"
  , "    7 (wp) (claims)"
  , "      8 (wp)"
  , "        9 (wp)" ]

-- | 'hideWorld' from a, asked for a's hidden folder and b's mirrored
-- content. a's hide reaches f's content under b: g is drawn apart,
-- with a, which hides it, under it. The hidden folder claims its
-- members, so a hide moves by cutting and pasting.
hidingFromA :: [String]
hidingFromA =
  [ "a"
  , "  [hidden]"
  , "    g (wp) (claims)"
  , "      f (wp)"
  , "  b (claims)"
  , "    [flock]"
  , "      f (wp)"
  , "        [hidden above]"
  , "          g (wp)"
  , "            a (wp)"
  , "        h (wp) (claims)"
  , "    [mirrored content]"
  , "      [mirrored content hidden above]"
  , "        g (wp)"
  , "          a (wp)"
  , "      h (wp)" ]

-- | 'hideWorld' from b: a is b's one container, so a's hide holds
-- beyond the root.
hidingFromB :: [String]
hidingFromB =
  [ "b"
  , "  [flock]"
  , "    f (wp)"
  , "      [hidden above]"
  , "        g (wp)"
  , "          a (wp)"
  , "      h (wp) (claims)" ]

-- | 'forkWorld' from b: b's containers fork, so neither's hides hold.
hidingForked :: [String]
hidingForked =
  [ "b"
  , "  [flock]"
  , "    f (wp)"
  , "      g (wp) (claims)"
  , "      h (wp) (claims)" ]

-- | Each check: what it shows, and whether it holds.
checks :: [(String, Bool)]
checks =
  [ ( "the content view, drawn afresh, nothing asked for"
    , viewOutline [] == languageDrawn )
  , ( "folders asked for, and a user's folder in context"
    , viewOutline [ (at ["1", "2"], Rq.ShowFolder (L.Folder MirroredContent))
                  , (at ["1", "2", "4"], Rq.ShowFolder (L.Folder ContainersFolder))
                  , (at ["1"], Rq.ShowFolder (L.Folder Unacknowledged)) ]
        == languageAsked )
  , ( "an occurrence asked to be editable is the note's one editable occurrence, drawn whole"
    , viewOutline [ ( at ["1", "2"] ++ [ L.FolderVnode (L.Folder Flock), L.GnodeVnode (Gnode "5")
                                       , L.FolderVnode (L.Folder KeptElsewhere), L.GnodeVnode (Gnode "7") ]
                    , Rq.MakeEditable ) ]
        == languageEditableAsked )
  , ( "an occurrence asked to be write-protected is, and keeps the content the buffer showed under it"
    , let protected = take 8 languageDrawn
                      ++ [ "  3 (wp) (claims)", "    4 (wp)", "    7 (wp)", "      8 (wp)", "        9 (wp)" ]
      in viewOutline [ (at ["1", "3"], Rq.MakeWriteProtected) ] == protected
         && viewOutline [ (at ["1", "3"], Rq.WriteProtectSubtree) ] == protected )
  , ( "seen from their skgrepo at 2, their follower stands in 2's place"
    , viewOutline [ (at ["1", "2"], Rq.SeeFrom (Skgrepo "theirs")) ] == languageSeenFromTheirs )
  , ( "a perspective set at the root holds throughout its tree"
    , viewOutline [ (at ["1"], Rq.SeeFrom (Skgrepo "theirs")) ] == languageSeenFromTheirs )
  , ( "a hide reaches what partners bring in below the note, and names its hider"
    , outlineIn hideWorld "a" [ (at ["a"], Rq.ShowFolder (L.Folder HiddenFolder))
                              , (at ["a", "b"], Rq.ShowFolder (L.Folder MirroredContent)) ]
        == hidingFromA )
  , ( "hiding reaches past the root, up containers that do not fork"
    , outlineIn hideWorld "b" [] == hidingFromB && outlineIn forkWorld "b" [] == hidingForked )
  , ( "a section of another's note in a skgrepo of the user's is reported; one in theirs is not"
    , let x = (blankNote "x" "theirs")
                { recSections = [ Section (Skgrepo "pub") (Just "my edit") Nothing []
                                , Section (Skgrepo "theirs2") Nothing Nothing [] ] }
          w = world [ ("x", x) ] ["pub"] ["theirs", "theirs2"]
      in map D.aboutNote (runIn (const w) (D.problems (Gnode "x"))) == [Gnode "x"]
         && null (runIn (const viewWorld) (concat <$> traverse (D.problems . Gnode) (Map.keys (notes viewWorld)))) )
  , ( "the diff view: its roots, and what it draws across HEAD"
    , runIn straddling Df.roots == [Gnode "1"]
        && V.outline (runIn straddling (V.draw Df.diffView 20 [Gnode "1"])) == diffDrawn )
  , ( "the diff view: a buffer of what is unprocessed roots only what has an unmarked leaf"
    , let allOf = runIn straddling (concat <$> (Df.changed >>= traverse Df.leavesOf))
          allMoves = runIn movesStraddle (concat <$> (Df.changed >>= traverse Df.leavesOf))
          twinsAgree b = runIn movesStraddle (Df.changedIn (Df.Unprocessed [] b)) == runIn movesStraddle (Df.changedIn b)
                         && null (runIn movesStraddle (Df.changedIn (Df.Unprocessed allMoves b)))
      in runIn straddling (Df.unprocessedRoots allOf) == []
         && runIn straddling (Df.unprocessedRoots []) == [Gnode "1"]
         && all twinsAgree [Df.AllChanges, Df.OwningSide, Df.Merges, Df.SkgrepoChanges, Df.OrderOnly] )
  , ( "the diff view's buffer of all changes: a body diff, a merge, both moves, a reorder"
    , bufferOf Df.AllChanges == ([Gnode "r", Gnode "s"], allMovesDrawn) )
  , ( "the other three buffers: each its own roots, and only its own changes editable"
    , let (mr, mo) = bufferOf Df.Merges
          (sr, so) = bufferOf Df.SkgrepoChanges
          (orr, oo) = bufferOf Df.OrderOnly
      in mr == [Gnode "r"] && editableIn mo == ["r", "a"]
         && sr == [Gnode "r"] && editableIn so == ["r", "h"]
         && orr == [Gnode "s"] && oo == drop 20 allMovesDrawn )
  , ( "the diff view's leaves: one for each change a note's file records"
    , runIn movesStraddle (traverse (Df.leavesOf . Gnode) ["r", "a", "h", "s", "q"])
        == [ [ Df.Member (Gnode "r") Contains (Gnode "q"), Df.RelRepoMove (Gnode "r") (Gnode "b") ]
           , [ Df.Text (Gnode "a"), Df.IdList (Gnode "a") ]
           , [ Df.HomeMove (Gnode "h") ]
           , [ Df.OtherChanges (Gnode "s") ]
           , [ Df.Existence (Gnode "q") ] ] )
  , ( "the report buffer: errors first, each kind newest first, a note always a link; the echo area restates"
    , let x = (blankNote "x" "theirs") { recSections = [ Section (Skgrepo "pub") (Just "my edit") Nothing [] ] }
          w = world [ ("x", x), ("n", blankNote "the note" "pub") ] ["pub"] ["theirs"]
          saveMsgs = [ Rp.message Rp.Error Rp.Save [Rp.Words "could not write ", Rp.Note (Gnode "n")]
                     , Rp.restating (Rp.message Rp.Success Rp.Save [Rp.Words "saved 1 note"]) ]
          (shown, echoed) = runIn (const w) $ do
            start <- Rp.startupMessages [Gnode "x", Gnode "n"]
            let b = Rp.accumulate saveMsgs (Rp.accumulate start [])
            (,) <$> Rp.render b <*> Rp.restatedNow saveMsgs
      in shown == [ "* Errors"
                  , "** Save: could not write [[id:n][the note]]"
                  , "* Warnings"
                  , "** Startup: [[id:x][x]]: An illegal edit to another's note, in pub: move what it says into a note of your own, and delete the file."
                  , "* Successes"
                  , "** Save: saved 1 note" ]
         && echoed == ["saved 1 note"] )
  , ( "a refresh answers view requests made at vnids, keeping every vnid and fold the buffer had, each vnid once"
    , let b0 = [ h { Rf.folded = True } | h <- freshBuffer ]
          b1 = refreshed b0 [ (vnidAt b0 (at ["1", "2"]), Rq.ShowFolder (L.Folder MirroredContent))
                            , (vnidAt b0 (at ["1", "2", "4"]), Rq.ShowFolder (L.Folder ContainersFolder))
                            , (vnidAt b0 (at ["1"]), Rq.ShowFolder (L.Folder Unacknowledged)) ]
          before = headlines [] b0
          after = headlines [] b1
          oldIds = map (Rf.vnid . snd) before
          newIds = [ i | (_, h) <- after, let i = Rf.vnid h, i `notElem` oldIds ]
      in V.outline (Rf.heldDrawn b1) == languageAsked
         && and [ lookup p [ (q, Rf.vnid h') | (q, h') <- after ] == Just (Rf.vnid h) | (p, h) <- before ]
         && all (> maximum oldIds) newIds && length newIds == length after - length before
         && map Rf.folded b1 == [True]
         && let ids = map (Rf.vnid . snd) after in length (nub ids) == length ids
         && refreshed b1 [] == b1 )
  , ( "a refresh keeps the user's order where no file records one, and adds what is new after it"
    , let reordered = editedAt containersAt reverse withContainers
          w = strayWorld { notes = Map.insert "c" ((blankNote "c" "pub") { recContains = ["x"] }) (notes strayWorld) }
          membersOf b = [ g | (p, h) <- headlines [] b, init p == containersAt
                            , L.GnodeVnode (Gnode g) <- [V.lineShows (Rf.heldLine h)] ]
      in membersOf withContainers == ["a", "b"]
         && membersOf (refreshedIn w reordered []) == ["b", "a", "c"] )
  , ( "a member the view cannot show stands as a placeholder that still claims: redacted, or unknown"
    , drop 4 (V.outline (Rf.heldDrawn withContainers))
        == [ "  y (claims)", "  p (redacted) (claims)", "  gone (unknown) (claims)" ] )
  , ( "a headline typed where no save reads it stays, unwarranted, if its note is there; so does a member the graph no longer gives"
    , let b = editedAt containersAt (++ [typed 900 "z", typed 901 "nowhere"]) withContainers
          noContainers = strayWorld { notes = Map.map (\r -> r { recContains = filter (/= "x") (recContains r) })
                                                      (notes strayWorld) }
      in take 5 (V.outline (Rf.heldDrawn (refreshedIn strayWorld b [])))
           == [ "x", "  [containers]", "    a (wp)", "    b (wp)", "    z ⊥ (wp)" ]
         && take 4 (V.outline (Rf.heldDrawn (refreshedIn noContainers withContainers [])))
           == [ "x", "  [containers]", "    a ⊥ (wp)", "    b ⊥ (wp)" ] )
  , ( "a folder that may no longer stand where it is becomes a tombstone, holding what stays; one holding nothing goes"
    , let following = strayWorld { notes = Map.insert "f" ((blankNote "f" "pub") { recFollows = ["x"] }) (notes strayWorld) }
          b = Rf.held (runIn (const following) (V.draw contentView 20 [Gnode "x"]))
          flockAt = at ["x"] ++ [L.FolderVnode (L.Folder Flock)]
          b' = editedAt flockAt (++ [typed 900 "z"]) b
          unfollowed = strayWorld { notes = Map.insert "f" (blankNote "f" "pub") (notes strayWorld) }
      in take 3 (V.outline (Rf.heldDrawn b)) == [ "x", "  [flock]", "    f (wp)" ]
         && take 4 (V.outline (Rf.heldDrawn (refreshedIn unfollowed b' [])))
              == [ "x", "  (something stood here)", "    f ⊥ (wp)", "    z ⊥ (wp)" ]
         && take 2 (V.outline (Rf.heldDrawn (refreshedIn strayWorld b [])))
              == [ "x", "  y (claims)" ] )
  , ( "a folder forgets a member claiming nothing as the view says: the hidden folder what the note no longer hides, the flock what the note hides, the mirrored-content folder everything"
    , let w = strayWorld { notes = Map.union (Map.fromList
                [ ("x", (blankNote "x" "pub") { recContains = ["y"], recHides = ["h"], recFollows = ["f"] })
                , ("f", (blankNote "f" "pub") { recContains = ["c"] })
                , ("c", blankNote "c" "pub"), ("h", blankNote "h" "pub") ]) (notes strayWorld) }
          b0 = Rf.held (runIn (const w) (V.draw contentView 20 [Gnode "x"]))
          asked = runIn (const w) (Rf.refresh contentView 20 b0
                    [ (vnidAt b0 (at ["x"]), Rq.ShowFolder (L.Folder f))
                    | f <- [HiddenFolder, MirroredContent] ])
          folderAt f = at ["x"] ++ [L.FolderVnode (L.Folder f)]
          typedIn = foldr (\(f, gs) b -> editedAt (folderAt f) (++ zipWith typed [900 ..] gs) b) asked
                      [ (HiddenFolder, ["z"]), (Flock, ["h", "z"]), (MirroredContent, ["z"]) ]
          after = runIn (const w) (Rf.refresh contentView 20 typedIn [])
          strays f = [ V.lineShows (Rf.heldLine h) | (p, h) <- headlines [] after, init p == folderAt f
                     , V.NoteLine _ _ _ _ tags <- [Rf.heldLine h], V.Unwarranted `elem` tags ]
      in strays HiddenFolder == [] && strays Flock == [L.GnodeVnode (Gnode "z")]
         && strays MirroredContent == [] )
  , ( "the flock forgets a member claiming nothing that a note above hides, as it draws: hiding is inherited"
    , let w = world [ ("top", (blankNote "top" "pub") { recContains = ["x"], recHides = ["g"] })
                    , ("x", (blankNote "x" "pub") { recFollows = ["f"] })
                    , ("f", blankNote "f" "pub"), ("g", blankNote "g" "pub"), ("z", blankNote "z" "pub") ]
                    ["pub"] []
          b0 = Rf.held (runIn (const w) (V.draw contentView 20 [Gnode "x"]))
          flockAt = at ["x"] ++ [L.FolderVnode (L.Folder Flock)]
          b = editedAt flockAt (++ [typed 900 "g", typed 901 "z"]) b0
          after = runIn (const w) (Rf.refresh contentView 20 b [])
      in [ g | (p, h) <- headlines [] after, init p == flockAt
             , V.NoteLine (Gnode g) _ _ _ tags <- [Rf.heldLine h], V.Unwarranted `elem` tags ]
           == ["z"] )
  , ( "in the diff view, a headline claiming nothing whose note HEAD still has becomes a ghost; one whose note HEAD lacks too, a tombstone, gone when it holds nothing"
    , let b0 = Rf.held (runIn straddling (V.draw Df.diffView 20 [Gnode "1"]))
          b = editedAt (at ["1", "2", "6"]) (++ [typed 900 "3", typed 901 "nowhere"]) b0
      in V.outline (Rf.heldDrawn (runIn straddling (Rf.refresh Df.diffView 20 b0 []))) == diffDrawn
         && V.outline (Rf.heldDrawn (runIn straddling (Rf.refresh Df.diffView 20 b [])))
              == take 5 diffDrawn
                 ++ [ "      3 ∃- ⊥ (wp)", "        [its other containers changed (other files)]"
                    , "          1 ~- (wp)", "        4 ~- (wp)" ]
                 ++ drop 5 diffDrawn )
  , ( "at a refresh, a folder no save reads that would hold nothing goes, but the flags folder stays"
    , let noContainers = strayWorld { notes = Map.delete "a" (Map.delete "b" (notes strayWorld)) }
          flagged = strayWorld { notes = Map.adjust (\r -> r { recFlags = ["f1"] }) "x" (notes strayWorld) }
          b0 = Rf.held (runIn (const flagged) (V.draw contentView 20 [Gnode "x"]))
          withFlags = refreshedIn flagged b0 [ (vnidAt b0 (at ["x"]), Rq.ShowFolder (L.Folder FlagsFolder)) ]
      in V.outline (Rf.heldDrawn (refreshedIn noContainers withContainers [])) == [ "x", "  y (claims)", "  p (redacted) (claims)", "  gone (unknown) (claims)" ]
         && take 3 (V.outline (Rf.heldDrawn withFlags)) == [ "x", "  [flags]", "    \"f1\"" ]
         && take 2 (V.outline (Rf.heldDrawn (refreshedIn strayWorld withFlags []))) == [ "x", "  [flags]" ] )
  , ( "an editable request made at a vnid stands on its headline at the next refresh"
    , let b0 = freshBuffer
          b1 = refreshed b0 [ ( vnidAt b0 (at ["1", "2"] ++ [ L.FolderVnode (L.Folder Flock), L.GnodeVnode (Gnode "5")
                                                            , L.FolderVnode (L.Folder KeptElsewhere), L.GnodeVnode (Gnode "7") ])
                              , Rq.MakeEditable ) ]
      in V.outline (Rf.heldDrawn b1) == languageEditableAsked
         && V.outline (Rf.heldDrawn (refreshed b1 [])) == languageEditableAsked )
  , ( "the containers folder leaves out the note's viewparent, but not a container further up the view"
    , let w = world [ ("g", (blankNote "g" "pub") { recContains = ["h", "i"] })
                    , ("h", (blankNote "h" "pub") { recContains = ["i"] })
                    , ("i", blankNote "i" "pub") ] ["pub"] []
          containersOf path = [ l | l <- outlineIn w "g" [ (path, Rq.ShowFolder (L.Folder ContainersFolder)) ] ]
      in containersOf (at ["g", "h", "i"])
           == [ "g", "  h (claims)", "    i (wp) (claims)", "      [containers]", "        g (wp)", "  i (claims)" ]
         && containersOf (at ["g", "i"])
           == [ "g", "  h (claims)", "    i (wp) (claims)", "  i (claims)", "    [containers]", "      h (wp)", "        g (wp)" ] )
  , ( "the other changes: text moved to a more private section, an alias's skgrepo moved, a member named by another ID"
    , let base = [ ("t", (blankNote "t" "pub") { recAliases = ["tee"], recContains = ["m"] })
                 , ("m", blankNote "m" "pub"), ("m2", blankNote "m2" "pub") ]
          headW = world (("u", (blankNote "u" "pub") { recContains = ["t"] }) : base) ["pub", "priv"] []
          nowW = (world (("u", (blankNote "u" "pub") { recContains = ["t"] })
                         : [ ("t", (blankNote "t" "pub") { recAliases = ["tee"], recAliasRepos = [("tee", "priv")]
                                                         , recContains = ["m2"]
                                                         , recSections = [Section (Skgrepo "priv") (Just "t") Nothing []] })
                           , ("m", (blankNote "m" "pub") { recExtraIds = ["m2"] }) ])
                  ["pub", "priv"] []) { changedFiles = ["t", "m"] }
          straddle g = if g == AtHead then headW else nowW
      in runIn straddle (Df.otherChanges (Gnode "t"))
           == [ ("text section", ["its text moved from its home to priv"])
              , ("alias skgrepo", ["its alias \"tee\" moved from pub to priv"])
              , ("member ID", ["its content names m by another ID: m2, not m"]) ]
         && Df.OtherChanges (Gnode "t") `elem` runIn straddle (Df.leavesOf (Gnode "t"))
         && not (any isMember (runIn straddle (Df.leavesOf (Gnode "t"))))
         && runIn straddle (Df.changedIn Df.OrderOnly) == [] )
  , ( "the owning-side buffer: a note that changed only as a member roots nothing, and is drawn write-protected under the note that records it; so too what is unprocessed"
    , let headW = world [ ("p", blankNote "p" "pub"), ("q", (blankNote "q" "pub") { recContains = ["k"] })
                        , ("k", (blankNote "k" "pub") { recContains = ["kk"] }), ("kk", blankNote "kk" "pub") ]
                        ["pub"] []
          nowW = (world [ ("p", (blankNote "p" "pub") { recContains = ["k"] }), ("q", (blankNote "q" "pub") { recContains = ["k"] })
                        , ("k", (blankNote "k" "pub") { recContains = ["kk"] }), ("kk", blankNote "kk" "pub") ]
                        ["pub"] []) { changedFiles = ["p"] }
          straddle g = if g == AtHead then headW else nowW
          gained = Df.Member (Gnode "p") Contains (Gnode "k")
      in runIn straddle (Df.changedIn Df.AllChanges) == map Gnode ["p", "k"]
         && runIn straddle (Df.changedIn Df.OwningSide) == [Gnode "p"]
         && runIn straddle (Df.rootsIn Df.OwningSide) == [Gnode "p"]
         && V.outline (runIn straddle (V.draw (Df.diffViewOf Df.OwningSide) 20 [Gnode "p"]))
              == [ "p", "  k ~+ (wp) (claims)" ]
         -- What is unprocessed: k is in it as the member of p's change,
         -- but not on the owning side; marked, the change leaves both.
         && runIn straddle (Df.changedIn (Df.Unprocessed [] Df.AllChanges)) == map Gnode ["p", "k"]
         && runIn straddle (Df.changedIn (Df.Unprocessed [] Df.OwningSide)) == [Gnode "p"]
         && runIn straddle (Df.changedIn (Df.Unprocessed [gained] Df.AllChanges)) == []
         && runIn straddle (Df.rootsIn (Df.Unprocessed [] Df.AllChanges)) == runIn straddle (Df.rootsIn Df.AllChanges) )
  , ( "the walk through mirrors roots the user's new follower under the user's note, and draws the way down"
    , runIn mirrorsStraddle Df.roots == [Gnode "x"]
        && sort (runIn mirrorsStraddle Df.extended) == map Gnode ["x", "xf", "y", "yf"]
        && V.outline (runIn mirrorsStraddle (Df.roots >>= V.draw Df.diffView 20))
           == [ "x"
              , "  [the way to a change, through its mirrors]"
              , "    xf"
              , "      y (claims)"
              , "        [the way to a change, through its mirrors]"
              , "          yf ∃+"
              , "            [its follows changed]"
              , "              y ~+ (wp)"
              , "                xf (wp)"
              , "        [its follows changed]"
              , "          yf ∃+ ~+ (wp)" ] )
  , ( "a root drawn under another root is dropped"
    , runIn (retitled diamond ["m", "a"]) (Df.forestOf Df.AllChanges >>= pure . Df.rootsFound) == map Gnode ["m", "p"]
        && runIn (retitled diamond ["m", "a"]) Df.roots == [Gnode "p"] )
  , ( "of two roots on a cycle, one is kept; a root a buffer already stands on is kept first"
    , runIn (retitled cycleOfTwo ["c1", "c2"]) Df.roots == [Gnode "c2"]
        && runIn (retitled cycleOfTwo ["c1", "c2"]) (Df.rootsKeeping [Gnode "c1"] Df.AllChanges) == [Gnode "c1"] )
  , ( "a ring of the user's followers hangs under one root, its least"
    , runIn (retitled ringOfTwo ["f1"]) Df.roots == [Gnode "f1"]
        && runIn (retitled ringOfTwo ["f2"]) Df.roots == [Gnode "f1"] )
  , ( "a folder named in metadata is skg's own: \"hides\" asks for the hiders and the hidden; every name finds its folders"
    , foldersNamed "hides" == [L.Folder HidersFolder, L.Folder HiddenFolder]
        && foldersNamed "aliases" == [L.Folder AliasFolder]
        && null (foldersNamed "no such folder")
        && and [ L.Folder f `elem` foldersNamed n
               | f <- [minBound .. maxBound :: ContentFolder], Just n <- [L.metadataName f] ] )
  , ( "search: each hit a root, write-protected, with its containers up to the roots"
    , searchOutline (S.search "four") Nothing == searchDrawn )
  , ( "search: narrowed to what the note at point contains, at any depth"
    , map fst (runIn (const viewWorld) (S.answer (S.search "e" `L.within` L.recursively L.content)
                                             (Just (Gnode "3"))))
        == map Gnode ["7", "8", "9"] )
  , ( "search: the interactive search asks for the threshold only after option n"
    , let s = answering ["heron", "rn", "3"] S.interactiveSearch
          s' = answering ["heron", "b"] S.interactiveSearch
      in S.reading s == S.AsPatterns False && S.longTitles s == 3
         && S.inBodies s' && S.longTitles s' == 8 )
  , ( "the graph rules: none broken in the example; a note containing itself is refused"
    , brokenGraphRules viewWorld == []
        && brokenGraphRules (withRecord "1" (\r -> r { recContains = "1" : recContains r }) viewWorld)
             == ["A note contains itself."] )
  , ( "a save is right when the view, redrawn, shows what the user left in it"
    , let d = runIn (const viewWorld) (V.draw myView 20 [Gnode "1"])
          withoutTwo = [ V.Drawn l (drop 1 kids) | V.Drawn l kids <- d ]
      in LS.savedAsShown d d && not (LS.savedAsShown withoutTwo d) )
  , ( "independent questions cost one round"
    , snd (roundsIn (const viewWorld) (traverse title (map Gnode ["1", "2", "3", "4", "5"]))) == 1 )
  , ( "dependent questions cost one round each"
    , snd (roundsIn (const viewWorld) (title (Gnode "1") >>= \_ -> title (Gnode "2"))) == 2 )
  , ( "a drawing asks no more rounds of a wide tree than of a narrow one (a level is one batch)"
    , snd (roundsIn (const wide) (V.draw contentView 10 [Gnode "1"]))
        == snd (roundsIn (const narrow) (V.draw contentView 10 [Gnode "1"])) )
  , ( "a drawing of a containment cycle ends, the note's second occurrence write-protected"
    , V.outline (runIn (const loop) (V.draw contentView 10 [Gnode "1"]))
        == ["1", "  2 (claims)", "    1 (wp) (claims)"] ) ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let failed = [ n | (n, False) <- checks ]
  mapM_ (\(n, ok) -> putStrLn ((if ok then "ok    " else "FAIL  ") ++ n)) checks
  unless (null failed) exitFailure
