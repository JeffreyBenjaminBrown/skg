-- | The engine of the view language: it draws a view
-- ('Skg.Lang.Language') afresh from its roots.
--
-- Everything the sentences leave unsaid is decided here, out of sight
-- of whoever writes a view ('Skg.Lang.Language' lists it all). The
-- engine grows the view level by level, nearest the roots first, so
-- that the questions of every headline of a level go to the graph
-- together. It picks each headline's sentence, the most specific that
-- fits. It decides which notes are editable, as the view's 'Editing'
-- rule says, and spends the node limit on them, nearest the roots
-- first. The limit is the caller's: a view cannot set it.
--
-- A fresh draw only: refreshing a buffer the user has edited, keeping
-- its folds, focus and vnids, is still to come.
module Skg.Lang.Draw
  ( Drawn (..)
  , Line (..)
  , Requests
  , draw
  , outline
  ) where

import Data.List (nub, sortOn)
import qualified Data.Map as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Skg.Core.Graph (Node (..), Q)
import qualified Skg.Core.Graph as G
import Skg.Lang.Language

-- | Whether a note's headline may be edited.
type Editability = Bool

-- | One drawn headline, without what stands under it. A headline
-- "claims" if a save reads it back (a 'members' part drew it).
data Line
  = NoteLine Node Editability Bool  -- ^ a note: editable or not; claiming or not
  | FolderLine String               -- ^ a folder, by name
  | ValueLine String Bool           -- ^ text, claiming or not
  deriving (Eq, Show)

-- | A drawn headline, and what stands under it.
data Drawn = Drawn Line [Drawn]
  deriving (Eq, Show)

-- | What the user asked for under which note: its gnid, and the name of
-- the part asked for ('partName').
type Requests = [(G.Gnid, String)]

-- | The drawn view as indented text, two spaces a level: for the tests.
outline :: [Drawn] -> [String]
outline = concatMap (go 0)
  where
    go d (Drawn line kids) = (replicate (2 * d) ' ' ++ say line) : concatMap (go (d + 1)) kids
    say (NoteLine (Node g) e c) = g ++ (if e then "" else " (wp)") ++ (if c then " (claims)" else "")
    say (FolderLine name) = "[" ++ name ++ "]"
    say (ValueLine t c) = "\"" ++ t ++ "\"" ++ (if c then " (claims)" else "")

--
-- Users' folders
--

-- | A note's headline, write-protected, holding nothing.
leaf :: Node -> Drawn
leaf n = Drawn (NoteLine n False False) []

-- | The first parent, by content, of each note START's content reaches,
-- level by level, until all of WANTED are reached.
firstParents :: Node -> Set.Set Node -> Q (Map.Map Node Node)
firstParents start wanted = go (Set.singleton start) [start] Map.empty
  where
    go _ [] found = pure found
    go seen frontier found
      | Set.null (Set.difference wanted (Map.keysSet found)) = pure found
      | otherwise = do
          kidss <- traverse G.content frontier
          let step' (s, nx, f) (p, ks) = foldl' (one p) (s, nx, f) ks
              one p (s, nx, f) k
                | Set.member k s = (s, nx, f)
                | otherwise = (Set.insert k s, k : nx, Map.insert k p f)
              (seen', next, found') = foldl' step' (seen, [], found) (zip frontier kidss)
          go seen' (reverse next) found'

-- | Paths as a forest, a shared beginning drawn once.
trie :: [[Node]] -> [Drawn]
trie paths = [ Drawn (NoteLine x False False) (trie [ rest | (y : rest) <- paths, y == x ])
             | x <- nub [ x | (x : _) <- paths ] ]

-- | What a user's folder holds: the notes R finds from H, drawn in
-- SHAPE, write-protected.
drawnBy :: Shape -> Rel -> Here -> Q [Drawn]
drawnBy Flat r h = map leaf <$> relFn r h
drawnBy InContext r h = do
  hits <- relFn r h
  parents <- firstParents (this h) (Set.fromList hits)
  let path x = reverse (takeWhile (/= this h) (up x))
      up y = y : maybe [] up (Map.lookup y parents)
      reached = [ path x | x <- hits, Map.member x parents ]
      alone = [ x | x <- hits, not (Map.member x parents), x /= this h ]
  pure (trie reached ++ map leaf alone)

--
-- What grows
--

-- | What the engine knows of a headline while the view grows: where
-- it stands, and what of the headlines above it bears on what stands
-- under it.
data Context = Context
  { kinds      :: [Kind]          -- ^ its own kind, then those above it
  , here       :: Here
  , depthLeft  :: Maybe Int       -- ^ how many more levels of notes may stand under it
  , chain      :: Maybe Rel       -- ^ a chain it stands in ('chainOf')
  , above      :: [Node]          -- ^ the notes above it, nearest first
  , folderDef  :: Maybe Folder    -- ^ for a folder, the folder
  , isEditable :: Bool            -- ^ its own note's editability (a folder's: its note's)
  }

-- | A headline waiting to grow: its number in the drawing, its line,
-- and its context.
data Seed = Seed
  { seedId   :: Int
  , seedLine :: Line
  , context  :: Context
  }

-- | Where a root stands: a note with nothing above it, editable if
-- EDITABLE.
rootContext :: Bool -> Node -> Context
rootContext editable r = Context [NoteKind] (Here r Nothing) Nothing Nothing [] Nothing editable

-- | A drawing so far.
data State = State
  { nextId        :: Int                      -- ^ the next headline's number
  , budget        :: Int                      -- ^ how many more notes may be made editable (the node limit)
  , editableNotes :: Set.Set Node             -- ^ the notes already editable somewhere
  , lines'        :: Map.Map Int (Line, [Int])  -- ^ each grown headline: its line, its children's numbers
  , prebuilt      :: Map.Map Int Drawn        -- ^ what users' folders drew whole
  }

-- | A headline just drawn under another, not yet numbered or grown:
-- its line, where it stands, whether it asks to be editable, and, for
-- what a user's folder draws, the whole of it, already drawn.
data Child = Child
  { childLine     :: Line
  , childContext  :: Context
  , wantsEditable :: Bool
  , drawnWhole    :: Maybe Drawn
  }

-- | Number one child; decide whether it is editable (spending the
-- budget); queue it to grow. The triple: the drawing so far, the
-- numbers placed under the current headline, and the next level's
-- seeds.
placeChild :: Editing -> (State, [Int], [Seed]) -> Child -> (State, [Int], [Seed])
placeChild rule (s, placed, next) c = case drawnWhole c of
  Just whole ->
    (s { nextId = i + 1, prebuilt = Map.insert i whole (prebuilt s) }, i : placed, next)
  Nothing ->
    let (line, editable, s') = decide (childLine c)
        ctx = (childContext c) { isEditable = case line of
                                   NoteLine {} -> editable
                                   _ -> isEditable (childContext c) }
    in (s' { nextId = i + 1 }, i : placed, Seed i line ctx : next)
  where
    i = nextId s
    decide line@(NoteLine n _ claimsIt)
      | wantsEditable c, OneOccurrencePerNote <- rule
      , budget s > 0, not (Set.member n (editableNotes s)) =
          ( NoteLine n True claimsIt, True
          , s { budget = budget s - 1, editableNotes = Set.insert n (editableNotes s) } )
      | otherwise = (line, False, s)
    decide line = (line, False, s)

-- | The headline numbered I, with everything that grew under it.
build :: State -> Int -> Drawn
build st i = case Map.lookup i (prebuilt st) of
  Just whole -> whole
  Nothing -> case Map.lookup i (lines' st) of
    Just (line, kids) -> Drawn line (map (build st) kids)
    Nothing -> Drawn (FolderLine "?") []

--
-- One headline's step
--

-- | The parts of the most specific sentence that fits these kinds.
partsFor :: View -> [Kind] -> [Part]
partsFor v ks = case sortOn (Down . specificity . fst)
                            [ (p, parts) | Sentence p parts <- sentences v, fits p ks ] of
  ((_, parts) : _) -> parts
  [] -> []

-- | The tighter of two depth limits.
minDepth :: Maybe Int -> Maybe Int -> Maybe Int
minDepth (Just a) (Just b) = Just (min a b)
minDepth a Nothing = a
minDepth Nothing b = b

-- | Note M's headline, standing under the headline at CTX: claiming
-- if CLAIMSIT, asking to be editable if ASKSEDITABLE, in the chain
-- INCHAIN if any, and at most LIMIT levels deep.
noteChild :: Context -> Bool -> Bool -> Maybe Rel -> Maybe Int -> Node -> Child
noteChild ctx claimsIt asksEditable inChain limit m = Child
  { childLine = NoteLine m False claimsIt
  , childContext = Context
      { kinds = NoteKind : kinds ctx
      , here = Here m (case kinds ctx of
                         (FolderKind _ : _) -> Just (this (here ctx))
                         _ -> theNote (here ctx))
      , depthLeft = subtract 1 <$> minDepth (depthLeft ctx) limit
      , chain = inChain
      , above = this (here ctx) : above ctx
      , folderDef = Nothing
      , isEditable = False }
  , wantsEditable = asksEditable && isEditable ctx
  , drawnWhole = Nothing }

-- | What stands under the headline SEED, by its sentence.
childrenOf :: View -> Requests -> Seed -> Q [Child]
childrenOf v requests seed = case seedLine seed of
  ValueLine _ _ -> pure []
  _ | depthLeft ctx == Just 0 -> pure []
  NoteLine n _ _ | Just r <- chain ctx ->
    map (\m -> noteChild ctx False False (Just r) Nothing m)
      . filter (`notElem` (n : above ctx)) <$> relFn r (here ctx)
  FolderLine _ | Just (Folder _ (Listed r)) <- folderDef ctx ->
    map (noteChild ctx False False Nothing Nothing) <$> relFn r (here ctx)
  FolderLine _ | Just (Folder _ (Found shape r)) <- folderDef ctx ->
    map (\d@(Drawn l _) -> Child l ctx False (Just d)) <$> drawnBy shape r (here ctx)
  _ -> concat <$> traverse (partChildren v requests ctx) (partsFor v (kinds ctx))
  where ctx = context seed

-- | What one part draws under the headline standing at CTX.
partChildren :: View -> Requests -> Context -> Part -> Q [Child]
partChildren v requests ctx p
  | editableHere p && not (isEditable ctx) = pure []
  | otherwise = case appears p of
      Always -> drawnHere
      OnRequest
        | (G.gnid (this (here ctx)), partName p) `elem` requests -> drawnHere
        | otherwise -> pure []
      Whenever test -> test (here ctx) >>= \ok -> if ok then drawnHere else pure []
      UnlessEmpty -> drawnHere >>= nonEmpty
  where
    drawnHere = case draws p of
      Notes r -> map (noteChild ctx (claims p) (editableHere p) Nothing (depthLimit p))
                   <$> relFn r (here ctx)
      Chain r -> map (noteChild ctx (claims p) False (Just r) (depthLimit p)) <$> relFn r (here ctx)
      Values _ f -> map (\t -> Child (ValueLine t (claims p)) ctx False Nothing)
                      <$> f (this (here ctx))
      AFolder f -> pure [ Child (FolderLine (folderName f)) (folderContext f) False Nothing ]
    folderContext f = ctx { kinds = FolderKind (folderName f) : kinds ctx
                          , depthLeft = minDepth (depthLeft ctx) (depthLimit p)
                          , chain = Nothing, folderDef = Just f }
    -- A folder is kept unless empty when what it would hold is not
    -- nothing: its own children are worked out the same way.
    nonEmpty [c@(Child (FolderLine _) fctx _ _)] = do
      inside <- childrenOf v requests (Seed 0 (childLine c) fctx)
      pure [ c | not (null inside) ]
    nonEmpty cs = pure cs

--
-- Growing, level by level
--

-- | Grow every headline of a level, asking all their questions
-- together; then the next level; until nothing is left to grow.
grow :: View -> Requests -> [Seed] -> State -> Q State
grow _ _ [] st = pure st
grow v requests seeds st = do
  childrens <- traverse (childrenOf v requests) seeds
  let (st', next) = foldl' place (st, []) (zip seeds childrens)
  grow v requests (reverse next) st'
  where
    place (s, next) (seed, kids) =
      let (s', placed, seeds') = foldl' (placeChild (editingRule v)) (s, [], next) kids
      in (s' { lines' = Map.insert (seedId seed) (seedLine seed, reverse placed) (lines' s') }, seeds')

-- | The view V drawn from ROOTS, with the parts REQUESTS asks for, at
-- most LIMIT notes made editable beyond the roots. The roots are
-- editable unless the view makes nothing editable (a search's).
draw :: View -> Requests -> Int -> [Node] -> Q [Drawn]
draw v requests limit roots = do
  table <- grow v requests firstSeeds start
  pure [ build table i | (i, _) <- zip [0 ..] roots ]
  where
    rootsEditable = case editingRule v of
      NothingEditable -> False
      OneOccurrencePerNote -> True
    firstSeeds = [ Seed i (NoteLine r rootsEditable False) (rootContext rootsEditable r)
                 | (i, r) <- zip [0 ..] roots ]
    start = State { nextId = length roots, budget = limit
                  , editableNotes = if rootsEditable then Set.fromList roots else Set.empty, lines' = Map.empty, prebuilt = Map.empty }
