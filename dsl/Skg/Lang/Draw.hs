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
-- first. The limit is the caller's: a view cannot set it. And it
-- honors the requests made at headlines ('Skg.Lang.Request'): a folder
-- asked for is drawn there, and an occurrence asked to be editable is
-- the note's one editable occurrence, drawn as deep as its content
-- goes, whatever the node limit and depth limits say.
--
-- A fresh draw only: refreshing a buffer the user has edited, keeping
-- its folds, focus and vnids, is still to come.
module Skg.Lang.Draw
  ( Drawn (..)
  , descendants
  , Line (..)
  , draw
  , outline
  ) where

import Data.List (nub, sortOn)
import Data.Maybe (mapMaybe)
import qualified Data.Map as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Skg.Core.Graph (Gnode (..), Q)
import qualified Skg.Core.Graph as G
import Skg.Lang.Language
import Skg.Lang.Request

-- | Whether a note's headline may be edited.
type Editability = Bool

-- | One drawn headline, without what stands under it. A headline
-- "claims" if a save reads it back (a 'members' part drew it).
data Line
  = NoteLine Gnode Editability Bool -- ^ a note: editable or not; claiming or not
  | FolderLine Folder               -- ^ a folder
  | ValueLine String Bool           -- ^ text, claiming or not
  deriving (Eq, Show)

-- | A drawn vnode, and what stands under it.
data Drawn = Drawn Line [Drawn]
  deriving (Eq, Show)

-- | D's descendants N levels down: D itself at 0, its children at 1,
-- and so on.
descendants :: Int -> Drawn -> [Drawn]
descendants 0 d = [d]
descendants n (Drawn _ kids) = concatMap (descendants (n - 1)) kids

-- | The drawn view as indented text, two spaces a level: for the tests.
outline :: [Drawn] -> [String]
outline = concatMap (go 0)
  where
    go d (Drawn line kids) = (replicate (2 * d) ' ' ++ say line) : concatMap (go (d + 1)) kids
    say (NoteLine (Gnode g) e c) = g ++ (if e then "" else " (wp)") ++ (if c then " (claims)" else "")
    say (FolderLine f) = "[" ++ titleOf f ++ "]"
    say (ValueLine t c) = "\"" ++ t ++ "\"" ++ (if c then " (claims)" else "")

--
-- Users' folders
--

-- | A note's headline, write-protected, holding nothing.
leaf :: Gnode -> Drawn
leaf n = Drawn (NoteLine n False False) []

-- | The first parent, by content, of each note START's content reaches,
-- level by level, until all of WANTED are reached.
firstParents :: Gnode -> Set.Set Gnode -> Q (Map.Map Gnode Gnode)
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
trie :: [[Gnode]] -> [Drawn]
trie paths = [ Drawn (NoteLine x False False) (trie [ rest | (y : rest) <- paths, y == x ])
             | x <- nub [ x | (x : _) <- paths ] ]

-- | What a user's folder holds: the gnodes R finds from V, drawn in
-- SHAPE, write-protected.
drawnBy :: Shape -> Rel -> SitedVnode -> Q [Drawn]
drawnBy Flat r v = map leaf <$> relFn r v
drawnBy InContext r v = case nearestAncestorGnode v of
  Nothing -> pure []
  Just start -> do
    hits <- relFn r v
    parents <- firstParents start (Set.fromList hits)
    let path x = reverse (takeWhile (/= start) (up x))
        up y = y : maybe [] up (Map.lookup y parents)
        reached = [ path x | x <- hits, Map.member x parents ]
        alone = [ x | x <- hits, not (Map.member x parents), x /= start ]
    pure (trie reached ++ map leaf alone)

--
-- What grows
--

-- | What the engine knows of a vnode while the view grows: the vnode,
-- with its ancestors, and what of them bears on what stands under it.
data Context = Context
  { sited      :: SitedVnode
  , depthLeft  :: Maybe Int       -- ^ how many more levels of notes may stand under it
  , chain      :: Maybe Rel       -- ^ a chain it stands in ('chainOf')
  , folderDef  :: Maybe FolderDef -- ^ for a folder, the folder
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
rootContext :: Bool -> Gnode -> Context
rootContext editable r = Context (rootShowing r) Nothing Nothing Nothing editable

-- | A drawing so far.
data State = State
  { nextId        :: Int                      -- ^ the next headline's number
  , budget        :: Int                      -- ^ how many more notes may be made editable (the node limit)
  , editableNotes :: Set.Set Gnode            -- ^ the notes already editable somewhere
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

-- | Whether the occurrence at V was asked to be editable.
askedEditable :: Requests -> SitedVnode -> Bool
askedEditable requests v = MakeEditable `elem` askedAt requests v

-- | The notes some occurrence of which was asked to be editable: each
-- is editable there and nowhere else.
pinned :: Requests -> Set.Set Gnode
pinned requests = Set.fromList
  [ g | (path, MakeEditable) <- requests, GnodeVnode g <- take 1 (reverse path) ]

-- | Number one child; decide whether it is editable (spending the
-- budget, unless it was asked for); queue it to grow. The triple: the
-- drawing so far, the numbers placed under the current headline, and
-- the next level's seeds.
placeChild :: Editing -> Requests -> (State, [Int], [Seed]) -> Child -> (State, [Int], [Seed])
placeChild rule requests (s, placed, next) c = case drawnWhole c of
  Just whole ->
    (s { nextId = i + 1, prebuilt = Map.insert i whole (prebuilt s) }, i : placed, next)
  Nothing ->
    let (line, editable, s') = decide (childLine c)
        ctx0 = childContext c
        ctx = ctx0 { isEditable = case line of
                       NoteLine {} -> editable
                       _ -> isEditable ctx0
                   , depthLeft = if asked then Nothing else depthLeft ctx0 }
    in (s' { nextId = i + 1 }, i : placed, Seed i line ctx : next)
  where
    i = nextId s
    asked = case (rule, childLine c) of
      (OneOccurrencePerNote, NoteLine {}) -> askedEditable requests (sited (childContext c))
      _ -> False
    decide (NoteLine n _ claimsIt)
      | asked =
          ( NoteLine n True claimsIt, True
          , s { editableNotes = Set.insert n (editableNotes s) } )
      | wantsEditable c, OneOccurrencePerNote <- rule
      , budget s > 0, not (Set.member n (editableNotes s))
      , not (Set.member n (pinned requests)) =
          ( NoteLine n True claimsIt, True
          , s { budget = budget s - 1, editableNotes = Set.insert n (editableNotes s) } )
    decide line = (line, False, s)

-- | The headline numbered I, with everything that grew under it.
build :: State -> Int -> Drawn
build st i = case Map.lookup i (prebuilt st) of
  Just whole -> whole
  Nothing -> case Map.lookup i (lines' st) of
    Just (line, kids) -> Drawn line (map (build st) kids)
    Nothing -> error "build: a headline was numbered but never grown"

--
-- One headline's step
--

-- | The parts of the most specific sentence that fits VN.
partsFor :: View -> SitedVnode -> [Part]
partsFor v vn = case sortOn (Down . specificity . fst)
                            [ (p, parts) | Sentence p parts <- sentences v, fits p vn ] of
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
noteChild :: Context -> Bool -> Bool -> Maybe Rel -> Maybe Int -> Gnode -> Child
noteChild ctx claimsIt asksEditable inChain limit m = Child
  { childLine = NoteLine m False claimsIt
  , childContext = Context
      { sited = m `showingUnder` sited ctx
      , depthLeft = subtract 1 <$> minDepth (depthLeft ctx) limit
      , chain = inChain
      , folderDef = Nothing
      , isEditable = False }
  , wantsEditable = asksEditable && isEditable ctx
  , drawnWhole = Nothing }

-- | What stands under the headline SEED, by its sentence.
childrenOf :: View -> Requests -> Seed -> Q [Child]
childrenOf v requests seed = case seedLine seed of
  ValueLine _ _ -> pure []
  _ | depthLeft ctx == Just 0 -> pure []
  NoteLine _ _ _ | Just r <- chain ctx ->
    map (\m -> noteChild ctx False False (Just r) Nothing m)
      . filter (`notElem` shownAbove) <$> relFn r (sited ctx)
  FolderLine _ | Just (FolderDef _ (Listed r)) <- folderDef ctx ->
    map (noteChild ctx False False Nothing Nothing) <$> relFn r (sited ctx)
  FolderLine _ | Just (FolderDef _ (Found shape r)) <- folderDef ctx ->
    map (\d@(Drawn l _) -> Child l ctx False (Just d)) <$> drawnBy shape r (sited ctx)
  _ -> concat <$> traverse (partChildren v requests ctx) (partsFor v (sited ctx))
  where
    ctx = context seed
    -- The gnodes this vnode and its ancestors show: a chain draws none
    -- of them again.
    shownAbove = mapMaybe (gnodeOf . vnode) (ancestors (sited ctx))

-- | What one part draws under the headline standing at CTX.
partChildren :: View -> Requests -> Context -> Part -> Q [Child]
partChildren v requests ctx p
  | editableHere p && not (isEditable ctx) = pure []
  | otherwise = case appears p of
      Always -> drawnHere
      OnRequest
        | AFolder d <- draws p
        , ShowFolder (whichFolder d) `elem` askedAt requests (sited ctx) -> drawnHere
        | otherwise -> pure []
      Whenever test -> test (sited ctx) >>= \ok -> if ok then drawnHere else pure []
      UnlessEmpty -> drawnHere >>= nonEmpty
  where
    drawnHere = case draws p of
      Notes r -> map (noteChild ctx (claims p) (editableHere p) Nothing (depthLimit p))
                   <$> relFn r (sited ctx)
      Chain r -> map (noteChild ctx (claims p) False (Just r) (depthLimit p)) <$> relFn r (sited ctx)
      Values f -> map (\t -> Child (ValueLine t (claims p)) (valueContext t) False Nothing)
                      <$> maybe (pure []) f (nearestAncestorGnode (sited ctx))
      AFolder d -> pure [ Child (FolderLine (whichFolder d)) (folderContext d) False Nothing ]
    valueContext t = ctx { sited = SitedVnode (ValueVnode t) (Just (sited ctx)) }
    folderContext d = ctx { sited = SitedVnode (FolderVnode (whichFolder d)) (Just (sited ctx))
                          , depthLeft = minDepth (depthLeft ctx) (depthLimit p)
                          , chain = Nothing, folderDef = Just d }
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
      let (s', placed, seeds') = foldl' (placeChild (editingRule v) requests) (s, [], next) kids
      in (s' { lines' = Map.insert (seedId seed) (seedLine seed, reverse placed) (lines' s') }, seeds')

-- | The view V drawn from ROOTS, honoring REQUESTS, at most LIMIT
-- notes made editable beyond the roots and what was asked to be. A
-- root is editable unless the view makes nothing editable (a
-- search's), or its note was asked to be editable somewhere else.
draw :: View -> Requests -> Int -> [Gnode] -> Q [Drawn]
draw v requests limit roots = do
  table <- grow v requests firstSeeds start
  pure [ build table i | (i, _) <- zip [0 ..] roots ]
  where
    editing' = case editingRule v of
      NothingEditable -> False
      OneOccurrencePerNote -> True
    rootEditable r = editing'
      && (not (Set.member r (pinned requests)) || askedEditable requests (rootShowing r))
    firstSeeds = [ Seed i (NoteLine r (rootEditable r) False) (rootContext (rootEditable r) r)
                 | (i, r) <- zip [0 ..] roots ]
    start = State { nextId = length roots, budget = limit
                  , editableNotes = Set.fromList (filter rootEditable roots)
                  , lines' = Map.empty, prebuilt = Map.empty }
