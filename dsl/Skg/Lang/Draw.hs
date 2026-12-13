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
-- first. The limit is the caller's: a view cannot set it. In a view
-- that substitutes ('substituting'), it draws in a note's place the
-- mirror the headline's perspective picks, where an 'editably' part
-- draws the note and at the roots.
--
-- It draws afresh ('draw'), or redraws a buffer ('redraw'). A redraw
-- unfolds alongside the buffer: each headline it draws is matched, as
-- it is drawn, to the first unmatched headline under the old parent's
-- match that shows the same note, folder or text, and carries that
-- match ('Old') down to its own children. A headline reads the view
-- requests ('Skg.Lang.Request') standing on its match: a folder asked
-- for is drawn there, and an occurrence asked to be editable is the
-- note's one editable occurrence, drawn as deep as its content goes,
-- whatever the node limit and depth limits say. No headline is found
-- by a path. Keeping vnids, folds and requests is
-- 'Skg.Lang.Refresh''s, which calls 'redraw'.
--
-- A redraw also keeps what the buffer showed that the graph does not
-- give now, where no save reads it ('strayed'): a headline the user
-- typed where no save reads children stays, marked unwarranted (⊥); a
-- folder the view still lets stand where it is stays while it holds
-- such a headline; a folder that may no longer stand there, or another
-- headline no longer drawn, becomes a tombstone holding what stays of
-- what it held, and a tombstone holding nothing goes. Under a
-- write-protected note it draws the content the buffer showed there,
-- and no more. A member the view cannot show stands as a placeholder
-- that still claims ('Elision'): redacted, if the skgrepo restriction
-- hides its home, or unknown, if no note answers to its ID.
module Skg.Lang.Draw
  ( Drawn (..)
  , descendants
  , Line (..)
  , Elision (..)
  , Tag (..)
  , interleave
  , draw
  , drawAsking
    -- * Redrawing
  , Old (..)
  , Redrawn (..)
  , redraw
  , plainly
  , lineShows
  , outline
  ) where

import Control.Applicative ((<|>))
import Data.List (inits, nub, sortOn)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Map as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Skg.Core.Graph (Gnode (..), Q, Skgrepo)
import qualified Skg.Core.Graph as G
import Skg.Lang.Language
import Skg.Lang.Request

-- | Whether a note's headline may be edited.
type Editability = Bool

-- | One drawn headline, without what stands under it. A headline
-- "claims" if a save reads it back (a 'members' part drew it).
data Line
  = NoteLine Gnode Editability Bool (Maybe Gnode) [Tag]
    -- ^ a note: editable or not; claiming or not; the note it stands
    -- in place of, if it is a mirror drawn in another's place; and, in
    -- a view drawn across HEAD, how it changed
  | FolderLine Folder               -- ^ a folder
  | ValueLine String Bool           -- ^ text, claiming or not
  | ElidedLine Elision Gnode Bool   -- ^ a member drawn as a placeholder, claiming or not
  | TombstoneLine                   -- ^ something stood here
  deriving (Eq, Show)

-- | Why a member stands as a placeholder, showing only its ID: it is
-- still a member of its parent's list, so a save keeps it there.
data Elision
  = Redacted  -- ^ the skgrepo restriction hides its home
  | Unknown   -- ^ no note answers to its ID
  deriving (Eq, Show)

-- | How a note drawn across HEAD ('acrossHead') changed since the last
-- commit: as a note, and as a member of what it stands under.
data Tag
  = NoteAdded    -- ^ ∃+: only the graph now has it
  | NoteRemoved  -- ^ ∃-: only HEAD has it; it is drawn as its ghost
  | Modified     -- ^ Δ: both have it, and its own text, aliases, flags or home differ
  | RelAdded     -- ^ ~+: only now does what it stands under reach it
  | RelRemoved   -- ^ ~-: only at HEAD did it
  | Unwarranted  -- ^ ⊥: nothing in the graph puts it here; the buffer had it, and no save reads it
  deriving (Eq, Show)

-- | A drawn vnode, and what stands under it.
data Drawn = Drawn Line [Drawn]
  deriving (Eq, Show)

-- | D's descendants N levels down: D itself at 0, its children at 1,
-- and so on.
descendants :: Int -> Drawn -> [Drawn]
descendants 0 d = [d]
descendants n (Drawn _ kids) = concatMap (descendants (n - 1)) kids

-- | What a line shows: its note, folder or text.
lineShows :: Line -> Vnode
lineShows line = case line of
  NoteLine g _ _ _ _ -> GnodeVnode g
  FolderLine f -> FolderVnode f
  ValueLine t _ -> ValueVnode t
  ElidedLine _ g _ -> GnodeVnode g
  TombstoneLine -> TombstoneVnode

-- | The notes an old headline held, in its order.
notesHeld :: Old -> [Gnode]
notesHeld o = [ g | k <- oldKids o, GnodeVnode g <- [lineShows (oldLine k)] ]

-- | A headline of the buffer being redrawn, as the drawing reads it:
-- how the caller knows it (the refresh: its vnid); what it shows; the
-- view requests standing on it; and the headlines under it.
data Old = Old
  { oldKey  :: Int
  , oldLine :: Line
  , oldAsks :: [Request]
  , oldKids :: [Old]
  }

-- | A redrawn headline: the key of the old headline it matched, if
-- any; its line; and what stands under it.
data Redrawn = Redrawn (Maybe Int) Line [Redrawn]
  deriving (Eq, Show)

-- | A redrawn headline, its matches forgotten.
plainly :: Redrawn -> Drawn
plainly (Redrawn _ line kids) = Drawn line (map plainly kids)

-- | A headline drawn whole (by a user's folder), matched to OLD if it
-- has a match, and each headline under it, as the engine matches: to
-- the first unmatched old one under its parent's match showing the
-- same.
matchedWhole :: Maybe Old -> Drawn -> Redrawn
matchedWhole old (Drawn line kids) =
  Redrawn (oldKey <$> old) line (go (maybe [] oldKids old) kids)
  where
    go _ [] = []
    go olds (d@(Drawn l _) : rest) = case break ((== lineShows l) . lineShows . oldLine) olds of
      (before, m : after) -> matchedWhole (Just m) d : go (before ++ after) rest
      (_, []) -> matchedWhole Nothing d : go olds rest

-- | The drawn view as indented text, two spaces a level: for the tests.
outline :: [Drawn] -> [String]
outline = concatMap (go 0)
  where
    go d (Drawn line kids) = (replicate (2 * d) ' ' ++ say line) : concatMap (go (d + 1)) kids
    say (NoteLine (Gnode g) e c ip tags) =
      g ++ concatMap ((' ' :) . tagWord) tags
        ++ maybe "" (\(Gnode o) -> " (in place of " ++ o ++ ")") ip
        ++ (if e then "" else " (wp)") ++ (if c then " (claims)" else "")
    say (FolderLine f) = "[" ++ titleOf f ++ "]"
    say (ValueLine t c) = "\"" ++ t ++ "\"" ++ (if c then " (claims)" else "")
    say (ElidedLine e (Gnode g) c) =
      g ++ (case e of Redacted -> " (redacted)"; Unknown -> " (unknown)")
        ++ (if c then " (claims)" else "")
    say TombstoneLine = "(something stood here)"
    tagWord t = case t of
      NoteAdded -> "∃+"
      NoteRemoved -> "∃-"
      Modified -> "Δ"
      RelAdded -> "~+"
      RelRemoved -> "~-"
      Unwarranted -> "⊥"

--
-- Users' folders
--

-- | A note's headline, write-protected, holding nothing.
leaf :: Gnode -> Drawn
leaf n = Drawn (NoteLine n False False Nothing []) []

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
trie paths = [ Drawn (NoteLine x False False Nothing []) (trie [ rest | (y : rest) <- paths, y == x ])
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
-- Across HEAD
--

-- | NOW, with each of WAS that NOW lacks placed after the nearest one
-- before it in WAS that the result has: the two lists' interleaved
-- diff.
interleave :: Eq a => [a] -> [a] -> [a]
interleave now was = foldl step now (zip (inits was) was)
  where
    step acc (before, w)
      | w `elem` acc = acc
      | otherwise = case [ x | x <- reverse before, x `elem` acc ] of
          (x : _) -> let (a, b) = break (== x) acc in a ++ take 1 b ++ [w] ++ drop 1 b
          [] -> w : acc

-- | How N changed as a note since HEAD. A note is there when its ID
-- names it, not another that acquired it in a merge.
noteTags :: Gnode -> Q [Tag]
noteTags n = do
  (now, was) <- (,) <$> namesIt <*> G.atHead namesIt
  if now && was
    then (\a b -> [ Modified | a /= b ]) <$> own n <*> G.atHead (own n)
    else pure ([ NoteAdded | now && not was ] ++ [ NoteRemoved | was && not now ])
  where
    namesIt = (== Just n) <$> G.resolve (G.gnid n)
    own m = (,,,,) <$> G.title m <*> G.body m <*> G.aliases m <*> G.flags m <*> G.home m

-- | The notes R reaches from V, each with how it changed: in a view
-- drawn across HEAD, what R reaches now and at HEAD, interleaved, each
-- tagged; else what it reaches now, untagged.
reach :: View -> Bool -> Rel -> SitedVnode -> Q [(Gnode, [Tag])]
reach v nowOnly' r at
  | not (overHead v) = map (\n -> (n, [])) <$> relFn r at
  | nowOnly' = relFn r at >>= traverse (\m -> (\ts -> (m, ts)) <$> noteTags m)
  | otherwise = do
      (now, was) <- (,) <$> relFn r at <*> G.atHead (relFn r at)
      let members' = interleave now was
          relTag m = [ RelAdded | m `notElem` was ] ++ [ RelRemoved | m `notElem` now ]
      traverse (\m -> (\ts -> (m, ts ++ relTag m)) <$> noteTags m) members'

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
  , perspective :: Maybe Skgrepo  -- ^ what it is seen from, in a view that substitutes
  , rawPosition :: Bool           -- ^ whether a part that never substitutes drew it
  , matched     :: Maybe Old      -- ^ the headline of the buffer being redrawn it matched
  , protected   :: Bool           -- ^ whether it stands in a subtree asked to be write-protected
  , forgetsHere :: Maybe (SitedVnode -> Gnode -> Q Bool)
    -- ^ for a folder, which stray members it forgets ('forgetting')
  }

-- | The view requests standing on the headline at CTX.
asksHere :: Context -> [Request]
asksHere = maybe [] oldAsks . matched

-- | The old headline under CTX's match that a headline showing VN
-- would match: the first that shows it.
oldKidShowing :: Context -> Vnode -> Maybe Old
oldKidShowing ctx vn = case matched ctx of
  Nothing -> Nothing
  Just o -> listToMaybe [ k | k <- oldKids o, lineShows (oldLine k) == vn ]

-- | Each of CS matched, in order, to the first unmatched headline under
-- PARENT's match that shows the same, which it carries down; a match
-- asked to write-protect its subtree protects it. One with no match
-- carries none (a folder's context starts as a copy of its parent's).
matchKids :: Context -> [Child] -> [Child]
matchKids parent = go (maybe [] oldKids (matched parent))
  where
    go _ [] = []
    go olds (c : rest) = case break ((== lineShows (childLine c)) . lineShows . oldLine) olds of
      (before, m : after) -> set m c : go (before ++ after) rest
      (_, []) -> c { childContext = (childContext c) { matched = Nothing } } : go olds rest
    set m c = c { childContext = withMatch m (childContext c) }

-- | CTX, matched to the old headline M: it carries M, reads what M
-- held ('formerly'), and is protected if M asked to write-protect its
-- subtree.
withMatch :: Old -> Context -> Context
withMatch m ctx = ctx
  { matched = Just m
  , sited = (sited ctx) { heldBefore = notesHeld m }
  , protected = protected ctx || WriteProtectSubtree `elem` oldAsks m }

-- | A headline waiting to grow: its number in the drawing, its line,
-- and its context.
data Seed = Seed
  { seedId   :: Int
  , seedLine :: Line
  , context  :: Context
  }

-- | Where a root stands: a note with nothing above it, editable if
-- EDITABLE, seen from PERSPECTIVE, matching OLD.
rootContext :: Bool -> Maybe Skgrepo -> Old -> Gnode -> Context
rootContext editable persp old r = withMatch old
  (Context (rootShowing r) Nothing Nothing Nothing editable persp False Nothing False Nothing)

--
-- Mirrors
--

-- | Where a note drawn under a headline stands: the note it shows, the
-- note it stands in place of (if it shows another's mirror), the
-- perspective it is seen from, and whether a part that never
-- substitutes drew it.
data Standing = Standing
  { standsAs  :: Gnode
  , inPlaceOf :: Maybe Gnode
  , seenFrom  :: Maybe Skgrepo
  , raw       :: Bool
  }

-- | The perspective REQUESTS set, if one does.
seeFrom :: [Request] -> Maybe Skgrepo
seeFrom requests = listToMaybe [ q | SeeFrom q <- requests ]

-- | Where M stands under the headline at CTX: in M's place, if SUBST,
-- the mirror its perspective picks. Its perspective is the one a
-- request sets at its headline (named by M or by the mirror drawn
-- there), else the headline's above it. RAWPOS: whether a part that
-- never substitutes draws it.
standing :: View -> Context -> Bool -> Bool -> Gnode -> Q Standing
standing v ctx subst rawPos m = case (mirrorRule v, perspective ctx) of
  (Just rule, Just above) | subst -> do
    first <- rule above m
    let set = here m <|> here first
    shown <- maybe (pure first) (\q -> rule q m) set
    pure (Standing shown (if shown /= m then Just m else Nothing) (Just (fromMaybe above set)) False)
  _ -> pure (Standing m Nothing (here m <|> perspective ctx) rawPos)
  where here g = seeFrom (maybe [] oldAsks (oldKidShowing ctx (GnodeVnode g)))

-- | Where a root R stands: seen from the perspective a request at its
-- match OLD sets, else from R's home; in a view that substitutes,
-- showing the mirror that perspective picks.
rootStanding :: View -> Old -> Gnode -> Q Standing
rootStanding v old r = case mirrorRule v of
  Nothing -> pure (Standing r Nothing Nothing False)
  Just rule -> do
    p <- maybe (G.home r) pure (here r)
    first <- rule p r
    let set = here r <|> here first
    shown <- maybe (pure first) (\q -> rule q r) set
    pure (Standing shown (if shown /= r then Just r else Nothing) (Just (fromMaybe p set)) False)
  where here _ = seeFrom (oldAsks old)

-- | A drawing so far.
data State = State
  { nextId        :: Int                      -- ^ the next headline's number
  , budget        :: Int                      -- ^ how many more notes may be made editable (the node limit)
  , editableNotes :: Set.Set Gnode            -- ^ the notes already editable somewhere
  , editableOnly  :: Maybe (Set.Set Gnode)
    -- ^ the only notes the rule makes editable, not counted against
    -- the budget ('OneOccurrenceEachOf'); Nothing, any
  , lines'        :: Map.Map Int (Line, Maybe Int, [Int])
    -- ^ each grown headline: its line, its match's key, its children's numbers
  , prebuilt      :: Map.Map Int (Maybe Old, Drawn)
    -- ^ what users' folders drew whole, each with its match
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

-- | Whether the occurrence at CTX was asked to be write-protected, or
-- stands in a subtree that was.
writeProtectedAt :: Context -> Bool
writeProtectedAt ctx = MakeWriteProtected `elem` asksHere ctx || protected ctx

-- | The notes some occurrence of which was asked to be editable, in
-- the buffer OLDS: each is editable there and nowhere else.
pinned :: [Old] -> Set.Set Gnode
pinned = Set.fromList . concatMap go
  where
    go o = [ g | MakeEditable `elem` oldAsks o, NoteLine g _ _ _ _ <- [oldLine o] ]
           ++ concatMap go (oldKids o)

-- | Number one child; decide whether it is editable (spending the
-- budget, unless it was asked for); queue it to grow. The triple: the
-- drawing so far, the numbers placed under the current headline, and
-- the next level's seeds.
placeChild :: Editing -> Set.Set Gnode -> (State, [Int], [Seed]) -> Child -> (State, [Int], [Seed])
placeChild rule pins (s, placed, next) c = case drawnWhole c of
  Just whole ->
    ( s { nextId = i + 1, prebuilt = Map.insert i (matched (childContext c), whole) (prebuilt s) }
    , i : placed, next )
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
    editsAny = case rule of
      NothingEditable -> False
      _ -> True
    asked = case childLine c of
      NoteLine {} -> editsAny && MakeEditable `elem` asksHere (childContext c)
      _ -> False
    decide (NoteLine n _ claimsIt ip tags)
      | writeProtectedAt (childContext c) =
          (NoteLine n False claimsIt ip tags, False, s)
      | asked, NoteRemoved `notElem` tags =
          ( NoteLine n True claimsIt ip tags, True
          , s { editableNotes = Set.insert n (editableNotes s) } )
      | wantsEditable c, editsAny
      , not (Set.member n (editableNotes s)), not (Set.member n pins)
      , maybe (budget s > 0) (Set.member n) (editableOnly s) =
          ( NoteLine n True claimsIt ip tags, True
          , s { budget = budget s - maybe 1 (const 0) (editableOnly s)
              , editableNotes = Set.insert n (editableNotes s) } )
    decide line = (line, False, s)

-- | The headline numbered I, with everything that grew under it.
build :: State -> Int -> Redrawn
build st i = case Map.lookup i (prebuilt st) of
  Just (old, whole) -> matchedWhole old whole
  Nothing -> case Map.lookup i (lines' st) of
    Just (line, key, kids) -> Redrawn key line (map (build st) kids)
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

-- | A note's headline, standing under the headline at CTX as ST says,
-- changed as TAGS say: claiming if CLAIMSIT, asking to be editable if
-- ASKSEDITABLE, in the chain INCHAIN if any, and at most LIMIT levels
-- deep. A ghost is never editable, and a member only HEAD's list held
-- claims nothing.
noteChild :: Context -> Bool -> Bool -> Maybe Rel -> Maybe Int -> [Tag] -> Standing -> Child
noteChild ctx claimsIt asksEditable inChain limit tags st = Child
  { childLine = NoteLine (standsAs st) False (claimsIt && RelRemoved `notElem` tags)
                         (inPlaceOf st) tags
  , childContext = Context
      { sited = standsAs st `showingUnder` sited ctx
      , depthLeft = subtract 1 <$> minDepth (depthLeft ctx) limit
      , chain = inChain
      , folderDef = Nothing
      , isEditable = False
      , perspective = seenFrom st
      , rawPosition = raw st
      , matched = Nothing
      , protected = protected ctx
      , forgetsHere = Nothing }
  , wantsEditable = asksEditable && isEditable ctx && NoteRemoved `notElem` tags
  , drawnWhole = Nothing }

-- | What stands under the headline SEED, by its sentence.
childrenOf :: View -> Seed -> Q [Child]
childrenOf v seed = case seedLine seed of
  ValueLine _ _ -> pure []
  ElidedLine {} -> pure []
  TombstoneLine -> pure []
  _ | depthLeft ctx == Just 0 -> pure []
  NoteLine {} | Just r <- chain ctx ->
    reach v False r (sited ctx)
      >>= traverse (\(m, ts) -> noteChild ctx False False (Just r) Nothing ts <$> rawly m)
            . filter ((`notElem` shownHere) . fst)
  FolderLine _ | Just (FolderDef _ (Listed r)) <- folderDef ctx ->
    reach v False r (sited ctx)
      >>= traverse (\(m, ts) -> noteChild ctx False False Nothing Nothing ts <$> rawly m >>= placeheld m ts)
  FolderLine _ | Just (FolderDef _ (Found shape r)) <- folderDef ctx ->
    map (\d@(Drawn l _) -> Child l ctx False (Just d)) <$> drawnBy shape r (sited ctx)
  _ -> do
    drawn <- traverse (\p -> (,) (keepsExtent p) <$> partChildren v ctx p) (partsFor v (sited ctx))
    -- What a write-protected note keeps of the buffer gives way to what
    -- another part draws there (a ghost's content, say).
    let others = [ lineShows (childLine c) | (False, cs) <- drawn, c <- cs ]
    pure (concat [ if kept then filter ((`notElem` others) . lineShows . childLine) cs else cs
                 | (kept, cs) <- drawn ])
  where
    ctx = context seed
    keepsExtent p = editableHere p && not (isEditable ctx)
    -- The gnodes this vnode and its ancestors show: a chain draws none
    -- of them again.
    shownHere = mapMaybe (gnodeOf . vnode) (ancestors (sited ctx))
    rawly = standing v ctx False True

-- | What one part draws under the headline standing at CTX.
partChildren :: View -> Context -> Part -> Q [Child]
partChildren v ctx p
  | editableHere p && not (isEditable ctx) = case (draws p, matched ctx) of
      -- Under a write-protected note: what the buffer showed, no more.
      (Notes r, Just _) ->
        reach v (nowOnly p) r (sited ctx)
          >>= traverse (\(m, ts) -> noteChild ctx False False Nothing (depthLimit p) ts
                                     <$> standing v ctx False True m >>= placeheld m ts)
                . filter (\(m, _) -> isJust (oldKidShowing ctx (GnodeVnode m)))
      _ -> pure []
  | otherwise = (case appears p of
      Always -> drawnHere
      OnRequest
        | AFolder d <- draws p
        , ShowFolder (whichFolder d) `elem` asksHere ctx -> drawnHere
        | otherwise -> pure []
      Whenever test -> test (sited ctx) >>= \ok -> if ok then drawnHere else pure []
      UnlessEmpty -> drawnHere >>= nonEmpty) >>= emptied
  where
    -- At a refresh, a folder the buffer had that would now hold
    -- nothing, not even a headline the refresh keeps, goes, unless a
    -- save reads its members or it is 'keptEmpty'.
    emptied [c@(Child (FolderLine f) _ _ _)]
      | Just _ <- oldKidShowing ctx (FolderVnode f), not (staysEmpty p) = do
          let fctx = case matchKids ctx [c] of
                c' : _ -> childContext c'
                [] -> childContext c
              read' = any claims (partsFor v (sited fctx))
          if read' then pure [c] else do
            inside <- childrenOf v (Seed 0 (childLine c) fctx) >>= strayed v fctx . matchKids fctx
            pure [ c | not (null inside) ]
    emptied cs = pure cs
    drawnHere = case draws p of
      Notes r -> do
        subst <- substitutesHere
        reach v (nowOnly p) r (sited ctx)
          >>= traverse (\(m, ts) -> noteChild ctx (claims p) (editableHere p) Nothing (depthLimit p) ts
                                     <$> standing v ctx subst (not (editableHere p)) m >>= placeheld m ts)
      Chain r -> reach v (nowOnly p) r (sited ctx)
        >>= traverse (\(m, ts) -> noteChild ctx (claims p) False (Just r) (depthLimit p) ts
                                   <$> standing v ctx False True m >>= placeheld m ts)
      Values f -> map (\t -> Child (ValueLine t (claims p)) (valueContext t) False Nothing)
                      <$> f (sited ctx)
      AFolder d -> pure [ folderChild ctx p d ]
    valueContext t = ctx { sited = SitedVnode (ValueVnode t) (Just (sited ctx)) [], matched = Nothing }
    -- An 'editably' part substitutes, in a view that does; but under a
    -- note drawn raw where another mirror would stand, it draws raw
    -- too, and substitution resumes below.
    substitutesHere
      | not (editableHere p) = pure False
      | Just rule <- mirrorRule v, Just persp <- perspective ctx, rawPosition ctx
      , Just g <- nearestAncestorGnode (sited ctx) = (== g) <$> rule persp g
      | otherwise = pure (isJust (mirrorRule v))
    -- A folder is kept unless empty when what it would hold is not
    -- nothing: its own children are worked out the same way.
    nonEmpty [c@(Child (FolderLine _) _ _ _)] = do
      let fctx = case matchKids ctx [c] of
            c' : _ -> childContext c'
            [] -> childContext c
      inside <- childrenOf v (Seed 0 (childLine c) fctx)
      pure [ c | not (null inside) ]
    nonEmpty cs = pure cs

-- | The headline of folder D, which part P draws under the headline at
-- CTX.
folderChild :: Context -> Part -> FolderDef -> Child
folderChild ctx p d = Child (FolderLine (whichFolder d)) fctx False Nothing
  where
    here = SitedVnode (FolderVnode (whichFolder d)) (Just (sited ctx)) []
    fctx = ctx { sited = here
               , depthLeft = minDepth (depthLeft ctx) (depthLimit p)
               , chain = Nothing, folderDef = Just d, forgetsHere = forgets p
               , perspective = (seeFrom . oldAsks =<< oldKidShowing ctx (vnode here))
                               <|> perspective ctx }

-- | The folders the view lets stand under the headline at CTX, each with
-- the part that draws it: one drawn only under an editable note stands
-- only there, and one drawn whenever a test holds stands only while it
-- holds. (One drawn on request, or unless empty, may stand here.)
standable :: View -> Context -> Q [(Folder, (Part, FolderDef))]
standable v ctx = case (chain ctx, folderDef ctx) of
  (Nothing, Nothing) -> concat <$> traverse allowed (partsFor v (sited ctx))
  _ -> pure []
  where
    allowed p = case draws p of
      AFolder d
        | editableHere p && not (isEditable ctx) -> pure []
        | Whenever test <- appears p -> (\ok -> [ (whichFolder d, (p, d)) | ok ]) <$> test (sited ctx)
        | otherwise -> pure [ (whichFolder d, (p, d)) ]
      _ -> pure []

-- | C, as a placeholder if its member M is one ('Elision'): unknown if
-- no note answers to M's ID, redacted if the skgrepo restriction hides
-- its home. A ghost (a note only HEAD has, tagged so) is drawn as
-- itself.
placeheld :: Gnode -> [Tag] -> Child -> Q Child
placeheld m tags c
  | NoteRemoved `elem` tags = pure c
  | otherwise = do
      found <- G.resolve (G.gnid m)
      e <- case found of
        Nothing -> pure (Just Unknown)
        Just _ -> (\shown -> if shown then Nothing else Just Redacted) <$> (G.home m >>= G.shownNow)
      pure $ case (e, childLine c) of
        (Just e', NoteLine g _ claimsIt _ _) -> c { childLine = ElidedLine e' g claimsIt, wantsEditable = False }
        _ -> c

-- | KIDS, the headlines drawn under the headline at CTX, with what its
-- match held that none of them matched and that the redraw keeps, each
-- where it stood among them. A note headline that claimed goes: a save
-- read it, so the graph gives it where it still belongs. One that did
-- not claim (the user typed it where no save reads children, or a set
-- folder drew it) stays, unwarranted, if its note is still there and
-- the skgrepo restriction shows it, unless its folder forgets it
-- ('forgetting'). If not, in a content view it goes; drawn across
-- HEAD, it becomes a ghost (∃-) if HEAD has its note, and otherwise a
-- tombstone. A folder
-- the view still lets stand here ('standable') stays while it holds
-- such a note. Any other headline (a folder that may no longer stand
-- here, a tombstone) becomes a tombstone holding what is kept of what
-- it held ('pruned' drops one holding nothing). Claiming text and
-- placeholders go: a save read them, so the graph gives them where
-- they belong now.
strayed :: View -> Context -> [Child] -> Q [Child]
strayed v ctx kids = case matched ctx of
  Nothing -> pure kids
  Just o -> do
    let taken = [ oldKey m | c <- kids, Just m <- [matched (childContext c)] ]
        olds = oldKids o
        strays = [ k | k <- olds, oldKey k `notElem` taken ]
    folders <- standable v ctx
    made <- traverse (keep folders) strays
    let -- each kept stray, by the key of the matched old headline before it
        anchored = [ (anchorOf k, c) | (k, Just c) <- zip strays made ]
        anchorOf k = case [ oldKey j | j <- takeWhile ((/= oldKey k) . oldKey) olds, oldKey j `elem` taken ] of
          [] -> Nothing
          js -> Just (last js)
        after key = [ c | (a, c) <- anchored, a == key ]
    pure (after Nothing ++ concat [ c : maybe [] (after . Just . oldKey) (matched (childContext c)) | c <- kids ])
  where
    keep folders k = case oldLine k of
      NoteLine g _ claimed _ _
        | claimed -> pure Nothing
        | otherwise -> do
            present <- isJust <$> G.resolve (G.gnid g)
            shown <- if present then G.home g >>= G.shownNow else pure False
            atHeadToo <- if overHead v && not present
                           then isJust <$> G.atHead (G.resolve (G.gnid g)) else pure False
            forgotten <- case (folderDef ctx, forgetsHere ctx) of
              (Just _, Just test) | present && shown -> test (sited ctx) g
              _ -> pure False
            pure $ case () of
              _ | forgotten -> Nothing
                | present && shown -> Just (strayNote k g [Unwarranted])
                | atHeadToo -> Just (strayNote k g [NoteRemoved, Unwarranted]) -- a ghost
                | overHead v -> Just (tombstone k)
                | otherwise -> Nothing
      ValueLine _ True -> pure Nothing
      ElidedLine {} -> pure Nothing
      -- A folder the view still lets stand here, but did not draw
      -- (asked for no more, or empty), stays if it holds a headline
      -- that stays; one the view no longer lets stand here becomes a
      -- tombstone.
      FolderLine f | Just (p, d) <- lookup f folders -> do
        held' <- or <$> traverse keepsItself (oldKids k)
        let c = folderChild ctx p d
        pure $ if held' then Just c { childContext = withMatch k (childContext c) } else Nothing
      _ -> pure (Just (tombstone k))
    -- Whether a stray headline would stay as itself (in a folder).
    keepsItself k = case oldLine k of
      NoteLine g _ False _ _ -> isJust <$> G.resolve (G.gnid g)
      _ -> pure False
    strayNote k g tags = Child
      { childLine = NoteLine g False False Nothing tags
      , childContext = withMatch k ctx
          { sited = g `showingUnder` sited ctx, depthLeft = subtract 1 <$> depthLeft ctx
          , chain = Nothing, folderDef = Nothing, isEditable = False, rawPosition = True }
      , wantsEditable = False, drawnWhole = Nothing }
    tombstone k = Child
      { childLine = TombstoneLine
      , childContext = withMatch k ctx
          { sited = SitedVnode TombstoneVnode (Just (sited ctx)) []
          , chain = Nothing, folderDef = Nothing, isEditable = False }
      , wantsEditable = False, drawnWhole = Nothing }

-- | D, without its tombstones that hold nothing, from the leaves up: a
-- tombstone whose tombstones all went goes too.
pruned :: Redrawn -> [Redrawn]
pruned (Redrawn k line kids) = case (line, concatMap pruned kids) of
  (TombstoneLine, []) -> []
  (_, kids') -> [Redrawn k line kids']

--
-- Growing, level by level
--

-- | Grow every headline of a level, asking all their questions
-- together; then the next level; until nothing is left to grow. PINS:
-- the notes asked to be editable somewhere ('pinned').
grow :: View -> Set.Set Gnode -> [Seed] -> State -> Q State
grow _ _ [] st = pure st
grow v pins seeds st = do
  childrens <- traverse (childrenOf v) seeds
  kept <- sequenceA [ strayed v (context seed) (matchKids (context seed) kids)
                    | (seed, kids) <- zip seeds childrens ]
  let (st', next) = foldl' place (st, []) (zip seeds kept)
  grow v pins (reverse next) st'
  where
    place (s, next) (seed, kids) =
      let (s', placed, seeds') = foldl' (placeChild (editingRule v) pins) (s, [], next) kids
      in ( s' { lines' = Map.insert (seedId seed)
                                    (seedLine seed, oldKey <$> matched (context seed), reverse placed)
                                    (lines' s') }
         , seeds' )

-- | The view V drawn afresh from ROOTS, nothing asked, at most LIMIT
-- notes made editable beyond the roots.
draw :: View -> Int -> [Gnode] -> Q [Drawn]
draw v limit = drawAsking v limit . map (\r -> (r, []))

-- | The view V drawn afresh from ROOTS, each with what is asked at it
-- (a search asks for the alias folder of a hit found through an
-- alias).
drawAsking :: View -> Int -> [(Gnode, [Request])] -> Q [Drawn]
drawAsking v limit roots =
  map plainly <$> redraw v limit [ Old 0 (NoteLine r False False Nothing []) rs [] | (r, rs) <- roots ]

-- | The buffer OLDS redrawn by view V, at most LIMIT notes made
-- editable beyond the roots and what was asked to be: from the note
-- of each of its roots, each new headline matched to an old one where
-- it can be. A root is editable unless the view makes nothing editable
-- (a search's), or its note was asked to be editable somewhere else.
redraw :: View -> Int -> [Old] -> Q [Redrawn]
redraw v limit olds = do
  standings <- traverse (\(o, r) -> rootStanding v o r) roots
  only <- case editingRule v of
    OneOccurrenceEachOf ns -> Just . Set.fromList <$> ns
    _ -> pure Nothing
  tagss <- if overHead v then traverse (noteTags . snd) roots else pure (map (const []) roots)
  let editableRoot o st ts = rootEditable o (standsAs st) && NoteRemoved `notElem` ts
                             && not (any (`elem` oldAsks o) [MakeWriteProtected, WriteProtectSubtree])
      firstSeeds =
        [ Seed i (NoteLine (standsAs st) (editableRoot o st ts) False (inPlaceOf st) ts)
               (rootContext (editableRoot o st ts) (seenFrom st) o (standsAs st))
        | (i, (o, _), st, ts) <- zip4 [0 ..] roots standings tagss ]
      start = State { nextId = length roots, budget = limit
                    , editableNotes = Set.fromList [ standsAs st | ((o, _), st, ts) <- zip3 roots standings tagss
                                                                 , editableRoot o st ts ]
                    , editableOnly = only, lines' = Map.empty, prebuilt = Map.empty }
  table <- grow v pins firstSeeds start
  pure (concatMap pruned [ build table i | (i, _) <- zip [0 ..] roots ])
  where
    roots = [ (o, g) | o@(Old _ (NoteLine g _ _ _ _) _ _) <- olds ]
    pins = pinned olds
    editing' = case editingRule v of
      NothingEditable -> False
      _ -> True
    rootEditable o r = editing'
      && (not (Set.member r pins) || MakeEditable `elem` oldAsks o)
    zip4 (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4 as bs cs ds
    zip4 _ _ _ _ = []
