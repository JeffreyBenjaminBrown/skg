-- | PROPOSAL, not wired to the server.
--
-- VIEW CONSTRUCTION: drawing a buffer from the graph, and redrawing
-- ("refreshing") a buffer the user has, against the graph.
--
-- Both are driven by the grammar ('Skg.Domain.Grammar'): what stands
-- under a headline is its position's 'goal'; how each member is drawn
-- is its 'draws'; which folders appear is each folder position's
-- 'appears'. This module adds only the walks, and the engine's few
-- policies that are not about any one position.
--
-- THE WALKS, AND THEIR ORDERS. Each walk the server makes to build a
-- view, the order it walks in, and the recursion scheme here that
-- states that order ('Skg.Core.Buffer' says what each scheme is):
--
-- * The fresh draw (server/update_buffer.rs, a stub the refresh
--   grows): LEVEL ORDER. 'drawFresh', by 'unfoldLevels'.
-- * The refresh's walk ('walk_in_level_order' in
--   server/refresh/mod.rs): LEVEL ORDER. 'refresh', by 'unfoldLevels'.
-- * Which occurrence of a note keeps its editability, before the walk
--   ('settle_before_the_walk' in server/refresh/editability.rs): LEVEL
--   ORDER. 'holdEditability', by 'mapAccumLevels'.
-- * The containerward chain under a partner folder's member
--   (server/refresh/chain.rs): LEVEL ORDER, up the containers.
--   'drawChain', by 'unfoldLevels'.
-- * The facts read from above, 'cycle' and 'repoBoundary' (the tail,
--   server/refresh/tail.rs): PREORDER. 'setDerivedFacts', by 'inherit'.
-- * Pruning childless tombstones (the tail): POSTORDER.
--   'pruneTombstones', by 'foldBuffer' (a catamorphism).
-- * Giving viewnodes their IDs (the tail): PREORDER.
--   'numberViewnodes', by 'mapAccumL'.
-- * Hits drawn in context, the diff view's changed notes under their
--   roots: FROM THE LEAVES. 'spanningForestOf': an unfold up each hit's
--   containers, then a fold of the paths into one forest.
--
-- Why level order, where the server uses it: the budget of editable
-- occurrences is spent nearest the root first, and of two occurrences
-- of one note the shallower one keeps the editability, whatever their
-- order in the text. A depth-first walk would spend the whole budget
-- down the first branch. (Batching does not decide it: a depth-first
-- unfold batches siblings too, through 'traverse'. 'unfoldLevels'
-- batches a whole level; @containers@'s breadth-first unfold, which
-- grows one seed at a time, batches nothing.)
--
-- The diff view's searches over the graph (its root walk,
-- server/diff_view/root_walk.rs; the leaves a change covers,
-- change_leaves.rs; the nearness of mirrors, mirrors.rs) are
-- breadth-first too, but walk the graph, not a tree: they choose what
-- a view's walks start from, and are the engine's.
--
-- A FRESH DRAW grows the root's content level by level, each note
-- editable, and its content drawn, while the budget lasts; then one
-- 'refresh' of it adds what the grammar draws unasked (the flock
-- folder of a note with follow partners, and so on), so that a fresh
-- draw is a fixpoint of 'refresh' by construction, and the folders'
-- rules live in one place.
--
-- A REFRESH is a rewrite of the forest the user has, level by level
-- from the roots: each headline's children are settled before any
-- grandchild is visited, so that what a visit adds is visited later.
-- Settling a headline's children is ten steps:
--
--  1. 'goalOf': what the position says should stand there.
--  2. 'idRule': what each child's ID makes it (CE4).
--  3. 'rekind': each child changed in place to that kind (CE5).
--  4. 'mergeSiblings': children that show one note merge (CE7).
--  5. 'warrants': each child warranted by the graph, by HEAD, or not (CE8).
--  6. 'strays': unwarranted children vanish or stay, by the position's 'stray'.
--  7. 'reinstate': goal members the buffer lacks are drawn, when the
--     position's 'extent' is 'All'.
--  8. 'reorder': children put in the goal's order, when it is 'ordered'.
--  9. 'unaskedFolders': folders whose 'appears' says so are added.
-- 10. 'emptyFolders': a folder that 'Goes' when empty goes.
--
-- Steps 1, 6, 7, 8, 9 and 10 are the grammar's. Steps 2-5 are the
-- engine's: they are the same for every position. Before the walk,
-- 'holdEditability'; after it, the tail ('tailOf'): the facts read
-- from above, the pruning, the viewnode IDs.
--
-- WHAT THIS LEAVES OUT (see the README for the whole list): the walk's
-- budget in a refresh (only 'drawFresh' has one), mirror substitution,
-- the diff view's merge of two versions ('straddle'), the view
-- requests a refresh fulfils, and the stats the tail reads from the
-- graph. Each builtin is typed, with its promise in its comment.
module Skg.Domain.View
  ( -- * Drawing and redrawing
    drawFresh
  , drawSearch
  , refresh
  , drawChain
  , spanningForestOf
  , pathsFromRoots
    -- * Before and after the walk
  , holdEditability
  , tailOf
  , setDerivedFacts
  , pruneTombstones
    -- * The steps of a refresh
  , goalOf
  , idRule
  , Answer (..)
  , rekind
  , mergeSiblings
  , warrants
  , strays
  , reinstate
  , reorder
  , unaskedFolders
  , emptyFolders
    -- * The engine's builtins
  , straddle
  , substituteMirrors
  , fulfilViewRequests
    -- * Drawing one headline
  , occurrenceHeadline
  , folderHeadline
  , partiesAt
  ) where

import Control.Monad (filterM)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Traversable (mapAccumL)
import Data.Tree (Forest, Tree, foldTree, rootLabel, subForest)
import qualified Data.Tree as T
import Skg.Core.Buffer
import Skg.Core.Graph
import Skg.Core.Query (Graph (..), within)
import Skg.Domain.Grammar

-- | A content view of ROOT, drawn fresh: ROOT editable, then its
-- content, each note editable and its content drawn, level by level,
-- until BUDGET editable occurrences have been drawn (the server's
-- "node budget"); past that, each note is drawn write-protected, with
-- nothing beneath it. A note already drawn editable is drawn
-- write-protected again (so a cycle ends).
--
-- A breadth-first unfold ('unfoldLevels'): a seed is a note, and the
-- state is the budget left and the notes drawn editable. Which notes
-- of a level are editable is decided first, in level order, and then
-- the level is drawn, its questions in one batch.
drawFresh :: Int -> Node -> Q Buffer
drawFresh budget root = do
  (_, content') <- unfoldLevels growLevel (budget, []) [root]
  refresh ContentView content'
  where
    growLevel state level = do
      let (state', editables) = mapAccumL decide state level
      grown <- traverse grow (zip level editables)
      pure (state', grown)
    decide (left, done) n
      | left > 0 && gnid n `notElem` done = ((left - 1, gnid n : done), True)
      | otherwise = ((left, done), False)
    grow (n, editable) = do
      h <- occurrenceHeadline editable n
      kids <- if editable then content n else pure []
      pure (h, kids)

-- | A search's buffer: each hit write-protected at the root, with
-- nothing under it. (C3: its content is drawn on request.)
drawSearch :: [Node] -> Q Buffer
drawSearch hits = numberViewnodes <$> traverse (\n -> (`T.Node` []) <$> occurrenceHeadline False n) hits

-- | Redraw BUFFER against the graph, keeping where the user put things:
-- 'holdEditability', then the walk, then the tail ('tailOf').
--
-- The walk is a breadth-first unfold ('unfoldLevels') whose seeds are
-- the user's subtrees, each with its context: a seed grows into its
-- own headline, as its parent's visit left it, and its children,
-- settled ('settleChildren'), as the seeds of the next level. So each
-- headline's children are settled before any grandchild is visited,
-- and what a visit adds is visited later. All the headlines of one
-- level are visited together, so their questions batch.
refresh :: Mode -> Buffer -> Q Buffer
refresh m roots = do
  let held = holdEditability roots
  (_, walked) <- unfoldLevels settleLevel () (zip held (withContext held))
  pure (tailOf walked)
  where
    settleLevel () level = (,) () <$> traverse settle level
    settle (T.Node h kids, T.Node ctx _) = do
      kids' <- settleChildren m ctx kids
      pure (h, zip kids' (contextsOf h ctx kids'))
    contextsOf h ctx kids' =
      [ T.Node (InContext (rootLabel k) (map rootLabel (subForest k)) (h : ancestors ctx)
                        [rootLabel s' | s' <- kids', rootLabel s' /= rootLabel k]
                        (depth ctx + 1)) []
      | k <- kids' ]

-- | Of the editable occurrences that show one note, the first in level
-- order stays editable, and the others become write-protected repeats
-- (server/refresh/editability.rs, 'settle_before_the_walk'). One that
-- asks to be editable ('EditableView') takes the editability from any
-- other: the first such, in level order.
--
-- A level-order visit carrying the notes already held
-- ('mapAccumLevels'). In preorder, a deep occurrence early in the text
-- would win over a shallow one later; the server keeps the shallow one.
holdEditability :: Buffer -> Buffer
holdEditability b = snd (mapAccumLevels hold [] b)
  where
    asked = [ g | h <- concatMap T.flatten b, EditableView `elem` viewRequests (meta h)
                , Just g <- [standsFor (meta h)] ]
    hold held h = case standsFor (meta h) of
      Just g | kind (meta h) == Occurrence ->
        let asks = EditableView `elem` viewRequests (meta h)
            editable = not (writeProtected (meta h))
        in if asks && g `notElem` held then (g : held, protect False h)
           else if editable && g `notElem` held && g `notElem` asked then (g : held, h)
           else if editable then (held, protect True h)
           else (held, h)
      _ -> (held, h)
    protect wp h = h { meta = (meta h) { writeProtected = wp } }

-- | The tail of a refresh, after the walk, as the server runs it: the
-- facts read from above, then the pruning, then the viewnode IDs.
tailOf :: Buffer -> Buffer
tailOf = numberViewnodes . pruneTombstones . setDerivedFacts

-- | The facts read from above, set on every occurrence, parents first
-- (the downward accumulation, 'inherit'): 'cycleFact' when its note
-- stands among the notes above it, and 'repoBoundary' when its home
-- differs from that of the nearest note above it. (The server's tail
-- also sets the stats it reads from the graph; this omits them.)
setDerivedFacts :: Buffer -> Buffer
setDerivedFacts = map (fmap set) . inherit carry (none, none)
  where
    none = ([], Nothing)
    -- Each headline carries what is above it, and what is above its
    -- children: the notes, and the nearest home.
    carry (_, aboveParentToo) h = (aboveParentToo, addedTo aboveParentToo h)
    addedTo (gs, r) h = case (kind (meta h), standsFor (meta h)) of
      (Occurrence, Just g) -> (g : gs, maybe r Just (nodeRepo (meta h)))
      _ -> (gs, r)
    set ((above, _), h)
      | kind (meta h) /= Occurrence = h
      | otherwise =
          let (gs, r) = above
              c = maybe False (`elem` gs) (standsFor (meta h))
              b = isJust r && isJust (nodeRepo (meta h)) && nodeRepo (meta h) /= r
          in h { meta = (meta h) { viewFacts = (viewFacts (meta h)) { cycleFact = c, repoBoundary = b } } }

-- | Remove every childless tombstone, and every folder that goes when
-- empty and is empty, a root included, children before their parent
-- (postorder: a catamorphism, 'foldBuffer'), so that one left
-- childless by the removals beneath it goes too. Focus on what goes
-- moves to the nearest headline above that stays. A tombstone that
-- holds anything stays, even when all it holds is tombstones.
--
-- Each subtree boils down to what stays of it, if anything, and
-- whether the focus went with what did not.
pruneTombstones :: Buffer -> Buffer
pruneTombstones = mapMaybe (fst . foldBuffer prune)
  where
    prune :: Headline -> [(Maybe (Tree Headline), Bool)] -> (Maybe (Tree Headline), Bool)
    prune h kids =
      let kept = [ t | (Just t, _) <- kids ]
          focusCameUp = or [ lost | (Nothing, lost) <- kids ]
          h' = if focusCameUp then h { meta = (meta h) { focused = True } } else h
      in if goes h' && null kept
           then (Nothing, focused (meta h'))
           else (Just (T.Node h' kept), False)
    goes h = kind (meta h) == Tombstone || goesWhenEmpty h

-- | The containerward chain under M0, a member of a partner folder
-- (server/refresh/chain.rs): under it, its containers; under each of
-- those, its containers; and so on, level by level, LIMIT levels deep,
-- up to the roots. Each is write-protected and claims nothing. A note
-- the walk met before (a cycle or a diamond) is shown once more, as a
-- leaf; level order makes that the farther of the two.
--
-- A breadth-first unfold, up the containers; the state is the notes
-- met.
drawChain :: Int -> Node -> Q (Forest Headline)
drawChain limit m0 = do
  firsts <- containers m0
  snd <$> unfoldLevels level [gnid m0] [ (c, 1 :: Int) | c <- firsts ]
  where
    level met seeds = do
      let (met', fresh) = mapAccumL meet met seeds
      grown <- traverse grow (zip seeds fresh)
      pure (met', grown)
    meet met (n, _)
      | gnid n `elem` met = (met, False)
      | otherwise = (gnid n : met, True)
    grow ((n, d), fresh) = do
      h <- occurrenceHeadline False n
      up <- if fresh && d < limit then containers n else pure []
      pure (h { meta = (meta h) { noClaim = True } }, [ (c, d + 1) | c <- up ])

-- | HITS drawn in context: each under its containers, up to its roots,
-- with what their paths share drawn once. That is the minimal spanning
-- forest of the hits under their roots. It is built from the leaves:
-- an unfold up each hit's containers ('pathsFromRoots'), then a fold
-- of the paths into one forest ('spanningForest'). The diff view draws
-- its changed notes so, but with one path each, the one its root walk
-- chooses; a user's folder of search hits could draw all.
spanningForestOf :: [Node] -> Q (Forest Node)
spanningForestOf hits = spanningForest . concat <$> traverse pathsFromRoots hits

-- | Every path down to N from a root above it (a note with no
-- container), along containment. A container already on the path (a
-- cycle) is not climbed, so a path may begin below a cycle.
--
-- A hylomorphism: an unfold up the containers grows the tree of N's
-- containers (N at its root, a root of the graph at each leaf), and a
-- fold down it ('foldTree', the catamorphism) reads off each leaf's
-- path, root first.
pathsFromRoots :: Node -> Q [[Node]]
pathsFromRoots n0 = do
  (_, upward) <- unfoldLevels level () [(n0, [])]
  pure (concatMap (foldTree pathsDown) upward)
  where
    level () seeds = (,) () <$> traverse grow seeds
    grow (n, below) = do
      cs <- containers n
      pure (n, [ (c, n : below) | c <- cs, c /= n, c `notElem` below ])
    pathsDown n [] = [[n]]
    pathsDown n above = map (++ [n]) (concat above)

-- | Steps 1-10 for one headline's children.
settleChildren :: Mode -> InContext -> [Tree Headline] -> Q [Tree Headline]
settleChildren m ctx kids = case positionFor ctx of
  Nothing -> pure kids      -- unsayable: validation's business, not the refresh's
  Just p -> do
    parties <- partiesAt m ctx
    g <- goalOf p parties
    answered <- traverse (\k -> (,) k <$> idRule m (map itemNode g) (rootLabel k)) kids
    let rekinded = [ k { rootLabel = rekind (rootLabel k) a } | (k, a) <- answered ]
        merged = mergeSiblings rekinded
        warranted = warrants g merged
        kept = strays p warranted
    reinstated <- reinstate p g kept
    folders <- unaskedFolders ctx p parties (reorder p g reinstated)
    pure (emptyFolders folders)

-- | 1. The goal of the position, in the view's mode: in the diff view,
-- both versions merged ('straddle').
goalOf :: Position -> Parties -> Q [Item]
goalOf p parties
  | mode parties `notElem` modes p = pure []
  | mode parties == DiffView = straddle (goal p parties)
  | otherwise = goal p parties

-- | What the ID rule answers for a headline.
data Answer
  = AnOccurrence Node
  | ARestricted
  | AGhost Node
  | AnUnknown
  | ATombstone
  | NotAnId           -- ^ A folder, property member or change: no ID to judge.
  deriving (Eq, Show)

-- | 2. CE4, the ID rule: what a headline's ID makes it, first match
-- wins. GOAL is what its parent's goal names.
idRule :: Mode -> [Node] -> Headline -> Q Answer
idRule m goalNodes h = case standsFor (meta h) of
  Nothing -> pure NotAnId
  Just i -> do
    present <- resolve i
    shown <- maybe (pure False) (\n -> home n >>= shownNow) present
    atHead <- if m == DiffView then within Baseline (resolve i) else pure Nothing
    let named = maybe False (`elem` goalNodes) present
    pure $ case present of
      Just n | shown -> AnOccurrence n
      Just _ -> if named then ARestricted else ATombstone
      Nothing -> case atHead of
        Just old | m == DiffView -> AGhost old
        _ -> if named then AnUnknown else ATombstone

-- | 3. CE5, re-kind in place: the headline keeps its place, its vnid,
-- its folding and its children, and becomes what the ID rule said.
-- (The server's eleven cases, by old kind and new, differ in which
-- requests survive; this keeps the rule they share and names the
-- rest as the README's "omitted".)
rekind :: Headline -> Answer -> Headline
rekind h a = case a of
  NotAnId -> h
  AnOccurrence n -> h { meta = (meta h) { kind = Occurrence, standsFor = Just (gnid n) } }
  ARestricted -> asKind Restricted
  AGhost n -> h { meta = (meta h) { kind = Ghost, standsFor = Just (gnid n), editRequests = [] } }
  AnUnknown -> asKind Unknown
  ATombstone -> asKind Tombstone
  where asKind k = h { meta = (meta h) { kind = k, editRequests = [] } }

-- | 4. CE7: sibling subtrees that show the same note merge into the
-- first, the later ones' children appended to its children. A
-- builtin: which of two differing titles wins is the engine's
-- (the first's).
mergeSiblings :: [Tree Headline] -> [Tree Headline]
mergeSiblings = foldr add []
  where
    add t acc = case standsFor (meta (rootLabel t)) of
      Nothing -> t : acc
      Just g -> case break (sameNote g) acc of
        (before, same : after) ->
          t { subForest = subForest t ++ subForest same } : before ++ after
        _ -> t : acc
    sameNote g t = standsFor (meta (rootLabel t)) == Just g
                   && kind (meta (rootLabel t)) == Occurrence

-- | 5. CE8: a child is warranted by the graph if the goal names it,
-- otherwise not. (In the diff view a goal item can be warranted by
-- HEAD; 'straddle' marks those.)
warrants :: [Item] -> [Tree Headline] -> [Tree Headline]
warrants g = map mark
  where
    named h = isJust (standsFor (meta h))
              && standsFor (meta h) `elem` map (Just . gnid . itemNode) g
    mark t =
      let h = rootLabel t
          w | not (isGnidBearing h) = ByGraph
            | named h = ByGraph
            | otherwise = NoWarrant
      in t { rootLabel = h { meta = (meta h) { viewFacts = (viewFacts (meta h)) { warrant = w } } } }

-- | 6. What becomes of unwarranted children: the position's 'stray'.
strays :: Position -> [Tree Headline] -> [Tree Headline]
strays p = filter keep
  where
    keep t =
      let h = rootLabel t
          unwarranted = warrant (viewFacts (meta h)) == NoWarrant
      in not unwarranted || case stray p of
           Vanishes -> False
           Stays -> True
           ClaimingVanishes -> noClaim (meta h)
           VanishesWhenHidden -> True       -- judged against the graph: 'VanishesWhenHidden' needs a question, see README
           VanishesUnlessFollowerAsSuch -> True

-- | 7. Goal members the buffer lacks, drawn, when the position's
-- extent is 'All'. Each is drawn as the position's 'draws' says.
reinstate :: Position -> [Item] -> [Tree Headline] -> Q [Tree Headline]
reinstate p g kids
  | extent p /= All = pure kids
  | otherwise = do
      let present = mapMaybe (standsFor . meta . rootLabel) kids
          missing = [ i | i <- g, gnid (itemNode i) `notElem` present ]
      drawn <- traverse (drawItem p) missing
      pure (kids ++ drawn)

drawItem :: Position -> Item -> Q (Tree Headline)
drawItem p i = do
  h <- occurrenceHeadline False (itemNode i)
  let m = meta h
      m' = case draws p of
        WriteProtectedAskingToBeEditable -> m { viewRequests = [EditableView] }
        WriteProtectedClaimingNothing -> m { noClaim = True }
        ChainHolders -> m { noClaim = True }
      m'' = m' { noClaim = noClaim m' || not (claimable' i)
               , relRepoRequest = itemRelRepo i }
  pure (T.Node h { meta = m'' } [])

-- | 8. Children put in the goal's order, when the goal is ordered.
-- Children the goal does not name keep their places relative to each
-- other, after those it does.
reorder :: Position -> [Item] -> [Tree Headline] -> [Tree Headline]
reorder p g kids
  | not (ordered p) = kids
  | otherwise = sortOn rank kids
  where
    order = zip (map (gnid . itemNode) g) [0 :: Int ..]
    rank t = fromMaybe (length g) (standsFor (meta (rootLabel t)) >>= (`lookup` order))

-- | 9. The folders every folder position would draw here unasked, in
-- 'descriptorOrder', that the buffer does not hold yet.
unaskedFolders :: InContext -> Position -> Parties -> [Tree Headline] -> Q [Tree Headline]
unaskedFolders holder p parties kids
  | isFolderPosition p = pure kids
  | otherwise = do
      let held = [ a | T.Node h _ <- kids, Folder (FolderKind a) <- [kind (meta h)] ]
          -- The folder would stand here: its own position must be the
          -- one the grammar gives that place ('positionFor').
          standsHere f = fmap name (positionFor (folderAt (name f))) == Just (name f)
          candidates = [ f | f <- grammar, isFolderPosition f, name f `notElem` held
                           , mode parties `elem` modes f, standsHere f ]
      wanted <- filterM (wants parties) candidates
      let new = [ T.Node (folderHeadline (name f)) [] | f <- wanted ]
      pure (kids ++ sortOn folderRank new)
  where
    folderAt a = InContext (folderHeadline a) [] (here holder : ancestors holder)
                           (map rootLabel kids) (depth holder + 1)
    folderRank (T.Node h _) = case kind (meta h) of
      Folder (FolderKind a) -> fromMaybe 99 (lookup a (zip descriptorOrder [0 :: Int ..]))
      _ -> 99

wants :: Parties -> Position -> Q Bool
wants parties f = case appears f of
  Unasked _ test -> test parties
  UnaskedWhenNonEmpty -> not . null <$> goal f parties
  _ -> pure False

-- | 10. A folder whose position 'Goes' when empty, and that is empty,
-- goes. (Judged here from the folder's members as drawn.)
emptyFolders :: [Tree Headline] -> [Tree Headline]
emptyFolders = filter keep
  where keep (T.Node h kids) = not (null kids && goesWhenEmpty h)

-- | Whether H is a folder whose position says it goes when empty.
goesWhenEmpty :: Headline -> Bool
goesWhenEmpty h = case kind (meta h) of
  Folder (FolderKind a) -> any (\p -> whenEmpty p == Goes) [ p | p <- grammar, name p == a ]
  _ -> False

--------------------------------------------------------------------------
-- The engine's builtins: typed, with their promises. A proposal does
-- not implement them; the server does, today, and would go on doing so.

-- | PROMISE: in the diff view, the goal's items at HEAD and now, merged
-- in the order of their interleaved diff, each marked with whether it
-- was added, removed or kept, and an item only HEAD has warranted by
-- HEAD. (In a content view it is the identity.)
straddle :: Q [Item] -> Q [Item]
straddle now = now

-- | PROMISE: where a member's note has a mirror the user can edit and
-- the member itself cannot be, the mirror is drawn in its place,
-- marked '(inPlaceOf ORIGINAL)', so that the save reads it as the
-- original.
substituteMirrors :: Buffer -> Q Buffer
substituteMirrors = pure

-- | PROMISE: each view request a headline carries is done and dropped:
-- '(folder R)' draws the folders whose 'appears' is 'OnRequest R';
-- 'editableView' makes the occurrence editable (see
-- 'holdEditability'); the write-protecting requests do the opposite.
fulfilViewRequests :: Buffer -> Q Buffer
fulfilViewRequests = pure

--------------------------------------------------------------------------
-- Drawing one headline.

-- | An occurrence of N, as drawn: its title, its body when editable,
-- its home.
occurrenceHeadline :: Bool -> Node -> Q Headline
occurrenceHeadline editable n = do
  t <- title n
  b <- if editable then body n else pure Nothing
  r <- home n
  pure Headline
    { meta = (plainMeta Occurrence)
        { standsFor = Just (gnid n), nodeRepo = Just r, writeProtected = not editable }
    , headlineTitle = t
    , headlineBody = b }

-- | A folder headline of the kind named. Its title is its kind's; the
-- client's heralds say what it is.
folderHeadline :: String -> Headline
folderHeadline a = Headline (plainMeta (Folder (FolderKind a))) "" Nothing

-- | Who a position at this headline is about: the nearest occurrence
-- at or above it (N), and, under a flock folder, the member (M).
partiesAt :: Mode -> InContext -> Q Parties
partiesAt m ctx = do
  let chain = here ctx : ancestors ctx
      occurrences = [ h | h <- chain, kind (meta h) == Occurrence ]
      note = case occurrences of
        (_ : rest) | memberAsSuch' ctx -> rest
        os -> os
      n = maybe (Node "") (\h -> Node (fromMaybe "" (standsFor (meta h)))) (headMay note)
      theMember = if memberAsSuch' ctx then Node <$> (headMay occurrences >>= standsFor . meta) else Nothing
  pure Parties
    { noteN = n
    , memberM = theMember
    , mode = m
    , viewAncestors = mapMaybe (standsFor . meta) (ancestors ctx)
    , editableFlockMembers = [] }
  where
    headMay xs = case xs of
      (x : _) -> Just x
      [] -> Nothing
    memberAsSuch' c = any ((== Folder (FolderKind "flockFolder")) . kind . meta) (take 3 (ancestors c))
