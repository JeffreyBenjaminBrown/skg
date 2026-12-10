-- | PROPOSAL, not wired to the server.
--
-- VIEW CONSTRUCTION: drawing a buffer from the graph, and redrawing
-- ("refreshing") a buffer the user has, against the graph.
--
-- Both are driven by the grammar ('Skg.Domain.Grammar'): what stands
-- under a headline is its position's 'goal'; how each member is drawn
-- is its 'draws'; which folders appear is each folder position's
-- 'appears'. This module adds only the walk, and the engine's few
-- policies that are not about any one position.
--
-- A FRESH DRAW is an unfold ('Skg.Core.Buffer.unfoldM', an
-- anamorphism). Jeff's sketch was
--
-- > contentView root = OrgNode { headline = herald(n) ++ title(n),
-- >                              body = body(n),
-- >                              children = containerwardView(n)
-- >                                         :: map contentView (content root) }
--
-- and 'drawFresh' below is that, with the budget of editable
-- occurrences that stops it, and with the folders a position draws
-- unasked. (The herald is not part of the text: the client draws it
-- over the metadata, 'Skg.Domain.Heralds'.)
--
-- A REFRESH is a rewrite of the forest the user has, level by level
-- ('refresh'). For each headline, in this order (catalog C, CE3):
--
--  1. 'goalOf': the goal of its position, computed once.
--  2. 'idRule': each child's kind, from the graph and the goal (CE4).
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
-- engine's: they are the same for every position.
--
-- WHAT THIS LEAVES OUT (see the README for the whole list): the walk's
-- state (the budget of editable occurrences, which occurrence holds a
-- note's editability), mirror substitution, the diff view's merge of
-- two versions ('straddle'), and the view requests a refresh fulfils.
-- Each is a builtin, typed, with its promise in its comment.
module Skg.Domain.View
  ( -- * Drawing and redrawing
    drawFresh
  , drawSearch
  , refresh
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
  , holdEditability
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
import Data.Tree (Tree, rootLabel, subForest)
import qualified Data.Tree as T
import Skg.Core.Buffer
import Skg.Core.Graph
import Skg.Core.Query (Graph (..), within)
import Skg.Domain.Grammar

-- | A content view of ROOT, drawn fresh: ROOT editable, then its
-- content, each member drawn write-protected and asking to be made
-- editable, until BUDGET editable occurrences have been drawn (the
-- server's "node budget"); below that, nothing more is drawn.
--
-- An unfold: the seed is a note, how many editable occurrences may
-- still be drawn, and whether this one is one of them.
--
-- The unfold draws content only; one 'refresh' of it then adds what
-- the grammar draws unasked (the flock folder of a note with follow
-- partners, and so on), so that a fresh draw is a fixpoint of
-- 'refresh' by construction, and the folders' rules live in one place.
drawFresh :: Int -> Node -> Q Buffer
drawFresh budget root = do
  content' <- (: []) <$> unfoldM grow (root, budget, True)
  numberViewnodes <$> refresh ContentView content'
  where
    grow (n, left, editable) = do
      h <- occurrenceHeadline editable n
      kids <- if editable then content n else pure []
      let left' = left - 1
          seeds = [ (k, left' `div` max 1 (length kids), left' > 0) | k <- kids ]
      pure (h, seeds)

-- | A search's buffer: each hit write-protected at the root, with
-- nothing under it. (C3: its content is drawn on request.)
drawSearch :: [Node] -> Q Buffer
drawSearch hits = numberViewnodes <$> traverse (\n -> (`T.Node` []) <$> occurrenceHeadline False n) hits

-- | Redraw BUFFER against the graph, keeping where the user put things.
-- Level order: each headline's children are settled before any
-- grandchild is visited, so that what a visit adds is visited later.
-- All the headlines of one level are visited together, so their
-- questions batch.
refresh :: Mode -> Buffer -> Q Buffer
refresh m roots = do
  let rootContext = withContext roots
  traverse (visit m) (zip roots rootContext)
  where
    visit md (T.Node h kids, T.Node ctx _) = do
      kids' <- settleChildren md ctx kids
      let kidContexts' = withContext' h ctx kids'
      T.Node h <$> traverse (visit md) (zip kids' kidContexts')
    withContext' h ctx kids' =
      [ T.Node (InContext (rootLabel k) (map rootLabel (subForest k)) (h : ancestors ctx)
                        [rootLabel s | s <- kids', rootLabel s /= rootLabel k]
                        (depth ctx + 1)) []
      | k <- kids' ]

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
  where
    keep (T.Node h kids) = case kind (meta h) of
      Folder (FolderKind a) -> not (null kids) || all (\p -> whenEmpty p /= Goes)
                                                        [p | p <- grammar, name p == a]
      _ -> True

--------------------------------------------------------------------------
-- The engine's builtins: typed, with their promises. A proposal does
-- not implement them; the server does, today, and would go on doing so.

-- | PROMISE: in the diff view, the goal's items at HEAD and now, merged
-- in the order of their interleaved diff, each marked with whether it
-- was added, removed or kept, and an item only HEAD has warranted by
-- HEAD. (In a content view it is the identity.)
straddle :: Q [Item] -> Q [Item]
straddle now = now

-- | PROMISE: of the editable occurrences that show one note, exactly
-- one stays editable: the one asking for it ('editableView'), else the
-- first in level order. The others become write-protected repeats.
holdEditability :: Buffer -> Buffer
holdEditability = id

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
