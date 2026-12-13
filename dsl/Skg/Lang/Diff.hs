-- | The diff view, in skg's language: what changed since the last
-- commit, drawn where it sits, so the user can review it, mark it
-- processed, and commit it ('docs/diff-view.org').
--
-- It is a view like the content view, drawn across HEAD
-- ('Skg.Lang.Language.acrossHead'): each part draws what it reaches
-- now and what it reached at HEAD, each note tagged with how it
-- changed ('Skg.Lang.Draw.Tag'). Three things make it the diff view:
--
-- * Its roots ('roots'): from each changed note ('changed'), up its
--   one container while it has exactly one, to where its content
--   hangs from.
-- * What it extends ('extended', U): the changed notes, the roots, and
--   every note on the climbs between them. Each of those is editable
--   where first drawn, its whole content drawn; every other note is
--   write-protected, its content not drawn. So the buffer is the
--   minimal spanning forest of what changed.
-- * Its sentences ('diffView'): no folder is drawn by default; a
--   folder appears where its list changed. A note whose text changed
--   holds its old text. A deleted note is its ghost, holding its old
--   content.
-- * Its marks ('Leaf'): each change is a leaf the user can mark
--   processed, and a buffer of what is unprocessed draws only the roots
--   of notes with a leaf unmarked ('unprocessedRoots').
-- * Its four buffers ('Buffer'): all changes, merges, skgrepo moves,
--   and order-only changes, each over its own set of changed notes
--   ('changedIn'), drawn by its own view ('diffViewOf').
--
-- Restoring what a change removed is a request
-- ('Skg.Lang.Request.RestoreNode', 'RestoreMembership'), which the
-- save makes ('Skg.Lang.Save.meaning').
--
-- What this hides from whoever writes a view: how a ghost is drawn
-- (write-protected, with HEAD's title and body), and that the view
-- shows raw graph facts (it does not substitute mirrors).
--
-- Not yet said: the walk through mirrors that roots a follower of the
-- user's under the note it follows; deduplicating roots whose walks
-- meet; the owning-side buffers; the other changes besides reorders
-- and attribution (overPrivateText, an alias's skgrepo, a list naming
-- a member by another ID); and stage and commit.
module Skg.Lang.Diff
  ( -- * What changed
    changed
  , climb
  , contentOrigin
  , roots
  , extended
    -- * The four buffers
  , Buffer (..)
  , changedIn
  , rootsIn
  , extendedIn
    -- * Its folders
  , DiffFolder (..)
  , oldTextFolder
  , bodyDiffFolder
  , otherChangesFolder
  , homeMovedFolder
  , relRepoMovedFolder
  , acquiredFolder
  , acquiredByFolder
  , aliasesChanged
  , flagsChanged
  , containersChanged
  , mentionersChanged
  , followsChanged
  , hidersChanged
  , hiddenChanged
    -- * Its relations and tests
  , acquired
  , acquiredBy
  , changedAcross
  , textChanged
  , ghostly
  , lineDiff
  , reorders
  , membershipMove
    -- * The views
  , diffView
  , diffViewOf
    -- * Marks
  , Leaf (..)
  , leavesOf
  , unprocessedRoots
  ) where

import Data.List (nub, sort)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, maybeToList)
import Skg.Core.Graph (Gnode (..), Q)
import qualified Skg.Core.Graph as G
import Skg.Core.Query (concatMapM, filterM)
import Skg.Lang.Draw (interleave)
import Skg.Lang.Language

--
-- What changed
--

-- | The notes that changed since HEAD: those whose own files changed,
-- and each note one of them gained or lost as content, followee or
-- hidden note (whose containers, followers or hiders changed so).
changed :: Q [Gnode]
changed = do
  out <- G.changedSinceHead
  ins <- concatMapM gainedOrLost out
  pure (nub (out ++ ins))
  where
    gainedOrLost n = concat <$> traverse (\r -> symmetricDiff <$> r n <*> G.atHead (r n))
                                         [G.content, G.follows, G.hides]
    symmetricDiff a b = filter (`notElem` b) a ++ filter (`notElem` a) b

-- | The climb from N: N, then its container, in either graph, while
-- each has exactly one, ending at a note with none or several (or
-- where a cycle comes back).
climb :: Gnode -> Q [Gnode]
climb = go []
  where
    go seen n = do
      cs <- (\a b -> nub (a ++ b)) <$> G.containers n <*> G.atHead (G.containers n)
      case cs of
        [c] | c `notElem` seen -> go (n : seen) c
        _ -> pure (reverse (n : seen))

-- | Where N's content hangs from: where its climb ends.
contentOrigin :: Gnode -> Q Gnode
contentOrigin n = last <$> climb n

-- | The diff view's roots: the content origins of what changed, each
-- once, by ID.
roots :: Q [Gnode]
roots = rootsIn AllChanges

-- | U, the notes the diff view extends contentward: the changed notes,
-- and every note on their climbs, the roots included.
extended :: Q [Gnode]
extended = extendedIn AllChanges

--
-- The four buffers
--

-- | The diff view's buffers. One command opens each that is not empty,
-- in this order.
data Buffer
  = AllChanges      -- ^ every change
  | Merges          -- ^ each note acquired since HEAD, and its acquirer
  | SkgrepoChanges  -- ^ each note whose home moved, or that records a membership whose skgrepo moved
  | OrderOnly       -- ^ each note whose only change is the order of some list: a flat list
  deriving (Eq, Show)

-- | The changed notes a buffer draws: its C.
changedIn :: Buffer -> Q [Gnode]
changedIn b = case b of
  AllChanges -> changed
  Merges -> do
    cs <- changed
    pairs <- traverse (\n -> (\as -> if null as then [] else n : as) <$> acquiredOf n) cs
    pure (nub (concat pairs))
  SkgrepoChanges -> changed >>= filterM (fmap (any moved) . leavesOf)
  OrderOnly -> changed >>= filterM orderOnly
  where
    moved l = case l of
      HomeMove _ -> True
      RelRepoMove {} -> True
      _ -> False
    orderOnly n = do
      ls <- leavesOf n
      kinds <- otherChangeKinds n
      pure (ls == [OtherChanges n] && all (/= attributionChange) kinds)

-- | A buffer's roots: the content origins of its C, each once, by ID;
-- the order-only buffer's, its C itself, a flat list.
rootsIn :: Buffer -> Q [Gnode]
rootsIn OrderOnly = sort <$> changedIn OrderOnly
rootsIn b = changedIn b >>= fmap (sort . nub) . traverse contentOrigin

-- | A buffer's U: its C, and every note on their climbs; the
-- order-only buffer's, its C, whose members are drawn write-protected.
extendedIn :: Buffer -> Q [Gnode]
extendedIn OrderOnly = changedIn OrderOnly
extendedIn b = changedIn b >>= fmap (nub . concat) . traverse climb

--
-- Its folders
--

-- | The diff view's folders.
data DiffFolder
  = OldText | Acquired | AcquiredBy | AliasesChanged | FlagsChanged
  | ContainersChanged | MentionersChanged | FollowsChanged
  | HidersChanged | HiddenChanged
  | BodyDiff | OtherChanges' | HomeMoved | RelRepoMoved
  deriving (Eq, Show)

instance IsFolder DiffFolder where
  folderTitle :: DiffFolder -> String
  folderTitle f = case f of
    OldText -> "old title and body"
    Acquired -> "it acquired"
    AcquiredBy -> "it was acquired by"
    AliasesChanged -> "its aliases changed"
    FlagsChanged -> "its flags changed"
    ContainersChanged -> "its other containers changed (other files)"
    MentionersChanged -> "its mentioners changed (other files)"
    FollowsChanged -> "its follows changed"
    HidersChanged -> "its hiders changed (other files)"
    HiddenChanged -> "the nodes it hides changed (this file)"
    BodyDiff -> "body diff"
    OtherChanges' -> "its other changes"
    HomeMoved -> "its home moved"
    RelRepoMoved -> "its membership moved"

-- | The note's title and body at HEAD.
oldTextFolder :: Part
oldTextFolder = folder OldText

-- | Under the old text, where the body changed: the line diff of HEAD's
-- body against now's.
bodyDiffFolder :: Part
bodyDiffFolder = folder BodyDiff

-- | What else its file changed: each list both graphs give it in
-- another order, with the old order against the new; and its
-- attribution.
otherChangesFolder :: Part
otherChangesFolder = folder OtherChanges'

-- | Its home skgrepo, "-OLD +NEW".
homeMovedFolder :: Part
homeMovedFolder = folder HomeMoved

-- | Under a member: the skgrepo its parent recorded the membership in,
-- at HEAD and now.
relRepoMovedFolder :: Part
relRepoMovedFolder = folder RelRepoMoved

-- | The notes it acquired in a merge since HEAD: their ghosts.
acquiredFolder :: Part
acquiredFolder = folderOf Acquired acquired

-- | Under a ghost: the note that acquired it.
acquiredByFolder :: Part
acquiredByFolder = folderOf AcquiredBy acquiredBy

-- | Its aliases, and its flags, now and at HEAD: "+ " before one only
-- now has, "- " before one only HEAD had.
aliasesChanged, flagsChanged :: Part
aliasesChanged = folder AliasesChanged
flagsChanged = folder FlagsChanged

-- | The partner folders, drawn where their lists changed. The
-- containers folder leaves out the note's parent in the view, whose
-- headline already shows that containment's change. (From the folder,
-- the note's parent is ancestor 2.)
containersChanged, mentionersChanged, followsChanged, hidersChanged, hiddenChanged :: Part
containersChanged = folderOf ContainersChanged (containers `minus` fromAncestor 2 itself)
mentionersChanged = folderOf MentionersChanged mentioners
followsChanged    = folderOf FollowsChanged (followees <> followers)
hidersChanged     = folderOf HidersChanged hiders
hiddenChanged     = folderOf HiddenChanged hidden

--
-- Its relations and tests
--

-- | The notes whose IDs the note acquired since HEAD.
acquired :: Relation
acquired = relation acquiredOf

-- | The notes whose IDs G acquired since HEAD.
acquiredOf :: Gnode -> Q [Gnode]
acquiredOf g = do
  (now, was) <- (,) <$> G.extraIds g <*> G.atHead (G.extraIds g)
  pure [ Gnode i | i <- now, i `notElem` was ]

-- | The note that acquired this one, if one did.
acquiredBy :: Relation
acquiredBy = relation $ \g -> do
  r <- G.resolve (G.gnid g)
  pure [ a | Just a <- [r], a /= g ]

-- | Whether what R reaches from V differs now from at HEAD.
changedAcross :: Relation -> SitedVnode -> Q Bool
changedAcross r v = (\a b -> sort a /= sort b) <$> relate r v <*> G.atHead (relate r v)

-- | Whether the note at V is in both graphs, its title or body
-- different.
textChanged :: SitedVnode -> Q Bool
textChanged v = case nearestAncestorGnode v of
  Nothing -> pure False
  Just g -> do
    both <- (&&) <$> namesIt g <*> G.atHead (namesIt g)
    if both then (/=) <$> text g <*> G.atHead (text g) else pure False
  where text g = (,) <$> G.title g <*> G.body g

-- | Whether the note at V is a ghost: HEAD has it, the graph now does
-- not (or has it only as another's acquired ID).
ghostly :: SitedVnode -> Q Bool
ghostly v = case nearestAncestorGnode v of
  Nothing -> pure False
  Just g -> (&&) <$> (not <$> namesIt g) <*> G.atHead (namesIt g)

-- | Whether the note at V is in both graphs, and TEST holds of V.
inBoth :: (SitedVnode -> Q Bool) -> SitedVnode -> Q Bool
inBoth test v = case nearestAncestorGnode v of
  Nothing -> pure False
  Just g -> do
    both <- (&&) <$> namesIt g <*> G.atHead (namesIt g)
    if both then test v else pure False

-- | Whether G's ID names G (not another note that acquired it).
namesIt :: Gnode -> Q Bool
namesIt g = (== Just g) <$> G.resolve (G.gnid g)

-- | The line diff of A against B: each line "- " (only A), "+ " (only
-- B) or "  " (both), along a longest common subsequence.
lineDiff :: [String] -> [String] -> [String]
lineDiff a b = go 0 0
  where
    (m, n) = (length a, length b)
    as = Map.fromList (zip [0 ..] a)
    bs = Map.fromList (zip [0 ..] b)
    -- The length of a longest common subsequence of the suffixes of A
    -- and B from I and J: each computed once, lazily.
    lcs = Map.fromList [ ((i, j), cell i j) | i <- [0 .. m], j <- [0 .. n] ]
    cell i j
      | i == m || j == n = 0 :: Int
      | as Map.! i == bs Map.! j = 1 + lcs Map.! (i + 1, j + 1)
      | otherwise = max (lcs Map.! (i + 1, j)) (lcs Map.! (i, j + 1))
    go i j
      | i == m = map ("+ " ++) (drop j b)
      | j == n = map ("- " ++) (drop i a)
      | as Map.! i == bs Map.! j = ("  " ++ as Map.! i) : go (i + 1) (j + 1)
      | lcs Map.! (i + 1, j) >= lcs Map.! (i, j + 1) = ("- " ++ as Map.! i) : go (i + 1) j
      | otherwise = ("+ " ++ bs Map.! j) : go i (j + 1)

-- | Each list of G whose members common to both graphs stand in
-- another order now: its name, and the line diff of the old order
-- against the new, a note by its title.
reorders :: Gnode -> Q [(String, [String])]
reorders g = catMaybes <$> sequenceA
  [ ofNotes "content" (G.related G.Contains G.Out)
  , ofNotes "follows" (G.related G.Follows G.Out)
  , ofNotes "hidden" (G.related G.Hides G.Out)
  , ofText "aliases" G.aliases
  , ofText "IDs" G.extraIds
  , ofText "flags" G.flags ]
  where
    ofText name f = orderChange g name pure f
    ofNotes name f = orderChange g name (traverse G.title) f

-- | Whether the members of G's list F common to both graphs stand in
-- another order now; if so, the list's NAME and the line diff of the
-- old order against the new, each member as SHOWN.
orderChange :: Eq a => Gnode -> String -> ([a] -> Q [String]) -> (Gnode -> Q [a])
            -> Q (Maybe (String, [String]))
orderChange g name shown f = do
  (now, was) <- (,) <$> f g <*> G.atHead (f g)
  let now' = filter (`elem` was) now
      was' = filter (`elem` now) was
  if now' == was' then pure Nothing else do
    (n', w') <- (,) <$> shown now' <*> G.atHead (shown was')
    pure (Just (name, lineDiff w' n'))

-- | What else G's file changed, besides what a leaf of its own records:
-- the lists it reordered, and its attribution.
otherChangeKinds :: Gnode -> Q [String]
otherChangeKinds g = do
  rs <- reorders g
  att <- differsAtHead G.attribution g
  pure (map fst rs ++ [ attributionChange | att ])

-- | The other change that is no reorder.
attributionChange :: String
attributionChange = "attribution"

-- | Where the note at V stands as content under a note: the skgrepo
-- its parent recorded that membership in at HEAD and now, if both
-- graphs record it and the skgrepo moved.
membershipMove :: SitedVnode -> Q (Maybe (G.Skgrepo, G.Skgrepo))
membershipMove v = case (gnodeOf (vnode v), ancestor 1 v >>= gnodeOf . vnode) of
  (Just n, Just p) -> do
    let recordedIn = fmap (\ms -> [ G.relRepo m | m <- ms, G.relation m == G.Contains
                                                 , G.member m == G.gnid n ]) . G.memberships
    (now, was) <- (,) <$> recordedIn p <*> G.atHead (recordedIn p)
    pure $ case (now, was) of
      ([a], [b]) | a /= b -> Just (b, a)
      _ -> Nothing
  _ -> pure Nothing

-- | Whether the note's list F differs now from at HEAD.
valuesChanged :: (Gnode -> Q [String]) -> SitedVnode -> Q Bool
valuesChanged f v = case nearestAncestorGnode v of
  Nothing -> pure False
  Just g -> (/=) <$> f g <*> G.atHead (f g)

-- | The note's list F now and at HEAD, interleaved, each that only one
-- has marked "+ " (now) or "- " (HEAD).
acrossHeadValues :: (Gnode -> Q [String]) -> Gnode -> Q [String]
acrossHeadValues f g = do
  (now, was) <- (,) <$> f g <*> G.atHead (f g)
  pure [ mark x now was | x <- interleave now was ]
  where
    mark x now was
      | x `notElem` was = "+ " ++ x
      | x `notElem` now = "- " ++ x
      | otherwise = x

--
-- The view
--

-- | The diff view: every folder drawn where its list changed, and none
-- otherwise; content edited in place, a ghost's old content under it;
-- only the notes of U editable, so only theirs drawn.
diffView :: View
diffView = diffViewOf AllChanges

-- | The view of one buffer: the same sentences, editing its U.
diffViewOf :: Buffer -> View
diffViewOf b = acrossHead $ (view
  [ note ==>
      [ oldTextFolder `whenever` textChanged
      , otherChangesFolder `whenever` inBoth (\v -> maybe (pure False) (fmap (not . null) . otherChangeKinds)
                                                       (nearestAncestorGnode v))
      , homeMovedFolder `whenever` inBoth (valuesChanged (fmap (pure . G.skgrepoName) . G.home))
      , relRepoMovedFolder `whenever` (fmap (/= Nothing) . membershipMove)
      , acquiredFolder `whenever` has acquired
      , acquiredByFolder `whenever` has acquiredBy
      , aliasesChanged `whenever` valuesChanged G.aliases
      , flagsChanged `whenever` valuesChanged G.flags
        -- From the note, its parent is ancestor 1.
      , containersChanged `whenever` changedAcross (containers `minus` fromAncestor 1 itself)
      , mentionersChanged `whenever` changedAcross mentioners
      , followsChanged `whenever` changedAcross (followees <> followers)
      , hidersChanged `whenever` changedAcross hiders
      , hiddenChanged `whenever` changedAcross hidden
      , editably content
      , content `whenever` ghostly ]

  , oldTextFolder ==>
      [ values (\g -> G.atHead ((\t bd -> t : maybeToList bd) <$> G.title g <*> G.body g))
      , bodyDiffFolder `whenever` valuesChanged (fmap maybeToList . G.body) ]
  , bodyDiffFolder ==>
      [ values (\g -> lineDiff <$> G.atHead (bodyLines g) <*> bodyLines g) ]
  , otherChangesFolder ==>
      [ values (\g -> do
          rs <- reorders g
          att <- differsAtHead G.attribution g
          pure (concat [ ("its " ++ name ++ " was reordered:") : d | (name, d) <- rs ]
                ++ [ "its attribution changed" | att ])) ]
  , homeMovedFolder ==>
      [ values (\g -> (\now was -> ["-" ++ G.skgrepoName was ++ " +" ++ G.skgrepoName now])
                        <$> G.home g <*> G.atHead (G.home g)) ]
  , relRepoMovedFolder ==>
      [ valuesAt (\folderAt -> maybe (pure []) (fmap moveText . membershipMove) (ancestor 1 folderAt)) ]
  , aliasesChanged ==> [ values (acrossHeadValues G.aliases) ]
  , flagsChanged   ==> [ values (acrossHeadValues G.flags) ]

    -- Bare: an acquirer and its acquiree hold each other.
  , memberOf [ acquiredFolder, acquiredByFolder ] ==> []

  , memberOf [ containersChanged, mentionersChanged, followsChanged
             , hidersChanged, hiddenChanged ] ==>
      [ chainOf containers ] ]

  `editing` oneOccurrenceEachOf (extendedIn b))
  where
    bodyLines g = maybe [] lines <$> G.body g
    moveText = maybe [] (\(was, now) -> [ "from " ++ G.skgrepoName was ++ " to " ++ G.skgrepoName now ])

--
-- Marks
--

-- | One change, as the user marks it processed: what a note's file
-- records changed since HEAD, each separately.
data Leaf
  = Existence Gnode                  -- ^ it is new, or deleted
  | Text Gnode                       -- ^ its title or body
  | Member Gnode G.Relation Gnode    -- ^ it gained or lost this member of this list
  | AliasList Gnode
  | FlagList Gnode
  | IdList Gnode                     -- ^ its extra IDs (a merge)
  | HomeMove Gnode
  | RelRepoMove Gnode Gnode          -- ^ the skgrepo it records this member's membership in
  | OtherChanges Gnode               -- ^ its reorders and attribution, together
  deriving (Eq, Show)

-- | The leaves N's own file records.
leavesOf :: Gnode -> Q [Leaf]
leavesOf n = do
  (now, was) <- (,) <$> namesIt n <*> G.atHead (namesIt n)
  if now /= was then pure [Existence n] else do
    let gainedOrLost r = (\a b -> [ Member n r m | m <- a ++ b, (m `elem` a) /= (m `elem` b) ])
                      <$> G.related r G.Out n <*> G.atHead (G.related r G.Out n)
    texts <- (||) <$> differsAtHead G.title n <*> differsAtHead G.body n
    lists <- (,,,) <$> differsAtHead (fmap sort . G.aliases) n <*> differsAtHead (fmap sort . G.flags) n
                   <*> differsAtHead (fmap sort . G.extraIds) n <*> differsAtHead G.home n
    ms <- concatMapM gainedOrLost [G.Contains, G.Follows, G.Hides]
    (msNow, msWas) <- (,) <$> G.memberships n <*> G.atHead (G.memberships n)
    other <- otherChangeKinds n
    let (al, fl, idl, ho) = lists
        moves = nub [ RelRepoMove n (Gnode (G.member a))
                    | a <- msNow, b <- msWas, G.relation a == G.relation b, G.member a == G.member b
                    , G.relRepo a /= G.relRepo b ]
    pure ([ Text n | texts ] ++ ms ++ [ AliasList n | al ] ++ [ FlagList n | fl ] ++ [ IdList n | idl ]
          ++ [ HomeMove n | ho ] ++ moves ++ [ OtherChanges n | not (null other) ])

-- | Whether F of N differs now from at HEAD.
differsAtHead :: Eq a => (Gnode -> Q a) -> Gnode -> Q Bool
differsAtHead f n = (/=) <$> f n <*> G.atHead (f n)

-- | The roots of a buffer of what is unprocessed, given the leaves
-- MARKED processed: the content origins of the changed notes with a
-- leaf not marked.
unprocessedRoots :: [Leaf] -> Q [Gnode]
unprocessedRoots marked = do
  open <- changed >>= filterM (\n -> any (`notElem` marked) <$> leavesOf n)
  sort . nub <$> traverse contentOrigin open
