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
--   one container while it has exactly one ('climb'); where that ends
--   at someone else's note or a follower of the user's, on through
--   mirrors to a root of the user's own ('walkThroughMirrors'); then
--   each root drawn under another dropped ('deduplicated'). These are
--   ordinary functions, not words of the language: to root otherwise,
--   write others.
-- * What it extends ('extended', U): the changed notes, the roots, and
--   every note on the way between them, the walks' included. Each of those is editable
--   where first drawn, its whole content drawn; every other note is
--   write-protected, its content not drawn. So the buffer is the
--   minimal spanning forest of what changed.
-- * Its sentences ('diffView'): no folder is drawn by default; a
--   folder appears where its list changed. A note whose text changed
--   holds its old text. A deleted note is its ghost, holding its old
--   content.
-- * Its marks ('Leaf'): each change is a leaf the user can mark
--   processed.
-- * Its buffers ('Buffer'): all changes, all changes from the side
--   whose file records them, merges, skgrepo moves, and order-only
--   changes, each over its own set of changed notes ('changedIn'),
--   drawn by its own view ('diffViewOf'); and each one's twin over
--   only what is unprocessed: the notes that record a change not
--   marked, or are the member of one ('Unprocessed').
--
-- Restoring what a change removed is a request
-- ('Skg.Lang.Request.RestoreNode', 'RestoreMembership'), which the
-- save makes ('Skg.Lang.Save.meaning').
--
-- What this hides from whoever writes a view: how a ghost is drawn
-- (write-protected, with HEAD's title and body), and that the view
-- shows raw graph facts (it does not substitute mirrors).
--
-- Not yet said: stage and commit.
module Skg.Lang.Diff
  ( -- * What changed
    changed
  , climb
  , contentOrigin
  , roots
  , extended
    -- * Roots: the minimal spanning forest
  , Forest (..)
  , forestOf
  , rooted
  , settled
  , walkThroughMirrors
  , deduplicated
  , rootsKeeping
  , followStepsIn
    -- * The buffers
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
  , otherChanges
  , otherChangeKinds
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
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, maybeToList)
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
    gainedOrLost n = concat <$> traverse (\r -> symmetricDiff <$> resolvedOut r n <*> G.atHead (resolvedOut r n))
                                         [G.Contains, G.Follows, G.Hides]
    symmetricDiff a b = filter (`notElem` b) a ++ filter (`notElem` a) b

-- | The members N's list R names, each as the note its ID names (a
-- merge may name one by another of its IDs), or as itself if none.
resolvedOut :: G.Relation -> Gnode -> Q [Gnode]
resolvedOut r n = G.related r G.Out n >>= traverse (\m -> fromMaybe m <$> G.resolve (G.gnid m))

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
-- The buffers
--

-- | The diff view's buffers. One command opens each that is not empty,
-- in this order.
data Buffer
  = AllChanges      -- ^ every change
  | OwningSide      -- ^ every change, from the side whose file records it: a note that changed only as a member roots nothing
  | Merges          -- ^ each note acquired since HEAD, and its acquirer
  | SkgrepoChanges  -- ^ each note whose home moved, or that records a membership whose skgrepo moved
  | OrderOnly       -- ^ each note whose only change is the order of some list: a flat list
  | Unprocessed [Leaf] Buffer
    -- ^ The buffer of what is unprocessed, twin of the buffer it names,
    -- given the leaves marked processed: over only the part of its
    -- twin's changed notes with a change not marked ('changedIn').
  deriving (Eq, Show)

-- | The buffer an unprocessed buffer is the twin of; any other, itself.
twin :: Buffer -> Buffer
twin (Unprocessed _ b) = twin b
twin b = b

-- | The changed notes a buffer draws: its C.
changedIn :: Buffer -> Q [Gnode]
changedIn b = case b of
  AllChanges -> changed
  OwningSide -> G.changedSinceHead
  Merges -> do
    cs <- changed
    pairs <- traverse (\n -> (\as -> if null as then [] else n : as) <$> acquiredOf n) cs
    pure (nub (concat pairs))
  SkgrepoChanges -> changed >>= filterM (fmap (any moved) . leavesOf)
  OrderOnly -> changed >>= filterM orderOnly
  Unprocessed marked b' -> do
    cs <- changedIn b'
    recorded <- G.changedSinceHead >>= concatMapM leavesOf
    let unmarked = filter (`notElem` marked) recorded
        -- It records a change not marked, or, but on the owning side,
        -- it is the member of one gained or lost.
        open n = any (`elem` unmarked) <$> leavesOf n >>= \own ->
          pure (own || (twin b' /= OwningSide && or [ m == n | Member _ _ m <- unmarked ]))
    case twin b' of
      Merges -> do
        -- Each merge whose acquirer or acquiree is open, both kept.
        pairs <- traverse (\n -> (n :) <$> acquiredOf n) cs
        keep <- filterM (fmap or . traverse open) [ p | p@(_ : _ : _) <- pairs ]
        pure (filter (`elem` concat keep) cs)
      SkgrepoChanges -> filterM (\n -> any (\l -> moved l && l `elem` unmarked) <$> leavesOf n) cs
      _ -> filterM open cs
  where
    moved l = case l of
      HomeMove _ -> True
      RelRepoMove {} -> True
      _ -> False
    orderOnly n = do
      ls <- leavesOf n
      kinds <- otherChangeKinds n
      rs <- reorders n
      pure (ls == [OtherChanges n] && kinds == map fst rs)

-- | A buffer's roots (D); the order-only buffer's, its C itself, a flat
-- list.
rootsIn :: Buffer -> Q [Gnode]
rootsIn = rootsKeeping []

-- | A buffer's roots, as 'rootsIn', keeping STANDING, the roots a
-- buffer already drawn has, wherever they are still roots: so a redrawn
-- buffer never trades one root of a cycle for another.
rootsKeeping :: [Gnode] -> Buffer -> Q [Gnode]
rootsKeeping standing b
  | twin b == OrderOnly = sort <$> changedIn b
  | otherwise = forestOf b >>= deduplicated standing

-- | A buffer's U; the order-only buffer's, its C, whose members are
-- drawn write-protected.
extendedIn :: Buffer -> Q [Gnode]
extendedIn b
  | twin b == OrderOnly = changedIn b
  | otherwise = extendedNotes <$> forestOf b

-- | The follow steps a buffer's walks through mirrors took: each note,
-- and the one it stepped to.
followStepsIn :: Buffer -> Q [(Gnode, Gnode)]
followStepsIn b
  | twin b == OrderOnly = pure []
  | otherwise = followSteps <$> forestOf b

--
-- Roots: the minimal spanning forest
--

-- | What a buffer draws from: its roots before deduplication (R), the
-- notes it extends contentward (U), and the follow steps its walks
-- through mirrors took.
data Forest = Forest
  { rootsFound    :: [Gnode]
  , extendedNotes :: [Gnode]
  , followSteps   :: [(Gnode, Gnode)]
  }

-- | The forest of a buffer's changes: each changed note rooted
-- ('rooted'), and U, every changed note and every note on the way to
-- its root.
forestOf :: Buffer -> Q Forest
forestOf b = do
  cs <- changedIn b
  rs <- traverse rooted cs
  pure Forest { rootsFound = sort (nub [ r | (r, _, _) <- rs ])
              , extendedNotes = nub (cs ++ concat [ r : via | (r, via, _) <- rs ])
              , followSteps = nub (concat [ steps | (_, _, steps) <- rs ]) }

-- | A changed note's root, the notes on the way to it, and the follow
-- steps taken on the way. It climbs ('climb'). Where the climb ends at
-- a settled note of the user's ('settled'), that is the root. Where it
-- does not (it ends at someone else's note, or at a follower of the
-- user's with no container), the root is where the walk through
-- mirrors from the climb's notes ends ('walkThroughMirrors'), else
-- where the climb ended.
rooted :: Gnode -> Q (Gnode, [Gnode], [(Gnode, Gnode)])
rooted n = do
  path <- climb n
  let origin = last path
  ok <- settled origin
  if ok then pure (origin, path, []) else do
    passed <- follower origin
    found <- walkThroughMirrors [ origin | passed ] path
    pure $ case found of
      Just (r, via, steps) -> (r, path ++ via, steps)
      Nothing -> (origin, path, [])

-- | Whether a climb may rest at N: the user's own note, contained, or
-- following nothing.
settled :: Gnode -> Q Bool
settled n = do
  isMine <- G.isMine n
  if not isMine then pure False else do
    cs <- containersEither n
    fs <- G.follows n
    pure (not (null cs) || null fs)

-- | Whether N is a follower of the user's with no container: the
-- user's own note, uncontained, that follows something.
follower :: Gnode -> Q Bool
follower n = do
  isMine <- G.isMine n
  if not isMine then pure False else do
    cs <- containersEither n
    fs <- G.follows n
    pure (null cs && not (null fs))

-- | Whether N is a root of the user's own: the user's note, with no
-- container, following nothing.
ownRoot :: Gnode -> Q Bool
ownRoot n = (&&) <$> G.isMine n <*> (not <$> follower n) >>= \ok ->
  if ok then null <$> containersEither n else pure False

-- | N's containers in either graph.
containersEither :: Gnode -> Q [Gnode]
containersEither n = (\a b' -> nub (a ++ b')) <$> G.containers n <*> G.atHead (G.containers n)

-- | The walk through mirrors, from the notes STARTS, having passed the
-- followers PASSED. It goes out in rounds. A round first climbs every
-- container of what it holds, to the top; then, if no root of the
-- user's own is among them ('ownRoot'), takes one follow step from
-- each, to the notes that follow it and those it follows (as the graph
-- now has them). It visits each note once. Its root is the root of the
-- user's own the fewest follow steps away, then the least ID; with the
-- notes on the way to it, and the follow steps taken.
--
-- Where it reaches none, it goes on from the nearest follower of the
-- user's with no container that it has not passed ('follower'), as
-- that one's own walk would; where that comes back to a follower it
-- passed, the followers since then are a ring, and the least of them
-- is the root. Where it reaches no such follower either, the last
-- follower passed is the root, if it passed one; else there is none.
--
-- It is an ordinary function, not part of the language: to walk
-- otherwise, write another.
walkThroughMirrors :: [Gnode] -> [Gnode] -> Q (Maybe (Gnode, [Gnode], [(Gnode, Gnode)]))
walkThroughMirrors passed starts = go (Map.fromList [ (n, Nothing) | n <- starts ]) starts
  where
    -- CAME maps each note visited to the note it came from, and
    -- whether by a follow step; FRONTIER is this round's new notes.
    go came frontier = do
      (came', reached) <- climbAll came frontier
      ends <- filterM ownRoot reached
      case sort ends of
        r : _ -> pure (Just (wayTo came' r))
        [] -> do
          next <- concat <$> traverse (\n -> map ((,) n) <$> partnersOf n) reached
          let new = nub [ (m, n) | (n, m) <- next, not (Map.member m came') ]
              came'' = foldr (\(m, n) -> Map.insert m (Just (n, True))) came' new
          if null new then fallback came' else go came'' (map fst new)
    -- Climb every container of FRONTIER, to the top.
    climbAll came [] = pure (came, [])
    climbAll came frontier = do
      ups <- concat <$> traverse (\n -> map ((,) n) <$> containersEither n) frontier
      let new = nub [ (c, n) | (n, c) <- ups, not (Map.member c came) ]
          came' = foldr (\(c, n) -> Map.insert c (Just (n, False))) came new
      (came'', more) <- climbAll came' (map fst new)
      pure (came'', frontier ++ more)
    partnersOf n = (\a b' -> nub (a ++ b')) <$> G.followers n <*> G.follows n
    -- The way to R: the notes from the starts to it, and the follow
    -- steps among them.
    wayTo came r = (r, reverse notes, [ (a, z) | (a, z, True) <- links ])
      where
        (notes, links) = back r
        back n = case Map.lookup n came of
          Just (Just (prev, step)) -> let (ns, ls) = back prev in (n : ns, (prev, n, step) : ls)
          _ -> ([n], [])
    fallback came = do
      fs <- filterM follower [ n | n <- Map.keys came, n `notElem` starts ]
      case fs of
        f : _
          | f `elem` passed ->
              let ring = dropWhile (/= f) passed
              in pure (Just (minimum ring, [], []))
          | otherwise -> do
              let (_, via, steps) = wayTo came f
              further <- walkThroughMirrors (passed ++ [f]) [f]
              pure $ Just $ case further of
                Just (r, via', steps') -> (r, via ++ via', steps ++ steps')
                Nothing -> (f, via, steps)
        [] -> pure (case reverse passed of
                      p : _ -> Just (p, [], [])
                      [] -> Nothing)

-- | D, the roots R deduplicated: taken in ID order, a root is dropped
-- when, going up from it within U (every container, in either graph,
-- and the follow steps the walks took), it reaches another root not
-- yet dropped. So of two roots on a shared cycle exactly one is kept.
-- The roots in STANDING are never dropped.
deduplicated :: [Gnode] -> Forest -> Q [Gnode]
deduplicated standing f = go [] (rootsFound f)
  where
    u = extendedNotes f
    go dropped [] = pure [ r | r <- rootsFound f, r `notElem` dropped ]
    go dropped (r : rest)
      | r `elem` standing = go dropped rest
      | otherwise = do
          above <- reachUp [r] [r]
          let others = [ o | o <- rootsFound f, o /= r, o `notElem` dropped, o `elem` above ]
          go (if null others then dropped else r : dropped) rest
    reachUp seen [] = pure seen
    reachUp seen frontier = do
      cs <- concat <$> traverse containersEither frontier
      let steps = [ z | (a, z) <- followSteps f, a `elem` frontier ] ++ [ a | (a, z) <- followSteps f, z `elem` frontier ]
          new = nub [ n | n <- cs ++ steps, n `elem` u, n `notElem` seen ]
      reachUp (seen ++ new) new

--
-- Its folders
--

-- | The diff view's folders.
data DiffFolder
  = OldText | Acquired | AcquiredBy | AliasesChanged | FlagsChanged
  | ContainersChanged | MentionersChanged | FollowsChanged
  | HidersChanged | HiddenChanged
  | BodyDiff | OtherChanges' | HomeMoved | RelRepoMoved | WalkedThrough
  deriving (Eq, Show)

instance IsFolder DiffFolder where
  folderLabel :: DiffFolder -> String
  folderLabel f = case f of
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
    WalkedThrough -> "the way to a change, through its mirrors"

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
-- containers folder leaves out the note's ancestors in the view, as
-- the server's does: each is drawn above it already, and where one
-- contains the note, the note's headline under it shows that
-- containment's change.
containersChanged, mentionersChanged, followsChanged, hidersChanged, hiddenChanged :: Part
containersChanged = folderOf ContainersChanged (containers `minus` shownByAncestors)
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
  [ ofNotes "content" (resolvedOut G.Contains)
  , ofNotes "follows" (resolvedOut G.Follows)
  , ofNotes "hidden" (resolvedOut G.Hides)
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

-- | What else G's file changed, besides what a leaf of its own records,
-- each kind with the lines its folder draws: the lists it reordered,
-- its attribution, its text moved between its home and a more private
-- section, an alias moved to another skgrepo, and a list naming a
-- member by another of its IDs.
otherChanges :: Gnode -> Q [(String, [String])]
otherChanges g = do
  rs <- reorders g
  att <- differsAtHead G.attribution g
  (privNow, privWas) <- (,) <$> overPrivateText g <*> G.atHead (overPrivateText g)
  (aliasesNow, aliasesWas) <- (,) <$> G.aliasRepos g <*> G.atHead (G.aliasRepos g)
  renamed <- renamedMembers g
  renamedLines <- traverse (\(list, m, was, now) -> (\t ->
                    "its " ++ list ++ " names " ++ t ++ " by another ID: " ++ now ++ ", not " ++ was) <$> G.title m)
                  renamed
  let movedAliases = [ "its alias \"" ++ a ++ "\" moved from " ++ G.skgrepoName w ++ " to " ++ G.skgrepoName n
                     | (a, n) <- aliasesNow, Just w <- [lookup a aliasesWas], w /= n ]
  pure (concat
    [ [ (name, ("its " ++ name ++ " was reordered:") : d) | (name, d) <- rs ]
    , [ ("attribution", ["its attribution changed"]) | att ]
    , [ ("text section", [textMove privWas privNow]) | privNow /= privWas ]
    , [ ("alias skgrepo", movedAliases) | not (null movedAliases) ]
    , [ ("member ID", renamedLines) | not (null renamed) ] ])
  where
    textMove was now = case (was, now) of
      (Nothing, Just r) -> "its text moved from its home to " ++ G.skgrepoName r
      (Just r, Nothing) -> "its text moved from " ++ G.skgrepoName r ++ " back to its home"
      (Just a, Just b) -> "its text moved from " ++ G.skgrepoName a ++ " to " ++ G.skgrepoName b
      (Nothing, Nothing) -> ""

-- | The kinds of G's other changes ('otherChanges').
otherChangeKinds :: Gnode -> Q [String]
otherChangeKinds g = map fst <$> otherChanges g

-- | The skgrepo, other than its home, whose section of G holds its
-- title or body, if one does: text kept more private than its home
-- (overPrivateText, 'docs/telescopes.org').
overPrivateText :: Gnode -> Q (Maybe G.Skgrepo)
overPrivateText g = do
  h <- G.home g
  ss <- G.sections g
  owners <- filterM (G.owned . G.sectionRepo) ss
  pure (listToMaybe [ G.sectionRepo s | s <- owners, G.sectionRepo s /= h
                                      , isJust (G.sectionTitle s) || isJust (G.sectionBody s) ])

-- | Each member of G's lists that both graphs give it, named now by
-- another of its IDs than at HEAD: the list's name, the member, and
-- the ID that named it at HEAD and now.
renamedMembers :: Gnode -> Q [(String, Gnode, G.Gnid, G.Gnid)]
renamedMembers g = concat <$> traverse one [("content", G.Contains), ("follows", G.Follows), ("hidden", G.Hides)]
  where
    one (name, r) = do
      (now, was) <- (,) <$> named r <*> G.atHead (named r)
      pure [ (name, m, w, n) | (n, m) <- now, (w, m') <- was, m == m', n /= w
                             , n `notElem` map fst was ]
    named r = G.related r G.Out g >>= traverse (\x -> (,) (G.gnid x) . fromMaybe x <$> G.resolve (G.gnid x))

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
      , walkedThrough `whenever` has walkStepped
      , acquiredFolder `whenever` has acquired
      , acquiredByFolder `whenever` has acquiredBy
      , aliasesChanged `whenever` valuesChanged G.aliases
      , flagsChanged `whenever` valuesChanged G.flags
      , containersChanged `whenever` changedAcross (containers `minus` shownByAncestors)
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
      [ values (fmap (concatMap snd) . otherChanges) ]
  , homeMovedFolder ==>
      [ values (\g -> (\now was -> ["-" ++ G.skgrepoName was ++ " +" ++ G.skgrepoName now])
                        <$> G.home g <*> G.atHead (G.home g)) ]
    -- Each note a walk through mirrors stepped from to this one, edited
    -- in place as itself, so the way down to the change is drawn.
  , walkedThrough ==> [ fromNowOnly (editableAsSuch walkStepped) ]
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
    walkedThrough = folder WalkedThrough
    walkStepped = relation (\g -> do
      steps <- followStepsIn b
      pure (nub [ a | (a, z) <- steps, z == g ]))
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
  | OtherChanges Gnode               -- ^ its other changes ('otherChanges'), together
  deriving (Eq, Show)

-- | The leaves N's own file records.
leavesOf :: Gnode -> Q [Leaf]
leavesOf n = do
  (now, was) <- (,) <$> namesIt n <*> G.atHead (namesIt n)
  if now /= was then pure [Existence n] else do
    let gainedOrLost r = (\a b -> [ Member n r m | m <- a ++ b, (m `elem` a) /= (m `elem` b) ])
                      <$> resolvedOut r n <*> G.atHead (resolvedOut r n)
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

-- | The roots of the buffer of what is unprocessed among all changes,
-- given the leaves MARKED processed ('Unprocessed').
unprocessedRoots :: [Leaf] -> Q [Gnode]
unprocessedRoots marked = rootsIn (Unprocessed marked AllChanges)
