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
--
-- What this hides from whoever writes a view: how a ghost is drawn
-- (write-protected, with HEAD's title and body), and that the view
-- shows raw graph facts (it does not substitute mirrors).
--
-- Not yet said: the walk through mirrors that roots a follower of the
-- user's under the note it follows; deduplicating roots whose walks
-- meet; the four buffers (all, merges, skgrepo moves, order-only);
-- old-text diffs of a body; relRepo and home moves; the order diff of
-- a reordered list; restoring what a change removed; and stage and
-- commit.
module Skg.Lang.Diff
  ( -- * What changed
    changed
  , climb
  , contentOrigin
  , roots
  , extended
    -- * Its folders
  , DiffFolder (..)
  , oldTextFolder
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
    -- * The view
  , diffView
    -- * Marks
  , Leaf (..)
  , leavesOf
  , unprocessedRoots
  ) where

import Data.List (nub, sort)
import Data.Maybe (maybeToList)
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
roots = changed >>= fmap (sort . nub) . traverse contentOrigin

-- | U, the notes the diff view extends contentward: the changed notes,
-- and every note on their climbs, the roots included.
extended :: Q [Gnode]
extended = changed >>= fmap (nub . concat) . traverse climb

--
-- Its folders
--

-- | The diff view's folders.
data DiffFolder
  = OldText | Acquired | AcquiredBy | AliasesChanged | FlagsChanged
  | ContainersChanged | MentionersChanged | FollowsChanged
  | HidersChanged | HiddenChanged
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

-- | The note's title and body at HEAD.
oldTextFolder :: Part
oldTextFolder = folder OldText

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
acquired = relation $ \g -> do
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

-- | Whether G's ID names G (not another note that acquired it).
namesIt :: Gnode -> Q Bool
namesIt g = (== Just g) <$> G.resolve (G.gnid g)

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
diffView = acrossHead $ (view
  [ note ==>
      [ oldTextFolder `whenever` textChanged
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
      [ values (\g -> G.atHead ((\t b -> t : maybeToList b) <$> G.title g <*> G.body g)) ]
  , aliasesChanged ==> [ values (acrossHeadValues G.aliases) ]
  , flagsChanged   ==> [ values (acrossHeadValues G.flags) ]

  , memberOf [ containersChanged, mentionersChanged, followsChanged
             , hidersChanged, hiddenChanged ] ==>
      [ chainOf containers ] ]

  `editing` oneOccurrenceEachOf extended)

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
  | HomeMove Gnode
  deriving (Eq, Show)

-- | The leaves N's own file records.
leavesOf :: Gnode -> Q [Leaf]
leavesOf n = do
  (now, was) <- (,) <$> namesIt n <*> G.atHead (namesIt n)
  if now /= was then pure [Existence n] else do
    let gainedOrLost r = (\a b -> [ Member n r m | m <- a ++ b, (m `elem` a) /= (m `elem` b) ])
                      <$> G.related r G.Out n <*> G.atHead (G.related r G.Out n)
    texts <- (||) <$> differsAtHead G.title n <*> differsAtHead G.body n
    lists <- (,,) <$> differsAtHead G.aliases n <*> differsAtHead G.flags n <*> differsAtHead G.home n
    ms <- concatMapM gainedOrLost [G.Contains, G.Follows, G.Hides]
    let (al, fl, ho) = lists
    pure ([ Text n | texts ] ++ ms ++ [ AliasList n | al ] ++ [ FlagList n | fl ] ++ [ HomeMove n | ho ])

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
