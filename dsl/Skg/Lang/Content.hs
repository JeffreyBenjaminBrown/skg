-- | skg's content view, in skg's language ('Skg.Lang.Language'): one
-- sentence per kind of headline, saying both what is drawn there and
-- what a save reads back from it.
--
-- Read it as definitions. "A note's members are its content." "A flock
-- folder's members are the note's followees; it also shows the note's
-- other followers and its indirect partners." "An alias folder's
-- members are the note's aliases." Each is all there is to say of that
-- kind of headline: what the view draws, what a save writes, what may
-- stand there ('Skg.Lang.SaveMayNot'), and what a refresh keeps
-- ('Skg.Lang.Refresh') follow from it.
--
-- What a save does with what the user removes, it does by one rule
-- ('Skg.Lang.Save.savedAsShown'), whose consequences here are:
--
-- * Deleting a note's child removes it from the note's content; and if
--   a partner's content would then show it under the note, the note
--   hides it.
-- * Deleting a member of the flock folder unfollows it; and if the
--   folder would still show it (as a follower, or indirectly), the
--   note hides it.
-- * Deleting a child under a member of the flock folder hides it in
--   the note: the member's content is drawn less what the note hides.
--   Placing a child there adds it to the member's content.
-- * Deleting from the folder of mirrored content hides it in the note.
-- * Editing the folder of what the note hides outside its partners
--   edits what it hides.
-- * Editing the hidden folder edits what the note hides: so a hide is
--   moved by cutting it from one note's hidden folder and pasting it
--   into another's.
--
-- Hiding is inherited ('hiddenAbove'): what a note's partners bring
-- in is drawn less what the note hides, and less what every note above
-- it hides, up its view to the root and on up its containers while
-- they do not fork ('upward'). What a note above hides stands in a
-- folder of its own, each with the notes above that hide it. A note's
-- own content is never hidden: hiding filters only what its partners
-- bring.
--
-- Where a note stands as content edited in place, or as a root, the
-- view draws in its place the mirror its perspective ranks first
-- ('mirrorShown'): a follower of the user's, say, in place of the note
-- it follows. A request at any headline sets the perspective of it and
-- everything under it ('Skg.Lang.Request.SeeFrom'); a headline no
-- request sets is seen from its root's home.
--
-- Left out: the illegal-edit folder, since what a hand-written file in
-- one of the user's skgrepos says of another's note is no part of that
-- note (it is reported instead: 'Skg.Lang.DataProblems'); and the
-- counts a headline's heralds show (said in the herald script,
-- 'heralds/').
module Skg.Lang.Content
  ( -- * The content view's folders
    ContentFolder (..)
  , foldersNamed
  , flock
  , hiddenOutside
  , keptElsewhereFolder
  , hiddenInIt
  , hiddenByIt
  , mirroredContent
  , hiddenMirrored
  , mirroredKeptElsewhere
  , hiddenAboveInIt
  , hiddenAboveMirrored
  , aliasFolder
  , idFolder
  , flagsFolder
  , containersFolder
  , mentionersFolder
  , hidersFolder
  , hiddenFolder
    -- * The content view's relations
  , followersOnly
  , indirect
  , partners
  , keptElsewhere
  , hiddenAbove
  , hiddenFromAbove
    -- * Mirrors
  , mirrors
  , mirrorShown
    -- * The content view
  , contentView
  ) where

import Data.List (elemIndex)
import Skg.Core.Graph (Gnode, Q, Skgrepo)
import qualified Skg.Core.Graph as G
import Skg.Lang.Language

--
-- The content view's folders
--
-- Each is a constructor of 'ContentFolder', and a part that draws it.
-- What stands in it is said by the view ('contentView'), and in words
-- in the comment on its part.

-- | The content view's folders: skg's own. (A user's are a sum type of
-- their own: 'Skg.Lang.MyFolders.MyFolder'.)
data ContentFolder
  = Flock | HiddenOutside | KeptElsewhere | HiddenInIt | HiddenByIt
  | MirroredContent | HiddenMirrored | MirroredKeptElsewhere
  | HiddenAboveInIt | HiddenAboveMirrored
  | AliasFolder | IdFolder | FlagsFolder
  | ContainersFolder | MentionersFolder | HidersFolder | HiddenFolder
  deriving (Eq, Show, Enum, Bounded)

instance IsFolder ContentFolder where
  folderLabel :: ContentFolder -> String
  folderLabel f = case f of
    Flock -> "flock"
    HiddenOutside -> "hidden outside its follow partners"
    KeptElsewhere -> "kept elsewhere"
    HiddenInIt -> "hidden in it"
    HiddenByIt -> "hidden by it"
    MirroredContent -> "mirrored content"
    HiddenMirrored -> "mirrored content it hides"
    MirroredKeptElsewhere -> "mirrored content kept elsewhere"
    HiddenAboveInIt -> "hidden above"
    HiddenAboveMirrored -> "mirrored content hidden above"
    AliasFolder -> "aliases"
    IdFolder -> "ids"
    FlagsFolder -> "flags"
    ContainersFolder -> "containers"
    MentionersFolder -> "mentioners"
    HidersFolder -> "hiders"
    HiddenFolder -> "hidden"
  metadataName :: ContentFolder -> Maybe String
  metadataName f = case f of
    AliasFolder -> Just "aliases"
    Flock -> Just "follows"
    MirroredContent -> Just "mirroredContent"
    ContainersFolder -> Just "containers"
    MentionersFolder -> Just "mentioners"
    HidersFolder -> Just "hides"
    HiddenFolder -> Just "hides"
    FlagsFolder -> Just "flags"
    _ -> Nothing

-- | The folders a headline's metadata names NAME ('metadataName'): one,
-- or, for "hides", the hiders and the hidden.
foldersNamed :: String -> [Folder]
foldersNamed name =
  [ Folder f | f <- [minBound .. maxBound :: ContentFolder], metadataName f == Just name ]

-- | The note's follow partners: what it follows, its other followers,
-- and its indirect partners.
-- A member claiming nothing that the note or a note above it now hides
-- ('hiddenAbove', as the followers and indirect partners are drawn) is
-- forgotten.
flock :: Part
flock               = folder Flock `forgetting` \v m -> (m `elem`) <$> relate hiddenAbove v
-- | What the note hides besides what its partners contain.
hiddenOutside :: Part
hiddenOutside       = folder HiddenOutside
-- | Under a member of the flock: what it contains that the user keeps
-- in a note of their own, and so is not drawn as what it adds.
-- Derived, so it forgets every member claiming nothing that the graph
-- no longer puts there; so do the three mirrored-content folders.
keptElsewhereFolder :: Part
keptElsewhereFolder = forgettingAll (folder KeptElsewhere)
-- | Under a member of the flock: what it contains that the note hides.
-- Moving a child out of here, to under the member, unhides it. Derived,
-- so it forgets every member claiming nothing that the graph no longer
-- puts there; so do the two folders of what is hidden above.
hiddenInIt :: Part
hiddenInIt          = forgettingAll (folder HiddenInIt)
-- | Under a member of the flock: what it hides of the note's content.
hiddenByIt :: Part
hiddenByIt          = folder HiddenByIt
-- | What the note's partners contain that the note neither contains
-- nor hides, nor the user keeps elsewhere.
mirroredContent :: Part
mirroredContent     = forgettingAll (folder MirroredContent)
-- | What the note hides of what its partners contain.
hiddenMirrored :: Part
hiddenMirrored      = forgettingAll (folder HiddenMirrored)
-- | What the note's partners contain that the note neither contains
-- nor hides, and that the user keeps in a note of their own: the
-- mirrored content they have already put somewhere.
mirroredKeptElsewhere :: Part
mirroredKeptElsewhere = forgettingAll (folder MirroredKeptElsewhere)
-- | Under a member of the flock: what it contains that a note above
-- the note hides, though the note does not. Each stands with the notes
-- above that hide it: to show it, the user unhides it there.
hiddenAboveInIt :: Part
hiddenAboveInIt = forgettingAll (folder HiddenAboveInIt)
-- | Under the mirrored-content folder: what the note's partners
-- contain that a note above it hides, though the note does not; each,
-- as above, with the notes that hide it.
hiddenAboveMirrored :: Part
hiddenAboveMirrored = forgettingAll (folder HiddenAboveMirrored)
-- | The note's aliases.
aliasFolder :: Part
aliasFolder         = folder AliasFolder
-- | The note's IDs other than its pid. Read only: what is not a
-- member, the save does not read, and text it does not read must stand
-- as drawn ('Skg.Lang.SaveMayNot').
idFolder :: Part
idFolder            = folder IdFolder
-- | The note's flags. Read only, as the ID folder. A flag is set by a request on the
-- note's headline ('Skg.Lang.Save.Request'). Asked for, it stays drawn
-- when the note has no flag left, as the server keeps it.
flagsFolder :: Part
flagsFolder         = keptEmpty (folder FlagsFolder)

-- | The notes that contain the note; and so on, for the next four. The
-- containers folder leaves out the note's plain container (from the
-- folder, ancestor 1's): where it contains the note, the view says so,
-- and that case is everywhere. A container further up is not left out,
-- since that it contains the note is not plain from the view. So it
-- forgets a member claiming nothing that is now the plain container.
containersFolder :: Part
containersFolder = folderOf ContainersFolder (fillingIn containers `minus` fromAncestor 1 plainContainer)
  `forgetting` \v m -> (m `elem`) <$> relate (fromAncestor 1 plainContainer) v

-- | The note the view plainly shows containing the vnode's: its
-- viewparent, if a note; or, if its viewparent is a folder whose label
-- says its note contains its members (what a member of the flock
-- contains that the user keeps elsewhere, or that the note hides in
-- it), that folder's note. Under any other folder, none.
plainContainer :: Relation
plainContainer = parentNoteThrough [Folder KeptElsewhere, Folder HiddenInIt]
mentionersFolder :: Part
mentionersFolder = folderOf MentionersFolder (fillingIn mentioners)
hidersFolder :: Part
hidersFolder     = folderOf HidersFolder (fillingIn hiders)
-- | What the note hides, as members: deleting one unhides it, and
-- pasting one in hides it. It forgets a member claiming nothing that
-- the note no longer hides: a hide a save removed.
hiddenFolder :: Part
hiddenFolder     = folder HiddenFolder `forgetting` \v m -> (m `notElem`) <$> relate (hidden :: Relation) v

--
-- The content view's relations
--

-- | What the note hides, and every note above it ('upward').
hiddenAbove :: Relation
hiddenAbove = hidden `ofEach` upward

-- | What the notes above the note hide, and the note does not.
hiddenFromAbove :: Relation
hiddenFromAbove = hiddenAbove `minus` hidden

-- | The followers the note neither follows nor hides, nor a note above
-- it hides.
followersOnly :: Relation
followersOnly = followers `minus` (followees <> hiddenAbove)

-- | The notes three steps of following away, either way, that the
-- note neither follows, nor is followed by, nor hides.
indirect :: Relation
indirect = upTo 3 (followees <> followers)
           `minus` (itself <> followees <> followers <> hiddenAbove)

-- | Everything the flock folder lists.
partners :: Relation
partners = followees <> followersOnly <> indirect

-- | Whether a note of the user's contains the note. (Under a member of
-- a flock, which is usually another's, that is a note other than the
-- member.)
keptElsewhere :: Gnode -> Q Bool
keptElsewhere = anyOf containers mine

--
-- Mirrors
--

-- | A note's mirrors: it, and every note joined to it by following,
-- either way, at any distance; each homed in a skgrepo the skgrepo
-- restriction shows.
mirrors :: Relation
mirrors = (itself <> recursively (followees <> followers)) `keeping` shown
  where shown g = G.home g >>= G.shownNow

-- | Which of N's mirrors stands in N's place, seen from perspective P:
-- the one whose home comes first in P's list, which is P, then every
-- other skgrepo in the config's order. Of several homed alike, N
-- itself, if it is one; else the least by gnid. (Who owns a skgrepo
-- plays no part.)
mirrorShown :: Skgrepo -> Gnode -> Q Gnode
mirrorShown p n = do
  ms <- relate mirrors (rootShowing n)
  homes <- traverse G.home ms
  order <- G.declared
  let list = p : filter (/= p) order
      rank r = maybe (length list) id (elemIndex r list)
      ranked = zip ms (map rank homes)
      best = minimum (map snd ranked)
      first = [ m | (m, k) <- ranked, k == best ]
  pure $ case first of
    [] -> n
    _ | n `elem` first -> n
      | otherwise -> minimum first

--
-- The content view
--

-- | skg's content view.
contentView :: View
contentView = view
  [ note ==>
      [ flock `whenever` has partners
      , onRequest mirroredContent
      , onRequest aliasFolder
      , onRequest idFolder
      , onRequest flagsFolder
      , onRequest containersFolder
      , onRequest mentionersFolder
      , onRequest hidersFolder
      , onRequest hiddenFolder
      , editably content ]

  , flock ==>
      [ members followees
      , followersOnly
      , indirect
      , unlessEmpty hiddenOutside ]

  , hiddenOutside ==>
      [ members (hidden `minus` content `ofEach` partners) ]

    -- A member of the flock, "as such": what it adds to the note. From
    -- the member, ancestor 1 is the flock folder and ancestor 2 the
    -- note. From a folder under the member, the member is ancestor 1
    -- (where a relation naming no ancestor reads from: 'nearestAncestorGnode') and
    -- the note ancestor 3. So "hidden in it" holds what the member
    -- contains that the note hides.
    -- Its parts are drawn one level deep, but for the folder of what is
    -- hidden above, whose members each stand with their hiders.
  , memberOf flock ==>
      ([ unlessEmpty keptElsewhereFolder
       , unlessEmpty hiddenInIt ] `toDepth` 1)
      ++ [ unlessEmpty hiddenAboveInIt ]
      ++ ([ unlessEmpty hiddenByIt
          , followedWhenCut $
              members (content `minus` fromAncestor 2 (hiddenAbove <> content) `dropping` keptElsewhere) ]
          `toDepth` 1)

  , keptElsewhereFolder ==>
      [ content `minus` fromAncestor 3 (hiddenAbove <> content) `keeping` keptElsewhere ]

  , hiddenInIt ==>
      [ content `within` fromAncestor 3 hidden ]

  , hiddenAboveInIt ==>
      [ content `within` fromAncestor 3 hiddenFromAbove `minus` fromAncestor 3 content ]

    -- Under each: the notes above that hide it. From it, the note is
    -- ancestor 4 (it, the folder, the member, the flock, the note).
  , memberOf hiddenAboveInIt ==>
      [ hiders `within` fromAncestor 4 upward ] `toDepth` 1

  , hiddenByIt ==>
      [ hidden `within` fromAncestor 3 content ]

  , mirroredContent ==>
      [ unlessEmpty hiddenMirrored
      , unlessEmpty hiddenAboveMirrored
      , unlessEmpty mirroredKeptElsewhere
      , content `ofEach` partners `minus` (content <> hiddenAbove) `dropping` keptElsewhere ]

  , mirroredKeptElsewhere ==>
      [ content `ofEach` partners `minus` (content <> hiddenAbove) `keeping` keptElsewhere ]

  , hiddenAboveMirrored ==>
      [ content `ofEach` partners `within` hiddenFromAbove `minus` content ]

    -- Under each: the notes above that hide it. From it, the note is
    -- ancestor 3 (it, the folder, the mirrored-content folder, the note).
  , memberOf hiddenAboveMirrored ==>
      [ hiders `within` fromAncestor 3 upward ] `toDepth` 1

  , hiddenMirrored ==>
      [ members (hidden `within` content `ofEach` partners) ]

  , aliasFolder ==> [ members aliases ]
  , idFolder    ==> [ ids ]
  , flagsFolder ==> [ flags ]
  , hiddenFolder ==> [ members hidden ]

  , memberOf [ containersFolder, mentionersFolder, hidersFolder, hiddenFolder
             , hiddenOutside, hiddenInIt, hiddenByIt ] ==>
      [ chainOf containers ] ]

  `editing` oneOccurrencePerNote
  `substituting` mirrorShown
