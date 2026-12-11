-- | skg's content view, in skg's language ('Skg.Lang.Language'): one
-- sentence per kind of headline, saying both what is drawn there and
-- what a save reads back from it.
--
-- Read it as definitions. "A note's members are its content." "A flock
-- folder's members are the note's followees; it also shows the note's
-- other followers and its indirect partners." "An alias folder's
-- members are the note's aliases." Each is all there is to say of that
-- kind of headline: what the view draws, what a save writes, what may
-- stand there ('Skg.Lang.Rules'), and what a refresh keeps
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
--
-- Left out so far: the illegal-edit folder (what a hand-written file
-- in one of the user's skgrepos says of another's note, which is no
-- part of that note; the graph's questions have no word for it yet:
-- docs/telescopes.org, "Illegal edits"), the diff view,
-- the folder of mirrored content the user keeps elsewhere, a
-- write-protected note's content on request, mirror substitution, and
-- the counts a headline's heralds show (said in the herald script,
-- 'heralds/').
module Skg.Lang.Content
  ( -- * The content view's folders
    flock
  , hiddenOutside
  , keptElsewhereFolder
  , hiddenInIt
  , hiddenByIt
  , mirroredContent
  , hiddenMirrored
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
    -- * The content view
  , contentView
  ) where

import Skg.Lang.Language

--
-- The content view's folders
--
-- Each is defined by name only: what stands in it is said by the view
-- ('contentView'), and in words in the comment above it.

-- | The note's follow partners: what it follows, its other followers,
-- and its indirect partners.
flock :: Part
flock               = folder "flock"
-- | What the note hides besides what its partners contain.
hiddenOutside :: Part
hiddenOutside       = folder "hidden outside its follow partners"
-- | Under a member of the flock: what it contains that the user keeps
-- in a note of their own, and so is not drawn as what it adds.
keptElsewhereFolder :: Part
keptElsewhereFolder = folder "kept elsewhere"
-- | Under a member of the flock: what it contains that the note hides.
-- Moving a child out of here, to under the member, unhides it.
hiddenInIt :: Part
hiddenInIt          = folder "hidden in it"
-- | Under a member of the flock: what it hides of the note's content.
-- (The server draws this under followers only; here, under every
-- member: see "simplifications" in dsl/README.org.)
hiddenByIt :: Part
hiddenByIt          = folder "hidden by it"
-- | What the note's partners contain that the note neither contains
-- nor hides.
mirroredContent :: Part
mirroredContent     = folder "mirrored content"
-- | What the note hides of what its partners contain.
hiddenMirrored :: Part
hiddenMirrored      = folder "mirrored content it hides"
-- | The note's aliases.
aliasFolder :: Part
aliasFolder         = folder "aliases"
-- | The note's IDs other than its pid. Read only: what is not a
-- member, the save does not read, and text it does not read must stand
-- as drawn ('Skg.Lang.Rules').
idFolder :: Part
idFolder            = folder "ids"
-- | The note's flags. Read only, as the ID folder. A flag is set by a request on the
-- note's headline ('Skg.Lang.Save.Request').
flagsFolder :: Part
flagsFolder         = folder "flags"

-- | The notes that contain the note; and so on, for the next four.
containersFolder :: Part
containersFolder = folderOf "containers" containers
mentionersFolder :: Part
mentionersFolder = folderOf "mentioners" mentioners
hidersFolder :: Part
hidersFolder     = folderOf "hiders" hiders
hiddenFolder :: Part
hiddenFolder     = folderOf "hidden" hidden

--
-- The content view's relations
--

-- | The followers the note neither follows nor hides.
followersOnly :: Relation
followersOnly = followers `minus` (followees <> hidden)

-- | The notes three steps of following away, either way, that the
-- note neither follows, nor is followed by, nor hides.
indirect :: Relation
indirect = upTo 3 (followees <> followers)
           `minus` (itself <> followees <> followers <> hidden)

-- | Everything the flock folder lists.
partners :: Relation
partners = followees <> followersOnly <> indirect

-- | Whether a note of the user's contains the note. (Under a member of
-- a flock, which is usually another's, that is a note other than the
-- member.)
keptElsewhere :: Test
keptElsewhere = anyOf containers mine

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
    -- note; from a folder under the member, the note is ancestor 3.
  , memberOf flock ==>
      [ unlessEmpty keptElsewhereFolder
      , unlessEmpty hiddenInIt
      , unlessEmpty hiddenByIt
      , followedWhenCut $
          members (content `minus` fromAncestor 2 (hidden <> content) `dropping` keptElsewhere) ]
      `toDepth` 1

  , keptElsewhereFolder ==>
      [ content `minus` fromAncestor 3 (hidden <> content) `keeping` keptElsewhere ]

  , hiddenInIt ==>
      [ content `within` fromAncestor 3 hidden ]

  , hiddenByIt ==>
      [ hidden `within` fromAncestor 3 content ]

  , mirroredContent ==>
      [ unlessEmpty hiddenMirrored
      , content `ofEach` partners `minus` (content <> hidden) ]

  , hiddenMirrored ==>
      [ members (hidden `within` content `ofEach` partners) ]

  , aliasFolder ==> [ members aliases ]
  , idFolder    ==> [ ids ]
  , flagsFolder ==> [ flags ]

  , memberOf [ containersFolder, mentionersFolder, hidersFolder, hiddenFolder
             , hiddenOutside, hiddenInIt, hiddenByIt ] ==>
      [ chainOf containers ] ]

  `editing` oneOccurrencePerNote
