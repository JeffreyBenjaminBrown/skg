-- | skg's content view, in the view language ('Skg.View.Language'):
-- one sentence per kind of headline.
--
-- It says what the server's refresh draws, but not yet all of it. Left
-- out so far: the ID and flags folders, the diff view's folders, the
-- illegal-edit folder, the folder of mirrored content the user keeps
-- elsewhere, a write-protected note's content on request, mirror
-- substitution, and the stats a headline's metadata carries.
module Skg.View.Content
  ( contentView
    -- * Its folders
  , flock
  , hiddenOutside
  , mirroredContent
  , hiddenMirrored
  , integratedElsewhere
  , aliasFolder
  , containersFolder
  , mentionersFolder
  , hidersFolder
  , hiddenFolder
    -- * Its relations
  , partners
  , followersOnly
  , indirect
  , keptElsewhere
  ) where

import Skg.View.Language

contentView :: View
contentView = view
  [ note ==>
      [ flock `whenever` has partners
      , onRequest mirroredContent
      , onRequest aliasFolder
      , onRequest containersFolder
      , onRequest mentionersFolder
      , onRequest hidersFolder
      , onRequest hiddenFolder
      , editably content ]

  , flock ==>
      [ claiming followees
      , followersOnly
      , indirect
      , unlessEmpty hiddenOutside ]

  , hiddenOutside ==>
      [ claiming (hidden `minus` content `ofEach` partners) ]

  , memberOf flock ==>
      [ unlessEmpty integratedElsewhere
      , content `minus` ofTheNote (hidden <> content) `dropping` keptElsewhere ]
      `toDepth` 1

  , integratedElsewhere ==>
      [ content `minus` ofTheNote (hidden <> content) `keeping` keptElsewhere ]

  , mirroredContent ==>
      [ unlessEmpty hiddenMirrored
      , content `ofEach` partners `minus` (content <> hidden) ]

  , hiddenMirrored ==>
      [ claiming (hidden `within` content `ofEach` partners) ]

  , aliasFolder ==>
      [ claiming aliases ]

  , memberOf [containersFolder, mentionersFolder, hidersFolder, hiddenFolder] ==>
      [ chainOf containers ] ]

  `editing` oneOccurrencePerNote

--
-- Its folders
--

flock :: Part
flock               = folder "flock"
hiddenOutside :: Part
hiddenOutside       = folder "hidden outside its follow partners"
mirroredContent :: Part
mirroredContent     = folder "mirrored content"
hiddenMirrored :: Part
hiddenMirrored      = folder "mirrored content it hides"
integratedElsewhere :: Part
integratedElsewhere = folder "kept elsewhere"
aliasFolder :: Part
aliasFolder         = folder "aliases"

containersFolder :: Part
containersFolder = folderOf "containers" containers
mentionersFolder :: Part
mentionersFolder = folderOf "mentioners" mentioners
hidersFolder :: Part
hidersFolder     = folderOf "hiders" hiders
hiddenFolder :: Part
hiddenFolder     = folderOf "hidden" hidden

--
-- Its relations
--

-- | Everything the flock folder lists.
partners :: Relation
partners = followees <> followersOnly <> indirect

-- | The followers the note neither follows nor hides.
followersOnly :: Relation
followersOnly = followers `minus` (followees <> hidden)

-- | The notes three steps of following away, either way, that the
-- note neither follows, nor is followed by, nor hides.
indirect :: Relation
indirect = upTo 3 (followees <> followers)
           `minus` (itself <> followees <> followers <> hidden)

-- | Whether a note of the user's contains the note. (Under a member of
-- a flock, which is usually another's, that is a note other than the
-- member.)
keptElsewhere :: Test
keptElsewhere = anyOf containers mine
