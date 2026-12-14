-- | A user's own folders, as the user's file would hold them: each a
-- part, available under every note on request
-- ('myView' = the content view 'withFolders' these).
--
-- A user's folder says what it finds and in which shape. It does not
-- say anything about the notes it draws: they are write-protected,
-- claim nothing, and hold only what the shape draws under them, since
-- no sentence speaks inside the folder. It cannot change the content
-- view it is added to, only stand in it on request.
module Skg.Lang.MyFolders
  ( MyFolder (..)
  , myView
  , unacknowledged
  , unacknowledgedByClaude
  , acknowledged
  ) where

import Skg.Lang.Content (contentView)
import Skg.Core.Graph (Gnode, Q)
import Skg.Lang.Language

-- | My folders.
data MyFolder = Unacknowledged | UnacknowledgedByClaude
  deriving (Eq, Show)

instance IsFolder MyFolder where
  folderLabel :: MyFolder -> String
  folderLabel f = case f of
    Unacknowledged -> "unacknowledged"
    UnacknowledgedByClaude -> "unacknowledged, by Claude"

-- | Whether a note of mine contains it, follows it or hides it.
acknowledged :: Gnode -> Q Bool
acknowledged = anyOf (containers <> followers <> hiders) mine

-- | Everything the note contains, recursively, that no note of mine
-- contains, follows or hides: what I have yet to acknowledge, each
-- where it sits.
unacknowledged :: Part
unacknowledged = userFolder Unacknowledged inContext $
  recursively content `dropping` acknowledged

-- | The same, but only what Claude wrote, listed.
unacknowledgedByClaude :: Part
unacknowledgedByClaude = userFolder UnacknowledgedByClaude flat $
  recursively content `dropping` acknowledged `keeping` homedIn ["claude-public", "claude-private"]

myView :: View
myView = contentView `withFolders` [ unacknowledged, unacknowledgedByClaude ]
