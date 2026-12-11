-- | A user's own folders, as the user's file would hold them: each a
-- part, available under every note on request
-- ('myView' = the content view 'withFolders' these).
module Skg.View.MyFolders
  ( myView
  , unacknowledged
  , unacknowledgedByClaude
  , acknowledged
  ) where

import Skg.View.Content (contentView)
import Skg.View.Language

myView :: View
myView = contentView `withFolders` [ unacknowledged, unacknowledgedByClaude ]

-- | Everything the note contains, recursively, that no note of mine
-- contains, follows or hides: what I have yet to acknowledge, each
-- where it sits.
unacknowledged :: Part
unacknowledged = userFolder "unacknowledged" inContext $
  recursively content `dropping` acknowledged

-- | The same, but only what Claude wrote, listed.
unacknowledgedByClaude :: Part
unacknowledgedByClaude = userFolder "unacknowledged, by Claude" flat $
  recursively content `dropping` acknowledged `keeping` homedIn ["claude-public", "claude-private"]

-- | Whether a note of mine contains it, follows it or hides it.
acknowledged :: Test
acknowledged = anyOf (containers <> followers <> hiders) mine
