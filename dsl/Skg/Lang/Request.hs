-- | What a user can ask of a headline, in skg's language: every kind of
-- request, in one type, and how a request names the headline it is
-- made at.
--
-- A request is made at one occurrence of a note (a headline), not at
-- the note: a note drawn twice can be asked to be editable at one
-- occurrence and not the other, or to show its aliases at one and not
-- the other. So a request names its headline by the path to it from
-- its root ('Path'), which a fresh drawing finds again.
--
-- Requests come in two kinds, by whom they ask ('asks'):
--
-- * The drawing: draw a folder drawn only on request ('ShowFolder'),
--   make this occurrence editable ('MakeEditable') or write-protected
--   ('MakeWriteProtected', 'WriteProtectSubtree'), see the subtree from
--   another skgrepo ('SeeFrom'). The save changes nothing for these;
--   the next drawing reads them ('Skg.Lang.Draw.draw',
--   'Skg.Lang.Refresh.asked').
-- * The save: delete the note, merge another into it, set a flag,
--   strip its attribution, record its membership in a skgrepo, restore
--   what the diff view shows removed. Each is a change to the graph
--   ('Skg.Lang.Save.meaning').
--
-- What this hides from whoever writes a view: how a client marks a
-- request on a headline. What it shows them but does not let them
-- change: the requests there are, and that a path names a headline.
module Skg.Lang.Request
  ( Request (..)
  , Asks (..)
  , asks
  , Path
  , pathOf
  , Requests
  , askedAt
  ) where

import Skg.Core.Graph (Gnode, Skgrepo)
import Skg.Lang.Language (Folder, SitedVnode (..), Vnode, ancestors)

-- | What the user can ask of a headline.
data Request
  -- Of the drawing:
  = ShowFolder Folder     -- ^ draw this folder here ('onRequest')
  | MakeEditable          -- ^ draw this occurrence editable, and its content as deep as it goes
  | MakeWriteProtected    -- ^ draw this occurrence write-protected
  | WriteProtectSubtree   -- ^ draw this occurrence, and everything under it, write-protected
  | SeeFrom Skgrepo       -- ^ draw this headline and what stands under it from this skgrepo's perspective
  -- Of the save:
  | Delete
  | Merge Gnode           -- ^ this note acquires that one
  | Flag String Bool
  | StripAttribution
  | RecordIn Skgrepo      -- ^ record its membership in its parent's list here
  | RestoreNode           -- ^ on a ghost: bring the deleted note back, as HEAD had it
  | RestoreMembership     -- ^ on a member only HEAD's list held: put it back in the list
  deriving (Eq, Show)

-- | Whom a request asks.
data Asks = TheDrawing | TheSave
  deriving (Eq, Show)

-- | Whom R asks.
asks :: Request -> Asks
asks r = case r of
  ShowFolder _ -> TheDrawing
  MakeEditable -> TheDrawing
  MakeWriteProtected -> TheDrawing
  WriteProtectSubtree -> TheDrawing
  SeeFrom _ -> TheDrawing
  _ -> TheSave

-- | A headline, named by what each headline on the way to it shows,
-- from its root down to it.
type Path = [Vnode]

-- | The path to V.
pathOf :: SitedVnode -> Path
pathOf = reverse . map vnode . ancestors

-- | The requests made at headlines of a view.
type Requests = [(Path, Request)]

-- | The requests made at V.
askedAt :: Requests -> SitedVnode -> [Request]
askedAt rs v = [ r | (p, r) <- rs, p == pathOf v ]
