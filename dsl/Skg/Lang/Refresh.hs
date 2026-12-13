-- | What a refresh does, in skg's language.
--
-- A refresh redraws a buffer the user already has ('Held'): from its
-- roots, asking for what its headlines stand asked for and what the
-- user newly asked ('Skg.Lang.Request.Asked', each by vnid). The
-- engine redraws alongside the buffer ('Skg.Lang.Draw.redraw'),
-- matching each headline it draws to one the buffer had as it goes, so
-- that each reads the requests standing on its match; a headline the
-- buffer had keeps its vnid, its fold and its requests, and a new one
-- gets a new vnid ('refresh'). So a member the graph gives that the
-- buffer lacks comes back (it is drawn afresh), and one that claimed
-- membership, which the graph no longer gives, goes (it is not). What
-- the buffer showed that no save reads stays, unwarranted, and what
-- may no longer stand where it is becomes a tombstone
-- ('Skg.Lang.Draw.redraw'). A view's own words read the old buffer
-- through 'Skg.Lang.Language.formerly', so that a set folder keeps the
-- user's order ('Skg.Lang.Language.fillingIn'). A save is followed by
-- a refresh of every view it changed, the saved one first.
--
-- Nothing here is per part: no sentence says how it is refreshed.
-- Where the server's refresh treats one kind of headline differently
-- from the rest, that is listed as a simplification to consider in
-- dsl/README.org.
--
-- What this hides from whoever writes a view: how the redrawn view is
-- matched against the buffer (a headline matches the first unmatched
-- one under its parent's match that shows the same note, folder or
-- text); which views a save refreshes (those that drew a note it
-- changed); and that two subtrees showing one note are each refreshed.
--
-- What it shows them but does not let them change: what a refresh
-- keeps ('Kept'), and what goes ('Gone').
--
-- Each folder says which members claiming nothing it forgets
-- ('Skg.Lang.Language.forgetting'), as the server's refresh does
-- ('leaves_its_write_protected_folder' in server/refresh/claims.rs),
-- but for one: under a member of the flock that is no follower, the
-- server's "hidden by it" folder forgets all, since the server draws
-- that folder under followers only, and the DSL draws it under every
-- member (dsl/README.org, "simplifications").
module Skg.Lang.Refresh
  ( Kept (..)
  , keeps
  , Gone (..)
  , goes
  , Held (..)
  , held
  , heldDrawn
  , refresh
  ) where

import Data.List (nub)
import qualified Data.Map as Map
import Skg.Core.Graph (Q)
import Skg.Lang.Draw (Drawn (..), Line (..), Old (..), Redrawn (..), redraw)
import Skg.Lang.Language (View)
import Skg.Lang.Request (Asked, Asks (..), Request (..), Vnid (..), asks)

-- | What a refresh keeps of the buffer.
data Kept
  = Folding
    -- ^ What the user folded stays folded, and point stays on its
    -- headline.
  | WhatWasAskedFor
    -- ^ A part drawn on request stays drawn; an occurrence made
    -- editable stays editable.
  | TheUsersOrder
    -- ^ Members of a relation with no order of its own (containers,
    -- followers, hiders, mentioners) stay in the order the user left
    -- them. Members of a list the note stores take the list's order.
  | WhatNoPartReads
    -- ^ A headline claiming nothing (one the user typed under a
    -- write-protected note, say, or one drawn in a set folder) stays,
    -- marked unwarranted (⊥), until the user moves or deletes it.
  | HowFarItWasDrawn
    -- ^ Under a write-protected note, what the buffer showed, and no
    -- more: a refresh does not grow what the node limit cut short.
  deriving (Eq, Show, Enum, Bounded)

keeps :: [Kept]
keeps = [minBound .. maxBound]

-- | What a refresh drops.
data Gone
  = Unwarranted
    -- ^ A member that claimed membership, which the graph no longer
    -- gives where it stands: a save read it, so the graph gives it
    -- where it belongs now.
  | EmptyReadOnlyFolders
    -- ^ A folder left empty, if no part of it reads members. A folder
    -- the user can write in stays, to be written in.
  | EmptyTombstones
    -- ^ Where something could no longer be drawn, the refresh leaves a
    -- tombstone holding its children; one holding nothing goes.
  deriving (Eq, Show, Enum, Bounded)

goes :: [Gone]
goes = [minBound .. maxBound]

--
-- Redrawing a buffer
--

-- | A headline of a buffer the user has: its vnid, what it shows,
-- whether it is folded, the requests of the drawing standing on it,
-- and what stands under it.
data Held = Held
  { vnid      :: Vnid
  , heldLine  :: Line
  , folded    :: Bool
  , standing  :: [Request]
  , heldKids  :: [Held]
  } deriving (Eq, Show)

-- | A fresh drawing as a buffer: its headlines numbered in order from
-- 1, none folded, no request standing.
held :: [Drawn] -> [Held]
held ds = fst (numbered 1 ds)
  where
    numbered k [] = ([], k)
    numbered k (Drawn line kids : rest) =
      let (kids', k') = numbered (k + 1) kids
          (rest', k'') = numbered k' rest
      in (Held (Vnid k) line False [] kids' : rest', k'')

-- | What a buffer shows, without vnids, folds or requests.
heldDrawn :: [Held] -> [Drawn]
heldDrawn = map (\h -> Drawn (heldLine h) (heldDrawn (heldKids h)))

-- | The buffer B refreshed by view V, at most LIMIT notes made
-- editable, answering the requests NEW the user made at its headlines.
-- Each headline asks for what stands asked on it, what the user newly
-- asked there, and each folder it shows, which so stays drawn. Edit
-- requests are the save's, not the drawing's, so they are not here. A
-- request naming no headline of B is ignored.
refresh :: View -> Int -> [Held] -> Asked -> Q [Held]
refresh v limit b new = fst . numbered (nextFree b) <$> redraw v limit (map old b)
  where
    stands = Map.fromListWith (flip (++))
      ([ (vnid h, standing h) | h <- everyHeadline b ]
       ++ [ (i, [r]) | (i, r) <- new, asks r == TheDrawing ])
    standingOn h = nub (Map.findWithDefault [] (vnid h) stands)
    old h = Old { oldKey = key (vnid h), oldLine = heldLine h
                , oldAsks = standingOn h ++ [ ShowFolder f | FolderLine f <- map heldLine (heldKids h) ]
                , oldKids = map old (heldKids h) }
    key (Vnid i) = i
    byKey = Map.fromList [ (key (vnid h), h) | h <- everyHeadline b ]
    everyHeadline = concatMap (\h -> h : everyHeadline (heldKids h))
    -- A headline that matched one the buffer had takes its vnid, fold
    -- and requests; one the buffer lacked takes a new vnid.
    numbered k [] = ([], k)
    numbered k (Redrawn m line kids : rest) = case m >>= (`Map.lookup` byKey) of
      Just h ->
        let (kids', k') = numbered k kids
            (rest', k'') = numbered k' rest
        in (Held (vnid h) line (folded h) (standingOn h) kids' : rest', k'')
      Nothing ->
        let (kids', k') = numbered (k + 1) kids
            (rest', k'') = numbered k' rest
        in (Held (Vnid k) line False [] kids' : rest', k'')
    nextFree hs = 1 + maximum (0 : [ i | Vnid i <- map vnid (everyHeadline hs) ])
