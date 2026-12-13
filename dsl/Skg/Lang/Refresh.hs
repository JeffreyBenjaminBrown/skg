-- | What a refresh does, in skg's language.
--
-- A refresh draws the view afresh ('Skg.Lang.Draw'), from the roots
-- the buffer has, asking for what the buffer asked for ('asked'), and
-- then keeps of the buffer what is the user's rather than the graph's
-- ('keeps'). So a member the graph gives that the buffer lacks comes
-- back (it is drawn afresh), and one the graph no longer gives goes
-- (it is not). A save is followed by a refresh of every view it
-- changed, the saved one first.
--
-- Nothing here is per part: no sentence says how it is refreshed.
-- Where the server's refresh treats one kind of headline differently
-- from the rest, that is listed as a simplification to consider in
-- dsl/README.org.
--
-- What this hides from whoever writes a view: how the redrawn view is
-- matched against the buffer, headline by headline (by note and part
-- name); which views a save refreshes (those that drew a note it
-- changed); and that two subtrees showing one note are each refreshed.
--
-- What it shows them but does not let them change: what a refresh
-- keeps ('Kept'), and what goes ('Gone').
module Skg.Lang.Refresh
  ( Kept (..)
  , keeps
  , Gone (..)
  , goes
  , asked
  ) where

import Skg.Lang.Draw (Drawn (..), Line (..))
import Skg.Lang.Language (Vnode (..))
import Skg.Lang.Request (Path, Request (..), Requests)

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
    -- ^ A headline the user typed where no part reads it (under a
    -- write-protected note, say) stays, marked as a member of
    -- nothing, until the user moves or deletes it.
  | HowFarItWasDrawn
    -- ^ Under a write-protected note, what the buffer showed, and no
    -- more: a refresh does not grow what the node limit cut short.
  deriving (Eq, Show, Enum, Bounded)

keeps :: [Kept]
keeps = [minBound .. maxBound]

-- | What a refresh drops.
data Gone
  = Unwarranted
    -- ^ A member the graph no longer gives where it stands.
  | EmptyReadOnlyFolders
    -- ^ A folder left empty, if no part of it reads members. A folder
    -- the user can write in stays, to be written in.
  | EmptyTombstones
    -- ^ Where something could no longer be drawn, the refresh leaves a
    -- tombstone holding its children; one holding nothing goes.
  deriving (Eq, Show, Enum, Bounded)

goes :: [Gone]
goes = [minBound .. maxBound]

-- | What a buffer asks the next drawing for: each folder it shows,
-- as a request for that folder at the headline it stands under. (The
-- buffer's other requests, an occurrence made editable or a subtree
-- seen from another skgrepo, are marks on its headlines, which the
-- client sends with them.)
asked :: [Drawn] -> Requests
asked = concatMap (go [])
  where
    go :: Path -> Drawn -> Requests
    go above (Drawn line kids) = case line of
      NoteLine g _ _ _ _ -> concatMap (go (above ++ [GnodeVnode g])) kids
      FolderLine f -> [ (above, ShowFolder f) | not (null above) ]
                      ++ concatMap (go (above ++ [FolderVnode f])) kids
      ValueLine _ _ -> []
