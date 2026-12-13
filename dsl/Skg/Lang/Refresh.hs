-- | What a refresh does, in skg's language.
--
-- A refresh redraws a buffer the user already has ('Held'): from its
-- roots, asking for what its headlines stand asked for and what the
-- user newly asked ('Skg.Lang.Request.Asked', each by vnid). It draws
-- the view afresh ('Skg.Lang.Draw'), then matches the new drawing to
-- the buffer, headline by headline, so that a headline the buffer had
-- keeps its vnid, its fold and its requests, and a new one gets a new
-- vnid ('refresh'). So a member the graph gives that the buffer lacks
-- comes back (it is drawn afresh), and one the graph no longer gives
-- goes (it is not). A save is followed by a refresh of every view it
-- changed, the saved one first.
--
-- Nothing here is per part: no sentence says how it is refreshed.
-- Where the server's refresh treats one kind of headline differently
-- from the rest, that is listed as a simplification to consider in
-- dsl/README.org.
--
-- What this hides from whoever writes a view: how the redrawn view is
-- matched against the buffer (a headline matches the first unmatched
-- one under the matched parent that shows the same note, folder or
-- text); which views a save refreshes (those that drew a note it
-- changed); and that two subtrees showing one note are each refreshed.
--
-- What it shows them but does not let them change: what a refresh
-- keeps ('Kept'), and what goes ('Gone').
--
-- Not yet said: the user's order where a relation has none of its own
-- ('TheUsersOrder'), what no part reads ('WhatNoPartReads'), how far a
-- write-protected note was drawn ('HowFarItWasDrawn'), and tombstones.
module Skg.Lang.Refresh
  ( Kept (..)
  , keeps
  , Gone (..)
  , goes
  , asked
  , Held (..)
  , held
  , heldDrawn
  , refresh
  ) where

import qualified Data.Map as Map
import Skg.Core.Graph (Q)
import Skg.Lang.Draw (Drawn (..), Line (..), draw)
import Skg.Lang.Language (View, Vnode (..))
import Skg.Lang.Request (Asked, Asks (..), Path, Request (..), Requests, Vnid (..), asks)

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
-- Edit requests are the save's, not the drawing's, so they are not
-- here. A request naming no headline of B is ignored.
refresh :: View -> Int -> [Held] -> Asked -> Q [Held]
refresh v limit b new = do
  drawn <- draw v located limit [ g | Held _ (NoteLine g _ _ _ _) _ _ _ <- b ]
  pure (match b drawn)
  where
    paths = Map.fromList (concatMap (pathsUnder []) b)
    pathsUnder above h = let p = above ++ shown (heldLine h)
                         in (vnid h, p) : concatMap (pathsUnder p) (heldKids h)
    stands = Map.fromListWith (flip (++))
      ([ (vnid h, standing h) | h <- everyHeadline b ]
       ++ [ (i, [r]) | (i, r) <- new, asks r == TheDrawing ])
    located = asked (heldDrawn b)
      ++ [ (p, r) | (i, rs) <- Map.toList stands, Just p <- [Map.lookup i paths], r <- rs ]
    everyHeadline = concatMap (\h -> h : everyHeadline (heldKids h))
    -- Each headline drawn takes the vnid, fold and requests of the
    -- first unmatched headline the buffer had there showing the same
    -- thing; one the buffer lacked takes a new vnid.
    match old drawn = fst (go old drawn (nextFree b))
    go _ [] k = ([], k)
    go old (Drawn line kids : rest) k = case break (sameAs line . heldLine) old of
      (before, h : after) ->
        let (kids', k') = go (heldKids h) kids k
            (rest', k'') = go (before ++ after) rest k'
        in (Held (vnid h) line (folded h) (Map.findWithDefault [] (vnid h) stands) kids' : rest', k'')
      (_, []) ->
        let (kids', k') = go [] kids (k + 1)
            (rest', k'') = go old rest k'
        in (Held (Vnid k) line False [] kids' : rest', k'')
    nextFree hs = 1 + maximum (0 : [ i | Vnid i <- map vnid (everyHeadline hs) ])

-- | What a line shows, as a step of a path.
shown :: Line -> Path
shown line = case line of
  NoteLine g _ _ _ _ -> [GnodeVnode g]
  FolderLine f -> [FolderVnode f]
  ValueLine t _ -> [ValueVnode t]

-- | Whether two lines show the same note, folder or text.
sameAs :: Line -> Line -> Bool
sameAs a b = shown a == shown b
