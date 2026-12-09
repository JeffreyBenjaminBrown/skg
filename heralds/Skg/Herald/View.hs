-- | The view a headline stands in, as the server last drew it: each
-- headline is a 'Viewnode', with its metadata and its place in the
-- view. While the user edits a buffer, the view here is the one before
-- the edits, until the next save or redraw.
module Skg.Herald.View
  ( Viewnode
  , vnid
  , metadata
  , parent
  , children
  , kind
  , kindOf
  , node
  , has
  , fact
  , ancestors
  , ancestorNodes
  , root
  , siblings
  , depth
  , viewDepth
  , depthFraction
  , isFolder
  , pendingDetachment
  , FolderChange (..)
  , folderChange
    -- * For the library
  , viewTables
  , outline
  ) where

import qualified Data.Map as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Skg.Herald.Query (Node (..))
import Skg.Herald.Sexp hiding (children)
import qualified Skg.Herald.Sexp as Sexp
import Skg.Herald.Tables

-- | A headline of the view.
data Viewnode = Viewnode
  { vnid :: String          -- ^ its viewnode ID, '(vnid X)'
  , metadata :: Sexp        -- ^ its '(skg ...)' metadata
  , parent :: Maybe Viewnode
  , children :: [Viewnode]
  , viewTables :: Tables
  , viewDepth :: Int        -- ^ the depth ('depth') of the view's deepest headline
  }

-- | The viewnodes of an outline, in the server's order: each
-- (VNID, PARENT VNID, METADATA), a parent before its children.
outline :: Tables -> [(String, Maybe String, Sexp)] -> [Viewnode]
outline t rows = [byId Map.! v | (v, _, _) <- rows]
  where
    byId = Map.fromList
      [ (v, Viewnode v m (p >>= (`Map.lookup` byId)) (childrenOf v) t deepest)
      | (v, p, m) <- rows ]
    deepest = maximum (1 : map depth (Map.elems byId))
    childrenOf v = [byId Map.! c | (c, Just p, _) <- rows, p == v]

-- | The headline's kind: 'node', 'ghost', 'alias', a folder's atom
-- ('aliasFolder', 'containerFolder', ...), a change viewnode's
-- ('oldText', 'flag', ...), and so on ('shared/metadata-fields.json'):
-- the first part of its metadata after its viewnode ID and position
-- atoms, an atom or a list's label.
kind :: Viewnode -> String
kind = kindOf . metadata

kindOf :: Sexp -> String
kindOf sexp = case filter (not . positional) (Sexp.children sexp) of
  (Atom k : _) -> k
  (List (Atom k : _) : _) -> k
  _ -> ""
  where
    positional (Atom a) = a `elem` ["focused", "folded", "bodyFolded"]
    positional item = label item == Just "vnid"

-- | The node the headline shows, if it shows one: a node, a ghost, an
-- unknown or a restricted one.
node :: Viewnode -> Maybe Node
node v = do
  form <- firstChildLabeled "gnid" (metadata v)
  value <- listToMaybe (Sexp.children form)
  case value of
    Atom g -> Just (Node g)
    Str g -> Just (Node g)
    _ -> Nothing

-- | Whether the metadata carries the atom A, at its top level or in
-- its '(view ...)': 'has "writeProtected" v'.
has :: String -> Viewnode -> Bool
has a v = hasAtom a (metadata v)
  || maybe False (hasAtom a) (firstChildLabeled "view" (metadata v))

-- | The part of the metadata at a path of labels: 'fact ["view",
-- "rels", "contains"] v' is its '(contains ...)' relationship facts.
fact :: [String] -> Viewnode -> Maybe Sexp
fact labels v = go labels (metadata v)
  where
    go [] sexp = Just sexp
    go (l : ls) sexp = firstChildLabeled l sexp >>= go ls

-- | Its ancestors, its parent first.
ancestors :: Viewnode -> [Viewnode]
ancestors v = case parent v of
  Nothing -> []
  Just p -> p : ancestors p

-- | The nodes its ancestors show, its parent's (if it shows one) first.
ancestorNodes :: Viewnode -> [Node]
ancestorNodes = mapMaybe node . ancestors

-- | The headline at the top of its tree.
root :: Viewnode -> Viewnode
root v = maybe v root (parent v)

-- | The other children of its parent.
siblings :: Viewnode -> [Viewnode]
siblings v = case parent v of
  Nothing -> []
  Just p -> [c | c <- children p, vnid c /= vnid v]

-- | How deep it stands: 1 for a headline with no parent.
depth :: Viewnode -> Int
depth = (+ 1) . length . ancestors

-- | How far down the view it stands, from 0 at a headline with no
-- parent to 1 at the view's deepest headlines: by the whole view's
-- depth, not its own branch's, so the deepest headline of a shallow
-- branch stays short of 1.
depthFraction :: Viewnode -> Double
depthFraction v
  | viewDepth v <= 1 = 0
  | otherwise = fromIntegral (depth v - 1) / fromIntegral (viewDepth v - 1)

-- | Whether it is a folder ('shared/metadata-fields.json').
isFolder :: Viewnode -> Bool
isFolder v = isFolderAtom (viewTables v) (kind v)

-- | Whether the next save detaches it from its parent's list: it
-- carries 'noClaim', the graph warrants it, and its parent reads
-- claims; in a flock folder it must also be a note the folder's
-- viewparent still follows.
pendingDetachment :: Viewnode -> Bool
pendingDetachment v =
  hasAtom "noClaim" (metadata v)
  && warranted
  && readsClaims
  && (fmap kind (parent v) /= Just "flockFolder" || followedByFoldersViewparent)
  where
    t = viewTables v
    view = firstChildLabeled "view" (metadata v)
    warranted = not (maybe False (hasAtom "noWarrant") view
                     || maybe False (hasAtom "ghostWarrant") view
                     || relationshipRemoved)
    relationshipRemoved = case firstChildLabeled "diff" (metadata v) >>= firstChildLabeled "rel" of
      Just (List [Atom "rel", Atom "removed"]) -> True
      _ -> False
    readsClaims = case parent v of
      Nothing -> False
      Just p
        | isFolderAtom t (kind p) ->
            not (folderIsWriteProtected t (kind p))
            && maybe False editableOccurrence (parent p)
        | otherwise -> editableOccurrence p
    followedByFoldersViewparent =
      let inSide = firstChildLabeled "view" (metadata v)
            >>= firstChildLabeled "rels" >>= firstChildLabeled "follows"
            >>= firstChildLabeled "in"
          gens = maybe [] Sexp.children (inSide >>= firstChildLabeled "ancestors")
      in Atom "2" `elem` gens

-- | A node's occurrence that is not write-protected.
editableOccurrence :: Viewnode -> Bool
editableOccurrence v = hasAtom "node" (metadata v) && not (hasAtom "writeProtected" (metadata v))

-- | A folder's change, in the diff view: whether some member carries a
-- change of its relationship to the folder's viewparent, and whether
-- every such change is processed.
data FolderChange = Processed | Unprocessed
  deriving (Eq, Show)

-- | The folder's change, or Nothing when it is no folder or no member
-- carries one.
folderChange :: Viewnode -> Maybe FolderChange
folderChange v
  | not (isFolder v) = Nothing
  | null changes = Nothing
  | Unprocessed `elem` changes = Just Unprocessed
  | otherwise = Just Processed
  where
    changes = mapMaybe membershipChange (children v)

-- | Whether a folder member carries a change of its relationship, and
-- whether it is processed: a '(rel ...)' in its '(diff ...)', or a
-- child that is a '(relRepoMove ...)'. Processed when the '(rel ...)'
-- has a '(processed ...)' naming 'rel' (if its '(leaves ...)' lists
-- 'rel'), and every '(relRepoMove ...)' child has a '(processed ...)'.
membershipChange :: Viewnode -> Maybe FolderChange
membershipChange member
  | not (isJust relChange) && null relRepoMoves = Nothing
  | relProcessed && all movedProcessed relRepoMoves = Just Processed
  | otherwise = Just Unprocessed
  where
    diffPart key m = firstChildLabeled "diff" m >>= firstChildLabeled key
    relChange = diffPart "rel" (metadata member)
    relRepoMoves = [c | c <- children member, isJust (firstChildLabeled "relRepoMove" (metadata c))]
    leavesListRel = maybe False (hasAtom "rel") (diffPart "leaves" (metadata member))
    relProcessed = case relChange of
      Nothing -> True
      Just _ -> case diffPart "processed" (metadata member) of
        Nothing -> False
        Just processed -> not leavesListRel || hasAtom "rel" processed
    movedProcessed c = isJust (diffPart "processed" (metadata c))
