-- | The requests a headline's metadata carries, read as skg's
-- language says them ('Skg.Lang.Request', in dsl/): the edit requests
-- of an '(editRequest ...)' form and the view requests of a
-- '(viewRequests ...)' form. The heralds draw from these values, so
-- the requests the heralds know and the requests the language knows
-- are one list.
module Skg.Herald.Requests
  ( MetadataFolder (..)
  , editRequestsIn
  , viewRequestsIn
  ) where

import Skg.Core.Graph (Gnode (..), Skgrepo (..))
import Skg.Herald.Sexp
import Skg.Lang.Language (Folder (..), IsFolder (..))
import Skg.Lang.Request (Request (..))

-- | A folder a view request names, as the metadata names it: by its
-- wire name, or the flags folder, which has a request of its own.
data MetadataFolder = MetadataFolder String | FlagsFolder
  deriving (Eq, Show)

instance IsFolder MetadataFolder where
  folderTitle :: MetadataFolder -> String
  folderTitle f = case f of
    MetadataFolder name -> name
    FlagsFolder -> "flags"

-- | The edit requests an '(editRequest ...)' form holds, in the order
-- the heralds show them.
editRequestsIn :: Sexp -> [Request]
editRequestsIn r =
  [ Delete | has "delete" ]
  ++ [ Merge (Gnode x) | x <- valuesLabeled "merge" ]
  ++ [ RestoreMembership | has "restoreRel" ]
  ++ [ StripAttribution | has "stripAttribution" ]
  ++ [ RecordIn (Skgrepo x) | x <- valuesLabeled "relRepo" ]
  ++ [ Flag name b
     | f <- childrenLabeled "flag" r
     , let atoms = [ a | Atom a <- children f ]
           name = case filter (`notElem` ["true", "false"]) atoms of
             n : _ -> n
             [] -> ""
     , b <- [ True | "true" `elem` atoms ] ++ [ False | "false" `elem` atoms ] ]
  ++ [ RestoreNode | has "restoreNode" ]
  where
    has a = not (null [ () | Atom a' <- children r, a' == a ])
    valuesLabeled l = [ text v | f <- childrenLabeled l r, v <- children f ]

-- | The view requests a '(viewRequests ...)' form holds, in the order
-- the heralds show them.
viewRequestsIn :: Sexp -> [Request]
viewRequestsIn r =
  [ ShowFolder (Folder (MetadataFolder (text x))) | f <- childrenLabeled "folder" r, x <- children f ]
  ++ [ ShowFolder (Folder FlagsFolder) | has "flags" ]
  ++ [ MakeEditable | has "editableView" ]
  ++ [ MakeWriteProtected | has "writeProtectedView" ]
  ++ [ WriteProtectSubtree | has "writeProtectedSubtreeView" ]
  where
    has a = not (null [ () | Atom a' <- children r, a' == a ])

-- | An atom or string, as text; a list, as it is written.
text :: Sexp -> String
text (Atom a) = a
text (Str a) = a
text (List items) = "(" ++ unwords (map text items) ++ ")"
