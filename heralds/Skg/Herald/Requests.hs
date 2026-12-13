-- | The requests a headline's metadata carries, read as skg's
-- language says them ('Skg.Lang.Request', in dsl/): the edit requests
-- of an '(editRequest ...)' form and the view requests of a
-- '(viewRequests ...)' form. The heralds draw from these values, so
-- the requests the heralds know and the requests the language knows
-- are one list.
module Skg.Herald.Requests
  ( editRequestsIn
  , viewRequestsIn
  ) where

import Skg.Core.Graph (Gnode (..), Skgrepo (..))
import Skg.Herald.Sexp
import Skg.Lang.Content (foldersNamed)
import Skg.Lang.Request (Request (..))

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
-- the heralds show them. A folder is named as the metadata names it
-- ('Skg.Lang.Language.metadataName'), and the flags folder by a request
-- of its own; a name no folder of skg's has is dropped.
viewRequestsIn :: Sexp -> [Request]
viewRequestsIn r =
  [ ShowFolder f | x <- childrenLabeled "folder" r, n <- children x, f <- foldersNamed (text n) ]
  ++ [ ShowFolder f | has "flags", f <- foldersNamed "flags" ]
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
