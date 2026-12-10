-- | What a scheme knows besides a headline's metadata: the tables of
-- 'shared/' (herald styles, relations, metadata fields) as the server
-- was built with them, and the skgrepo labels of its config. The
-- server hands them to the script once, when it starts it.
module Skg.Herald.Tables
  ( Tables (..)
  , SkgrepoLabel (..)
  , tablesFrom
  , nodeHeraldStyle
  , relationshipStyle
  , sideTier
  , floorStyle
  , maxTier
  , relationsInDisplayOrder
  , relationLetter
  , folderChangedLabel
  , folderIsWriteProtected
  , isFolderAtom
  , skgrepoLabel
  , isForeignSkgrepo
  ) where

import Data.List (elemIndex, sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Skg.Herald.Json
import Skg.Herald.Styled (Style)

data SkgrepoLabel = SkgrepoLabel
  { labelRepo :: String
  , labelText :: String
  , labelForeign :: Bool
  } deriving (Eq, Show)

data Tables = Tables
  { heraldStyles   :: Json -- ^ 'shared/herald-styles.json'
  , relations      :: Json -- ^ 'shared/relations.json'
  , metadataFields :: Json -- ^ 'shared/metadata-fields.json'
  , skgrepoLabels  :: [SkgrepoLabel]
  }

-- | The tables from the files of 'shared/', by name, and the labels.
tablesFrom :: [(String, String)] -> [SkgrepoLabel] -> Either String Tables
tablesFrom files labels = do
  styles <- file "herald-styles.json"
  rels <- file "relations.json"
  fields <- file "metadata-fields.json"
  Right (Tables styles rels fields labels)
  where
    file name = case lookup name files of
      Nothing -> Left ("the server sent no " ++ name)
      Just body -> either (\err -> Left (name ++ ": " ++ err)) Right (parseJson body)

-- | The style 'node_heralds' gives KEY.
nodeHeraldStyle :: Tables -> String -> Maybe Style
nodeHeraldStyle t key = path ["node_heralds", key] (heraldStyles t) >>= text

-- | A style named in 'relationship_heralds' ("letter", "birth_letter", ...).
relationshipStyle :: Tables -> String -> Style
relationshipStyle t key =
  fromMaybe "normal" (path ["relationship_heralds", key] (heraldStyles t) >>= text)

-- | The tier of a relation's side ("in", "out", "in_substantive", ...).
sideTier :: Tables -> String -> String -> Style
sideTier t rel key =
  fromMaybe "normal" (path ["relationship_heralds", "side_tiers", rel, key] (heraldStyles t) >>= text)

-- | The floor named KEY ("ancestor_a", "ancestor_b_and_higher").
floorStyle :: Tables -> String -> Style
floorStyle t key =
  fromMaybe "normal" (path ["relationship_heralds", "floors", key] (heraldStyles t) >>= text)

-- | The greater of two tiers, by 'tier_order'.
maxTier :: Tables -> Style -> Style -> Style
maxTier t a b =
  let order = maybe [] texts (field "tier_order" (heraldStyles t))
  in if elemIndex a order > elemIndex b order then a else b

-- | The relations' names, in display order.
relationsInDisplayOrder :: Tables -> [String]
relationsInDisplayOrder t =
  map fst (sortOn snd (mapMaybe entry (relationList t)))
  where
    entry r = do
      name <- field "name" r >>= text
      JNumber position <- field "display_position" r
      Just (name, position)

relationList :: Tables -> [Json]
relationList t = case field "relations" (relations t) of
  Just (JArray rs) -> rs
  _ -> []

-- | A relation's letter, "?" for one the table lacks.
relationLetter :: Tables -> String -> String
relationLetter t name = fromMaybe "?" (lookup name
  [ (n, l) | r <- relationList t
           , Just n <- [field "name" r >>= text]
           , Just l <- [field "letter" r >>= text] ])

-- | The label of a folder the diff view shows because a member's
-- relationship changed ('folder_heralds', 'changed_labels').
folderChangedLabel :: Tables -> String -> Maybe String
folderChangedLabel t folder =
  path ["folder_heralds", "changed_labels", folder] (heraldStyles t) >>= text

-- | Whether a folder's label carries ☮ ('folder_heralds', 'write_protected').
folderIsWriteProtected :: Tables -> String -> Bool
folderIsWriteProtected t folder =
  folder `elem` maybe [] texts (path ["folder_heralds", "write_protected"] (heraldStyles t))

-- | Whether ATOM names a folder: a kind 'folder' of 'metadata-fields.json'.
isFolderAtom :: Tables -> String -> Bool
isFolderAtom t atom = case field "kinds" (metadataFields t) of
  Just (JArray kinds) -> any folderKind kinds
  _ -> False
  where
    folderKind kind = (field "kind" kind >>= text) == Just "folder"
                      && atom `elem` maybe [] texts (field "atoms" kind)

-- | A skgrepo's label: its abbreviation, or else its name; the name
-- itself when the config lacks it.
skgrepoLabel :: Tables -> String -> String
skgrepoLabel t repo =
  maybe repo labelText (lookupLabel t repo)

-- | Whether the user does not own a skgrepo. One the config lacks
-- counts as foreign, unless the table is empty.
isForeignSkgrepo :: Tables -> String -> Bool
isForeignSkgrepo t repo = case lookupLabel t repo of
  Just l -> labelForeign l
  Nothing -> not (null (skgrepoLabels t))

lookupLabel :: Tables -> String -> Maybe SkgrepoLabel
lookupLabel t repo = case filter ((== repo) . labelRepo) (skgrepoLabels t) of
  (l : _) -> Just l
  [] -> Nothing
