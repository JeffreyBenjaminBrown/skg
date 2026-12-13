-- | The default herald scheme: the heralds as 'docs/heralds.org'
-- describes them, drawn from each headline's metadata. Each kind of
-- headline has its case in 'byKind', which lists what it shows, in
-- order. The Neovim client draws the same heralds from the rule table
-- in 'server/heralds.rs'; both are held to
-- 'tests/shared/herald-rendering-cases.txt'.
--
-- The pieces are there for other schemes to use: 'relationshipHeralds'
-- ("2/5C3 M1 A2"), 'relationHerald' (one relation's), 'propertyCounts'
-- and 'homeRepo' ("⌂:LABEL").
module Skg.Herald.Default
  ( defaultScheme
  , defaultHerald
  , relationshipHeralds
  , relationHerald
  , propertyCounts
  , homeRepo
    -- * For tests
  , defaultText
  ) where

import Data.Maybe (isJust, listToMaybe)
import Data.List (nub)
import Skg.Core.Graph (Gnode (..), Skgrepo (..))
import Skg.Herald.Relationships
import Skg.Herald.Requests
import Skg.Herald.Scheme
import Skg.Herald.Sexp
import Skg.Herald.Styled (Styled)
import qualified Skg.Herald.Styled as S
import Skg.Herald.Tables
import Skg.Herald.Text
import Skg.Herald.View
  (FolderChange (..), Viewnode, folderChange, kindOf, metadata,
   pendingDetachment, viewTables)
import Skg.Lang.Language (Folder (..), IsFolder (..))
import Skg.Lang.Request (Request (..))

defaultScheme :: Scheme
defaultScheme v = pure (defaultHerald v)

-- | The default herald of a headline.
defaultHerald :: Viewnode -> Herald
defaultHerald v = maybe none fromStyled
  (defaultText (viewTables v) (pendingDetachment v) (folderChange v) (metadata v))

-- | Every relation's herald, then the property counts: "2/5C3 M1 A2".
relationshipHeralds :: Viewnode -> Herald
relationshipHeralds v = maybe none fromStyled (relationshipText (viewTables v) (metadata v))

-- | One relation's herald, by the relation's name in
-- 'shared/relations.json': 'relationHerald "contains" v' is "2/5C3".
relationHerald :: String -> Viewnode -> Herald
relationHerald rel v = maybe none fromStyled (relationText (viewTables v) (metadata v) rel)

-- | "A2 I1 F3": how many aliases, extra IDs and flags.
propertyCounts :: Viewnode -> Herald
propertyCounts v = spaced (map fromStyled (propertyCountsText (viewTables v) (metadata v)))

-- | "⌂:LABEL" where a headline's home skgrepo differs from its
-- parent's: LABEL the skgrepo's label, styled as foreign when the user
-- does not own it.
homeRepo :: Viewnode -> Herald
homeRepo v = case [ b | view <- childrenLabeled "view" (metadata v)
                        , Atom "repoBoundary" `elem` children view
                        , b <- [repoBoundary (viewTables v) (metadata v)] ] of
  (Tok text' _ : _) -> fromStyled text'
  [] -> none

-- | A token of a herald: text, and whether it joins the token before it
-- with no space.
data Tok = Tok Styled Bool

-- | The default herald of a headline with metadata SEXP: DETACH when
-- the next save detaches it, CHANGE when it is a folder whose members'
-- relationships changed.
defaultText :: Tables -> Bool -> Maybe FolderChange -> Sexp -> Maybe Styled
defaultText t detach change sexp
  | label sexp /= Just "skg" = Nothing
  | Just folder <- listToMaybe [a | Atom a <- children sexp, isFolderAtom t a]
  , Just c <- change
  , isJust (folderChangedLabel t folder) = Just (changedFolderText t folder c)
  | null toks = Nothing
  | otherwise = Just (joinToks toks)
  where
    obj = List (Atom "skg" : children sexp ++ [Atom "pendingDetachment" | detach])
    toks = positionGlyphs t obj ++ byKind t sexp obj (kindOf sexp)

-- | The tokens, a space between each two but before one that abuts.
joinToks :: [Tok] -> Styled
joinToks = foldl add []
  where
    add out (Tok t abut) = out ++ (if null out || abut then [] else S.plain " ") ++ t

-- | ᗣ on a ghost and on what HEAD alone warrants; ⊥ on what the graph
-- does not relate to its viewparent as its position implies.
positionGlyphs :: Tables -> Sexp -> [Tok]
positionGlyphs t obj =
  say t "ghost" "ghost" "ᗣ" obj
  ++ concat [ say t "ghostWarrant" "ghostWarrant" "ᗣ" view ++ say t "noWarrant" "noWarrant" "⊥" view
            | view <- childrenLabeled "view" obj ]

-- | What each kind of headline shows, after its position glyphs.
byKind :: Tables -> Sexp -> Sexp -> String -> [Tok]
byKind t sexp obj k = case k of
  "node" ->
    abutting t "writeProtected" "writeProtected" "☮" obj
    ++ viewFacts
    ++ inEach "skgRepos" (relRepos t "relRepo" "~")
    ++ inEach "view" (\view -> boundary view ++ echoed view)
    ++ inEach "diff" (\d -> inEach' d "homeSkgrepoMove" (homeMove t) ++ values' d "movedLikeAncestor" "movedLikeAncestor" "Δ⌂=")
    ++ detach
    ++ inEach "editRequest" nodeRequests
    ++ viewRequests t obj ++ twoObjectChanges t obj ++ processedRequests t obj
  "ghost" ->
    abutting t "writeProtected" "ghost" "☮" obj
    ++ inEach "editRequest" (\r -> concatMap (editRequestToks t) [ q | q@RestoreNode <- editRequestsIn r ])
    ++ viewRequests t obj ++ twoObjectChanges t obj ++ processedRequests t obj
  "unknown" -> gnidOnly "Reference to unknown node."
  "restricted" -> gnidOnly "restricted"
  "tombstone" -> say t "tombstone" "tombstone" "something stood here" obj
  "alias" ->
    say t "alias" "alias" "alias" obj
    ++ inEach "skgRepos" (relRepos t "relRepo" "~")
    ++ inEach "editRequest" recordedIn
    ++ detach ++ oneObjectChange "+" "-"
  "id" -> say t "id" "id" "ID" obj ++ detach ++ oneObjectChange "+" "-"
  "flag" ->
    [ tok t "writeProtected" "☮" | _ <- childrenLabeled "flag" obj ]
    ++ inEach "flag" (\f -> concat [ say t "flag" a text' f | (a, text') <- flagWords ])
    ++ oneObjectChange "+" "-"
  "oldText" ->
    inEach "oldText" (\o -> concat [ say t "oldText" a text' o | (a, text') <- oldTextWords ])
    ++ oneObjectChange "+" "-"
  "bodyDiff" -> say t "bodyDiff" "bodyDiff" "body diff" obj
  "homeSkgrepoMove" ->
    inEach "homeSkgrepoMove" (\m -> tok t "homeSkgrepoMove" "⌂" : homeMove t m)
    ++ oneObjectChange "+" "-"
  "relRepoMove" ->
    inEach "relRepoMove" (\m ->
      tok t "relRepoMove" "relationship moved from"
      : concat [ [tok t "relRepoMove_skgrepo" x | x <- valuesOf o] | o <- childrenLabeled "old" m ]
      ++ [ tok t "relRepoMove" "to" | _ <- childrenLabeled "new" m ]
      ++ concat [ [tok t "relRepoMove_skgrepo" x | x <- valuesOf n] | n <- childrenLabeled "new" m ])
    ++ oneObjectChange "+" "-"
  "changesetMarker" ->
    inEach "changesetMarker" (\m -> say t "changesetMarker" "content" "its content changed" m
                                    ++ say t "changesetMarker" "relRepo" "some content relationships changed skgrepo" m)
    ++ oneObjectChange "+" "-"
  "otherChanges" ->
    inEach "otherChanges" (\m ->
      case [ text' | (a, text') <- otherChangesWords, Atom a' <- children m, a' == a ] of
        [] -> []
        texts' -> [Tok (inStyle t "otherChanges" (joinWith "; " texts')) False])
    ++ oneObjectChange "+" "-"
  _ -> case lookup k folderWords of
    Just words' -> [ tok t key text' | (key, text') <- words' ]
    Nothing -> []
  where
    inEach l f = concatMap f (childrenLabeled l obj)
    inEach' o l f = concatMap f (childrenLabeled l o)
    detach = say t "pendingDetachment" "pendingDetachment" "detach" obj
    oneObjectChange added removed = oneObjectChanges t obj added removed ++ processedRequests t obj
    gnidOnly text' =
      say t k k text' obj
      ++ inEach "skgRepos" (relRepos t "relRepo" "~")
      ++ detach
      ++ inEach "editRequest" recordedIn
      ++ oneObjectChanges t obj "~+" "~-" ++ processedRequests t obj
    -- '(view ...)': B for an omitted body, where the relationship
    -- heralds go, ⟳ for a cycle.
    viewFacts = concat
      [ abutting t "omittedBody" "omittedBody" "B" view
        ++ (if i == (0 :: Int) && relsHere then maybe [] (\r -> [Tok r False]) (relationshipText t sexp) else [])
        ++ say t "cycle" "cycle" "⟳" view
      | (i, view) <- zip [0 ..] (childrenLabeled "view" obj)
      , let relsHere = any (\l -> isJust (firstChildLabeled l view)) ["rels", "props"] ]
    -- "⌂:LABEL", or a bare ⌂ when the metadata names no skgrepo.
    boundary view
      | hasRepo = [ repoBoundary t sexp | Atom "repoBoundary" `elem` children view ]
      | otherwise = say t "repoBoundary" "repoBoundary" "⌂" view
    hasRepo = isJust (nodeRepo sexp)
    echoed view =
      [ Tok (inStyle t "echoed" ("≡" ++ concat ["?" | Atom "unreachable" <- children e])) False
      | e <- childrenLabeled "echoed" view ]
    values' o key l prefix =
      concat [ [tok t key (prefix ++ x) | x <- valuesOf f] | f <- childrenLabeled l o ]
    nodeRequests r = concatMap (editRequestToks t) (filter (/= RestoreNode) (editRequestsIn r))
    recordedIn r = concatMap (editRequestToks t) [ q | q@(RecordIn _) <- editRequestsIn r ]

-- | What an edit request shows.
editRequestToks :: Tables -> Request -> [Tok]
editRequestToks t r = case r of
  Delete -> [ tok t "delete" "request:delete" ]
  Merge (Gnode x) -> [ tok t "merge" ("request:merge:" ++ x) ]
  RestoreMembership -> [ tok t "restoreRel" "request:restore membership" ]
  StripAttribution -> [ tok t "stripAttribution" "request:strip attribution" ]
  RecordIn (Skgrepo x) -> [ tok t "editRequest_relRepo" ("request:~" ++ x) ]
  Flag _ True -> [ tok t "editRequest_flag" "request:no search matching" ]
  Flag _ False -> [ tok t "editRequest_flag" "request:search matching" ]
  RestoreNode -> [ tok t "restoreNode" "request:restore node" ]
  _ -> []

-- | The words of each folder, each (STYLE KEY, TEXT).
folderWords :: [(String, [(String, String)])]
folderWords =
  [ ("aliasFolder", [("aliasFolder", "aliases")])
  , ("hiddenInFollowPartnerFolder",
      [ ("writeProtected", "☮"), ("hiddenInFollowPartnerFolder", "It contains these, but")
      , ("hiddenInFollowPartnerFolder_hider", "c"), ("hiddenInFollowPartnerFolder", "hides them.") ])
  , ("hiddenByFollowerFolder",
      [ ("writeProtected", "☮"), ("hiddenByFollowerFolder_hider", "a")
      , ("hiddenByFollowerFolder", "hides these, which")
      , ("hiddenByFollowerFolder_container", "c"), ("hiddenByFollowerFolder", "contains.") ])
  , ("hiddenOutsideOfFollowPartnersFolder",
      [ ("hiddenOutsideOfFollowPartnersFolder_hider", "b")
      , ("hiddenOutsideOfFollowPartnersFolder", "hides these, but no follow partner shown contains them.") ])
  , ("flockFolder", [("flockFolder", "Its mirrors are these.")])
  , ("mirroredContentFolder", [("mirroredContentFolder", "Its mirrors contain these.")])
  , ("hiddenMirroredContentFolder",
      [ ("hiddenMirroredContentFolder_hider", "b")
      , ("hiddenMirroredContentFolder", "hides these, which its mirrors contain.") ])
  , writeProtectedFolder "integratedElsewhereFolder" "It contains these, and you keep them elsewhere."
  , writeProtectedFolder "integratedMirroredContentFolder" "Its mirrors contain these, and you keep them elsewhere."
  , writeProtectedFolder "hiddenFolder" "the nodes it hides, each with its containerward forest"
  , writeProtectedFolder "hiderFolder" "These hide it from their followers."
  , writeProtectedFolder "containerFolder" "These also contain it."
  , writeProtectedFolder "mentionerFolder" "These mention it."
  , writeProtectedFolder "acquiredByFolder" "it was acquired by"
  , writeProtectedFolder "acquiredFolder" "it acquired"
    -- A section the user wrote into another owner's node.
  , writeProtectedFolder "illegalEditFolder" "ILLEGAL EDIT TO FOREIGN NODE"
  , ("idFolder", [("idFolder", "IDs")])
  , writeProtectedFolder "flagsFolder" "flags" ]
  where
    writeProtectedFolder folder text' = (folder, [("writeProtected", "☮"), (folder, text')])

flagWords, oldTextWords, otherChangesWords :: [(String, String)]
flagWords =
  [ ("hadId", "had ID before import")
  , ("wasOverloaded", "was overloaded during org-roam import")
  , ("noSearchMatching", "no search matching") ]
oldTextWords =
  [ ("titleAndBody", "old title and body"), ("title", "old title"), ("body", "old body") ]
otherChangesWords =
  [ ("sectionMove", "its text moved between a private and a public section")
  , ("attributionChange", "its attribution changed")
  , ("aliasSkgrepoMove", "an alias moved to another skgrepo")
  , ("contentOrder", "its content was reordered")
  , ("followsOrder", "its followers were reordered")
  , ("hiddenOrder", "the nodes it hides were reordered")
  , ("aliasOrder", "its aliases were reordered")
  , ("idOrder", "its IDs were reordered")
  , ("flagOrder", "its flags were reordered")
  , ("otherInFile", "something else in its file changed") ]

-- | "~NAME" in KEY's style for each '(relRepo NAME)' in FORM, after PREFIX.
relRepos :: Tables -> String -> String -> Sexp -> [Tok]
relRepos t key prefix form =
  concat [ [tok t key (prefix ++ x) | x <- valuesOf r] | r <- childrenLabeled "relRepo" form ]

-- | A home skgrepo move's "-OLD" and "+NEW".
homeMove :: Tables -> Sexp -> [Tok]
homeMove t m =
  concat [ [tok t "homeSkgrepoMove_skgrepo" ('-' : x) | x <- valuesOf o] | o <- childrenLabeled "old" m ]
  ++ concat [ [tok t "homeSkgrepoMove_skgrepo" ('+' : x) | x <- valuesOf n] | n <- childrenLabeled "new" m ]

-- | "⌂:LABEL", the label of the headline's home skgrepo, styled as
-- foreign when the user does not own it; on an attributed follower
-- "⌂:<LABEL/ORIGINAL>", ORIGINAL its original's skgrepo's label, then
-- "?" when the attribution is unverified.
repoBoundary :: Tables -> Sexp -> Tok
repoBoundary t sexp = Tok (homePart ++ originalPart) False
  where
    repo = maybe "" id (nodeRepo sexp)
    foreignStyle r = if isForeignSkgrepo t r then "foreignSkgrepo" else "repoBoundary"
    attribution = firstChildLabeled "view" sexp >>= firstChildLabeled "attribution"
    homePart = inStyle t (foreignStyle repo)
      ("⌂:" ++ (if isJust attribution then "<" else "") ++ skgrepoLabel t repo)
    originalPart = case attribution of
      Just a | (name : rest) <- children a ->
        inStyle t (foreignStyle (princ name))
          ("/" ++ skgrepoLabel t (princ name)
           ++ (if Atom "unverified" `elem` rest then "?" else "") ++ ">")
      _ -> []

nodeRepo :: Sexp -> Maybe String
nodeRepo sexp = do
  repos <- firstChildLabeled "skgRepos" sexp
  form <- firstChildLabeled "nodeRepo" repos
  value <- listToMaybe (children form)
  Just (princ value)

-- | The diff view's facts on a headline with one diff object, its
-- existence: ADDED or REMOVED, then ✓ when processed.
oneObjectChanges :: Tables -> Sexp -> String -> String -> [Tok]
oneObjectChanges t obj added removed = concat
  [ existence d "node" ++ existence d "rel"
    ++ [ Tok (inStyle t "processed" "✓") True | _ <- childrenLabeled "processed" d ]
  | d <- childrenLabeled "diff" obj ]
  where
    existence d object = concat
      [ say t "existence" "added" added o ++ say t "removedExistence" "removed" removed o
      | o <- childrenLabeled object d ]

-- | A node's or a ghost's diff facts: its existence (∃+ ∃-), Δ when its
-- other properties changed, ✓ when processed, then its relationship to
-- its viewparent (~+ ~-) and its ✓.
twoObjectChanges :: Tables -> Sexp -> [Tok]
twoObjectChanges t obj = concat
  [ concat [ say t "existence" "added" "∃+" o ++ say t "removedExistence" "removed" "∃-" o
           | o <- childrenLabeled "node" d ]
    ++ concat [ say t "properties" "changed" "Δ" p | p <- childrenLabeled "properties" d ]
    ++ concat [ abutting t "processed" "node" "✓" p | p <- childrenLabeled "processed" d ]
    ++ concat [ say t "existence" "added" "~+" o ++ say t "removedExistence" "removed" "~-" o
              | o <- childrenLabeled "rel" d ]
    ++ concat [ abutting t "processed" "rel" "✓" p | p <- childrenLabeled "processed" d ]
  | d <- childrenLabeled "diff" obj ]

-- | The processed request inside '(editRequest ...)':
-- "request:processed:node", and so on.
processedRequests :: Tables -> Sexp -> [Tok]
processedRequests t obj = concat
  [ request "processedRequest" "processed" "request:processed" r
    ++ request "unprocessedRequest" "unprocessed" "request:unprocessed" r
  | r <- childrenLabeled "editRequest" obj ]
  where
    request key l prefix r = concat
      [ case [ prefix ++ ":" ++ o | o <- ["node", "rel", "newContent", "newOutward"]
                                   , Atom o' <- children p, o' == o ] of
          [] -> [tok t key prefix]
          named -> [tok t key n | n <- named]
      | p <- childrenLabeled l r ]

-- | The view requests: "req:folder:NAME", "req:flags", "req:editable", ...
viewRequests :: Tables -> Sexp -> [Tok]
viewRequests t obj =
  [ tok t "viewRequests" w | r <- childrenLabeled "viewRequests" obj
                           , w <- nub (concatMap shown (viewRequestsIn r)) ]
  where
    -- Folders that share a metadata name (the hiders and the hidden,
    -- "hides") were asked for once, and are shown once.
    shown q = case q of
      ShowFolder (Folder f) -> case metadataName f of
        Just "flags" -> ["req:flags"]
        Just x -> ["req:folder:" ++ x]
        Nothing -> []
      MakeEditable -> ["req:editable"]
      MakeWriteProtected -> ["req:write-protected"]
      WriteProtectSubtree -> ["req:write-protected-subtree"]
      _ -> []

-- | The herald of a folder shown because a member's relationship
-- changed: its ☮ when it is write-protected, its changed label, then ✓
-- when every such change is processed.
changedFolderText :: Tables -> String -> FolderChange -> Styled
changedFolderText t folder change =
  (if folderIsWriteProtected t folder then inStyle t "writeProtected" "☮" ++ S.plain " " else [])
  ++ inStyle t folder (maybe "" id (folderChangedLabel t folder))
  ++ (if change == Processed then inStyle t "processed" "✓" else [])

-- | TEXT, in KEY's style, once for each atom A in FORM.
say :: Tables -> String -> String -> String -> Sexp -> [Tok]
say t key a text' form = [ tok t key text' | Atom a' <- children form, a' == a ]

-- | As 'say', each token joining the one before it with no space.
abutting :: Tables -> String -> String -> String -> Sexp -> [Tok]
abutting t key a text' form = [ Tok (inStyle t key text') True | Atom a' <- children form, a' == a ]

tok :: Tables -> String -> String -> Tok
tok t key text' = Tok (inStyle t key text') False

-- | TEXT in the style 'node_heralds' gives KEY, or plain.
inStyle :: Tables -> String -> String -> Styled
inStyle t key text' = maybe (S.plain text') (`S.styled` text') (nodeHeraldStyle t key)

-- | The values of a form, as text.
valuesOf :: Sexp -> [String]
valuesOf = map princ . children

princ :: Sexp -> String
princ (Atom a) = a
princ (Str a) = a
princ (List items) = "(" ++ unwords (map princ items) ++ ")"

joinWith :: String -> [String] -> String
joinWith _ [] = ""
joinWith sep (x : xs) = x ++ concatMap (sep ++) xs
