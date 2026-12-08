-- | The default herald scheme: the heralds as 'docs/heralds.org'
-- describes them. Its rule table ('defaultTable') was
-- 'herald_rule_table' in 'server/heralds.rs', which still serves it to
-- the Neovim client; a test holds the two equal.
module Skg.Herald.Default
  ( defaultScheme
  , defaultTable
  , heraldsByTable
  , withRepoBoundaryLabel
  , changedFolderText
  , relsSentinel
  ) where

import Data.Maybe (isJust, listToMaybe)
import Skg.Herald.Lens
import Skg.Herald.Relationships
import Skg.Herald.Rule
import Skg.Herald.Scheme
import Skg.Herald.Sexp
import Skg.Herald.Styled
import Skg.Herald.Tables

-- | The default scheme: 'heraldsByTable' with 'defaultTable'.
defaultScheme :: Scheme
defaultScheme = heraldsByTable defaultTable

-- | A scheme that draws a headline by a rule table, as the default
-- does: a changed folder by its changed label ('changedFolderText');
-- anything else by the table, after the skgrepo labels are put in its
-- 'repoBoundary' ('withRepoBoundaryLabel') and 'pendingDetachment'
-- beside its parts when the context says so, with the relationship
-- heralds ('relationshipHeralds') where the table emits 'relsSentinel'.
heraldsByTable :: Rule -> Scheme
heraldsByTable table t (Headline sexp context)
  | label sexp /= Just "skg" = Nothing
  | Just folder <- folderAtom, Just change <- contextFolderChange context
  , isJust (folderChangedLabel t folder) =
      Just (changedFolderText t folder change)
  | null spliced = Nothing
  | otherwise = Just (tokensText spliced)
  where
    spliced = splice tokens
    folderAtom = listToMaybe [a | Atom a <- children sexp, isFolderAtom t a]
    lensed = appendIf (contextPendingDetachment context) (Atom "pendingDetachment")
                      (withRepoBoundaryLabel t sexp)
    tokens = applyTable (nodeHeraldStyle t) table lensed
    rels = relationshipHeralds t sexp
    -- The first sentinel becomes the relationship heralds (or nothing),
    -- and any other is dropped: a headline with both '(rels ...)' and
    -- '(props ...)' emits two.
    splice = go False
      where
        go _ [] = []
        go done (tok : rest)
          | unstyledText (tokenText tok) /= relsSentinel = tok : go done rest
          | done = go done rest
          | otherwise = maybe [] (\r -> [Token r False]) rels ++ go True rest

appendIf :: Bool -> Sexp -> Sexp -> Sexp
appendIf True extra (List items) = List (items ++ [extra])
appendIf _ _ sexp = sexp

-- | The placeholder token the table's 'rels' and 'props' rules emit,
-- where the relationship heralds go.
relsSentinel :: String
relsSentinel = "__RELS_SPANS__"

-- | The metadata with the atom 'repoBoundary' in its '(view ...)'
-- replaced by '(repoBoundary (HOME LABEL))': LABEL the label of its
-- nodeRepo, and HOME 'home', or 'foreignHome' when the user does not
-- own that skgrepo. On an attributed follower, whose '(view ...)' holds
-- '(attribution NAME [unverified])', it is '(repoBoundary (HOME
-- "<LABEL") (ORIGINAL "/ORIG>"))': ORIG NAME's label, then "?" when
-- unverified, and ORIGINAL 'original' or 'foreignOriginal'. A headline
-- naming no nodeRepo keeps the bare atom, which shows "⌂".
withRepoBoundaryLabel :: Tables -> Sexp -> Sexp
withRepoBoundaryLabel t sexp = case nodeRepo of
  Nothing -> sexp
  Just repo -> mapView repo sexp
  where
    nodeRepo = do
      repos <- firstChildLabeled "skgRepos" sexp
      form <- firstChildLabeled "nodeRepo" repos
      value <- listToMaybe (children form)
      Just (princ value)
    mapView repo (List items) = List (map (viewPart repo) items)
    mapView _ other = other
    viewPart repo part@(List (Atom "view" : facts)) =
      let attribution = firstChildLabeled "attribution" part
          home = if isForeignSkgrepo t repo then "foreignHome" else "home"
          homeLabel = skgrepoLabel t repo
          parts = case attribution of
            Just a | (name : rest) <- children a ->
              [ List [Atom home, Str ("<" ++ homeLabel)]
              , List [ Atom (if isForeignSkgrepo t (princ name) then "foreignOriginal" else "original")
                     , Str ("/" ++ skgrepoLabel t (princ name)
                            ++ (if Atom "unverified" `elem` rest then "?" else "") ++ ">") ] ]
            _ -> [List [Atom home, Str homeLabel]]
      in List (Atom "view" : map (\fact -> if fact == Atom "repoBoundary"
                                            then List (Atom "repoBoundary" : parts)
                                            else fact) facts)
    viewPart _ part = part
    princ (Atom a) = a
    princ (Str a) = a
    princ other = renderSexp other

-- | The herald of FOLDER, shown because a member's relationship
-- changed: its ☮ when it is write-protected, its changed label styled
-- as its ordinary one, then ✓ when every such change is processed.
changedFolderText :: Tables -> String -> FolderChange -> Styled
changedFolderText t folder change =
  (if folderIsWriteProtected t folder
     then styledBy "writeProtected" "☮" ++ plain " " else [])
  ++ styledBy folder (maybe "" id (folderChangedLabel t folder))
  ++ (if change == Processed then styledBy "processed" "✓" else [])
  where
    styledBy key text' = case nodeHeraldStyle t key of
      Just style -> styled style text'
      Nothing -> plain text'

-- | The table, in presentation order: a token emitted by a rule
-- earlier in it is shown first, whatever the order of the metadata.
defaultTable :: Rule
defaultTable = root
  [ [ vac "focused", vac "folded", vac "bodyFolded"
    , vac "vnid" ] -- the viewnode ID starts every wrapper
  , positionGlyphRules
  , [ leaf "aliasFolder" "aliases"
    , leaf "alias" "alias"
      -- An alias's stored relRepo is a derived fact. A requested
      -- replacement lives under editRequest, so the two can be shown
      -- side by side.
    , when ["alias"]
        [ rule "skgRepos" [ crule "relRepo" [ anyR [s "~", It] ] ]
        , rule "editRequest"
            [ cruleStyledAs "editRequest_relRepo" "relRepo" [ anyR [s "request:~", It] ] ] ] ]
    -- The write-protected folders carry ☮ ("cannot be changed from
    -- here"); the editable ones (flockFolder,
    -- hiddenOutsideOfFollowPartnersFolder, mirroredContentFolder,
    -- hiddenMirroredContentFolder, aliasFolder) do not. The compound
    -- folders name the notes whose hides they show by their ancestor
    -- letters, styled apart from the words around them.
  , [ leafStyledAs "writeProtected" "hiddenInFollowPartnerFolder" "☮"
    , leaf "hiddenInFollowPartnerFolder" "It contains these, but"
    , leafStyledAs "hiddenInFollowPartnerFolder_hider" "hiddenInFollowPartnerFolder" "c"
    , leaf "hiddenInFollowPartnerFolder" "hides them."
      -- Under a follower as such, what it hides of the note's content:
      -- the follower is the folder's viewparent, 'a', and the note
      -- three generations up, 'c'.
    , leafStyledAs "writeProtected" "hiddenByFollowerFolder" "☮"
    , leafStyledAs "hiddenByFollowerFolder_hider" "hiddenByFollowerFolder" "a"
    , leaf "hiddenByFollowerFolder" "hides these, which"
    , leafStyledAs "hiddenByFollowerFolder_container" "hiddenByFollowerFolder" "c"
    , leaf "hiddenByFollowerFolder" "contains."
    , leafStyledAs "hiddenOutsideOfFollowPartnersFolder_hider" "hiddenOutsideOfFollowPartnersFolder" "b"
    , leaf "hiddenOutsideOfFollowPartnersFolder" "hides these, but no follow partner shown contains them."
    , leaf "flockFolder" "Its mirrors are these."
    , leaf "mirroredContentFolder" "Its mirrors contain these."
    , leafStyledAs "hiddenMirroredContentFolder_hider" "hiddenMirroredContentFolder" "b"
    , leaf "hiddenMirroredContentFolder" "hides these, which its mirrors contain." ]
  , writeProtectedLeaves "integratedElsewhereFolder" "It contains these, and you keep them elsewhere."
  , writeProtectedLeaves "integratedMirroredContentFolder" "Its mirrors contain these, and you keep them elsewhere."
  , writeProtectedLeaves "hiddenFolder" "It hides these from its followers."
  , writeProtectedLeaves "hiderFolder" "These hide it from their followers."
  , writeProtectedLeaves "containerFolder" "These also contain it."
  , writeProtectedLeaves "mentionerFolder" "These mention it."
  , writeProtectedLeaves "acquiredByFolder" "it was acquired by"
  , writeProtectedLeaves "acquiredFolder" "it acquired"
    -- A section the user wrote into another owner's node: shown under
    -- the node, never part of it.
  , writeProtectedLeaves "illegalEditFolder" "ILLEGAL EDIT TO FOREIGN NODE"
  , [ leaf "idFolder" "IDs"
    , leaf "id" "ID"
    , when ["alias", "id"] [pendingDetachmentRule] ]
  , writeProtectedLeaves "flagsFolder" "flags"
  , [ -- A flag row is write-protected too: one rule emits its ☮, the
      -- other its text.
      cruleStyledAs "writeProtected" "flag" [ anyR [s "☮"] ]
    , crule "flag"
        [ rule "hadId" [s "had ID before import"]
        , rule "wasOverloaded" [s "was overloaded during org-roam import"]
        , rule "noSearchMatching" [s "no search matching"] ] ]
  , diffViewPropertyRules
    -- The diff view's facts on a property member: + and - for its
    -- existence in its folder, ✓ when processed, then its processed
    -- request.
  , [ when kindsWhoseDiffHasOneObject
        (changeFactRulesForOneObject "+" "-" ++ processedRequestRules) ]
  , [ -- One kind of tombstone, which says only that something stood here.
      crule "tombstone" [s "something stood here"]
    , gnidOnlyVognodeRule "unknown" "Reference to unknown node."
      -- A node the skgrepo restriction keeps out, which a visible
      -- record names: nothing of it shows but this.
    , gnidOnlyVognodeRule "restricted" "restricted"
      -- A ghost is write-protected: its ☮ abuts its ᗣ. Its two objects
      -- are its existence (∃-) and its relationship to its viewparent.
    , when ["ghost"]
        ( [ leafAbutStyledAs "writeProtected" "ghost" "☮"
          , vac "gnid"
          , rule "skgRepos" [vac "nodeRepo"]
          , rule "editRequest" [leaf "restoreNode" "restore node"]
          , viewRequestRules ]
          ++ changeFactRulesForTwoObjects ++ processedRequestRules )
    , when ["node"] (nodeRules ++ changeFactRulesForTwoObjects ++ processedRequestRules) ] ]
  where
    root groups = Rule Nothing Nothing [] (Just "skg") False (concat groups)

nodeRules :: [Child]
nodeRules =
  [ vac "node"
  , vac "gnid"
    -- A child that does not claim membership carries 'noClaim'; it
    -- has no glyph of its own.
  , vac "noClaim"
    -- ABUT, so the ☮ rides the position glyphs before it.
  , leafAbut "writeProtected" "☮"
  , rule "view"
      [ -- On a write-protected node whose body the rendering hides;
        -- ABUT, so the B rides the ☮.
        leafAbut "omittedBody" "B"
        -- The relationship heralds are per-character styled spans the
        -- rules cannot style, so these rules only position them, with
        -- the sentinel 'heraldsByTable' replaces.
      , rule "rels" [ anyR [s relsSentinel] ]
      , rule "props" [ anyR [s relsSentinel] ]
      , vac "birth"
      , leaf "cycle" "⟳" ]
    -- inPlaceOf shows as a crucial ĥ inside the K token
    -- ('relationshipHeralds'); its ID is save metadata, never shown.
  , vac "inPlaceOf"
  , rule "skgRepos"
      [ vac "nodeRepo"
        -- A derived fact: "~" and the skgrepo name, just before the ⌂
        -- of repoBoundary below.
      , crule "relRepo" [ anyR [s "~", It] ] ]
  , rule "view"
      [ -- '(repoBoundary (home LABEL))' shows "⌂:LABEL", and with an
        -- original "⌂:<LABEL/ORIGINAL>" ('withRepoBoundaryLabel'); one
        -- token, each part in its own style. The bare atom shows "⌂".
        vac "attribution"
      , intercStyledAs "repoBoundary" "" "repoBoundary"
          [ cruleStyledAs "repoBoundary" "home" [ anyR [s "⌂", It] ]
          , cruleStyledAs "foreignSkgrepo" "foreignHome" [ anyR [s "⌂", It] ]
          , cruleStyledAs "repoBoundary" "original" [ anyR [It] ]
          , cruleStyledAs "foreignSkgrepo" "foreignOriginal" [ anyR [It] ] ]
      , leaf "repoBoundary" "⌂"
        -- The note echoes its followee's title or body: "≡", and "≡?"
        -- where that text is unreachable here.
      , crule "echoed" [ s "≡", vac "title", vac "body", rule "unreachable" [s "?"] ] ]
  , rule "diff"
      [ -- The skgrepo-changes buffer: "-OLD +NEW", then "Δ⌂=a" when the
        -- nearest moved ancestor (here a) moved the same way.
        rule "homeSkgrepoMove"
          [ cruleStyledAs "homeSkgrepoMove_skgrepo" "old" [ s "-", anyR [It] ]
          , cruleStyledAs "homeSkgrepoMove_skgrepo" "new" [ s "+", anyR [It] ] ]
      , crule "movedLikeAncestor" [ anyR [s "Δ⌂=", It] ] ]
  , pendingDetachmentRule
  , rule "editRequest"
      [ leaf "delete" "delete"
      , crule "merge" [ anyR [s "merge:", It] ]
      , leaf "restoreRel" "restore membership"
      , leaf "stripAttribution" "request:strip attribution"
      , cruleStyledAs "editRequest_relRepo" "relRepo" [ anyR [s "request:~", It] ]
      , cruleStyledAs "editRequest_flag" "flag"
          [ vac "noSearchMatching"
          , rule "true" [s "request:no search matching"]
          , rule "false" [s "request:search matching"] ] ]
  , viewRequestRules ]

-- | ☮ in the style of a write-protected node, then the label's text.
writeProtectedLeaves :: String -> String -> [Child]
writeProtectedLeaves l t = [leafStyledAs "writeProtected" l "☮", leaf l t]

-- | ᗣ on a ghost and on what HEAD alone warrants; ⊥ on what the graph
-- does not relate to its viewparent as its position implies.
positionGlyphRules :: [Child]
positionGlyphRules =
  [ leaf "ghost" "ᗣ"
  , rule "view" [leaf "ghostWarrant" "ᗣ", leaf "noWarrant" "⊥"] ]

-- | A detached child, which the next save takes out of its parent's
-- list: the context says so ('contextPendingDetachment').
pendingDetachmentRule :: Child
pendingDetachmentRule = leaf "pendingDetachment" "detach"

viewRequestRules :: Child
viewRequestRules = crule "viewRequests"
  [ rule "folder" [ anyR [s "req:folder:", It] ]
  , rule "flags" [s "req:flags"]
  , rule "editableView" [s "req:editable"]
  , rule "writeProtectedView" [s "req:write-protected"]
  , rule "writeProtectedSubtreeView" [s "req:write-protected-subtree"] ]

-- | The diff view's properties, each a label.
diffViewPropertyRules :: [Child]
diffViewPropertyRules =
  [ crule "oldText"
      [ rule "titleAndBody" [s "old title and body"]
      , rule "title" [s "old title"]
      , rule "body" [s "old body"] ]
  , leaf "bodyDiff" "body diff"
  , crule "homeSkgrepoMove"
      [ anyR [s "⌂"]
        -- The sign is a prefix: an ANY rule would join it to the name
        -- with a colon.
      , cruleStyledAs "homeSkgrepoMove_skgrepo" "old" [ s "-", anyR [It] ]
      , cruleStyledAs "homeSkgrepoMove_skgrepo" "new" [ s "+", anyR [It] ] ]
  , crule "relRepoMove"
      [ anyR [s "relationship moved from"]
      , rule "old" [ anyStyledAs "relRepoMove_skgrepo" [It] ]
      , rule "new" [ anyR [s "to"] ]
      , rule "new" [ anyStyledAs "relRepoMove_skgrepo" [It] ] ]
  , crule "changesetMarker"
      [ rule "content" [s "its content changed"]
      , rule "relRepo" [s "some content relationships changed skgrepo"] ]
    -- The node's other changes, each in words, joined by "; ".
  , intercStyledAs "otherChanges" "; " "otherChanges"
      [ rule "sectionMove" [s "its text moved between a private and a public section"]
      , rule "attributionChange" [s "its attribution changed"]
      , rule "aliasSkgrepoMove" [s "an alias moved to another skgrepo"]
      , rule "contentOrder" [s "its content was reordered"]
      , rule "followsOrder" [s "its followers were reordered"]
      , rule "hiddenOrder" [s "the nodes it hides were reordered"]
      , rule "aliasOrder" [s "its aliases were reordered"]
      , rule "idOrder" [s "its IDs were reordered"]
      , rule "flagOrder" [s "its flags were reordered"]
      , rule "otherInFile" [s "something else in its file changed"] ] ]

-- | A vognode's '(diff ...)': its node's existence as ∃+ ∃-, its other
-- properties as Δ, and its relationship to its viewparent as ~+ ~-,
-- each followed by ✓ when '(processed ...)' names that object.
-- '(leaves ...)' shows nothing.
changeFactRulesForTwoObjects :: [Child]
changeFactRulesForTwoObjects =
  [ rule "diff"
      [ rule "node"
          [ leafStyledAs "existence" "added" "∃+"
          , leafStyledAs "removedExistence" "removed" "∃-" ]
      , rule "properties" [leafStyledAs "properties" "changed" "Δ"]
      , rule "processed" [leafAbutStyledAs "processed" "node" "✓"]
      , rule "rel"
          [ leafStyledAs "existence" "added" "~+"
          , leafStyledAs "removedExistence" "removed" "~-" ]
      , rule "processed" [leafAbutStyledAs "processed" "rel" "✓"]
      , vac "leaves" ] ]

-- | The same for a headline with one diff object, whose '(processed)'
-- names none.
changeFactRulesForOneObject :: String -> String -> [Child]
changeFactRulesForOneObject added removed =
  [ rule "diff"
      [ existence "node"
      , existence "rel"
      , rule "processed" [anyAbutStyledAs "processed" "✓"]
      , vac "leaves" ] ]
  where
    existence object = rule object
      [ leafStyledAs "existence" "added" added
      , leafStyledAs "removedExistence" "removed" removed ]

-- | The processed request inside '(editRequest ...)', after the change
-- facts it acts on.
processedRequestRules :: [Child]
processedRequestRules =
  [ rule "editRequest"
      [ processedRequestRule "processedRequest" "processed" "request:processed"
      , processedRequestRule "unprocessedRequest" "unprocessed" "request:unprocessed" ] ]
  where
    processedRequestRule key l prefix = cruleStyledAs key l
      [ s prefix
      , rule "node" [s ":node"]
      , rule "rel" [s ":rel"]
      , rule "newContent" [s ":newContent"]
      , rule "newOutward" [s ":newOutward"] ]

-- | An unknown or a restricted viewnode, which shows only a gnid.
gnidOnlyVognodeRule :: String -> String -> Child
gnidOnlyVognodeRule kind herald = when [kind]
  ( [ leaf kind herald
    , vac "gnid"
    , rule "skgRepos" [ crule "relRepo" [ anyR [s "~", It] ] ]
    , pendingDetachmentRule
    , rule "editRequest"
        [ cruleStyledAs "editRequest_relRepo" "relRepo" [ anyR [s "request:~", It] ] ] ]
    ++ changeFactRulesForOneObject "~+" "~-"
    ++ processedRequestRules )

-- | The property members and the change viewnodes but the body diff,
-- each of whose '(diff ...)' has one object.
kindsWhoseDiffHasOneObject :: [String]
kindsWhoseDiffHasOneObject =
  [ "alias", "id", "flag", "oldText", "homeSkgrepoMove", "relRepoMove"
  , "changesetMarker", "otherChanges" ]
