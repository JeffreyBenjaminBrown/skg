{-# LANGUAGE LambdaCase #-}
-- | DRAFT, not wired to the server. Save validation, as the rules the
-- Rust server checks ('server/from_text/', 'server/types/errors.rs'),
-- written in the herald DSL plus the words 'Skg.Validate.Vocabulary'
-- adds. Each rule is named for the Rust error it raises. What the Rust
-- does that no rule here can affect is listed in
-- 'heralds/validation-draft.org'.
module Skg.Validate.Rules
  ( validate
  , Rule
    -- * The buffer's shape
  , grammar
  , localStructure
  , occurrenceSkgrepos
    -- * Headlines against each other
  , multipleDefiningViewnodes
  , ambiguousDeletion
  , contradictoryProcessedRequests
  , editableViewRequests
  , viewRoots
  , relRepoRequestsNoSaveReads
  , bodyOfNonVognode
  , editRequestOnWriteProtected
  , emptyTitle
    -- * Headlines against the graph
  , idFolderEdited
  , inPlaceOfMismatch
  , nodeMergeRequests
  , editedWriteProtected
  , flagsSurfaceEdited
  , foreignMemberAsSuch
    -- * Against the baseline
  , mirroredContentEdits
  , madeEditableByTheirLines
  , changedSinceRendered
  , renderedUnderAnotherRestriction
    -- * Against the plan
  , foreignWrites
  , mergeForeign
  , flagEdits
  , moveAndMerge
  , deleteAndMerge
  , recordsLandingRestricted
  , followSkgrepos
  , reservedTitle
    -- * Against the graph the save would leave
  , followRules
  ) where

import Control.Monad (filterM, forM)
import Control.Applicative ((<|>))
import Data.List (group, nub, sort)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, isNothing, mapMaybe)
import Skg.Herald.Query (Node (..), Query, aliases, containers, content, extraIds, flags, follows, hides, isMine, skgrepo)
import qualified Skg.Herald.Query
import Skg.Herald.Sexp (Sexp (..), firstChildLabeled, hasAtom)
import Skg.Herald.View (Viewnode, children, kind, metadata, node, parent, vnid)
import Skg.Validate.Vocabulary

-- | A rule reads the save and says what is wrong with it.
type Rule = Save -> Query [Problem]

-- | Every rule, in the order the Rust checks them.
validate :: Rule
validate s = concat <$> mapM ($ s)
  [ renderedUnderAnotherRestriction
  , bodyOfNonVognode, editRequestOnWriteProtected
  , multipleDefiningViewnodes, ambiguousDeletion, contradictoryProcessedRequests
  , nodeMergeRequests, editableViewRequests, idFolderEdited, inPlaceOfMismatch
  , viewRoots, relRepoRequestsNoSaveReads, localStructure, occurrenceSkgrepos, emptyTitle
  , mirroredContentEdits
  , madeEditableByTheirLines, editedWriteProtected, flagsSurfaceEdited, foreignMemberAsSuch
  , changedSinceRendered
  , foreignWrites, mergeForeign, flagEdits, moveAndMerge, deleteAndMerge, recordsLandingRestricted
  , followSkgrepos, reservedTitle
  , followRules ]

----------------------------------------------------------------------
-- Reading a headline's metadata. All of this the DSL can already say.

everyHeadline :: [Viewnode] -> [Viewnode]
everyHeadline = concatMap (\v -> v : everyHeadline (children v))

isOccurrence, isWriteProtected, isEditable :: Viewnode -> Bool
isOccurrence v = kind v == "node"
isWriteProtected v = hasAtom "writeProtected" (metadata v)
isEditable v = isOccurrence v && not (isWriteProtected v)

isVognode :: Viewnode -> Bool
isVognode v = kind v `elem` ["node", "ghost", "unknown", "restricted"]

-- | The headline's edit request, by its head: "delete", "merge", ...
editRequest :: Viewnode -> Maybe Sexp
editRequest v = firstChildLabeled "editRequest" (metadata v) >>= \case
  List [_, request] -> Just request
  _ -> Nothing

requestHead :: Sexp -> String
requestHead (Atom a) = a
requestHead (List (Atom a : _)) = a
requestHead _ = ""

requests :: String -> Viewnode -> Bool
requests what v = maybe False ((== what) . requestHead) (editRequest v)

mergeTarget :: Viewnode -> Maybe Node
mergeTarget v = editRequest v >>= \case
  List [Atom "merge", Atom g] -> Just (Node g)
  List [Atom "merge", Str g] -> Just (Node g)
  _ -> Nothing

viewRequests :: Viewnode -> [String]
viewRequests v = [ a | Just (List (_ : as)) <- [firstChildLabeled "viewRequests" (metadata v)]
                     , Atom a <- as ]

inPlaceOf :: Viewnode -> Maybe Node
inPlaceOf v = firstChildLabeled "inPlaceOf" (metadata v) >>= \case
  List [_, Atom g] -> Just (Node g)
  List [_, Str g] -> Just (Node g)
  _ -> Nothing

nodeRepo :: Viewnode -> Maybe String
nodeRepo v = do
  repos <- firstChildLabeled "skgRepos" (metadata v)
  List [_, Atom r] <- firstChildLabeled "nodeRepo" repos
  pure r

hasRelRepoRequest :: Viewnode -> Bool
hasRelRepoRequest = requests "relRepo"

-- | Whether the headline claims membership in its parent: it carries no
-- 'noClaim', and its parent reads its children's claims.
claims :: Viewnode -> Bool
claims v = not (hasAtom "noClaim" (metadata v)) && maybe False readsClaims (parent v)
  where
    readsClaims p
      | isEditable p = True
      | kind p `elem` writeProtectedFolders = False
      | otherwise = isFolderKind (kind p) && maybe False isEditable (parent p)

-- | The folders whose members claim nothing ('folderIsWriteProtected'
-- reads this from 'shared/metadata-fields.json' in the herald tables).
writeProtectedFolders :: [String]
writeProtectedFolders =
  [ "idFolder", "flagsFolder", "mirroredContentFolder", "hiddenMirroredContentFolder"
  , "integratedMirroredContentFolder", "acquiredByFolder", "acquiredFolder", "illegalEditFolder"
  , "integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder" ]

isFolderKind :: String -> Bool
isFolderKind k = k `elem` folderKinds

folderKinds :: [String]
folderKinds =
  [ "aliasFolder", "idFolder", "flagsFolder", "flockFolder", "hiderFolder", "hiddenFolder"
  , "integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder"
  , "hiddenOutsideOfFollowPartnersFolder", "mirroredContentFolder"
  , "hiddenMirroredContentFolder", "integratedMirroredContentFolder", "containerFolder"
  , "mentionerFolder", "acquiredByFolder", "acquiredFolder", "illegalEditFolder" ]

-- | The headlines of the save grouped by the node they show, in buffer order.
byNode :: [Viewnode] -> [(Node, [Viewnode])]
byNode vs = [ (n, [ v | v <- vs, node v == Just n ]) | n <- nub (mapMaybe node vs) ]

pureProblems :: [Problem] -> Query [Problem]
pureProblems = pure

----------------------------------------------------------------------
-- The buffer's shape ('local.rs'): which kind of headline may stand
-- under which, which must be unique among its siblings, and which may
-- not hold two claiming children for one node. A table, where the Rust
-- has a function per kind.

data Shape = Shape
  { parentsMayBe :: Maybe [String]   -- ^ Nothing: any parent
  , childrenMayBe :: Maybe [String]  -- ^ of its claiming children; Nothing: any
  , uniqueAmongSiblings :: Bool
  , distinctMembers :: Bool          -- ^ no two claiming children for one node
  }

members, membersOrGhosts :: [String]
members = ["node", "tombstone", "restricted", "unknown"]
membersOrGhosts = "ghost" : members

vognodes :: [String]
vognodes = ["node", "ghost", "restricted", "unknown"]

grammar :: [(String, Shape)]
grammar =
  [ ("alias",       Shape (Just ["aliasFolder"]) (Just []) False False)
  , ("aliasFolder", Shape (Just ["node"]) (Just ["alias", "tombstone"]) True False)
  , ("flag",        Shape (Just ["flagsFolder"]) (Just []) False False)
  , ("flagsFolder", Shape (Just ["node"]) (Just ["flag", "tombstone"]) True False)
  , ("id",          Shape (Just ["idFolder"]) (Just []) False False)
  , ("idFolder",    Shape (Just ["node"]) (Just ["id", "tombstone"]) True False)
  , ("flockFolder", Shape (Just ["node"]) (Just (membersOrGhosts ++ ["hiddenOutsideOfFollowPartnersFolder"])) True True)
  , ("hiddenOutsideOfFollowPartnersFolder", Shape (Just ["flockFolder"]) (Just members) True True)
  , ("mirroredContentFolder", Shape (Just ["node"])
      (Just (members ++ ["hiddenMirroredContentFolder", "integratedMirroredContentFolder"])) True True)
  , ("hiddenMirroredContentFolder", Shape (Just ["mirroredContentFolder"]) (Just members) True True)
  , ("integratedMirroredContentFolder", Shape (Just ["mirroredContentFolder"]) (Just members) True True)
  , ("acquiredByFolder", Shape (Just ["ghost"]) (Just membersOrGhosts) True False)
  , ("acquiredFolder", Shape (Just ["node"]) (Just membersOrGhosts) True False)
  , ("illegalEditFolder", Shape (Just ["node"]) (Just vognodes) True False)
  , ("oldText",     Shape (Just vognodes) (Just ["bodyDiff"]) True False)
  , ("bodyDiff",    Shape (Just ["oldText"]) (Just []) False False)
  , ("homeSkgrepoMove", Shape (Just vognodes) (Just []) True False)
  , ("relRepoMove", Shape (Just vognodes) (Just []) True False)
  , ("otherChanges", Shape (Just vognodes) (Just []) True False)
  , ("node",        Shape Nothing Nothing False True)
  , ("ghost",       Shape Nothing (Just (vognodes ++ ["acquiredByFolder"])) False True)
  ] ++
  [ (f, Shape (Just ["node"]) (Just membersOrGhosts) True True)
  | f <- ["hiderFolder", "hiddenFolder", "containerFolder", "mentionerFolder"] ] ++
  [ (f, Shape (Just ["node"]) (Just members) True True)  -- under a member as such of a flock folder
  | f <- ["integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder"] ]

-- | LocalStructureViolation, and the mirrored-content subfolder that
-- stands outside its folder (MirroredContentEdit SubfolderOutsideItsFolder).
localStructure :: Rule
localStructure s = pureProblems (concatMap check (everyHeadline (saved s)))
  where
    check v = case lookup (kind v) grammar of
      Nothing -> []
      Just shape -> catMaybes
        [ case parentsMayBe shape of
            Just ps | maybe True ((`notElem` ps) . kind) (parent v) ->
              Just (refuse v (kind v ++ " must have a parent of kind " ++ unwords ps ++ "."))
            _ -> Nothing
        , case childrenMayBe shape of
            Just cs | any ((`notElem` cs) . kind) (filter claims (children v)) ->
              Just (refuse v (kind v ++ "'s claiming children may only be " ++ unwords cs ++ "."))
            _ -> Nothing
        , if uniqueAmongSiblings shape
             && length [ c | Just p <- [parent v], c <- children p, kind c == kind v ] > 1
            then Just (refuse v (kind v ++ " must be unique among its siblings."))
            else Nothing
        , if distinctMembers shape
             && hasDuplicates (mapMaybe collected (filter claims (children v)))
            then Just (refuse v ("Two claiming children of this " ++ kind v ++ " stand for one node; only one may claim."))
            else Nothing
        , if isOccurrence v && isNothing (node v)
            then Just (refuse v "Occurrence must have an ID.") else Nothing
        , if isVognode v && any (misplacedUnder v) (children v)
            then Just (refuse v ("This " ++ kind v ++ " has a child whose structure belongs elsewhere."))
            else Nothing
        , if requests "restoreRel" v && not (restoreRelMayStand v)
            then Just (refuse v "A restoreRel request stands only on a removed member.")
            else Nothing ]
    misplacedUnder p c =
      kind c `elem` ["forestRoot", "alias", "id", "flag", "hiddenOutsideOfFollowPartnersFolder"]
      || (kind c `elem` ["integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder"]
          && fmap kind (parent p) /= Just "flockFolder")
    restoreRelMayStand v = case parent v of
      Just p | kind p `elem` ["hiderFolder", "hiddenFolder", "containerFolder", "mentionerFolder", "flockFolder"] -> True
             | isVognode p -> not (claims v) && not (inContainerwardChain v)
      _ -> False

-- | The node a claiming child adds to its parent's list: the original a
-- mirror stands in place of, else its own.
collected :: Viewnode -> Maybe Node
collected v = inPlaceOf v <|> node v

-- | Whether the diff view draws this headline as a link of the
-- containerward chain ('stands_in_containerward_chain'): a fact of the
-- headline's '(view ...)' the draft assumes the server would write.
inContainerwardChain :: Viewnode -> Bool
inContainerwardChain v = maybe False (hasAtom "containerwardChain") (firstChildLabeled "view" (metadata v))

-- | Each occurrence's home skgrepo is one the config names.
occurrenceSkgrepos :: Rule
occurrenceSkgrepos s = fmap concat $ forM [ v | v <- everyHeadline (saved s), isOccurrence v ] $ \v ->
  case nodeRepo v of
    Nothing -> pure [refuse v "Occurrence must have a repo that exists in the config."]
    Just r -> do
      ok <- configured r
      pure [ refuse v "Occurrence must have a repo that exists in the config." | not ok ]

hasDuplicates :: Ord a => [a] -> Bool
hasDuplicates xs = any ((> 1) . length) (group (sort xs))

----------------------------------------------------------------------
-- Headlines against each other ('validate_tree.rs',
-- 'contradictory_instructions.rs', 'viewnode_metadata.rs').

-- | Two editable occurrences of one node both define its content.
multipleDefiningViewnodes :: Rule
multipleDefiningViewnodes s = pureProblems
  [ refuseAll vs ("Node " ++ g ++ " has more than one editable occurrence.")
  | (Node g, vs) <- byNode (filter isEditable (everyHeadline (saved s))), length vs > 1 ]

-- | One editable occurrence of a node asks to delete it, another not.
ambiguousDeletion :: Rule
ambiguousDeletion s = pureProblems
  [ refuseAll vs ("Node " ++ g ++ " is both deleted and kept.")
  | (Node g, vs) <- byNode (filter isEditable (everyHeadline (saved s)))
  , any (requests "delete") vs, not (all (requests "delete") vs) ]

contradictoryProcessedRequests :: Rule
contradictoryProcessedRequests s = do
  let hs = everyHeadline (saved s)
  asked <- forM hs (\v -> map (\(leaf, p) -> (leaf, (p, v))) <$> processedRequests v)
  let byLeaf = Map.fromListWith (++) [ (leaf, [pv]) | (leaf, pv) <- concat asked ]
  pure [ refuseAll (nubOn vnid (map snd pvs)) ("One headline marks " ++ leaf ++ " processed and another unprocessed.")
       | (leaf, pvs) <- Map.toList byLeaf, any fst pvs, not (all fst pvs) ]

nubOn :: Eq b => (a -> b) -> [a] -> [a]
nubOn f = foldr (\x acc -> if any ((== f x) . f) acc then acc else x : acc) [] . reverse

editableViewRequests :: Rule
editableViewRequests s = pureProblems $
  [ refuseAll vs ("More than one occurrence of " ++ g ++ " asks for an editable view.")
  | (Node g, vs) <- byNode (filter (elem "editableView" . viewRequests) hs), length vs > 1 ] ++
  [ refuse v "One occurrence asks to be both write-protected and editable."
  | v <- hs, "editableView" `elem` viewRequests v
  , any (`elem` viewRequests v) ["writeProtectedView", "writeProtectedSubtreeView"] ]
  where hs = filter isOccurrence (everyHeadline (saved s))

viewRoots :: Rule
viewRoots s = pureProblems
  [ refuse v "View roots must be Occurrences, tombstones, restricted viewnodes, unknown viewnodes or ghosts."
  | v <- saved s, kind v `notElem` ("tombstone" : vognodes) ]

-- | A relRepo request no save reads: on a flock-folder member that
-- claims nothing, or on a write-protected occurrence no editable
-- occurrence collects.
relRepoRequestsNoSaveReads :: Rule
relRepoRequestsNoSaveReads s = pureProblems $
  [ refuse v "relRepo request on a member of a flock folder that claims nothing."
  | v <- hs, hasRelRepoRequest v, not (claims v), fmap kind (parent v) == Just "flockFolder" ] ++
  [ refuse v "relRepo request on a write-protected node that no editable node collects."
  | v <- hs, hasRelRepoRequest v, isWriteProtected v, not (readByASave v)
  , fmap kind (parent v) /= Just "flockFolder" || claims v ]
  where
    hs = filter isOccurrence (everyHeadline (saved s))
    readByASave v = claims v && case parent v of
      Just p | isOccurrence p -> saveEligible p
             | kind p == "flockFolder" -> maybe False saveEligible (parent p)
      _ -> False
    saveEligible p = isEditable p && not (requests "delete" p)
                     && fmap kind (parent p) /= Just "flockFolder"

-- | Body text under a headline that saves none (an alias, a folder).
bodyOfNonVognode :: Rule
bodyOfNonVognode s = pureProblems
  [ refuse v ("A " ++ kind v ++ " has no body; its text would be lost.")
  | v <- everyHeadline (saved s), not (isVognode v)
  , maybe False (not . null) (headlineBody v) ]

editRequestOnWriteProtected :: Rule
editRequestOnWriteProtected s = pureProblems
  [ refuse v "A write-protected node cannot carry a delete or merge request; visit an editable view of it first."
  | v <- everyHeadline (saved s), isVognode v, not (isEditable v)
  , any (`requests` v) ["delete", "merge", "flag", "stripAttribution"] ]

emptyTitle :: Rule
emptyTitle s = pureProblems
  [ refuse v "Editable node has an empty title."
  | v <- everyHeadline (saved s), isEditable v, not (requests "delete" v)
  , all (== ' ') (headlineTitle v) ]

----------------------------------------------------------------------
-- Headlines against the graph.

-- | An ID folder must still list every ID of its recorder.
idFolderEdited :: Rule
idFolderEdited s = fmap concat $ forM folders $ \(f, p, n) -> do
  known <- exists n
  ids <- extraIds n
  let real = let Node g = n in g : ids
      listed = [ g | c <- children f, kind c == "id", Just (Node g) <- [node c] ]
  pure [ refuse p "An ID was removed from the ID folder; edit the .skg file to remove an ID."
       | not known || any (`notElem` listed) real ]
  where
    folders = [ (f, p, n) | f <- everyHeadline (saved s), kind f == "idFolder"
                          , Just p <- [parent f], isOccurrence p, Just n <- [node p] ]

-- | '(inPlaceOf N)' only on a mirror of N, judged unrestricted.
inPlaceOfMismatch :: Rule
inPlaceOfMismatch s = fmap concat $ forM bearers $ \(v, bearer, original) -> do
  ok <- unrestricted (isMirrorOf bearer original)
  if ok then pure [] else do
    shown <- mirrorShownFor v original
    pure [refuse v ("(inPlaceOf " ++ gnidOf original ++ ") was not drawn here; the mirror shown would be "
                    ++ maybe "none" gnidOf shown ++ ".")]
  where
    bearers = [ (v, b, o) | v <- everyHeadline (saved s), Just o <- [inPlaceOf v], Just b <- [node v] ]

gnidOf :: Node -> String
gnidOf (Node g) = g

-- | Both merge nodes occurrences with IDs, distinct, in the graph; no
-- node both acquirer and acquiree, nor in two merges.
nodeMergeRequests :: Rule
nodeMergeRequests s = do
  let pairs = [ (v, a, b) | v <- everyHeadline (saved s), requests "merge" v
                          , Just a <- [node v], Just b <- [mergeTarget v] ]
      involved = concat [ [a, b] | (_, a, b) <- pairs ]
  missing <- fmap concat $ forM pairs $ \(v, a, b) -> do
    ea <- exists a
    eb <- exists b
    pure [ refuse v "Both merge nodes must already be in the graph." | not (ea && eb) ]
  pure $ missing ++
    [ refuse v "A node cannot merge with itself." | (v, a, b) <- pairs, a == b ] ++
    [ refuse v "A node can take part in only one merge."
    | (v, a, b) <- pairs, length (filter (`elem` [a, b]) involved) > 2 ]

-- | A write-protected occurrence must say what the graph says: title
-- (as the note reads, or as the baseline drew it), home skgrepo, aliases.
editedWriteProtected :: Rule
editedWriteProtected s = fmap concat $ forM wps $ \(v, n) -> do
  asItReads <- readsAs n
  home <- skgrepo n
  as <- aliases n
  let drawn = drawnAs s v
      titleOk = headlineTitle v == asItReads || fmap headlineTitle drawn == Just (headlineTitle v)
      homeOk = maybe True (\r -> r == home || (drawn >>= nodeRepo) == Just r) (nodeRepo v)
      shownAliases = [ headlineTitle a | f <- children v, kind f == "aliasFolder", a <- children f ]
      aliasesOk = null shownAliases && not (any ((== "aliasFolder") . kind) (children v))
                  || shownAliases == as
  pure [ refuse v ("This write-protected occurrence differs from the graph; edit it where it is editable.")
       | not (titleOk && homeOk && aliasesOk) ]
  where wps = [ (v, n) | v <- everyHeadline (saved s), isOccurrence v, isWriteProtected v, Just n <- [node v] ]

-- | A flags folder, server-owned, must show the node's flags.
flagsSurfaceEdited :: Rule
flagsSurfaceEdited s = fmap concat $ forM folders $ \(p, f, n) -> do
  fs <- flags n
  let shown = sort [ headlineTitle c | c <- children f, kind c == "flag" ]
  pure [ refuse p "The flags folder differs from the node's flags; use the flag request instead."
       | shown /= sort fs ]
  where folders = [ (p, f, n) | f <- everyHeadline (saved s), kind f == "flagsFolder"
                              , Just p <- [parent f], Just n <- [node p] ]

----------------------------------------------------------------------
-- Against the baseline.

madeEditableByTheirLines :: Rule
madeEditableByTheirLines s = pureProblems
  [ refuseAll vs "These occurrences were drawn write-protected; their marks were removed by hand. Ask for an editable view (C-c s e)."
  | let vs = [ v | v <- everyHeadline (saved s), isEditable v
                 , Just d <- [drawnAs s v], isWriteProtected d
                 , "editableView" `notElem` viewRequests v ]
  , not (null vs) ]

-- | The save would write over a change made after the buffer was drawn.
changedSinceRendered :: Rule
changedSinceRendered s = fmap concat $ forM [ w | w <- writes s, writeChanges w ] $ \w -> do
  stale <- staleSince s (writeNode w)
  pure [ refuseAll (writeFrom w) ("This note changed after the view was drawn: " ++ why ++ ". Refresh first.")
       | Just why <- [stale] ]

renderedUnderAnotherRestriction :: Rule
renderedUnderAnotherRestriction s = pureProblems
  [ refuseAll [] "This view was drawn under another skgrepo restriction; refresh it first."
  | restrictionRenderedUnder s /= restrictionNow s ]

----------------------------------------------------------------------
-- Against the plan ('validate.rs', 'follow.rs', 'supplement_from_disk.rs').

-- | No deleting, creating in, or moving to or from a foreign skgrepo.
-- (An edited foreign note is no error: it becomes a follower, which
-- 'followers' reports; that transformation is the Rust's.)
foreignWrites :: Rule
foreignWrites s = (++) <$> writesProblems <*> deletesProblems
  where
    writesProblems = fmap concat $ forM (writes s) $ \w -> do
      homeOwned <- owned (writeHome w)
      diskOwned <- maybe (pure True) owned (writeHomeOnDisk w)
      let Node g = writeNode w
      pure $
        [ refuseAll (writeFrom w) ("Cannot create node " ++ g ++ " in foreign skgrepo " ++ writeHome w ++ ".")
        | isNothing (writeHomeOnDisk w), not homeOwned ] ++
        [ refuseAll (writeFrom w) ("Cannot move node " ++ g ++ " to or from a foreign skgrepo.")
        | Just d <- [writeHomeOnDisk w], d /= writeHome w, not (homeOwned && diskOwned) ]
    deletesProblems = fmap concat $ forM (deletes s) $ \d -> do
      mine <- isMine (deleteNode d)
      pure [ refuseAll (deleteFrom d) "Cannot delete a foreign node." | not mine ]

moveAndMerge :: Rule
moveAndMerge s = pureProblems
  [ refuse (mergeFrom m) "Cannot move and merge a node in one save."
  | m <- merges s, w <- writes s, writeNode w `elem` [acquirer m, acquiree m]
  , maybe False (/= writeHome w) (writeHomeOnDisk w) ]

deleteAndMerge :: Rule
deleteAndMerge s = fmap concat $ forM [ (m, d) | m <- merges s, d <- deletes s
                                               , deleteNode d `elem` [acquirer m, acquiree m] ] $ \(m, d) -> do
  t <- readsAs (deleteNode d)
  pure [ refuseAll (mergeFrom m : deleteFrom d) ("Cannot delete " ++ t ++ ", which this save merges.") ]

-- | Under a restriction, no record lands in, or leaves, a hidden section.
recordsLandingRestricted :: Rule
recordsLandingRestricted s = pureProblems $
  [ refuseAll [] ("The " ++ relation r ++ " record of " ++ member r ++ " would land in restricted skgrepo " ++ relRepo r ++ ".")
  | r <- records s, not (shownNow s (relRepo r)), graphRelRepo r /= Just (relRepo r) ] ++
  [ refuseAll [] ("The " ++ relation r ++ " record of " ++ member r ++ " would move out of restricted skgrepo " ++ g ++ ".")
  | r <- records s, Just g <- [graphRelRepo r], g /= relRepo r, not (shownNow s g) ]

-- | Each follower's clone needs an owned skgrepo the restriction shows,
-- and none of the user's notes may follow the note already.
followSkgrepos :: Rule
followSkgrepos s = fmap concat $ forM (followers s) $ \(n, repo, v) -> case repo of
  Nothing -> pure [refuse v "No skgrepo for the follower: set one in the confirmation buffer."]
  Just r -> do
    mine <- owned r
    already <- filterM isMine =<< followersOf n
    pure $ [ refuse v ("The follower's skgrepo " ++ r ++ " is not yours.") | not mine ] ++
           [ refuse v ("The follower's skgrepo " ++ r ++ " is restricted now.") | not (shownNow s r) ] ++
           [ refuse v "You already follow this note." | not (null already) ]
  where followersOf = Skg.Herald.Query.followers

-- | The title whose words are reserved ('UNREACHABLE_ECHOED_TITLE').
reservedTitle :: Rule
reservedTitle s = fmap concat $ forM (writes s) $ \w -> do
  echoes <- echoesTitle (writeNode w)
  pure [ refuseAll (writeFrom w) "That title's words are reserved."
       | not echoes, any ((== reservedWords) . headlineTitle) (writeFrom w) ]
  where reservedWords = "(unreachable echoed title)"

----------------------------------------------------------------------
-- Against the graph the save would leave ('follow_rules.rs').

followRules :: Rule
followRules s = fmap concat $ forM (writes s) $ \w -> afterTheSave s $ do
  let n = writeNode w
  fs <- follows n
  cs <- content n
  hs <- hides n
  holders <- containers n
  folks <- Skg.Herald.Query.followers n
  home <- configured (writeHome w)
  pure $ [ refuseAll (writeFrom w) "A note may not follow itself." | n `elem` fs ] ++
         [ refuseAll (writeFrom w) "A note may not contain itself." | n `elem` cs ] ++
         [ refuseAll (writeFrom w) "A note may not hide itself." | n `elem` hs ] ++
         [ refuseAll (writeFrom w) "A note may not both follow and contain one note." | any (`elem` cs) fs ] ++
         [ refuseAll (writeFrom w) "A note may not contain a note that follows it." | any (`elem` cs) folks ] ++
         [ refuseAll (writeFrom w) "A note may not follow a note that contains it." | any (`elem` holders) fs ] ++
         [ refuseAll (writeFrom w) "The note's home skgrepo is not configured." | not home ]

----------------------------------------------------------------------
-- The mirrored-content folders ('mirrored_content_edits.rs'): a save
-- writes nothing through them but two gestures, and refuses every
-- other change, judged against the baseline.

mirroredContentKinds :: [String]
mirroredContentKinds = ["mirroredContentFolder", "hiddenMirroredContentFolder", "integratedMirroredContentFolder"]

-- | A headline as the comparison sees it: what writes nothing set
-- aside (its viewnode ID, fold and focus, statistics and warrants,
-- view requests).
asCompared :: Viewnode -> (String, Maybe Node, [Sexp], String, Maybe String, [(String, Maybe Node, [Sexp], String, Maybe String, [()])])
asCompared v = ( kind v, node v, kept (metadata v), headlineTitle v, headlineBody v
               , [ (kind c, node c, kept (metadata c), headlineTitle c, headlineBody c, []) | c <- children v ] )
  where
    kept (List (_ : parts)) = filter (not . ignored) parts
    kept _ = []
    ignored (Atom a) = a `elem` ["focused", "folded", "bodyFolded"]
    ignored (List (Atom l : _)) = l `elem` ["vnid", "view", "viewRequests"]
    ignored _ = False

sameSubtree :: Viewnode -> Viewnode -> Bool
sameSubtree a b = asCompared a == asCompared b
  && length (children a) == length (children b)
  && and (zipWith sameSubtree (children a) (children b))

-- | Where a folder stands, for matching: its kind, its note, editable.
folderPlace :: Viewnode -> Maybe (String, Node, Bool)
folderPlace f = do
  owner <- parent f >>= \p -> if kind f == "mirroredContentFolder" then Just p else parent p
  n <- node owner
  pure (kind f, n, isEditable owner)

mirroredContentEdits :: Rule
mirroredContentEdits s = pureProblems (unmatched ++ changed ++ dismissedAlone ++ movedOut)
  where
    folders = filter ((`elem` mirroredContentKinds) . kind) . everyHeadline
    savedFolders = folders (saved s)
    baseFolders = folders (baseline s)
    -- Rule 1: each folder matches one the baseline held, as a multiset.
    unmatched =
      [ refuse f (kind f ++ " was not drawn here.")
      | f <- savedFolders
      , length [ g | g <- savedFolders, folderPlace g == folderPlace f ]
        > length [ g | g <- baseFolders, folderPlace g == folderPlace f ] ]
    pairs = [ (f, g) | f <- savedFolders, g <- baseFolders, folderPlace f == folderPlace g ]
    -- Rule 2: a matched folder shows what the baseline's showed, in any
    -- order, but for a member gone by a gesture.
    changed =
      [ refuse f (kind f ++ " was changed in place; nothing saves through it.")
      | (f, g) <- pairs
      , let extra = [ c | c <- children f, not (any (sameSubtree c) (children g)) ]
            gone = [ c | c <- children g, not (any (sameSubtree c) (children f)) ]
      , not (null extra) || any (not . goneByGesture f) gone ]
    goneByGesture f c = kind f == "mirroredContentFolder" && isOccurrence c
                        && (integratedUnder f c || deletedEverywhere c)
    integratedUnder f c = case parent f of
      Just owner -> isEditable owner && any (\k -> node k == node c && claims k) (children owner)
      Nothing -> False
    deletedEverywhere c = node c `notElem` map node (everyHeadline (saved s))
    dismissedAlone =
      [ refuse g (kind g ++ " was dismissed alone; dismiss its mirrored-content folder instead.")
      | (f, g) <- pairs, kind f == "mirroredContentFolder"
      , sub <- children g, kind sub `elem` drop 1 mirroredContentKinds
      , not (any ((== kind sub) . kind) (children f)) ]
    -- Rule 3: a node the baseline showed directly in a folder stands
    -- outside them only where the baseline also showed it, or once,
    -- integrated.
    movedOut =
      [ refuse v "A member of a mirrored-content folder was moved out; only integrating it under its note saves."
      | n <- nub [ node c | g <- baseFolders, c <- children g, isOccurrence c ]
      , let outside hs = [ v | v <- hs, node v == n, not (insideAFolder v) ]
            now = outside (everyHeadline (saved s))
            before = outside (everyHeadline (baseline s))
            integrations = [ v | v <- now, maybe False isEditable (parent v)
                               , any (\f -> fmap vnid (parent f) == fmap vnid (parent v)) savedFolders ]
      , length now - length before > min 1 (length integrations)
      , v <- take 1 now ]
    insideAFolder v = any ((`elem` mirroredContentKinds) . kind) (ancestorsOf v)
    ancestorsOf v = maybe [] (\p -> p : ancestorsOf p) (parent v)

----------------------------------------------------------------------
-- A foreign note shown as a member as such of a flock folder (a
-- followee or follower as such): its title and body must read as they
-- do ('validate_text_claims.rs'), and no child may be added under it
-- ('placed_children.rs'). Where it is the user's, the save writes the
-- new child into its list, placed after the sibling before it: that
-- placement is the Rust's.

foreignMemberAsSuch :: Rule
foreignMemberAsSuch s = fmap concat $ forM asSuch $ \(v, n) -> do
  mine <- isMine n
  if mine then pure [] else do
    asItReads <- readsAs n
    listed <- content n
    let added = [ c | c <- children v, claims c, Just m <- [collected c], m `notElem` listed ]
    pure $ [ refuse v "A foreign note shown as a member of a flock folder keeps its title; edit its follower."
           | headlineTitle v /= asItReads ] ++
           [ refuse v "Cannot add a child under a foreign node shown as a member of a flock folder; view it as itself, where an edit starts a follow."
           | not (null added) ]
  where
    asSuch = [ (v, n) | v <- everyHeadline (saved s), isEditable v
                      , fmap kind (parent v) == Just "flockFolder", Just n <- [node v] ]

-- | A merge into or of a foreign note modifies it; only a direct edit
-- follows a foreign note (ModifiedForeignNode).
mergeForeign :: Rule
mergeForeign s = fmap concat $ forM (merges s) $ \m -> do
  mines <- mapM isMine [acquirer m, acquiree m]
  pure [ refuse (mergeFrom m) "Cannot merge a foreign note: only its owner can." | not (and mines) ]

-- | A flag request on a foreign note, or one the graph lacks.
flagEdits :: Rule
flagEdits s = fmap concat $ forM [ (v, n) | v <- everyHeadline (saved s), requests "flag" v
                                         , Just n <- [node v] ] $ \(v, n) -> do
  known <- exists n
  mine <- if known then isMine n else pure True
  pure $ [ refuse v "Cannot flag a note the graph lacks." | not known ] ++
         [ refuse v "Cannot change flags of a foreign note; this never makes a follower." | not mine ]
