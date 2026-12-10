-- | DRAFT, not wired to the server. Save validation: the rules the Rust
-- server checks ('server/from_text/', 'server/types/errors.rs'), each
-- named for the Rust error it raises, written with 'Skg.Validate.Check'
-- over the words of 'Skg.Validate.Headline' and 'Skg.Validate.Vocabulary'.
-- What the Rust does that no rule here can affect: 'heralds/validation-draft.org'.
module Skg.Validate.Rules (validate, grammar) where

import Control.Monad (filterM, unless)
import Data.List (group, nub, sort)
import Data.Maybe (isNothing, mapMaybe)
import Skg.Herald.Query (Node (..), aliases, containers, content, extraIds, flags, follows, followers, hides, isMine, skgrepo)
import Skg.Herald.View (Viewnode, children, kind, node, parent, vnid)
import Skg.Validate.Check
import Skg.Validate.Headline
import Skg.Validate.Vocabulary hiding (followers)
import qualified Skg.Validate.Vocabulary as Plan

-- | Every rule, in the order the Rust checks them.
validate :: Rule
validate = mconcat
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

anywhere :: Viewnode -> Bool
anywhere = const True

----------------------------------------------------------------------
-- The buffer's shape ('local.rs'): a table, where the Rust has a
-- function per kind. Per kind: the kinds its parent may be (Nothing:
-- any), the kinds its claiming children may be, whether it is unique
-- among its siblings, whether two of its claiming children may stand
-- for one node.

data Shape = Shape (Maybe [String]) (Maybe [String]) Bool Bool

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
  , ("mirroredContentFolder", Shape (Just ["node"]) (Just (members ++ drop 1 mirroredContentKinds)) True True)
  , ("acquiredByFolder", Shape (Just ["ghost"]) (Just membersOrGhosts) True False)
  , ("acquiredFolder", Shape (Just ["node"]) (Just membersOrGhosts) True False)
  , ("illegalEditFolder", Shape (Just ["node"]) (Just vognodes) True False)
  , ("oldText",     Shape (Just vognodes) (Just ["bodyDiff"]) True False)
  , ("bodyDiff",    Shape (Just ["oldText"]) (Just []) False False)
  , ("node",        Shape Nothing Nothing False True)
  , ("ghost",       Shape Nothing (Just (vognodes ++ ["acquiredByFolder"])) False True) ]
  ++ [ (f, Shape (Just ["mirroredContentFolder"]) (Just members) True True) | f <- drop 1 mirroredContentKinds ]
  ++ [ (f, Shape (Just ["node"]) (Just membersOrGhosts) True True) | f <- relationFolders ]
  ++ [ (f, Shape (Just ["node"]) (Just members) True True)
     | f <- ["integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder"] ]
  ++ [ (f, Shape (Just vognodes) (Just []) True False) | f <- ["homeSkgrepoMove", "relRepoMove", "otherChanges"] ]

-- | LocalStructureViolation (and a mirrored-content subfolder outside its folder).
localStructure :: Rule
localStructure = everywhere anywhere $ \v -> do
  let k = kind v
      claiming = filter claims (children v)
  case lookup k grammar of
    Nothing -> pure ()
    Just (Shape parents kids unique distinct) -> do
      refuseIf (maybe False (\ps -> maybe True (`notElem` ps) (parentKind v)) parents) v
        (k ++ " must have a parent of kind " ++ maybe "" unwords parents ++ ".")
      refuseIf (maybe False (\ks -> any ((`notElem` ks) . kind) claiming) kids) v
        (k ++ "'s claiming children may only be " ++ maybe "" unwords kids ++ ".")
      refuseIf (unique && length (siblingsOfKind v) > 1) v (k ++ " must be unique among its siblings.")
      refuseIf (distinct && hasDuplicates (mapMaybe collected claiming)) v
        ("Two claiming children of this " ++ k ++ " stand for one node; only one may claim.")
  refuseIf (isOccurrence v && isNothing (node v)) v "Occurrence must have an ID."
  refuseIf (isVognode v && any (misplacedUnder v) (children v)) v
    ("This " ++ k ++ " has a child whose structure belongs elsewhere.")
  refuseIf (requests "restoreRel" v && not (restoreRelMayStand v)) v
    "A restoreRel request stands only on a removed member."
  where
    misplacedUnder p c =
      kind c `elem` ["forestRoot", "alias", "id", "flag", "hiddenOutsideOfFollowPartnersFolder"]
      || (kind c `elem` ["integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder"]
          && parentKind p /= Just "flockFolder")
    restoreRelMayStand v = case parent v of
      Just p | kind p `elem` ("flockFolder" : relationFolders) -> True
             | isVognode p -> not (claims v) && not (inContainerwardChain v)
      _ -> False

hasDuplicates :: Ord a => [a] -> Bool
hasDuplicates = any ((> 1) . length) . group . sort

occurrenceSkgrepos :: Rule
occurrenceSkgrepos = everywhere isOccurrence $ \v -> do
  ok <- maybe (pure False) (graph . configured) (nodeRepo v)
  refuseIf (not ok) v "Occurrence must have a repo that exists in the config."

viewRoots :: Rule
viewRoots = do
  roots <- fromSave saved
  forEach roots $ \v -> refuseIf (kind v `notElem` ("tombstone" : vognodes)) v
    "View roots must be Occurrences, tombstones, restricted viewnodes, unknown viewnodes or ghosts."

----------------------------------------------------------------------
-- Headlines against each other.

multipleDefiningViewnodes :: Rule
multipleDefiningViewnodes = perNode isEditable $ \n vs ->
  refuseAllIf (length vs > 1) vs ("Node " ++ gnid n ++ " has more than one editable occurrence.")

ambiguousDeletion :: Rule
ambiguousDeletion = perNode isEditable $ \n vs ->
  refuseAllIf (any (requests "delete") vs && not (all (requests "delete") vs)) vs
    ("Node " ++ gnid n ++ " is both deleted and kept.")

contradictoryProcessedRequests :: Rule
contradictoryProcessedRequests = do
  roots <- fromSave saved
  let hs = preorder roots
  asked <- graph (traverse processedRequests hs)
  let named = [ (leaf, processed, v) | (v, leaves) <- zip hs asked, (leaf, processed) <- leaves ]
  forEach (nub [ l | (l, _, _) <- named ]) $ \leaf -> do
    let these = [ (p, v) | (l, p, v) <- named, l == leaf ]
    refuseAllIf (any fst these && not (all fst these)) (map snd these)
      ("One headline marks " ++ leaf ++ " processed and another unprocessed.")

editableViewRequests :: Rule
editableViewRequests = do
  perNode (elem "editableView" . viewRequests) $ \n vs ->
    refuseAllIf (length vs > 1) vs ("More than one occurrence of " ++ gnid n ++ " asks for an editable view.")
  everywhere (elem "editableView" . viewRequests) $ \v ->
    refuseIf (any (`elem` viewRequests v) ["writeProtectedView", "writeProtectedSubtreeView"]) v
      "One occurrence asks to be both write-protected and editable."

-- | A relRepo request no save reads.
relRepoRequestsNoSaveReads :: Rule
relRepoRequestsNoSaveReads = everywhere (\v -> isOccurrence v && requests "relRepo" v) $ \v -> do
  let inFlock = parentKind v == Just "flockFolder"
  refuseIf (inFlock && not (claims v)) v "relRepo request on a member of a flock folder that claims nothing."
  refuseIf (isWriteProtected v && not (readByASave v) && (claims v || not inFlock)) v
    "relRepo request on a write-protected node that no editable node collects."
  where
    readByASave v = claims v && case parent v of
      Just p | isOccurrence p -> saveEligible p
             | kind p == "flockFolder" -> maybe False saveEligible (parent p)
      _ -> False
    saveEligible p = isEditable p && not (requests "delete" p) && parentKind p /= Just "flockFolder"

bodyOfNonVognode :: Rule
bodyOfNonVognode = everywhere (not . isVognode) $ \v ->
  refuseIf (maybe False (not . null) (headlineBody v)) v ("A " ++ kind v ++ " has no body; its text would be lost.")

editRequestOnWriteProtected :: Rule
editRequestOnWriteProtected = everywhere (\v -> isVognode v && not (isEditable v)) $ \v ->
  refuseIf (any (`requests` v) ["delete", "merge", "flag", "stripAttribution"]) v
    "A write-protected node cannot carry a delete or merge request; visit an editable view of it first."

emptyTitle :: Rule
emptyTitle = everywhere (\v -> isEditable v && not (requests "delete" v)) $ \v ->
  refuseIf (all (== ' ') (headlineTitle v)) v "Editable node has an empty title."

----------------------------------------------------------------------
-- Headlines against the graph.

idFolderEdited :: Rule
idFolderEdited = everywhereWith (folderOfANode "idFolder") $ \f (p, n) -> do
  known <- graph (exists n)
  ids <- graph (extraIds n)
  let listed = [ gnid m | c <- children f, kind c == "id", Just m <- [node c] ]
  refuseIf (not known || any (`notElem` listed) (gnid n : ids)) p
    "An ID was removed from the ID folder; edit the .skg file to remove an ID."

-- | A folder of kind K under an occurrence: the occurrence and its node.
folderOfANode :: String -> Viewnode -> Maybe (Viewnode, Node)
folderOfANode k f = do
  p <- parent f
  n <- node p
  if kind f == k && isOccurrence p then Just (p, n) else Nothing

inPlaceOfMismatch :: Rule
inPlaceOfMismatch = everywhereWith (\v -> (,) <$> node v <*> inPlaceOf v) $ \v (bearer, original) -> do
  ok <- graph (unrestricted (isMirrorOf bearer original))
  unless ok $ do
    shown <- graph (mirrorShownFor v original)
    refuse v ("(inPlaceOf " ++ gnid original ++ ") was not drawn here; the mirror shown would be "
              ++ maybe "none" gnid shown ++ ".")

nodeMergeRequests :: Rule
nodeMergeRequests = do
  roots <- fromSave saved
  let pairs = [ (v, a, b) | v <- preorder roots, Just a <- [node v], Just b <- [mergeTarget v] ]
      involved = concat [ [a, b] | (_, a, b) <- pairs ]
  forEach pairs $ \(v, a, b) -> do
    known <- graph (and <$> traverse exists [a, b])
    refuseIf (not known) v "Both merge nodes must already be in the graph."
    refuseIf (a == b) v "A node cannot merge with itself."
    refuseIf (length (filter (`elem` [a, b]) involved) > 2) v "A node can take part in only one merge."

-- | A write-protected occurrence says what the graph says, or what the
-- baseline drew.
editedWriteProtected :: Rule
editedWriteProtected = everywhereWith (node `onlyWhere` (\v -> isOccurrence v && isWriteProtected v)) $ \v n -> do
  asItReads <- graph (readsAs n)
  home <- graph (skgrepo n)
  as <- graph (aliases n)
  drawn <- fromSave (`drawnAs` v)
  let titleOk = headlineTitle v `elem` (asItReads : map headlineTitle (maybe [] pure drawn))
      homeOk = maybe True (`elem` (home : maybe [] (maybe [] pure . nodeRepo) drawn)) (nodeRepo v)
      aliasFolders = filter ((== "aliasFolder") . kind) (children v)
      aliasesOk = null aliasFolders || map headlineTitle (concatMap children aliasFolders) == as
  refuseIf (not (titleOk && homeOk && aliasesOk)) v
    "This write-protected occurrence differs from the graph; edit it where it is editable."

flagsSurfaceEdited :: Rule
flagsSurfaceEdited = everywhereWith (folderOfANode "flagsFolder") $ \f (p, n) -> do
  fs <- graph (flags n)
  refuseIf (sort [ headlineTitle c | c <- children f, kind c == "flag" ] /= sort fs) p
    "The flags folder differs from the node's flags; use the flag request instead."

-- | A foreign note shown as a member as such of a flock folder keeps its
-- title, and takes no new child ('validate_text_claims.rs',
-- 'placed_children.rs'). Where the note is the user's, placing the new
-- child in its list is the Rust's.
foreignMemberAsSuch :: Rule
foreignMemberAsSuch = everywhereWith (node `onlyWhere` (\v -> isEditable v && parentKind v == Just "flockFolder")) $ \v n -> do
  mine <- graph (isMine n)
  unless mine $ do
    asItReads <- graph (readsAs n)
    listed <- graph (content n)
    refuseIf (headlineTitle v /= asItReads) v
      "A foreign note shown as a member of a flock folder keeps its title; edit its follower."
    refuseIf (any (`notElem` listed) (mapMaybe collected (filter claims (children v)))) v
      "Cannot add a child under a foreign node shown as a member of a flock folder; view it as itself."

----------------------------------------------------------------------
-- Against the baseline.

madeEditableByTheirLines :: Rule
madeEditableByTheirLines = do
  roots <- fromSave saved
  drawn <- fromSave drawnAs
  let vs = [ v | v <- preorder roots, isEditable v, "editableView" `notElem` viewRequests v
               , maybe False isWriteProtected (drawn v) ]
  refuseAllIf (not (null vs)) vs
    "These occurrences were drawn write-protected; their marks were removed by hand. Ask for an editable view (C-c s e)."

changedSinceRendered :: Rule
changedSinceRendered = do
  ws <- fromSave writes
  forEach (filter writeChanges ws) $ \w -> do
    stale <- fromSave staleSince >>= \since -> graph (since (writeNode w))
    forEach (maybe [] pure stale) $ \why ->
      refuseAll (writeFrom w) ("This note changed after the view was drawn: " ++ why ++ ". Refresh first.")

renderedUnderAnotherRestriction :: Rule
renderedUnderAnotherRestriction = do
  differs <- fromSave (\s -> restrictionRenderedUnder s /= restrictionNow s)
  refuseAllIf differs [] "This view was drawn under another skgrepo restriction; refresh it first."

-- | The mirrored-content folders ('mirrored_content_edits.rs'): nothing
-- saves through them but two gestures, judged against the baseline.
mirroredContentEdits :: Rule
mirroredContentEdits = do
  now <- preorder <$> fromSave saved
  before <- preorder <$> fromSave baseline
  let isMC = (`elem` mirroredContentKinds) . kind
      nowFolders = filter isMC now
      beforeFolders = filter isMC before
      at f = do owner <- parent f >>= \p -> if kind f == "mirroredContentFolder" then Just p else parent p
                n <- node owner
                pure (kind f, n, isEditable owner)
      pairs = [ (f, g) | f <- nowFolders, g <- beforeFolders, at f == at g ]
      deleted c = node c `notElem` map node now
      integrated f c = maybe False (\o -> isEditable o && any (\k -> node k == node c && claims k) (children o)) (parent f)
      byGesture f c = kind f == "mirroredContentFolder" && isOccurrence c && (integrated f c || deleted c)
      outside hs n = [ v | v <- hs, node v == n, not (any isMC (ancestorsOf v)) ]
  -- Every folder matches one the baseline held, as a multiset.
  forEach nowFolders $ \f -> refuseIf
    (length (filter ((== at f) . at) nowFolders) > length (filter ((== at f) . at) beforeFolders)) f
    (kind f ++ " was not drawn here.")
  -- A matched folder shows what the baseline's did, in any order, but
  -- for a member gone by a gesture; no subfolder is dismissed alone.
  forEach pairs $ \(f, g) -> do
    let extra = [ c | c <- children f, not (any (sameSubtree c) (children g)) ]
        gone = [ c | c <- children g, not (any (sameSubtree c) (children f)) ]
    refuseIf (not (null extra) || not (all (byGesture f) gone)) f
      (kind f ++ " was changed in place; nothing saves through it.")
    forEach [ sub | kind f == "mirroredContentFolder", sub <- children g, isMC sub
                  , kind sub `notElem` map kind (children f) ] $ \sub ->
      refuse f (kind sub ++ " was dismissed alone; dismiss its mirrored-content folder instead.")
  -- A member the baseline showed directly stands outside the folders
  -- only where it stood before, or once, integrated.
  forEach (nub [ node c | g <- beforeFolders, c <- children g, isOccurrence c ]) $ \n -> do
    let here = outside now n
        integrations = [ v | v <- here, maybe False isEditable (parent v)
                           , any ((== fmap vnid (parent v)) . fmap vnid . parent) nowFolders ]
    forEach (take 1 here) $ \v ->
      refuseIf (length here - length (outside before n) > min 1 (length integrations)) v
        "A member of a mirrored-content folder was moved out; only integrating it under its note saves."

----------------------------------------------------------------------
-- Against the plan ('validate.rs', 'follow.rs', 'supplement_from_disk.rs').

foreignWrites :: Rule
foreignWrites = do
  ws <- fromSave writes
  forEach ws $ \w -> do
    homeOwned <- graph (owned (writeHome w))
    diskOwned <- graph (maybe (pure True) owned (writeHomeOnDisk w))
    refuseAllIf (isNothing (writeHomeOnDisk w) && not homeOwned) (writeFrom w)
      ("Cannot create node " ++ gnid (writeNode w) ++ " in foreign skgrepo " ++ writeHome w ++ ".")
    refuseAllIf (maybe False (/= writeHome w) (writeHomeOnDisk w) && not (homeOwned && diskOwned)) (writeFrom w)
      ("Cannot move node " ++ gnid (writeNode w) ++ " to or from a foreign skgrepo.")
  ds <- fromSave deletes
  forEach ds $ \d -> do
    mine <- graph (isMine (deleteNode d))
    refuseAllIf (not mine) (deleteFrom d) "Cannot delete a foreign node."

mergeForeign :: Rule
mergeForeign = fromSave merges >>= \ms -> forEach ms $ \m -> do
  mine <- graph (and <$> traverse isMine [acquirer m, acquiree m])
  refuseIf (not mine) (mergeFrom m) "Cannot merge a foreign note: only its owner can."

flagEdits :: Rule
flagEdits = everywhereWith (node `onlyWhere` requests "flag") $ \v n -> do
  known <- graph (exists n)
  mine <- if known then graph (isMine n) else pure True
  refuseIf (not known) v "Cannot flag a note the graph lacks."
  refuseIf (not mine) v "Cannot change flags of a foreign note; this never makes a follower."

moveAndMerge :: Rule
moveAndMerge = do
  ms <- fromSave merges
  ws <- fromSave writes
  forEach [ m | m <- ms, w <- ws, writeNode w `elem` [acquirer m, acquiree m]
              , maybe False (/= writeHome w) (writeHomeOnDisk w) ] $ \m ->
    refuse (mergeFrom m) "Cannot move and merge a node in one save."

deleteAndMerge :: Rule
deleteAndMerge = do
  ms <- fromSave merges
  ds <- fromSave deletes
  forEach [ (m, d) | m <- ms, d <- ds, deleteNode d `elem` [acquirer m, acquiree m] ] $ \(m, d) -> do
    t <- graph (readsAs (deleteNode d))
    refuseAll (mergeFrom m : deleteFrom d) ("Cannot delete " ++ t ++ ", which this save merges.")

recordsLandingRestricted :: Rule
recordsLandingRestricted = do
  rs <- fromSave records
  shown <- fromSave shownNow
  forEach rs $ \r -> do
    let what = "The " ++ relation r ++ " record of " ++ member r
    refuseAllIf (not (shown (relRepo r)) && graphRelRepo r /= Just (relRepo r)) []
      (what ++ " would land in restricted skgrepo " ++ relRepo r ++ ".")
    forEach [ g | Just g <- [graphRelRepo r], g /= relRepo r, not (shown g) ] $ \g ->
      refuseAll [] (what ++ " would move out of restricted skgrepo " ++ g ++ ".")

followSkgrepos :: Rule
followSkgrepos = do
  fs <- fromSave Plan.followers
  shown <- fromSave shownNow
  forEach fs $ \(n, repo, v) -> case repo of
    Nothing -> refuse v "No skgrepo for the follower: set one in the confirmation buffer."
    Just r -> do
      mine <- graph (owned r)
      already <- graph (filterM isMine =<< followers n)
      refuseIf (not mine) v ("The follower's skgrepo " ++ r ++ " is not yours.")
      refuseIf (not (shown r)) v ("The follower's skgrepo " ++ r ++ " is restricted now.")
      refuseIf (not (null already)) v "You already follow this note."

reservedTitle :: Rule
reservedTitle = fromSave writes >>= \ws -> forEach ws $ \w -> do
  echoes <- graph (echoesTitle (writeNode w))
  refuseAllIf (not echoes && any ((== "(unreachable echoed title)") . headlineTitle) (writeFrom w)) (writeFrom w)
    "That title's words are reserved."

----------------------------------------------------------------------
-- Against the graph the save would leave ('follow_rules.rs').

followRules :: Rule
followRules = do
  ws <- fromSave writes
  after <- fromSave afterTheSave
  forEach ws $ \w -> do
    let n = writeNode w
        no c why = refuseAllIf c (writeFrom w) ("A note may not " ++ why ++ ".")
    (fs, cs, hs, folks, holders, home) <- graph $ after $
      (,,,,,) <$> follows n <*> content n <*> hides n <*> followers n <*> containers n
              <*> configured (writeHome w)
    no (n `elem` fs) "follow itself"
    no (n `elem` cs) "contain itself"
    no (n `elem` hs) "hide itself"
    no (any (`elem` cs) fs) "both follow and contain one note"
    no (any (`elem` cs) folks) "contain a note that follows it"
    no (any (`elem` holders) fs) "follow a note that contains it"
    refuseAllIf (not home) (writeFrom w) "The note's home skgrepo is not configured."
