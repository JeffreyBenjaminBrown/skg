-- | PROPOSAL, not wired to the server.
--
-- BUFFER VALIDATION: whether a saved buffer may be saved.
--
-- This supersedes heralds/Skg/Validate (the earlier draft) and
-- heralds/validation-draft.org. The draft hand-rolled its monad and
-- listed the grammar a second time, as a table of shapes; here the
-- monad is 'Skg.Core.Check' (a standard transformer stack), and the
-- grammar is 'Skg.Domain.Grammar', the same declarations the view
-- draws from and the save reads back by. So:
--
-- PART I, THE GRAMMAR'S OWN RULES, is ONE rule ('grammarRule'), not
-- the sixty-odd of catalog A's part II (A42-A108). Each of those was
-- an instance of five shapes, and each shape is a field of 'Position':
--
-- >  PARENT  "a K stands only under …"      'under'      (no position matches: unsayable)
-- >  ONLY    "K's claiming children are …"  'accepts'
-- >  ONCE    "at most one K among siblings" 'once'
-- >  DISTINCT "no two claiming children show one note"  'distinct'
-- >  NONE    "K is not edited"              'refusesEdits'
--
-- A user who declares a folder ('Skg.Domain.Grammar.followersContainersFolder')
-- gets its validation from the declaration; no rule to write.
--
-- The remaining parts are rules the grammar cannot state, because they
-- are about more than one headline, or about the graph:
--
-- PART II, ONE NOTE, MANY HEADLINES. Jeff's three shapes from the
--   herald request: per gnid ('forEachGroup'), "if any satisfies P, no
--   other may" ('atMostOne'), "they don't contradict each other on any
--   field" ('noTwoDisagree').
-- PART III, ONE HEADLINE. Its own metadata against itself.
-- PART IV, THE WRITE-PROTECTED SURFACE. What the user may not have
--   changed, against the graph.
-- PART V, THE PLAN. Rules over the save's instructions
--   ('Skg.Domain.Save'), and over the graph after the save
--   ('AfterTheSave'): ownership, merges, the follow invariants.
-- PART VI, STALENESS. The view was drawn under conditions that no
--   longer hold.
--
-- Every rule is a 'Rule Saving': a name and a check. The checks ask
-- the graph through 'askGraph', and since 'Check' is applicative over
-- 'Q', the questions of independent rules batch ('runRules').
module Skg.Domain.Validation
  ( -- * Validating a save
    Saving (..)
  , validate
  , rules
    -- * Part I: the grammar
  , grammarRule
    -- * Part II: one note, many headlines
  , oneEditableOccurrence
  , deletedOrKept
  , processedOrNot
  , oneEditableViewRequest
  , mergeRequests
    -- * Part III: one headline
  , bodyOnlyOnNotes
  , editRequestsOnlyWhereEditable
  , titledNotes
  , configuredHomes
    -- * Part IV: the write-protected surface
  , writeProtectedUnchanged
  , foreignMemberAsSuchUnchanged
    -- * Part V: the plan
  , ownership
  , moveOrMerge
  , deleteOrMerge
  , conflictingVisibilityRule
  , followInvariants
    -- * Part VI: staleness
  , drawnUnderThisRestriction
  ) where

import Control.Monad (when)
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Skg.Core.Buffer
import Skg.Core.Check
import Skg.Core.Graph
import Skg.Core.Instruction
import Skg.Core.Query (Graph (..), within)
import Skg.Domain.Grammar

-- | What a validation sees: the buffer as saved, the buffer as it was
-- drawn, the plan the save would carry out, and the skgrepo
-- restrictions the view was drawn under and is under now.
data Saving = Saving
  { saved :: Buffer
  , baseline :: Buffer
  , plan :: Plan
  , restrictionDrawnUnder :: [String]
  , restrictionNow :: [String]
  }

-- | All the problems with a save. A save with any 'Refuse' does not
-- happen; one with a 'Confirm' asks first; 'Warn's are told.
validate :: Saving -> Q [Problem]
validate s = runRules s rules

-- | Every rule, in the order the problems are reported.
rules :: [Rule Saving]
rules =
  [ grammarRule
  , oneEditableOccurrence, deletedOrKept, processedOrNot, oneEditableViewRequest, mergeRequests
  , bodyOnlyOnNotes, editRequestsOnlyWhereEditable, titledNotes, configuredHomes
  , writeProtectedUnchanged, foreignMemberAsSuchUnchanged
  , ownership, moveOrMerge, deleteOrMerge, conflictingVisibilityRule, followInvariants
  , drawnUnderThisRestriction ]

--------------------------------------------------------------------------
-- Part I. The grammar's own rules: one rule, from the declarations.

-- | Every headline is somewhere the grammar says it may stand, and its
-- children are what its position accepts, as often as it allows.
grammarRule :: Rule Saving
grammarRule = rule "grammar" $ do
  hs <- judged (everyHeadline . saved)
  forEach hs $ \c -> case positionFor c of
    Nothing ->
      refuseIf (needsAPosition c) [at c]
        (describeKind c ++ " cannot stand here: no position of the grammar puts it under "
         ++ parentName c ++ ".")
    Just p -> do
      let kids = children c
          judgedKids = if acceptsClaimingOnly p then filter claims kids else kids
      forEach judgedKids $ \k ->
        refuseIf (not (accepts p (kind (meta k)))) [name' k]
          (describe (kind (meta k)) ++ " cannot stand in " ++ name p ++ ".")
      when (distinct p) $
        forEachGroup id (mapMaybe (standsFor . meta) (filter claims kids)) $ \g same ->
          refuseIf (length same > 1) [g]
            ("Two claiming children of " ++ name p ++ " show one note; only one may claim.")
      when (once p) $
        refuseIf (length [ s | s <- siblings c, kind (meta s) == kind (meta (here c)) ] > 0) [at c]
          (name p ++ " may stand only once among its siblings.")
      when (refusesEdits p) $ do
        drawnAs <- judged (\s -> lookup (vnid (meta (here c))) (drawnHeadlines s))
        refuseIf (maybe False (not . sameSurface (here c)) drawnAs) [at c]
          (name p ++ " is read-only; edit the .skg file instead.")
  where
    needsAPosition c = kind (meta (here c)) `notElem` [Occurrence, Ghost, Unknown, Restricted, Tombstone]
                       || not (null (ancestors c))
    parentName c = case ancestors c of
      (p : _) -> describe (kind (meta p))
      [] -> "the buffer root"
    describeKind c = describe (kind (meta (here c)))

--------------------------------------------------------------------------
-- Part II. One note, many headlines.

-- | B: a note has at most one editable occurrence in a buffer. (The
-- refresh keeps this so; a hand edit can break it.)
oneEditableOccurrence :: Rule Saving
oneEditableOccurrence = rule "oneEditableOccurrence" $ do
  hs <- judged (editableOccurrences . saved)
  forEachGroup fst hs $ \g vs ->
    refuseIf (length vs > 1) [g] ("Note " ++ g ++ " has more than one editable occurrence.")

-- | No two editable occurrences of a note disagree on whether to
-- delete it. (Subsumed by 'oneEditableOccurrence' today; kept because
-- a user who relaxes that rule still needs this one.)
deletedOrKept :: Rule Saving
deletedOrKept = rule "deletedOrKept" $ do
  hs <- judged (editableOccurrences . saved)
  forEachGroup fst hs $ \g vs ->
    noTwoDisagree (const g) (Just . (DeleteReq `elem`) . editRequests . meta . snd) vs
      ("Note " ++ g ++ " is both deleted and kept.")

-- | No change is marked both processed and unprocessed.
processedOrNot :: Rule Saving
processedOrNot = rule "processedOrNot" $ do
  hs <- judged (map here . everyHeadline . saved)
  let marks = [ (leaf, b) | h <- hs, r <- editRequests (meta h)
                          , (leaf, b) <- case r of
                              ProcessedReq ls -> [ (l, True) | l <- ls ]
                              UnprocessedReq ls -> [ (l, False) | l <- ls ]
                              _ -> [] ]
  forEachGroup fst marks $ \leaf ms ->
    noTwoDisagree (const leaf) (Just . snd) ms
      ("One headline marks " ++ leaf ++ " processed and another unprocessed.")

-- | At most one occurrence of a note asks to be made editable; and
-- none asks to be both editable and write-protected.
oneEditableViewRequest :: Rule Saving
oneEditableViewRequest = rule "oneEditableViewRequest" $ do
  hs <- judged (map here . everyHeadline . saved)
  let asking = [ (g, h) | h <- hs, EditableView `elem` viewRequests (meta h), Just g <- [standsFor (meta h)] ]
  forEachGroup fst asking $ \g vs ->
    refuseIf (length vs > 1) [g] ("More than one occurrence of " ++ g ++ " asks for an editable view.")
  forEach (map snd asking) $ \h ->
    refuseIf (any (`elem` viewRequests (meta h)) [WriteProtectedView, WriteProtectedSubtreeView]) [name' h]
      "One occurrence asks to be both write-protected and editable."

-- | Each note takes part in at most one merge, both its notes exist,
-- and a note does not merge with itself.
mergeRequests :: Rule Saving
mergeRequests = rule "mergeRequests" $ do
  ms <- judged (\s -> [ (a, b) | Merge a b <- instructions (plan s) ])
  let involved = concat [ [a, b] | (a, b) <- ms ]
  forEach ms $ \(a, b) -> do
    known <- askGraph (and <$> traverse (fmap isJust . resolve) [a, b])
    refuseIf (not known) [a, b] "Both merge notes must already be in the graph."
    refuseIf (a == b) [a] "A note cannot merge with itself."
    refuseIf (length (filter (`elem` [a, b]) involved) > 2) [a, b] "A note can take part in only one merge."

--------------------------------------------------------------------------
-- Part III. One headline.

-- | Only a note has a body: on a folder, a property member or a change,
-- a body would be lost.
bodyOnlyOnNotes :: Rule Saving
bodyOnlyOnNotes = rule "bodyOnlyOnNotes" $ do
  hs <- judged (map here . everyHeadline . saved)
  forEach [ h | h <- hs, not (isGnidBearing h) ] $ \h ->
    refuseIf (maybe False (not . null) (headlineBody h)) [name' h]
      (describe (kind (meta h)) ++ " has no body; its text would be lost.")

-- | Delete, merge, flag and strip requests stand only on editable
-- occurrences.
editRequestsOnlyWhereEditable :: Rule Saving
editRequestsOnlyWhereEditable = rule "editRequestsOnlyWhereEditable" $ do
  hs <- judged (map here . everyHeadline . saved)
  forEach [ h | h <- hs, isGnidBearing h, not (editableOccurrence h) ] $ \h ->
    refuseIf (any changesTheNote (editRequests (meta h))) [name' h]
      "A write-protected note cannot carry a delete, merge, flag or strip request; visit an editable view of it first."
  where
    changesTheNote r = case r of
      DeleteReq -> True
      MergeReq _ -> True
      SetFlagReq _ _ -> True
      StripAttributionReq -> True
      _ -> False

-- | An editable note, not being deleted, has a title.
titledNotes :: Rule Saving
titledNotes = rule "titledNotes" $ do
  hs <- judged (map snd . editableOccurrences . saved)
  forEach [ h | h <- hs, DeleteReq `notElem` editRequests (meta h) ] $ \h ->
    refuseIf (all (== ' ') (headlineTitle h)) [name' h] "Editable note has an empty title."

-- | Every occurrence's home is a configured skgrepo.
configuredHomes :: Rule Saving
configuredHomes = rule "configuredHomes" $ do
  hs <- judged (map here . everyHeadline . saved)
  forEach [ h | h <- hs, kind (meta h) == Occurrence ] $ \h -> do
    ok <- askGraph (maybe (pure False) configured (nodeRepo (meta h)))
    refuseIf (not ok) [name' h] "Occurrence must have a skgrepo that exists in the config."

--------------------------------------------------------------------------
-- Part IV. The write-protected surface.

-- | A write-protected occurrence reads as the graph says, or as it was
-- drawn. (Its text is not saved; an edit there would be lost.)
writeProtectedUnchanged :: Rule Saving
writeProtectedUnchanged = rule "writeProtectedUnchanged" $ do
  pairs <- judged (\s -> pairWithBaseline (saved s) (baseline s))
  forEach [ (here c, d) | (c, d) <- pairs, kind (meta (here c)) == Occurrence
                        , writeProtected (meta (here c)) ] $ \(h, drawnAs) -> do
    t <- askGraph (maybe (pure "") (\g -> maybe "" id <$> (resolve g >>= traverse title)) (standsFor (meta h)))
    let ok = headlineTitle h `elem` (t : map headlineTitle (maybe [] pure drawnAs))
    refuseIf (not ok) [name' h]
      "This write-protected occurrence differs from the graph; edit it where it is editable."

-- | A foreign note shown as a member as such keeps its title, and gains
-- no children.
foreignMemberAsSuchUnchanged :: Rule Saving
foreignMemberAsSuchUnchanged = rule "foreignMemberAsSuchUnchanged" $ do
  hs <- judged (everyHeadline . saved)
  forEach [ c | c <- hs, memberAsSuch c, editableOccurrence (here c) ] $ \c ->
    case standsFor (meta (here c)) of
      Nothing -> pure ()
      Just g -> do
        known <- askGraph (resolve g)
        forEach (maybe [] pure known) $ \n -> do
          (mine, t, listed) <- askGraph ((,,) <$> isMine n <*> title n <*> (map gnid <$> content n))
          unless' mine $ do
            refuseIf (headlineTitle (here c) /= t) [g]
              "A foreign note shown as a member of a flock folder keeps its title; edit its follower."
            refuseIf (any (`notElem` listed) (mapMaybe (standsFor . meta) (filter claims (children c)))) [g]
              "Cannot add a child under a foreign note shown as a member; view it as itself."

--------------------------------------------------------------------------
-- Part V. The plan.

-- | What only the owner may do: create in, delete, merge, flag or strip
-- a note in, a skgrepo; move a note to or from one.
ownership :: Rule Saving
ownership = rule "ownership" $ do
  is <- judged (instructions . plan)
  forEach is $ \i -> case i of
    Create g r -> do
      ok <- askGraph (owned r)
      refuseIf (not ok) [g] ("Cannot create a note in foreign skgrepo " ++ skgrepoName r ++ ".")
    MoveHome g r -> do
      from <- askGraph (resolve g >>= traverse home)
      ok <- askGraph ((&&) <$> owned r <*> maybe (pure True) owned from)
      refuseIf (not ok) [g] "Cannot move a note to or from a foreign skgrepo."
    Delete g -> mustOwn g "Cannot delete a foreign note."
    Merge a b -> mustOwn a "Cannot merge a foreign note." >> mustOwn b "Cannot merge a foreign note."
    SetFlag g _ _ -> mustOwn g "Cannot change the flags of a foreign note; this never makes a follower."
    StripAttribution g -> mustOwn g "Cannot strip the attribution of a foreign note."
    _ -> pure ()
  where
    mustOwn g says = do
      mine <- askGraph (resolve g >>= maybe (pure True) isMine)
      refuseIf (not mine) [g] says

-- | A note is not moved and merged in one save.
moveOrMerge :: Rule Saving
moveOrMerge = rule "moveOrMerge" $ do
  is <- judged (instructions . plan)
  let moved = [ g | MoveHome g _ <- is ]
  forEach [ (a, b) | Merge a b <- is, a `elem` moved || b `elem` moved ] $ \(a, b) ->
    refuse [a, b] "Cannot move and merge a note in one save."

-- | A note is not deleted and merged in one save.
deleteOrMerge :: Rule Saving
deleteOrMerge = rule "deleteOrMerge" $ do
  is <- judged (instructions . plan)
  let deleted = [ g | Delete g <- is ]
  forEach [ (a, b) | Merge a b <- is, a `elem` deleted || b `elem` deleted ] $ \(a, b) ->
    refuse [a, b] "Cannot delete a note that this save merges."

-- | EI0: two parts of the buffer do not disagree on whether a note
-- shows another: one hiding it and another listing it.
conflictingVisibilityRule :: Rule Saving
conflictingVisibilityRule = rule "conflictingVisibility" $ do
  is <- judged (instructions . plan)
  let says = [ ((n, m), b) | Members n (ListOf Hides) ms <- is, (m, _) <- ms, b <- [False] ]
          ++ [ ((n, m), b) | Members n (ListOf Contains) ms <- is, (m, _) <- ms, b <- [True] ]
  forEachGroup fst says $ \(n, m) ss ->
    noTwoDisagree (const n) (Just . snd) ss
      ("The buffer both shows and hides " ++ m ++ " in " ++ n ++ ".")

-- | The follow invariants, judged in the graph as the save would leave
-- it: a note does not follow, contain or hide itself; does not both
-- follow and contain one note; does not contain a note that follows
-- it, nor follow one that contains it.
followInvariants :: Rule Saving
followInvariants = rule "followInvariants" $ do
  is <- judged (instructions . plan)
  forEach (nub (map gnidOf is)) $ \g -> do
    let n = Node g
    (fs, cs, hs, folks, holders) <- askGraph $ within AfterTheSave $
      (,,,,) <$> ids (follows n) <*> ids (content n) <*> ids (hides n)
             <*> ids (followers n) <*> ids (containers n)
    let no c why = refuseIf c [g] ("A note may not " ++ why ++ ".")
    no (g `elem` fs) "follow itself"
    no (g `elem` cs) "contain itself"
    no (g `elem` hs) "hide itself"
    no (any (`elem` cs) fs) "both follow and contain one note"
    no (any (`elem` cs) folks) "contain a note that follows it"
    no (any (`elem` holders) fs) "follow a note that contains it"
  where ids q = map gnid <$> q

--------------------------------------------------------------------------
-- Part VI. Staleness.

-- | The view was drawn under the skgrepo restriction now in force.
drawnUnderThisRestriction :: Rule Saving
drawnUnderThisRestriction = rule "drawnUnderThisRestriction" $ do
  (before, now) <- judged (\s -> (restrictionDrawnUnder s, restrictionNow s))
  refuseIf (before /= now) []
    "This view was drawn under another skgrepo restriction; refresh it first."

--------------------------------------------------------------------------
-- Helpers.

editableOccurrences :: Buffer -> [(Gnid, Headline)]
editableOccurrences b =
  [ (g, h) | c <- everyHeadline b, let h = here c, editableOccurrence h, Just g <- [standsFor (meta h)] ]

drawnHeadlines :: Saving -> [(Maybe Vnid, Headline)]
drawnHeadlines s = [ (vnid (meta h), h) | c <- everyHeadline (baseline s), let h = here c ]

-- | Two headlines read the same, ignoring folding and focus.
sameSurface :: Headline -> Headline -> Bool
sameSurface a b = headlineTitle a == headlineTitle b && headlineBody a == headlineBody b

at :: InContext -> String
at = name' . here

name' :: Headline -> String
name' h = fromMaybe (headlineTitle h) (standsFor (meta h))

describe :: Kind -> String
describe k = case k of
  Folder (FolderKind a) -> a
  Change ck -> show ck
  _ -> show k
