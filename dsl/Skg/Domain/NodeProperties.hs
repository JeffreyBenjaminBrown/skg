-- | PROPOSAL, not wired to the server.
--
-- NODE PROPERTIES: the invariants of the graph itself (catalog B,
-- B1-B17), whatever buffer produced it.
--
-- Each is a rule about ONE note (or one of its memberships), checked
-- in two PHASES: at startup over every note, and at a save over the
-- notes the save could have changed ('saveScope'). The server checks
-- them in hand-written passes, one per phase, with a scope derived by
-- hand for each family (catalog B, section 6). Here:
--
-- * A rule is a function of a note, so the phase is only WHICH notes
--   it is run on ('Phase', 'notesToJudge').
--
-- * The scope of a save is a 'Path' walk ('saveScope'): the notes the
--   plan touches, and one hop along contains and follows, either way,
--   in the graph after the save. The server's derivation
--   ('derive_fork_rule_scope') is this walk; its comment explains each
--   clause in prose. Here the walk is the explanation.
--
-- * SEVERITY MAY DEPEND ON THE PHASE. B10 (a note contains a note
--   that follows it) is one rule in the server's code but three in
--   catalog B's rendering, because at startup it refuses when both
--   notes are owned and warns when one is foreign, and at a save it
--   always refuses. Here it is one rule whose severity is a function
--   ('severityFor'). The silly distinction was the notation's.
--
-- * Rules that are the implementation checking itself are NOT here:
--   B11 (the stored inverse indexes equal their definitions) is
--   vacuous when, as here, 'containers' IS 'related Contains In'.
--   B1 (no two notes share a pid) is unsayable: a note IS its pid.
--   B16-B17 are about files, which the graph abstracts away.
module Skg.Domain.NodeProperties
  ( -- * Checking the graph
    Phase (..)
  , Judging (..)
  , checkGraph
  , notesToJudge
  , saveScope
  , properties
    -- * The invariants
  , duplicateExtraId
  , configuredHome
  , notItsOwnMember
  , followeeNotContained
  , followerNotContained
  , noExtraIdRevoked
  , configuredRelRepos
  , noLeakShapedMembership
    -- * Phase-dependent severity
  , severityFor
  ) where

import Data.List (nub)
import Skg.Core.Check
import Skg.Core.Graph
import Skg.Core.Instruction
import Skg.Core.Path
import Skg.Core.Query (Graph (..), within)

-- | When the graph is judged.
data Phase
  = Startup         -- ^ Every note, as loaded.
  | AtSave Plan     -- ^ The notes the plan could change, after it.

-- | What the rules see.
data Judging = Judging
  { phase :: Phase
  , everyNote :: [Node]   -- ^ At startup, all of them. (The graph has no "all notes" question.)
  }

-- | All the problems with the graph in this phase.
checkGraph :: Judging -> Q [Problem]
checkGraph j = runRules j properties

-- | The invariants, in the order they are reported.
properties :: [Rule Judging]
properties =
  [ duplicateExtraId, configuredHome
  , notItsOwnMember, followeeNotContained, followerNotContained
  , noExtraIdRevoked, configuredRelRepos, noLeakShapedMembership ]

--------------------------------------------------------------------------
-- Identity (B2, B3, B12).

-- | B2, B3: each of a note's extra IDs resolves to that note. One rule
-- for two of the server's: "no ID is an extra ID of two notes" (B2)
-- and "no ID is one note's pid and another's extra ID" (B3) both say
-- that an ID names one note, and 'resolve' is that naming.
duplicateExtraId :: Rule Judging
duplicateExtraId = rule "duplicateExtraId" $ eachNote $ \n -> do
  ids <- inJudgedGraph (extraIds n)
  forEach ids $ \i -> do
    carrier <- inJudgedGraph (resolve i)
    refuseIf (maybe False (/= n) carrier) [gnid n, i]
      ("ID " ++ i ++ " names more than one note.")

-- | B4, B5: every note's home is configured. (The server checks this
-- twice, in two passes with two messages; one rule here.)
configuredHome :: Rule Judging
configuredHome = rule "configuredHome" $ eachNote $ \n -> do
  ok <- inJudgedGraph (home n >>= configured)
  refuseIf (not ok) [gnid n] ("Note " ++ gnid n ++ " has an unconfigured home skgrepo.")

-- | B12: a save drops no extra ID a note had. (A transition rule: it
-- compares two graphs.)
noExtraIdRevoked :: Rule Judging
noExtraIdRevoked = rule "noExtraIdRevoked" $ do
  j <- judged phase
  case j of
    Startup -> pure ()
    AtSave _ -> eachNote $ \n -> do
      (before, after) <- askGraph ((,) <$> within Baseline (extraIds n) <*> within AfterTheSave (extraIds n))
      let lost = filter (`notElem` after) before
      refuseIf (not (null lost)) [gnid n]
        ("Saving " ++ gnid n ++ " would revoke extra IDs " ++ unwords lost
         ++ ". Skg keeps acquired IDs stable because another dataset may link to them.")

--------------------------------------------------------------------------
-- The follow rules (B6-B10).

-- | B6-B8: an owned note does not follow, contain or hide itself.
notItsOwnMember :: Rule Judging
notItsOwnMember = rule "notItsOwnMember" $ eachNote $ \n -> do
  mine <- inJudgedGraph (isMine n)
  unless' (not mine) $ forEach [Follows, Contains, Hides] $ \r -> do
    ms <- inJudgedGraph (related r Out n)
    refuseIf (n `elem` ms) [gnid n] ("A note may not " ++ verb r ++ " itself.")
  where
    verb r = case r of
      Follows -> "follow"
      Contains -> "contain"
      Hides -> "hide"
      LinksTo -> "link to"

-- | B9: an owned note does not both follow and contain one note.
followeeNotContained :: Rule Judging
followeeNotContained = rule "followeeNotContained" $ eachNote $ \n -> do
  (mine, fs, cs) <- inJudgedGraph ((,,) <$> isMine n <*> follows n <*> content n)
  unless' (not mine) $
    forEach [ m | m <- fs, m `elem` cs, m /= n ] $ \m ->
      refuse [gnid n, gnid m] "A note may not contain a note it follows."

-- | B10: no note contains a note that follows it, when either is
-- owned. ONE rule; its severity depends on the phase and on ownership
-- ('severityFor').
followerNotContained :: Rule Judging
followerNotContained = rule "followerNotContained" $ eachNote $ \e -> do
  folks <- inJudgedGraph (followers e)
  cs <- inJudgedGraph (content e)
  forEach [ f | f <- folks, f `elem` cs, f /= e ] $ \f -> do
    (ownsF, ownsE) <- inJudgedGraph ((,) <$> isMine f <*> isMine e)
    j <- judged phase
    forEach (maybe [] pure (severityFor j ownsF ownsE)) $ \s ->
      report s [gnid f, gnid e] "A note may not contain a note that follows it, nor follow a note that contains it."

-- | B10's severity: none if both notes are foreign; refuse at a save;
-- at startup, refuse if both are owned, else warn (the server starts
-- anyway, so that a foreign skgrepo's state cannot lock the user out).
severityFor :: Phase -> Bool -> Bool -> Maybe Severity
severityFor ph ownsF ownsE
  | not (ownsF || ownsE) = Nothing
  | AtSave _ <- ph = Just Refuse
  | ownsF && ownsE = Just Refuse
  | otherwise = Just Warn

--------------------------------------------------------------------------
-- Memberships (B13-B15).

-- | B13: every membership's skgrepo is configured. (A warning: the
-- save goes through.)
configuredRelRepos :: Rule Judging
configuredRelRepos = rule "configuredRelRepos" $ eachNote $ \n -> do
  ms <- inJudgedGraph (memberships n)
  forEach ms $ \m -> do
    ok <- inJudgedGraph (configured (relRepo m))
    warnIf (not ok) [gnid (recorder m), member m]
      ("A membership is kept in " ++ skgrepoName (relRepo m) ++ ", which is not configured.")

-- | B14, B15: an owned membership is no more public than its member's
-- home (or, if the member is absent, than its recorder's home). One
-- rule: "the home it is judged against" is the member's, else the
-- recorder's.
noLeakShapedMembership :: Rule Judging
noLeakShapedMembership = rule "noLeakShapedMembership" $ eachNote $ \n -> do
  ms <- inJudgedGraph (memberships n)
  forEach ms $ \m -> do
    let r = relRepo m
    ownedR <- inJudgedGraph (owned r)
    unless' (not ownedR) $ do
      target <- inJudgedGraph (resolve (member m))
      against <- inJudgedGraph (home (maybe n id target))
      ownedAgainst <- inJudgedGraph (owned against)
      leaks <- inJudgedGraph (morePublicThan r against)
      warnIf (ownedAgainst && leaks) [gnid (recorder m), member m]
        ("A membership kept in " ++ skgrepoName r ++ " names a note whose home "
         ++ skgrepoName against ++ " is more private. Move it with skg-set-relRepo (C-c s r).")

--------------------------------------------------------------------------
-- Helpers.

-- | Run F on each note to judge, in the graph after the save when
-- saving.
eachNote :: (Node -> Check Judging ()) -> Check Judging ()
eachNote f = notesToJudge >>= \ns -> forEach ns f

-- | The notes a rule judges: all of them at startup; the save's scope
-- at a save, judged in the graph as the save leaves it.
notesToJudge :: Check Judging [Node]
notesToJudge = do
  j <- judged id
  case phase j of
    Startup -> pure (everyNote j)
    AtSave p -> askGraph (within AfterTheSave (saveScope p))

-- | The notes a save could put in violation: those it touches, and
-- those one contains- or follows-hop away from them, either way. (A
-- pair rule like B10 has two ends; the touched note may be the end
-- the rule does not report.) In the graph after the save.
saveScope :: Plan -> Q [Node]
saveScope p = walkAll (hopsEitherWay 1 [Contains, Follows]) touched
  where touched = map Node (nub (map gnidOf (instructions p)))

-- | Ask in the graph the rules judge: the graph after the save when
-- saving, the graph as loaded at startup.
inJudgedGraph :: Q a -> Check Judging a
inJudgedGraph q = do
  j <- judged phase
  askGraph (case j of
    Startup -> q
    AtSave _ -> within AfterTheSave q)
