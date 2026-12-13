-- | What a save may not do, in skg's language: each rule a sentence,
-- an outcome, and what it judges.
--
-- Three kinds of rule, by where they come from:
--
-- * 'byTheView': rules nobody writes, because a view says them. A
--   headline can stand only where the view could draw one of its
--   kind; and so on.
-- * 'graphRules': what the graph never holds, judged in the graph a
--   save would leave. Most are a relation that must reach nothing from
--   any note of the user's: "a note follows nothing it contains" is
--   @never (followees `within` content)@. The rest judge each note
--   ('everyNote').
-- * 'bufferRules' and 'saveRules': what one note's headlines, one
--   headline, or the save as a whole must be. Jeff's three shapes are
--   the words for them: per note ('eachNote'), at most one may
--   ('atMostOne'), and none may disagree ('agreeOn').
--
-- What this hides from whoever writes a rule: when each is judged
-- (before the save writes anything; a graph rule, of the graph it
-- would leave, and at startup); that a graph rule broken at startup
-- only warns where another's note is involved, so that the server
-- starts whatever a foreign skgrepo holds; and that every problem a
-- save has is reported at once, not only the first.
--
-- Some rules need no writing, because the vocabulary cannot break
-- them: no 'Change' takes an ID from a note, so no save drops one.
--
-- What it shows them but does not let them change: the outcomes
-- ('Outcome'), and what a rule can judge ('Judges').
module Skg.Lang.SaveMayNot
  ( Rule (..)
  , Outcome (..)
  , Judges (..)
  , Implied (..)
  , Session (..)
  , refuse
  , warn
  , never
  , everyNote
  , eachNote
  , eachHeadline
  , ofTheSave
  , eachChange
  , ofTheSession
  , atMostOne
  , agreeOn
    -- * The rules
  , byTheView
  , graphRules
  , bufferRules
  , saveRules
  , sessionRules
  ) where

import Skg.Core.Graph (Gnode, Q, Skgrepo)
import qualified Skg.Core.Graph as G
import Skg.Lang.Language
import Skg.Lang.Save

-- | What happens when a rule is broken.
data Outcome
  = Refuse   -- ^ the save does not happen
  | Warn     -- ^ it does, and the user is told
  deriving (Eq, Show)

-- | What the view was drawn under, and what is in force now.
data Session = Session
  { restrictionDrawnUnder :: [Skgrepo]
  , restrictionNow        :: [Skgrepo]
  }

-- | The rules a view implies, which nobody writes ('byTheView').
data Implied
  = StandsWhereItCould
    -- ^ A headline stands only where a sentence of the view could draw
    -- one of its kind: a note in a part that draws notes, a value in
    -- one that draws values, a folder where a sentence names it, once.
  | MembersOnce
    -- ^ A part's members name each note once.
  | UnreadTextStands
    -- ^ What no part reads stands as drawn: a write-protected note's
    -- title and body, the IDs, the flags.
  | ShowableAsLeft
    -- ^ Some graph satisfies 'savedAsShown': no two parts ask the note
    -- both to hide a child and to show it.
  deriving (Eq, Show, Enum, Bounded)

-- | What a rule can judge.
data Judges
  = TheGraphAfter Relation
    -- ^ This relation reaches nothing from any note of the user's.
  | EveryNote (Gnode -> Q Bool)
    -- ^ This holds of every note, in the graph the save would leave.
  | EachNote ([Headline] -> Bool)
    -- ^ Of all the headlines in the buffer showing one note.
  | EachHeadline (Headline -> Bool)
    -- ^ Of each headline in the buffer.
  | TheSave ([Change] -> Bool)
    -- ^ Of all the changes the save would make.
  | EachChange (Change -> Q Bool)
    -- ^ Of each change the save would make, asked of the graph before
    -- it.
  | TheSession (Session -> Bool)
    -- ^ Of the session the save is made in.
  | Implied Implied
    -- ^ Said by the view; see 'byTheView'.

-- | A rule: what happens when it is broken, what it tells the user,
-- and what it judges.
data Rule = Rule
  { outcome :: Outcome
  , says    :: String
  , judges  :: Judges
  }

-- | A rule that refuses the save (warns), with this message.
refuse, warn :: String -> Judges -> Rule
refuse = Rule Refuse
warn = Rule Warn

-- | R reaches nothing, from any note, in the graph the save leaves.
never :: Relation -> Judges
never = TheGraphAfter

-- | The other kinds of 'Judges', as words to write rules with.
everyNote :: (Gnode -> Q Bool) -> Judges
everyNote = EveryNote

eachNote :: ([Headline] -> Bool) -> Judges
eachNote = EachNote

eachHeadline :: (Headline -> Bool) -> Judges
eachHeadline = EachHeadline

ofTheSave :: ([Change] -> Bool) -> Judges
ofTheSave = TheSave

eachChange :: (Change -> Q Bool) -> Judges
eachChange = EachChange

ofTheSession :: (Session -> Bool) -> Judges
ofTheSession = TheSession

-- | At most one of XS satisfies P.
atMostOne :: (a -> Bool) -> [a] -> Bool
atMostOne p xs = length (filter p xs) <= 1

-- | All of XS agree on F.
agreeOn :: Eq b => (a -> b) -> [a] -> Bool
agreeOn f xs = case map f xs of
  [] -> True
  (y : ys) -> all (== y) ys

-- | Whether the headline makes a request that P picks out.
asking :: (Request -> Bool) -> Headline -> Bool
asking p = any p . asks

--
-- The rules
--

-- | What a view implies (see 'Implied').
byTheView :: [Rule]
byTheView =
  [ refuse "A headline stands where nothing of its kind can." (Implied StandsWhereItCould)
  , refuse "A list names a note twice." (Implied MembersOnce)
  , refuse "An edit of something the save does not read." (Implied UnreadTextStands)
  , refuse "The buffer asks a note both to show and to hide a child." (Implied ShowableAsLeft) ]

-- | What the graph never holds.
graphRules :: [Rule]
graphRules =
  [ refuse "A note contains itself."                 $ never (content `within` itself)
  , refuse "A note follows itself."                  $ never (followees `within` itself)
  , refuse "A note hides itself."                    $ never (hidden `within` itself)
  , refuse "A note follows a note it contains."      $ never (followees `within` content)
  , refuse "A note contains a note that follows it." $ never (content `within` followers)
  , refuse "An ID names two notes." $
      everyNote (\n -> G.extraIds n >>= fmap (all (== Just n)) . traverse G.resolve)
  , refuse "A note's home is not a configured skgrepo." $
      everyNote (\n -> G.home n >>= G.configured)
  , warn "A membership is recorded in a skgrepo that is not configured." $
      everyNote (\n -> G.memberships n >>= allM (G.configured . G.relRepo))
  , warn "A membership is recorded more publicly than the note it names (C-c s r moves it)." $
      everyNote (\n -> G.memberships n >>= allM (notLeaking n)) ]
  where
    -- Judged against the member's home, or, if it names no note, the
    -- recorder's; only where both skgrepos are the user's.
    notLeaking n m = do
      target <- G.resolve (G.member m)
      against <- G.home (maybe n id target)
      mineBoth <- (&&) <$> G.owned (G.relRepo m) <*> G.owned against
      leaks <- G.morePublicThan (G.relRepo m) against
      pure (not (mineBoth && leaks))
    allM f = fmap and . traverse f

-- | What the buffer being saved must be.
bufferRules :: [Rule]
bufferRules =
  [ refuse "A note is editable in two places."       $ eachNote (atMostOne editable)
  , refuse "A note's headlines disagree on deleting it." $ eachNote (agreeOn deleting)
  , refuse "A note asks twice to be made editable."  $ eachNote (atMostOne (asking (== MakeEditable)))
  , refuse "A headline asks to be both editable and write-protected." $
      eachHeadline (\h -> not (asking (== MakeEditable) h
                               && asking (`elem` [MakeWriteProtected, WriteProtectSubtree]) h))
  , refuse "Only a note has a body."                 $ eachHeadline (\h -> isNote h || bodyText h == Nothing)
  , refuse "An editable note has no title."          $ eachHeadline (\h -> not (editable h) || deleting h || titleText h /= "")
  , refuse "A request stands where nothing is edited." $
      eachHeadline (\h -> editable h || not (asking isEdit h)) ]
  where
    isNote h = case is h of
      ANote _ -> True
      _ -> False
    deleting = asking (== Delete)
    isEdit r = case r of
      Delete -> True
      Merge _ -> True
      Flag _ _ -> True
      StripAttribution -> True
      RecordIn _ -> True
      RestoreNode -> True
      RestoreMembership -> True
      _ -> False

-- | What the save, as a whole, must be.
saveRules :: [Rule]
saveRules =
  [ refuse "A note is merged twice, or merged and deleted." $
      ofTheSave (\cs -> all (\n -> atMostOne (fates n) cs) (merged cs))
  , refuse "A merge names a note the graph lacks." $
      eachChange (\c -> case c of
        Merged a b -> (&&) <$> G.exists (G.gnid a) <*> G.exists (G.gnid b)
        _ -> pure True)
  , refuse "A note merges with itself." $
      ofTheSave (all (\c -> case c of Merged a b -> a /= b; _ -> True))
    -- An edit of another's title, body or content goes to a follower
    -- ('Skg.Lang.Save.skgPolicy'); these have nowhere to go.
  , refuse "Only its owner deletes, merges, flags or strips a note." $
      eachChange (\c -> case c of
        Deleted n -> mine n
        Merged a b -> (&&) <$> mine a <*> mine b
        Flagged n _ _ -> mine n
        AttributionStripped n -> mine n
        _ -> pure True) ]
  where
    merged cs = concat [ [a, b] | Merged a b <- cs ]
    fates :: Gnode -> Change -> Bool
    fates n c = case c of
      Merged a b -> n == a || n == b
      Deleted a -> n == a
      _ -> False

-- | What the session must be.
sessionRules :: [Rule]
sessionRules =
  [ refuse "The view was drawn under another skgrepo restriction; refresh it first." $
      ofTheSession (\s -> restrictionDrawnUnder s == restrictionNow s) ]
