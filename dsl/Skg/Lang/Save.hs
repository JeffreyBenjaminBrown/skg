-- | What a save does, in skg's language.
--
-- Most of it is said already, by the view the buffer was drawn in:
-- each 'members' part says which of a note's lists the user edits
-- there ('Skg.Lang.Language.members'). What this module adds is one
-- rule, 'savedAsShown', which says what the save makes of what the
-- user removed; what a headline says of its own note ('ownText');
-- what the user can ask of a note ('Request'); and the few choices
-- that are policy rather than consequence ('Policy').
--
-- THE RULE. A save leaves the graph so that, drawn again, the view
-- shows what the user left in it: each part's members as the user left
-- them, in their order, and nothing the user removed from under a note
-- back under it. Of the graphs that would, it leaves the one nearest
-- the graph before, changing only the lists 'levers' names. Every
-- inferred hide follows from that ('Skg.Lang.Content' lists them).
-- When no graph would, the save is refused ('Skg.Lang.SaveMayNot').
--
-- What this hides from whoever writes a view: the order the save
-- works in (its stages); how it finds the nearest graph; which
-- skgrepo records each membership it writes (the one the user asked
-- for, 'RecordIn', else the one it was in, else the most public that
-- reveals nothing more private); how a follower is made of another's
-- note ('ForeignEdit'); and how what the skgrepo restriction hid from
-- view keeps its place in each list (a window's rule, said once at
-- 'Skg.Lang.Language.members').
--
-- What it shows them but does not let them change: the rule itself;
-- the lists a save can write ('Skg.Lang.Language.List'); and what a
-- save can change ('Change').
module Skg.Lang.Save
  ( -- * The rule
    savedAsShown
  , Lever (..)
  , levers
    -- * What a headline says
  , Headline (..)
  , Is (..)
  , ownText
  , Request (..)
  , meaning
    -- * What a save can change
  , Change (..)
  , Entry (..)
    -- * Policy
  , Policy (..)
  , ForeignEdit (..)
  , skgPolicy
  ) where

import Skg.Core.Graph (Gnid, Gnode (..), Skgrepo)
import Skg.Lang.Draw (Drawn (..), Line (..), descendants)
import Skg.Lang.Language (Folder, List (..), titleOf)

--
-- The rule
--

-- | The ways a save may change the graph to satisfy 'savedAsShown',
-- in the order it reaches for them.
data Lever
  = TheList
    -- ^ The list a 'members' part is a window on, if it is the
    -- note's own: what the user put there joins it, what the user
    -- removed leaves it. (A member's content is not the note's own:
    -- what is put there joins it, but what is removed is not taken
    -- from another's list. The next lever removes it from view.)
  | WhatTheNoteHides
    -- ^ What the user removed, and the view would draw under the note
    -- again, the note hides, wherever the part that would draw it
    -- leaves out what the note hides. What the user put back where
    -- the note's hiding kept it out, the note stops hiding.
  deriving (Eq, Show)

-- | The levers, in the order the save reaches for them.
levers :: [Lever]
levers = [TheList, WhatTheNoteHides]

-- | D and its descendants at every level, level by level.
throughout :: Drawn -> [Drawn]
throughout d = concat (takeWhile (not . null) [ descendants k d | k <- [0 ..] ])

-- | Every vnode of DS.
everyHeadline :: [Drawn] -> [Drawn]
everyHeadline = concatMap throughout

-- | Note N's editable headline in DS, if it has one.
editableOccurrence :: Gnode -> [Drawn] -> Maybe Drawn
editableOccurrence n ds = case [ d | d@(Drawn (NoteLine m True _) _) <- everyHeadline ds, m == n ] of
  (d : _) -> Just d
  [] -> Nothing

-- | A headline as 'savedAsShown' compares it: a note by its ID, a
-- folder by its name in brackets, a value by its text.
label :: Line -> String
label (NoteLine (Gnode g) _ _) = g
label (FolderLine f) = "[" ++ titleOf f ++ "]"
label (ValueLine t _) = show t

-- | Every descendant of D (levels 1 and down), each by its label.
everythingBelow :: Drawn -> [String]
everythingBelow d = [ label l | Drawn l _ <- drop 1 (throughout d) ]

-- | Whether a save reads the headline back.
claimsLine :: Line -> Bool
claimsLine (NoteLine _ _ c) = c
claimsLine (FolderLine _) = False
claimsLine (ValueLine _ c) = c

-- | D and each of its descendants, by the path to it, with its members:
-- the children (descendants 1) a save reads back.
membersBelow :: Drawn -> [([String], [String])]
membersBelow = go []
  where
    go path d@(Drawn line _) =
      let here = path ++ [label line]
          kids = descendants 1 d
      in (here, [ label l | Drawn l _ <- kids, claimsLine l ]) : concatMap (go here) kids

-- | Whether REDRAWN, the view drawn again from the graph a save left,
-- shows what the user left in LEFT, the buffer as saved (each new
-- headline in it standing for the note the save made of it): under
-- each note the user could edit, every headline holds the same members
-- in the same order, and nothing shows that the user had removed.
savedAsShown :: [Drawn] -> [Drawn] -> Bool
savedAsShown left redrawn = and
  [ membersBelow d' == membersBelow d
    && all (`elem` everythingBelow d) (everythingBelow d')
  | d@(Drawn (NoteLine n True _) _) <- everyHeadline left
  , Just d' <- [editableOccurrence n redrawn] ]

--
-- What a headline says
--

-- | What a headline shows.
data Is
  = ANote (Maybe Gnode) -- ^ a note; Nothing for one the user typed, which is new
  | AFolder Folder      -- ^ a folder
  | AValue              -- ^ text that is no note, such as an alias
  deriving (Eq, Show)

-- | What the user can ask of a note, on its headline.
data Request
  = Delete
  | Merge Gnode             -- ^ this note acquires that one
  | Flag String Bool
  | StripAttribution
  | RecordIn Skgrepo        -- ^ record its membership in its parent's list here
  | MakeEditable            -- ^ a view request: draw this occurrence editable
  | ShowPart String         -- ^ a view request: draw the part of this name ('onRequest')
  deriving (Eq, Show)

-- | A vnode as the user leaves it in the buffer, before the save.
data Headline = Headline
  { is        :: Is
  , editable  :: Bool
  , titleText :: String
  , bodyText  :: Maybe String
  , asks      :: [Request]
  }

--
-- What a save can change
--

-- | One entry of a list: a note (or an alias's text), and the skgrepo
-- that records it.
data Entry = Entry
  { entry      :: Either Gnid String
  , recordedIn :: Skgrepo
  } deriving (Eq, Show)

-- | What a save can change in the graph.
data Change
  = Created Gnode Skgrepo
  | Retitled Gnode String
  | Rebodied Gnode (Maybe String)
  | Relisted Gnode List [Entry] -- ^ the note's list of that kind, now this
  | Deleted Gnode               -- ^ and it leaves every list that named it
  | Merged Gnode Gnode
  | Flagged Gnode String Bool
  | AttributionStripped Gnode
  deriving (Eq, Show)

-- | What a headline says of its own note: if it is editable, its
-- title and body are the note's. A headline the user typed is a new
-- note, homed where the nearest note above it is.
ownText :: Gnode -> Headline -> [Change]
ownText n h
  | not (editable h) = []
  | otherwise = case is h of
      ANote _ -> [Retitled n (titleText h), Rebodied n (bodyText h)]
      _ -> []

-- | What a request asks the save for. View requests ask it for
-- nothing: they ask the next drawing ('Skg.Lang.Refresh').
meaning :: Gnode -> Request -> [Change]
meaning n r = case r of
  Delete -> [Deleted n]
  Merge m -> [Merged n m]
  Flag f b -> [Flagged n f b]
  StripAttribution -> [AttributionStripped n]
  RecordIn _ -> []
  MakeEditable -> []
  ShowPart _ -> []

--
-- Policy
--

-- | What becomes of an edit to a note that is not the user's.
data ForeignEdit
  = Refused
    -- ^ The save is refused.
  | ToAFollower
    -- ^ The edit goes to a note of the user's that follows the other,
    -- made for it if there is none, homed where the user may write.
  deriving (Eq, Show)

-- | What the rule leaves open, decided once.
data Policy = Policy
  { editingAnothersNote  :: ForeignEdit
    -- ^ The user edits the title, body or content of a note that is not
    -- theirs.
  , placingUnderAnothers :: ForeignEdit
    -- ^ The user puts a child under another's note, drawn as a member
    -- of a flock.
  }

-- | skg's policy today. (Two answers to one question: see
-- "simplifications" in dsl/README.org.)
skgPolicy :: Policy
skgPolicy = Policy
  { editingAnothersNote = ToAFollower
  , placingUnderAnothers = Refused }
