-- | PROPOSAL, not wired to the server.
--
-- What a save asks for: the instructions a saved buffer reads back as
-- ('Skg.Domain.Save'), and what validation of a save judges
-- ('Skg.Domain.Validation').
--
-- They follow Jeff's sketch ("the parse rules": Merge, Delete, Text,
-- Members). The simplification is 'Members': one instruction for
-- every list a note keeps (its content, its followees, what it hides,
-- its aliases), with a 'Role' naming which. The server has a field
-- intent per list, each with its own combination and supplementation
-- code; most of that code is the same up to the field.
module Skg.Core.Instruction
  ( Plan (..)
  , Instruction (..)
  , Role (..)
  , roleOfRelation
  , instructionsAbout
  , gnidOf
  ) where

import Skg.Core.Graph (Gnid, Relation (..), Skgrepo)

-- | A save's instructions, in the order the buffer read them. Plans
-- combine with '<>', so the read-back of a buffer is the '<>' of what
-- each headline reads back as ('Skg.Core.Buffer.foldBuffer').
newtype Plan = Plan { instructions :: [Instruction] }
  deriving (Eq, Show)

instance Semigroup Plan where
  Plan a <> Plan b = Plan (a ++ b)

instance Monoid Plan where
  mempty = Plan []

-- | One thing the save should do, or one thing the buffer showed that
-- later inferences need ('Shown').
data Instruction
  = Text Gnid (Maybe String) (Maybe (Maybe String))
    -- ^ Redefine the note's title (if Just) and body (if Just; Just
    -- Nothing removes it). Nothing: no opinion, keep the graph's.
  | Members Gnid Role [(Gnid, Maybe Skgrepo)]
    -- ^ The note's list for ROLE is exactly these, in this order, each
    -- with the relRepo it asks for (Nothing: the usual one).
  | Shown Gnid Role [Gnid]
    -- ^ A SIGNAL, not a change: the buffer showed these as the note's
    -- ROLE members (E9, E10, E13). The inferences compare what was
    -- shown with what is read back, to tell a deletion from an
    -- omission ('Skg.Domain.Save').
  | Create Gnid Skgrepo
    -- ^ A new note, with its home.
  | MoveHome Gnid Skgrepo
  | Delete Gnid
  | Merge Gnid Gnid
    -- ^ The first acquires the second.
  | SetFlag Gnid String Bool
  | StripAttribution Gnid
  | FollowInto Gnid Skgrepo
    -- ^ Make a follower of the note, homed in the skgrepo.
  | RestoreNode Gnid
  | RestoreRel Gnid Role Gnid
  | MarkProcessed Gnid [String] Bool
  deriving (Eq, Show)

-- | Which of a note's lists. 'MirroredContentShown' is a signal's
-- role only: what a mirrored-content folder showed, which its
-- gestures are read from.
data Role = ListOf Relation | AliasList | MirroredContentShown
  deriving (Eq, Ord, Show)

roleOfRelation :: Relation -> Role
roleOfRelation = ListOf

-- | The instructions about one note.
instructionsAbout :: Gnid -> Plan -> [Instruction]
instructionsAbout g (Plan is) = filter ((== g) . gnidOf) is

-- | The note an instruction is about (its first gnid).
gnidOf :: Instruction -> Gnid
gnidOf i = case i of
  Text g _ _ -> g
  Members g _ _ -> g
  Shown g _ _ -> g
  Create g _ -> g
  MoveHome g _ -> g
  Delete g -> g
  Merge g _ -> g
  SetFlag g _ _ -> g
  StripAttribution g -> g
  FollowInto g _ -> g
  RestoreNode g -> g
  RestoreRel g _ _ -> g
  MarkProcessed g _ _ -> g
