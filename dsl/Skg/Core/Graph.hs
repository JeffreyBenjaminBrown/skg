-- | PROPOSAL, not wired to the server.
--
-- The graph, as rules see it: the questions they may ask about notes
-- ('Question'), and the words built on them.
--
-- A SIMPLIFICATION. The herald library asks eight relation questions
-- ('containers', 'content', 'mentions', 'mentioners', 'hides',
-- 'hiders', 'follows', 'followers'). They are four relations, each read
-- in two directions. Here there is one question, 'Related', with a
-- 'Relation' and a 'Direction'; the eight names remain, as one-line
-- definitions. A user who adds nothing new gains nothing, but every
-- rule that is "the same for each relation" (the self-containment
-- rules, the leak-shaped-membership warnings, the herald's counts, the
-- relRepo of a membership) is written once, over 'Relation', instead
-- of four times.
--
-- The notes themselves: a note ('Gnode', a graph node) is its primary ID. Everything
-- else about it is a question, so that a rule reads only what it needs
-- and the engine can batch what many rules need ('Skg.Core.Query').
module Skg.Core.Graph
  ( -- * Asking the graph
    Q
  , Question (..)
  , atHead
    -- * Notes and skgrepos
  , Gnode (..)
  , Gnid
  , Skgrepo (..)
  , Relation (..)
  , allRelations
  , orderedRelations
  , Direction (..)
  , Membership (..)
    -- * The relations, by their usual names
  , related
  , containers
  , content
  , mentions
  , mentioners
  , hides
  , hiders
  , follows
  , followers
  , memberships
    -- * Text search
  , Hit (..)
  , matching
    -- * A note's own fields
  , exists
  , title
  , body
  , aliases
  , aliasRepos
  , extraIds
  , flags
  , home
  , attribution
  , Attribution (..)
  , echoes
  , EchoedField (..)
  , sections
  , Section (..)
    -- * The configuration and the session
  , configured
  , declared
  , changedSinceHead
  , owned
  , isForeign
  , morePublicThan
  , shownNow
  , isMine
    -- * Identity
  , resolve
  ) where

import Data.Kind (Type)
import Skg.Core.Query

-- | A note's primary ID.
type Gnid = String

-- | A gnode: a note of the graph, by its primary ID ('pid' in its
-- '.skg' file). (The server's Rust calls it a graphnode.)
newtype Gnode = Gnode { gnid :: Gnid }
  deriving (Eq, Ord, Show)

-- | A skgrepo, by its name in the config ('[[repos]] name').
newtype Skgrepo = Skgrepo { skgrepoName :: String }
  deriving (Eq, Ord, Show)

-- | The relations a note records about other notes. Each is stored at
-- the note that holds it (the "recorder"), as a list in its '.skg'
-- file; 'LinksTo' is not a list but the links in its title and body.
data Relation = Contains | Follows | Hides | LinksTo
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every relation.
allRelations :: [Relation]
allRelations = [minBound .. maxBound]

-- | The relations whose members a recorder lists in an order of its
-- choosing ('contains' and 'follows'); 'Hides' is a set, and
-- 'LinksTo' is ordered by where the links stand in the text.
orderedRelations :: [Relation]
orderedRelations = [Contains, Follows]

-- | Which way to read a relation: 'Out' from the recorder to its
-- members, 'In' from a member back to the notes that record it.
data Direction = Out | In
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One recorded membership: RECORDER relates MEMBER, the record kept
-- in the skgrepo 'relRepo'. Every relation's records carry one, aliases
-- too ('docs/telescopes.org'); a rule about where a membership is kept
-- (the leak-shaped-membership warnings, the relRepo requests, the
-- skgrepo floors) reads this, not just 'related'.
data Membership = Membership
  { recorder :: Gnode
  , relation :: Relation
  , member :: Gnid
    -- ^ As written: it may name no note ('exists' says), or name one
    -- by an extra ID ('resolve' says which).
  , relRepo :: Skgrepo
  } deriving (Eq, Show)

-- | A follower's record of the note it was followed from, when that
-- note lived in another skgrepo ('docs/follows.org', "Attribution").
data Attribution = Attribution
  { original :: Gnid
  , originalSkgrepo :: String
  , remoteHash :: Maybe String
  , commit :: Maybe String
  , uncommitted :: Bool
  } deriving (Eq, Show)

-- | A field a note may echo from its followee instead of storing it.
data EchoedField = EchoesTitle | EchoesBody
  deriving (Eq, Show)

-- | One file of a note's ID: the slice of the note one skgrepo
-- records ('docs/telescopes.org'). The note itself is composed of its
-- owner's sections only; a section in a skgrepo of another owner is an
-- illegal edit, and is no part of it.
data Section = Section
  { sectionRepo     :: Skgrepo
  , sectionTitle    :: Maybe String
  , sectionBody     :: Maybe String
  , sectionContains :: [Gnid]
  } deriving (Eq, Show)

-- | A note a text search found, and whether it was found through one
-- of its aliases (rather than its title or body).
data Hit = Hit
  { hitNote      :: Gnode
  , throughAlias :: Bool
  } deriving (Eq, Show)

-- | The questions. The answer to a 'Question a' has type 'a'.
data Question :: Type -> Type where
  -- About the graph's notes.
  Related :: Relation -> Direction -> Gnode -> Question [Gnode]
  Memberships :: Gnode -> Question [Membership]
  Exists :: Gnid -> Question Bool
  Resolve :: Gnid -> Question (Maybe Gnode)
  Title :: Gnode -> Question String
  Body :: Gnode -> Question (Maybe String)
  Aliases :: Gnode -> Question [String]
  AliasRepos :: Gnode -> Question [(String, Skgrepo)]
  ExtraIds :: Gnode -> Question [Gnid]
  Flags :: Gnode -> Question [String]
  Home :: Gnode -> Question Skgrepo
  AttributionOf :: Gnode -> Question (Maybe Attribution)
  Echoes :: Gnode -> Question [EchoedField]
  Sections :: Gnode -> Question [Section]
  -- | The notes whose title or an alias (or, if asked, body) holds
  -- every one of the words, best first: the search index's answer.
  Matching :: [String] -> Bool -> Question [Hit]
  -- About the configuration and the session.
  Configured :: Skgrepo -> Question Bool
  Declared :: Question [Skgrepo]
  -- | The notes whose files differ from HEAD's, as git reports them:
  -- new, deleted, or edited.
  ChangedSinceHead :: Question [Gnode]
  Owned :: Skgrepo -> Question Bool
  MorePublicThan :: Skgrepo -> Skgrepo -> Question Bool
  ShownNow :: Skgrepo -> Question Bool

-- | The questions this module asks, in 'Query'. Every rule's type
-- mentions 'Q'; nothing else in the language talks to the server.
type Q = Query Question

-- | Q, asked of the graph at the last commit ('AtHead').
atHead :: Q a -> Q a
atHead = within AtHead

-- | The notes holding every one of WORDS in a title or alias, or, if
-- BODIES, in a body; best first.
matching :: [String] -> Bool -> Q [Hit]
matching ws bodies = ask (Matching ws bodies)

-- | The notes N relates to (Out) or that relate to N (In), in the
-- recorder's order where it has one. Out gives every ID N's list
-- names, even one no note answers to ('resolve' says which): the list
-- holds it still, and a view draws it as a placeholder.
related :: Relation -> Direction -> Gnode -> Q [Gnode]
related r d n = ask (Related r d n)

-- | The usual names. 'content' is what N contains, in N's order.
containers, content, mentions, mentioners, hides, hiders, follows, followers
  :: Gnode -> Q [Gnode]
containers = related Contains In
content = related Contains Out
mentions = related LinksTo Out
mentioners = related LinksTo In
hides = related Hides Out
hiders = related Hides In
follows = related Follows Out
followers = related Follows In

-- | Every membership N records, with each one's relRepo.
memberships :: Gnode -> Q [Membership]
memberships = ask . Memberships

-- | Whether some note has this ID, as its pid or an extra ID.
exists :: Gnid -> Q Bool
exists = ask . Exists

-- | The note an ID names: by its pid, or by an extra ID it acquired in
-- a merge.
resolve :: Gnid -> Q (Maybe Gnode)
resolve = ask . Resolve

-- | N's title, or, if N echoes its title, its followee's (the
-- "unreachable-text placeholder" if that cannot be read).
title :: Gnode -> Q String
title = ask . Title

-- | N's body, or, if it echoes its body, its followee's.
body :: Gnode -> Q (Maybe String)
body = ask . Body

aliases :: Gnode -> Q [String]
aliases = ask . Aliases

-- | Each of N's aliases, with the skgrepo that records it.
aliasRepos :: Gnode -> Q [(String, Skgrepo)]
aliasRepos = ask . AliasRepos

-- | N's IDs other than its pid: those it acquired in merges.
extraIds :: Gnode -> Q [Gnid]
extraIds = ask . ExtraIds

flags :: Gnode -> Q [String]
flags = ask . Flags

-- | Where N was followed from, if from another skgrepo.
attribution :: Gnode -> Q (Maybe Attribution)
attribution = ask . AttributionOf

-- | Which of its fields N echoes from its followee.
echoes :: Gnode -> Q [EchoedField]
echoes = ask . Echoes

-- | Every file of N's ID, in every skgrepo: its owner's sections, and
-- any illegal ones.
sections :: Gnode -> Q [Section]
sections = ask . Sections

-- | Whether the config names R.
configured :: Skgrepo -> Q Bool
configured = ask . Configured

-- | Every configured skgrepo, in the config's order ('[[repos]]'),
-- owned and foreign alike. (The owned ones run most public first.)
declared :: Q [Skgrepo]
declared = ask Declared

-- | The notes whose files differ from HEAD's.
changedSinceHead :: Q [Gnode]
changedSinceHead = ask ChangedSinceHead

-- | Whether A stands strictly more public than B on the privacy
-- ladder (both owned; the ladder is the config's order of owned
-- skgrepos).
morePublicThan :: Skgrepo -> Skgrepo -> Q Bool
morePublicThan a b = ask (MorePublicThan a b)

-- | Whether the session's skgrepo restriction shows R now.
shownNow :: Skgrepo -> Q Bool
shownNow = ask . ShownNow

-- | N's home: its most public section's skgrepo.
home :: Gnode -> Q Skgrepo
home = ask . Home

-- | Whether the user owns R: configured, and not 'foreign = true'.
owned :: Skgrepo -> Q Bool
owned = ask . Owned

-- | Whether R is someone else's: configured, but not the user's.
isForeign :: Skgrepo -> Q Bool
isForeign r = (&&) <$> configured r <*> (not <$> owned r)

-- | Whether N lives in a skgrepo the user owns.
isMine :: Gnode -> Q Bool
isMine n = home n >>= owned
