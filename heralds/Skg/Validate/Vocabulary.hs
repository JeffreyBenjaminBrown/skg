-- | DRAFT, not wired to the server. The words save validation needs
-- that the herald DSL lacks. Each is a typed stub ('gap'): the rules in
-- 'Skg.Validate.Rules' type-check against them, so this module's
-- export list is the list of linguistic gaps. 'heralds/validation-draft.org'
-- says what each would ask of the server.
module Skg.Validate.Vocabulary
  ( -- * What a rule says
    Problem (..)
  , refuse
  , refuseAll
    -- * GAP A: the save's two forests
  , Save
  , saved
  , baseline
  , drawnAs
    -- * GAP B: a headline's own text
  , headlineTitle
  , headlineBody
  , headlineName
    -- * GAP C: the save's plan
  , Write (..)
  , Delete (..)
  , Merge (..)
  , Record (..)
  , writes
  , deletes
  , merges
  , records
  , followers
    -- * GAP D: the configuration and the session
  , configured
  , owned
  , shownNow
  , restrictionRenderedUnder
  , restrictionNow
    -- * GAP E: which graph a question asks
  , unrestricted
  , afterTheSave
  , exists
  , readsAs
  , isMirrorOf
  , mirrorShownFor
  , staleSince
  , echoesTitle
    -- * GAP F: the diff view's change model
  , processedRequests
  ) where

import Skg.Herald.Query (Node (..), Query)
import Skg.Herald.View (Viewnode)

-- | What a rule finds: the headlines to name, and what to say.
data Problem = Problem
  { problemAt :: [Viewnode]
  , problemSays :: String
  }

refuse :: Viewnode -> String -> Problem
refuse v = Problem [v]

refuseAll :: [Viewnode] -> String -> Problem
refuseAll = Problem

gap :: String -> a
gap name = error ("Skg.Validate.Vocabulary: no server support yet for " ++ name)

----------------------------------------------------------------------
-- GAP A. A herald sees one view, as the server last drew it. A save
-- has two: the buffer the user saves, and the baseline, the text the
-- server last drew for it. Several rules compare them.

data Save

-- | The saved buffer's top headlines, parsed.
saved :: Save -> [Viewnode]
saved = gap "saved"

-- | The baseline's top headlines.
baseline :: Save -> [Viewnode]
baseline = gap "baseline"

-- | The baseline headline a saved one keeps the viewnode ID of, if it
-- is an occurrence of the same node.
drawnAs :: Save -> Viewnode -> Maybe Viewnode
drawnAs = gap "drawnAs"

----------------------------------------------------------------------
-- GAP B. A herald needs only metadata; validation reads titles and
-- bodies, and names headlines the way the clients jump to them.

headlineTitle :: Viewnode -> String
headlineTitle = gap "headlineTitle"

headlineBody :: Viewnode -> Maybe String
headlineBody = gap "headlineBody"

-- | "VNID TITLE", as refusals name headlines ('HeadlineName').
headlineName :: Viewnode -> String
headlineName = gap "headlineName"

----------------------------------------------------------------------
-- GAP C. What the save would do. The plan is extracted in Rust (the
-- field intents, visibility resolution, disk supplementation): the
-- rules can read it, not make it.

data Write = Write
  { writeNode :: Node
  , writeHome :: String        -- ^ the home skgrepo the save gives it
  , writeHomeOnDisk :: Maybe String -- ^ Nothing for a new node
  , writeChanges :: Bool       -- ^ differs from disk in any field the buffer speaks to
  , writeFrom :: [Viewnode]    -- ^ the headlines it was read from
  }

data Delete = Delete { deleteNode :: Node, deleteFrom :: [Viewnode] }

data Merge = Merge { acquirer :: Node, acquiree :: Node, mergeFrom :: Viewnode }

-- | A relationship record the save writes: RECORDER's RELATION names
-- MEMBER, in the section of skgrepo RELREPO, which the graph holds at
-- GRAPHRELREPO (Nothing for a new record).
data Record = Record
  { recorder :: Node
  , relation :: String
  , member :: String
  , relRepo :: String
  , graphRelRepo :: Maybe String
  }

writes :: Save -> [Write]
writes = gap "writes"

deletes :: Save -> [Delete]
deletes = gap "deletes"

merges :: Save -> [Merge]
merges = gap "merges"

records :: Save -> [Record]
records = gap "records"

-- | The follows the save would make: an edited foreign note, and the
-- owned skgrepo its clone would live in, if one resolves.
followers :: Save -> [(Node, Maybe String, Viewnode)]
followers = gap "followers"

----------------------------------------------------------------------
-- GAP D. The configuration and the session.

-- | Whether the config names this skgrepo.
configured :: String -> Query Bool
configured = gap "configured"

-- | Whether the user owns this skgrepo ('isMine' asks it of a node).
owned :: String -> Query Bool
owned = gap "owned"

-- | Whether the connection's skgrepo restriction now shows this skgrepo.
shownNow :: Save -> String -> Bool
shownNow = gap "shownNow"

restrictionRenderedUnder :: Save -> [String]
restrictionRenderedUnder = gap "restrictionRenderedUnder"

restrictionNow :: Save -> [String]
restrictionNow = gap "restrictionNow"

----------------------------------------------------------------------
-- GAP E. Which graph a question asks. Herald questions ask the graph
-- as it stands, under the view's restriction.

-- | Ask under no skgrepo restriction.
unrestricted :: Query a -> Query a
unrestricted = gap "unrestricted"

-- | Ask of the graph as the save would leave it.
afterTheSave :: Save -> Query a -> Query a
afterTheSave = gap "afterTheSave"

exists :: Node -> Query Bool
exists = gap "exists"

-- | The title the note reads as under the restriction (its followee's,
-- if it echoes its title).
readsAs :: Node -> Query String
readsAs = gap "readsAs"

echoesTitle :: Node -> Query Bool
echoesTitle = gap "echoesTitle"

-- | Whether the first stands for the second ('mirrors' lists them; this
-- answers in either direction, through other mirrors too).
isMirrorOf :: Node -> Node -> Query Bool
isMirrorOf = gap "isMirrorOf"

-- | The mirror of ORIGINAL the tree containing a headline would show.
mirrorShownFor :: Viewnode -> Node -> Query (Maybe Node)
mirrorShownFor = gap "mirrorShownFor"

-- | How the graph's copy of the node differs from the baseline's, if it
-- does: it changed after the buffer was drawn.
staleSince :: Save -> Node -> Query (Maybe String)
staleSince = gap "staleSince"

----------------------------------------------------------------------
-- GAP F. The diff view's change model: which change leaves a
-- '(processed ...)' or '(unprocessed ...)' request names, an 'all'
-- request or a changeset marker's naming a set the change forest fills
-- in ('leaves_named_at', 'NamedLeafSet::overlap').

-- | The leaves the headline's processed or unprocessed requests name,
-- each with whether it asks processed; leaves are compared as text.
processedRequests :: Viewnode -> Query [(String, Bool)]
processedRequests = gap "processedRequests"
