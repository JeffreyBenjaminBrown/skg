-- | PROPOSAL, not wired to the server.
--
-- A buffer, as every domain sees it: a forest of headlines, each with
-- its metadata parsed into a typed record ('Meta'), its title and its
-- body. The same type serves the view the server draws (view
-- construction makes one), the buffer the user saves (save generation
-- and validation read one), and the view a herald reads (the last one
-- drawn).
--
-- WHY TYPED METADATA. The herald library holds metadata as an
-- s-expression and asks for atoms by name ('has "writeProtected" v'),
-- so a misspelt atom is silently false. Here it is a record, so a
-- misspelling does not compile, and a rule's type says what it reads.
-- The s-expression stays the wire format; parsing it is the engine's.
--
-- RECURSION SCHEMES. A buffer is a rose tree ('Data.Tree'). Every
-- domain walks it in one of three ways, and each way is a standard
-- recursion scheme from Kmett's @recursion-schemes@:
--
-- * VIEW CONSTRUCTION grows a tree from a seed (a note and the
--   position it stands in). That is an ANAMORPHISM ("unfold"): give a
--   function from a seed to one headline and the seeds of its
--   children, and @ana@ grows the whole tree. Ours asks the graph as it
--   goes, so it is the monadic unfold, 'unfoldM' (in @containers@,
--   @Data.Tree.unfoldTreeM@).
--
-- * SAVE GENERATION boils a tree down to one value (the save's
--   instructions, which combine with '<>'). That is a CATAMORPHISM
--   ("fold"): give what one headline contributes given what its
--   children contributed, and @cata@ boils the tree. When a headline's
--   contribution needs its children themselves and not only what they
--   contributed, it is a PARAMORPHISM (@para@).
--
-- * VALIDATION and HERALDS look at each headline in its context: its
--   ancestors, its siblings. That is the "inherited attribute" of
--   attribute grammars: thread the context down ('withContext') and
--   then judge each headline on its own. The same pattern, zipped with
--   the baseline buffer, pairs each saved headline with the headline it
--   was drawn as ('pairWithBaseline').
--
-- Why use the schemes, and not plain recursion? Each scheme does its
-- own recursion, so a rule cannot forget a child or recurse twice, and
-- a reader sees from the scheme's name what shape of walk it is: an
-- unfold builds, a fold consumes. The rules themselves are then
-- functions of ONE headline, which is the point of the whole language.
module Skg.Core.Buffer
  ( -- * Buffers and headlines
    Buffer
  , Headline (..)
  , Meta (..)
  , plainMeta
    -- * Kinds
  , Kind (..)
  , FolderKind (..)
  , ChangeKind (..)
  , isFolder
  , isGnidBearing
    -- * Requests
  , EditRequest (..)
  , ViewRequest (..)
    -- * Facts the server writes into a view
  , ViewFacts (..)
  , noViewFacts
  , Warrant (..)
  , DiffFacts (..)
  , Existence (..)
    -- * Headlines in context
  , InContext (..)
  , withContext
  , everyHeadline
  , pairWithBaseline
  , numberViewnodes
    -- * Recursion schemes on buffers
  , foldBuffer
  , paraBuffer
  , unfoldM
  , Vnid
  ) where

import Data.Functor.Base (TreeF (..))
import Data.Traversable (mapAccumL)
import Data.Functor.Foldable (cata, para)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Data.Tree (Tree (..), Forest, unfoldTreeM)
import Skg.Core.Graph (Gnid, Skgrepo)

-- | A buffer: the headlines with no parent, each with its subtree.
-- (The server's buffer root, 'forestRoot', is the forest itself.)
type Buffer = Forest Headline

-- | One headline: its metadata, its title and its body.
data Headline = Headline
  { meta :: Meta
  , headlineTitle :: String
  , headlineBody :: Maybe String
  } deriving (Eq, Show)

-- | A viewnode ID, '(vnid X)': the server's name for a headline, which
-- survives redraws and is how a saved headline is paired with the one
-- it was drawn as. A headline the user typed has none.
type Vnid = String

-- | The metadata of a headline: the parts of 'shared/metadata-fields.json',
-- in its order.
data Meta = Meta
  { vnid :: Maybe Vnid
  , focused :: Bool
  , folded :: Bool
  , bodyFolded :: Bool
  , kind :: Kind
  , standsFor :: Maybe Gnid
    -- ^ '(gnid X)': the note it stands for, if it stands for one
    -- ('isGnidBearing').
  , nodeRepo :: Maybe Skgrepo
    -- ^ '(skgRepos (nodeRepo R))': the note's home as drawn, or as the
    -- user asks for it (a home skgrepo move is an edit of this).
  , relRepoRequest :: Maybe Skgrepo
    -- ^ '(editRequest (relRepo R))': keep this headline's membership in
    -- its parent in R.
  , noClaim :: Bool
    -- ^ It stands under its parent without being its member: "what
    -- stands here is not read as a member of what it stands under".
  , writeProtected :: Bool
  , contentInPart :: Bool
    -- ^ Its content is not all drawn: what is missing is not removed.
  , inPlaceOf :: Maybe Gnid
    -- ^ It is a mirror drawn in place of this original.
  , editRequests :: [EditRequest]
  , viewRequests :: [ViewRequest]
  , viewFacts :: ViewFacts
  , diffFacts :: Maybe DiffFacts
  } deriving (Eq, Show)

-- | Metadata for a headline of kind K with nothing else said: what a
-- headline the user typed reads as, and what view construction starts
-- from.
plainMeta :: Kind -> Meta
plainMeta k = Meta
  { vnid = Nothing, focused = False, folded = False, bodyFolded = False
  , kind = k, standsFor = Nothing, nodeRepo = Nothing, relRepoRequest = Nothing
  , noClaim = False, writeProtected = False, contentInPart = False
  , inPlaceOf = Nothing, editRequests = [], viewRequests = []
  , viewFacts = noViewFacts, diffFacts = Nothing }

-- | What a headline is. In the server these are three unrelated
-- enumerations (the viewnode kinds, the folder kinds and the change
-- kinds); here, one sum type.
data Kind
  = Occurrence           -- ^ 'node': a note, drawn.
  | Ghost                -- ^ A note the graph no longer has (diff view).
  | Unknown              -- ^ An ID no note answers to.
  | Restricted           -- ^ A note the skgrepo restriction keeps out.
  | AliasMember          -- ^ One alias, in an alias folder.
  | IdMember             -- ^ One ID, in an ID folder.
  | FlagMember           -- ^ One flag, in a flags folder.
  | Change ChangeKind    -- ^ A change viewnode (diff view).
  | Folder FolderKind
  | Tombstone            -- ^ What stands where something could no longer be said.
  deriving (Eq, Ord, Show)

-- | A folder kind, by the atom that names it in metadata. NOT a closed
-- enumeration: the built-in kinds are names the grammar
-- ('Skg.Domain.Grammar') gives meanings to, and a user who adds a
-- position to the grammar adds a folder kind by naming it. The server
-- today has eighteen kinds in a Rust enum, with a 'match' over them in
-- each of a dozen places; here a kind means only what its position
-- says.
newtype FolderKind = FolderKind { folderAtom :: String }
  deriving (Eq, Ord, Show)

-- | The kinds of change viewnode the diff view draws.
data ChangeKind
  = OldText | BodyDiff | HomeSkgrepoMove | RelRepoMove | ChangesetMarker | OtherChanges
  deriving (Eq, Ord, Show)

isFolder :: Headline -> Bool
isFolder h = case kind (meta h) of
  Folder _ -> True
  _ -> False

-- | Whether it stands for a note: an occurrence, a ghost, or a
-- gnid-only viewnode (unknown, restricted).
isGnidBearing :: Headline -> Bool
isGnidBearing h = kind (meta h) `elem` [Occurrence, Ghost, Unknown, Restricted]

-- | '(editRequest ...)': something the save should do to the note.
data EditRequest
  = DeleteReq
  | MergeReq Gnid              -- ^ This note acquires that one.
  | SetFlagReq String Bool     -- ^ '(flag NAME true|false)'.
  | StripAttributionReq
  | RestoreNodeReq             -- ^ Diff view, on a ghost.
  | RestoreRelReq              -- ^ Diff view, on an occurrence.
  | ProcessedReq [String]      -- ^ Diff view: these changes are processed.
  | UnprocessedReq [String]
  deriving (Eq, Show)

-- | '(viewRequests ...)': something the next draw should do.
data ViewRequest
  = FolderOf String            -- ^ '(folder RELNAME)': draw that relation's folder(s).
  | EditableView
  | WriteProtectedView
  | WriteProtectedSubtreeView
  | FlagsView
  | FollowRequest              -- ^ Make the note follow this one (explicit).
  deriving (Eq, Show)

-- | '(view ...)': what the server says about a headline it drew, for
-- heralds and for the next save. Only what the rules here read.
data ViewFacts = ViewFacts
  { warrant :: Warrant
  , cycleFact :: Bool          -- ^ 'cycle': it is its own ancestor.
  , omittedBody :: Bool
  , repoBoundary :: Bool       -- ^ Its home differs from its viewparent's.
  , followedFact :: Bool
  , containerwardChain :: Bool -- ^ It stands in a containerward chain.
  , counts :: [(String, Int)]  -- ^ The relation counts the server drew it with.
  } deriving (Eq, Show)

noViewFacts :: ViewFacts
noViewFacts = ViewFacts ByGraph False False False False False []

-- | Why a headline stands where it does: the graph says so, or the
-- diff view's baseline (HEAD) does, or nothing does any more.
data Warrant = ByGraph | ByHead | NoWarrant
  deriving (Eq, Show)

-- | '(diff ...)': what changed, in the diff view.
data DiffFacts = DiffFacts
  { nodeChange :: Maybe Existence      -- ^ '(node added|removed)'
  , propertiesChanged :: Bool
  , relChange :: Maybe Existence       -- ^ '(rel added|removed)', toward its viewparent
  , leaves :: [String]                 -- ^ '(leaves N OBJECT...)': what processing would cover
  , processed :: [String]
  } deriving (Eq, Show)

data Existence = Added | Removed | Unchanged
  deriving (Eq, Show)

-- | A headline with everything above and around it: the inherited
-- attribute that validation and heralds judge by.
data InContext = InContext
  { here :: Headline
  , children :: [Headline]
  , ancestors :: [Headline]   -- ^ Its parent first.
  , siblings :: [Headline]    -- ^ Its parent's other children, in order.
  , depth :: Int              -- ^ 1 for a headline with no parent.
  }

-- | Pair each saved headline with the headline it was drawn as (the
-- baseline headline with the same viewnode ID), or Nothing for one
-- the user typed. The validation draft's gap A ("two forests").
pairWithBaseline :: Buffer -> Buffer -> [(InContext, Maybe Headline)]
pairWithBaseline saved baseline =
  [ (c, vnid (meta (here c)) >>= (`Map.lookup` drawn)) | c <- everyHeadline saved ]
  where
    drawn = Map.fromList (mapMaybe keyed (concatMap flattenT baseline))
    keyed h = (\v -> (v, h)) <$> vnid (meta h)
    flattenT (Node h kids) = h : concatMap flattenT kids

-- | Every headline in context, parents before children, in buffer
-- order: what a rule that judges headlines one at a time ranges over.
everyHeadline :: Buffer -> [InContext]
everyHeadline = concatMap flatten' . withContext
  where flatten' (Node x kids) = x : concatMap flatten' kids

-- | Each headline of the buffer in its context, in tree shape.
--
-- This is the "thread the context down" walk: a fold can only pass
-- information up, so the ancestors are carried down by an unfold over
-- (ancestors, subtree) pairs instead. It is 'unfoldM' in the identity
-- monad.
withContext :: Buffer -> Forest InContext
withContext roots = map (go [] roots) roots
  where
    go above level (Node h kids) =
      Node (InContext h (map rootLabel kids) above
                      [rootLabel s | s <- level, rootLabel s /= h]
                      (length above + 1))
           (map (go (h : above) kids) kids)

-- | Give every headline a viewnode ID, in buffer order: what the
-- server does to a view it sends. (A headline the user types has
-- none; that is how a save tells it from one the server drew.)
numberViewnodes :: Buffer -> Buffer
numberViewnodes = snd . mapAccumL (mapAccumL number) (0 :: Int)
  where number k h = (k + 1, h { meta = (meta h) { vnid = Just ("v" ++ show k) } })

-- | Boil a tree down, children first: the catamorphism. F gets one
-- headline and what its children's subtrees boiled down to.
--
-- > instructionsOf = foldBuffer (\h kids -> emit h <> mconcat kids)
foldBuffer :: (Headline -> [r] -> r) -> Tree Headline -> r
foldBuffer f = cata (\(NodeF h rs) -> f h rs)

-- | As 'foldBuffer', but F also sees each child's subtree as it was:
-- the paramorphism. Needed where what a headline contributes depends on
-- its children themselves (a folder reads back its members' titles).
paraBuffer :: (Headline -> [(Tree Headline, r)] -> r) -> Tree Headline -> r
paraBuffer f = para (\(NodeF h kids) -> f h kids)

-- | Grow a tree from a seed, asking as it goes: the monadic
-- anamorphism. STEP turns a seed into its headline and its children's
-- seeds. (@Data.Tree.unfoldTreeM@ from @containers@; with
-- @recursion-schemes@ it would be @anaM@ on @TreeF@.)
unfoldM :: Monad m => (seed -> m (Headline, [seed])) -> seed -> m (Tree Headline)
unfoldM = unfoldTreeM
