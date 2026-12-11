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
-- RECURSION SCHEMES. A buffer is a rose tree ('Data.Tree'). Each walk
-- the server makes over a view is one of five kinds, each a standard
-- recursion scheme (Kmett's @recursion-schemes@, or @containers@), and
-- each with an order the scheme states rather than leaves to the code.
-- The table in 'Skg.Domain.View' says which walk is which.
--
-- * GROWING A TREE FROM SEEDS is an ANAMORPHISM ("unfold"): say what
--   one seed becomes (a headline, and the seeds of its children), and
--   the scheme grows the rest. The server grows views in LEVEL ORDER
--   (breadth-first): its budget of editable notes is spent nearest
--   the root first, and of two occurrences of one note the shallower
--   keeps the editability. So the unfold here is 'unfoldLevels', which
--   grows a whole level before the next, and asks the graph about a
--   whole level as one batch. ('unfoldM', the depth-first
--   unfold, @Data.Tree.unfoldTreeM@, is kept for walks whose order
--   does not matter; with @recursion-schemes@ it would be @anaM@ on
--   @TreeF@.)
--
-- * BOILING A TREE DOWN to one value is a CATAMORPHISM ("fold"):
--   say what one headline makes of what its children made, and @cata@
--   does the rest, children before their parent (POSTORDER). Save
--   generation boils a buffer down to instructions; the refresh's
--   pruning ('Skg.Domain.View.pruneTombstones') boils it down to a
--   smaller buffer, so that a tombstone emptied by the pruning of its
--   children goes too. When a headline needs its children themselves,
--   not only what they made, it is a PARAMORPHISM (@para@).
--
-- * CARRYING SOMETHING DOWN (a headline's ancestors, its viewparent's
--   home) is the "inherited attribute" of attribute grammars, Gibbons's
--   DOWNWARD ACCUMULATION ('inherit', and 'withContext' for the whole
--   context): parents before children (PREORDER). Validation and
--   heralds judge each headline in the context it carries; the
--   refresh's tail sets the facts read from above ('cycle',
--   'repoBoundary'). The same pattern, zipped with the baseline
--   buffer, pairs each saved headline with the headline it was drawn
--   as ('pairWithBaseline').
--
-- * VISITING EVERY HEADLINE IN ORDER, carrying a state from one to the
--   next, is 'mapAccumL': in preorder, from 'Traversable' (numbering
--   viewnodes), or in level order, 'mapAccumLevels' (which occurrence
--   of a note keeps its editability).
--
-- * BUILDING A TREE FROM ITS LEAVES has no one scheme of its own: it
--   is an unfold toward the roots (from each leaf, its paths up, along
--   'containers'), then a fold of those paths into one forest, sharing
--   what they share ('spanningForest'). That forest is the minimal
--   spanning forest of the leaves under their roots: what the diff
--   view draws, and what a user's folder of search hits would.
--
-- WHAT THE TYPES CATCH. A scheme's argument handles one layer, so a
-- walk cannot forget a child or visit one twice. Which cases a layer
-- covers is a 'case' over 'Kind'; the library is compiled with
-- @-Werror=incomplete-patterns@ ('skg-dsl.cabal'), so a rule that
-- forgets a kind of headline does not compile.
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
  , unfoldLevels
  , mapAccumLevels
  , inherit
  , foldBuffer
  , paraBuffer
  , unfoldM
  , spanningForest
  , Vnid
  ) where

import Data.Functor.Base (TreeF (..))
import Data.Functor.Identity (Identity (..))
import Data.Traversable (mapAccumL)
import Data.Functor.Foldable (cata, para)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Data.Tree (Tree (..), Forest, flatten, unfoldTreeM)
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

-- | Give every headline that lacks a viewnode ID one, in buffer order
-- (preorder, 'Traversable''s order), numbering on from the highest the
-- buffer holds: what the server does to a view it sends
-- ('assign_viewnode_ids'). A headline the user types has none; that is
-- how a save tells it from one the server drew.
numberViewnodes :: Buffer -> Buffer
numberViewnodes b = snd (mapAccumL (mapAccumL number) next b)
  where
    next = 1 + maximum ((-1) : [ k | h <- concatMap flatten b
                                   , Just ('v' : ds) <- [vnid (meta h)]
                                   , [(k, "")] <- [reads ds] ])
    number k h = case vnid (meta h) of
      Just _ -> (k, h)
      Nothing -> (k + 1, h { meta = (meta h) { vnid = Just ("v" ++ show (k :: Int)) } })

-- | Grow a forest from SEEDS a level at a time: the breadth-first
-- anamorphism. STEP gets every seed of one level, in level order, and
-- the walk's state, and returns the state after that level and, for
-- each seed, its label and the seeds of its children. No seed is
-- grown before every seed of the level above it, and the seeds of a
-- level are grown together, so a step that asks the graph with
-- 'traverse' asks for the whole level in one round.
--
-- (@containers@ has @unfoldForestM_BF@, which grows in the same
-- order, but one seed at a time, so that no two questions batch: a
-- tree three wide took 28 rounds where one a single note wide took 12.)
unfoldLevels :: Monad m => (s -> [seed] -> m (s, [(a, [seed])])) -> s -> [seed] -> m (s, Forest a)
unfoldLevels _ s [] = pure (s, [])
unfoldLevels step s seeds = do
  (s', grown) <- step s seeds
  (s'', below) <- unfoldLevels step s' (concatMap snd grown)
  pure (s'', snd (mapAccumL attach below grown))
  where
    attach rest (a, kids) =
      let (mine, rest') = splitAt (length kids) rest
      in (rest', Node a mine)

-- | Visit every label in level order, carrying a state from one to
-- the next: 'mapAccumL', breadth-first. ('Traversable' on 'Tree'
-- visits in preorder.) It is 'unfoldLevels' with no questions, each
-- subtree its own seed.
mapAccumLevels :: (s -> a -> (s, b)) -> s -> Forest a -> (s, Forest b)
mapAccumLevels f s0 forest = runIdentity (unfoldLevels step s0 forest)
  where
    step s level =
      let (s', bs) = mapAccumL f s (map rootLabel level)
      in Identity (s', zip bs (map subForest level))

-- | Carry an attribute down: each label's is F of its parent's (I's, at
-- the roots) and of the label itself. The downward accumulation;
-- parents before children.
--
-- > ancestorsOf = inherit (\above h -> h : above) []   -- each with itself first
inherit :: (i -> a -> i) -> i -> Forest a -> Forest (i, a)
inherit f i = map (\(Node a kids) -> let j = f i a in Node (j, a) (inherit f j kids))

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

-- | Grow a tree from a seed, asking as it goes, depth-first: the
-- monadic anamorphism in preorder. STEP turns a seed into its headline
-- and its children's seeds. No walk of view construction uses it: the
-- server grows views in level order ('unfoldLevels').
-- (@Data.Tree.unfoldTreeM@ from @containers@; with @recursion-schemes@
-- it would be @anaM@ on @TreeF@.)
unfoldM :: Monad m => (seed -> m (Headline, [seed])) -> seed -> m (Tree Headline)
unfoldM = unfoldTreeM

-- | The forest of PATHS, each from a root down, with the paths that
-- share a beginning sharing it: their trie, in the order the paths
-- first name each label. A fold: each path is added to the forest the
-- ones before it made. Given the paths from the roots to some leaves,
-- it is the minimal spanning forest of those leaves under their roots:
-- every label is on some path, and none stands twice under one parent.
--
-- > spanningForest [[1,2,4], [1,3], [1,2,5]]  ==  1 (2 (4, 5), 3)
spanningForest :: Eq a => [[a]] -> Forest a
spanningForest = foldl (flip addPath) []
  where
    addPath [] f = f
    addPath (x : xs) f = case break ((== x) . rootLabel) f of
      (before, Node _ kids : after) -> before ++ Node x (addPath xs kids) : after
      _ -> f ++ [Node x (addPath xs [])]
