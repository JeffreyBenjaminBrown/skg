-- | skg's language: for each kind of headline, one sentence saying
-- what stands under it. The same sentence says what a view draws there
-- and what a save reads back from it.
--
-- > aliasFolder ==> [ members aliases ]
--
-- reads "an alias folder's members are its note's aliases": a view
-- draws them there, and a save makes the note's aliases what the user
-- leaves there. And
--
-- > flock ==>
-- >   [ members followees
-- >   , followersOnly
-- >   , indirect
-- >   , unlessEmpty hiddenOutside ]
--
-- reads "a flock folder's members are the note's followees; after them
-- it shows the note's other followers, then its indirect partners,
-- then, unless it is empty, the folder of what the note hides outside
-- them". A view is a list of such sentences ('Skg.Lang.Content' is
-- skg's own, 'Skg.Lang.Search' the search's), and a user's folder is
-- one more ('Skg.Lang.MyFolders').
--
-- The rest of skg is said in these words too:
--
-- * what a save reads: 'members' and 'editably' parts, and one rule
--   ('Skg.Lang.Save');
-- * what a refresh keeps of the buffer it redraws ('Skg.Lang.Refresh');
-- * what a save may not do ('Skg.Lang.SaveMayNot');
-- * what a search finds, and what it asks first ('Skg.Lang.Search',
--   'Skg.Lang.Ask').
--
-- MEMBERS. A 'members' part is a 'Window' on one of the lists a note
-- stores ('List'): its content, its followees, what it hides, its
-- aliases. Only such a part can be read back, and the type says so:
-- 'members' takes a window, and 'followers', which a note does not
-- store, is no window. A window may be narrowed ('minus', 'within',
-- 'keeping', 'dropping') and stays a window: it then shows part of
-- the list, and a save writes only that part.
--
-- The sentences say nothing of how a view is drawn or a save carried
-- out. That is the engine's ('Skg.Lang.Draw' draws); the two lists
-- below say where the line falls.
--
-- What the language hides from whoever writes a view (the engine
-- decides it, and no sentence can say otherwise):
--
-- * The order headlines are drawn in, level by level from the roots,
--   and which questions go to the graph together (all of a level's).
-- * Which sentence speaks for a headline when several fit: the most
--   specific ('memberOf' over a folder's own over 'note'), and of two
--   equally specific, the first in the list.
-- * Which occurrence of a note is editable: under 'oneOccurrencePerNote',
--   the first an 'editably' part draws under an editable note, nearest
--   the roots first; and the node limit those are counted against,
--   which is the caller's ('Skg.Lang.Draw.draw'), not the view's. Every
--   other note is write-protected, and every folder and value.
-- * That a relation reaches each note once, and that '<>' puts A's
--   notes first.
-- * Which gnode a relation reads from when its sentence names no
--   ancestor ('nearestAncestorGnode'): the one the vnode shows, or, at a folder or a
--   value (which show none), the one its nearest ancestor shows. This
--   is a default only: what a folder holds is whatever its sentence
--   says, read from whichever ancestors it names ('fromAncestor').
-- * Where a view that substitutes ('substituting') draws a note's
--   mirror in its place: wherever an 'editably' part draws it, and at
--   a root. Every other part draws the note itself (raw), and a note
--   drawn raw where another mirror would stand, if editable, draws its
--   own content raw too; substitution resumes below that.
-- * Which perspective a headline is drawn from: the one a request set
--   at it or at its nearest ancestor that has one
--   ('Skg.Lang.Request.SeeFrom'), else its root's home.
-- * What a view drawn across HEAD ('acrossHead') draws: under each
--   headline, what a part reaches now and what it reached at the last
--   commit, each note tagged with how it changed; a note the graph no
--   longer has drawn as its ghost, write-protected, holding its old
--   content.
-- * How deep 'toDepth' counts: notes only; folders take no level.
-- * That a chain ('chainOf') never draws a note under itself.
-- * How a request finds its headline: it stands on one headline of
--   the buffer, and the redraw carries it to the headline matching
--   that one ('Skg.Lang.Draw.redraw'), so it holds at that occurrence
--   of the note and no other. Only a folder can be asked for
--   ('onRequest'); the other requests are the engine's
--   ('Skg.Lang.Request').
-- * How 'unlessEmpty' decides a folder is empty: by working out what
--   it would hold, one level down.
-- * That a user's folder ('userFolder') is drawn whole by its shape:
--   no sentence speaks for anything inside it, and nothing in it is
--   editable.
-- * How a refresh matches what it redraws against what the buffer
--   shows ('Skg.Lang.Refresh' says what it keeps).
--
-- What the language shows whoever writes a view, but does not let them
-- change:
--
-- * What a vnode can show ('Vnode'): a gnode, a folder, or a value.
--   Folders are the one kind a user adds to ('IsFolder'). No sentence
--   can be about a value: an alias has nothing under it.
-- * What a sentence can be about ('Pattern'): every note, a root, a
--   member of some folders, or a folder itself.
-- * The two editing rules ('Editing').
-- * The two shapes of a user's folder ('Shape'). 'inContext' always
--   follows content, by the first path found.
-- * When a part may appear ('Appears'): always, on request, when a
--   test holds, or unless empty.
-- * The lists a note stores ('List'), and so which parts can be
--   members. A view cannot store anything new.
-- * The one rule a save follows ('Skg.Lang.Save.savedAsShown'): what
--   it writes is whatever makes the view show what the user left in
--   it. A view says what each part shows; it cannot say how a removal
--   is written, only make it possible (by leaving out what the note
--   hides) or not.
-- * What a relation reads ('SitedVnode'): the vnode it is drawn under, and
--   that vnode's ancestors. Not what stands under it: that is what the
--   relation is about to draw. So what stands under a vnode, a folder
--   or a note alike, can depend on any of its ancestors. Under a member
--   of a flock stands what the member contains that the flock's note
--   (ancestor 2) does not hide; under the folder 'hidden in it', below
--   that member, what the member (ancestor 1) contains that the note
--   (ancestor 3) hides. Each is one sentence ('Skg.Lang.Content').
-- * The questions the graph answers ('Skg.Core.Graph'): every relation
--   and test is built from those, and no other.
-- * What a drawn view is ('Skg.Lang.Draw.Drawn'): vnodes, each with
--   its descendants ('Skg.Lang.Draw.descendants'), each note editable
--   or not, claiming or not.
--
-- Defaults are the common case, so only the exceptions are written.
-- A part is drawn in the graph's order, always, write-protected, and
-- claiming nothing. 'members' says what a save reads back; 'onRequest',
-- 'whenever' and 'unlessEmpty' say when a part is drawn; 'editably'
-- marks the content that is edited in place; and 'toDepth' says how
-- far down a sentence's parts go.
--
-- The relations ('content', 'followers' and the rest) are an algebra:
-- '<>' joins two, 'minus' takes one from another, 'within' keeps what
-- both reach, 'ofEach' composes, and 'recursively' follows one all the
-- way.
--
-- Each file defines a word before it uses it, so it reads from the
-- simplest words up: here, from where a headline stands to whole views.
-- (For the big picture first, read a file from the bottom.)
module Skg.Lang.Language
  ( -- * Gnodes and vnodes
    IsFolder (..)
  , Folder (..)
  , labelOf
  , Vnode (..)
  , SitedVnode (..)
  , ancestor
  , ancestors
  , gnodeOf
  , nearestAncestorGnode
  , rootShowing
  , showingUnder
  , Rel (..)
    -- * Parts
  , Shape (..)
  , Members (..)
  , FolderDef (..)
  , Draws (..)
  , Appears (..)
  , List (..)
  , Window (..)
  , Part (..)
  , onRequest
  , forgetting
  , forgettingAll
  , keptEmpty
  , whenever
  , unlessEmpty
    -- * Members: windows on what a note stores
  , members
  , claims
  , editably
  , editableAsSuch
  , fromNowOnly
  , followedWhenCut
  , Listed (..)
    -- * Relations
  , Relation
  , Narrowable (..)
  , relOf
  , relate
  , relation
  , content
  , containers
  , mentions
  , mentioners
  , hidden
  , hiders
  , followees
  , followers
  , itself
  , shownByAncestors
  , noteHere
  , parentNoteThrough
  , formerly
  , fillingIn
  , upward
  , minus
  , within
  , keeping
  , dropping
  , ofEach
  , fromAncestor
  , recursively
  , upTo
  , chainOf
    -- * Values: what is not a note
  , values
  , valuesAt
  , aliases
  , ids
  , flags
    -- * Tests
  , has
  , mine
  , homedIn
  , anyOf
    -- * Folders
  , folder
  , folderOf
  , userFolder
  , flat
  , inContext
    -- * Sentences
  , Pattern (..)
  , specificity
  , fits
  , note
  , root
  , Folders (..)
  , memberOf
  , Subject (..)
  , Sentence (..)
  , (==>)
  , toDepth
    -- * Views
  , Editing (..)
  , oneOccurrencePerNote
  , oneOccurrenceEachOf
  , MirrorRule
  , View (..)
  , view
  , editing
  , substituting
  , acrossHead
  , withFolders
  ) where

import Data.List (nub)
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Typeable (Typeable, cast)
import qualified Data.Set as Set
import Skg.Core.Graph (Gnode (..), Q)
import qualified Skg.Core.Graph as G
import Skg.Core.Query (anyM, concatMapM, filterM)

--
-- Gnodes and vnodes
--
-- A gnode ('Gnode', from 'Skg.Core.Graph') is a note of the graph. A
-- vnode is a headline of a view. One gnode may be shown by many vnodes,
-- or by none. (The server's Rust calls them graphnodes and viewnodes.)

-- | A kind of folder. Folders come in sum types: skg's own are
-- 'Skg.Lang.Content.ContentFolder' (a flock, an alias folder, ...). A
-- user adds folders with a sum type of their own and an instance of
-- this class ('Skg.Lang.MyFolders.MyFolder'); no list of all folders
-- needs editing.
class (Typeable f, Eq f, Show f) => IsFolder f where
  -- | The folder's label: what its headline's herald says. A folder's
  -- headline has no title; the server writes its metadata, naming the
  -- folder, and the herald shows the label.
  folderLabel :: f -> String
  -- | How a headline's metadata names the folder in a view request to
  -- draw it ('(viewRequests (folder NAME))'), if one can: the server's
  -- name for the relation it shows. Several folders may share a name,
  -- which then asks for each. A user's folders have none.
  metadataName :: f -> Maybe String
  metadataName _ = Nothing

-- | A folder of any kind. Two are equal when they are the same value of
-- the same type.
data Folder = forall f. IsFolder f => Folder f

instance Eq Folder where
  (==) :: Folder -> Folder -> Bool
  Folder a == Folder b = Just a == cast b

instance Show Folder where
  show :: Folder -> String
  show (Folder f) = show f

-- | A folder's label ('folderLabel').
labelOf :: Folder -> String
labelOf (Folder f) = folderLabel f

-- | What a vnode shows.
data Vnode
  = GnodeVnode Gnode
  | FolderVnode Folder
  | ValueVnode String    -- ^ text that is no note, such as an alias
  | TombstoneVnode       -- ^ a tombstone: something stood here
  deriving (Eq, Show)

-- | A vnode where it stands: what it shows, and the sited vnode it
-- stands under ('Nothing' for a root). This is what a relation reads.
-- What stands under it is not here: a relation is read to draw that.
-- (A vnode once drawn, with what stands under it, is a
-- 'Skg.Lang.Draw.Drawn'.)
data SitedVnode = SitedVnode
  { vnode      :: Vnode
  , parent     :: Maybe SitedVnode
  , heldBefore :: [Gnode]
    -- ^ in a redraw, the notes the buffer's old headline here held, in
    -- its order ('formerly'); drawn afresh, none
  }

-- | V's ancestor N levels up: V itself at 0, its parent at 1, and so
-- on; 'Nothing' above the root.
ancestor :: Int -> SitedVnode -> Maybe SitedVnode
ancestor 0 v = Just v
ancestor n v = parent v >>= ancestor (n - 1)

-- | V's ancestors at every level, nearest first: V, its parent, ...
ancestors :: SitedVnode -> [SitedVnode]
ancestors v = v : maybe [] ancestors (parent v)

-- | The gnode V shows, if it shows one.
gnodeOf :: Vnode -> Maybe Gnode
gnodeOf v = case v of
  GnodeVnode g -> Just g
  _ -> Nothing

-- | The gnode a relation reads from at V when its sentence names no
-- ancestor: the one V shows, or, if V is a folder or a value (which
-- show none), the one its nearest ancestor shows. This is only a
-- default. It says nothing of what a folder holds: that is up to the
-- folder's sentence, which can read from any ancestor ('fromAncestor').
nearestAncestorGnode :: SitedVnode -> Maybe Gnode
nearestAncestorGnode = listToMaybe . mapMaybe (gnodeOf . vnode) . ancestors

-- | A root vnode showing G.
rootShowing :: Gnode -> SitedVnode
rootShowing g = SitedVnode (GnodeVnode g) Nothing []

-- | A vnode showing G, under V.
showingUnder :: Gnode -> SitedVnode -> SitedVnode
showingUnder g v = SitedVnode (GnodeVnode g) (Just v) []

-- | A way from a vnode to a list of gnodes: 'content' leads from a
-- note to what it contains. ('Relation', below, makes one usable in a
-- view.)
newtype Rel = Rel { relFn :: SitedVnode -> Q [Gnode] }

--
-- Parts
--

-- | How a user's folder (one the user defines: 'userFolder') draws the
-- notes it finds: each alone, or where it sits.
data Shape = Flat | InContext
  deriving (Eq, Show)

-- | What a folder holds.
data Members
  = BySentence      -- ^ what the view says stands under this folder ('folder')
  | Listed Rel      -- ^ the notes a 'Rel' reaches, each drawn as the view draws a note
  | Found Shape Rel -- ^ a user's folder: what a 'Rel' finds, drawn whole, in a 'Shape'

-- | A folder as a part draws it: which folder, and what it holds.
data FolderDef = FolderDef
  { whichFolder :: Folder
  , holds       :: Members
  }

-- | What a part puts under a headline.
data Draws
  = Notes Rel              -- ^ the notes a 'Rel' reaches, each a headline
  | Chain Rel              -- ^ the same, each holding what the 'Rel' reaches from it, and so on ('chainOf')
  | AFolder FolderDef      -- ^ a folder
  | Values (SitedVnode -> Q [String])  -- ^ text that is no note, such as aliases

-- | When a part is drawn.
data Appears
  = Always
  | OnRequest                -- ^ when the user asks for it under the headline
  | Whenever (SitedVnode -> Q Bool)  -- ^ when this holds of the vnode it is drawn under
  | UnlessEmpty              -- ^ when it would hold something

-- | The lists a note stores, and so the only lists a save can change
-- to match what the user left under a headline. (A note also stores its title, body and flags, which its
-- own headline says, and its IDs, which nothing edits.)
data List = Content | Followees | Hidden | Aliases
  deriving (Eq, Show)

-- | One of the lists a note stores ('list'), and how much of it is
-- shown ('shownBy': all of it, or less, if narrowed). A save writes
-- back only through a window, so only into a stored list ('members').
-- 'content' is a window on all of the note's content.
data Window = Window
  { list    :: List
  , shownBy :: Part
  }

-- | One kind of thing that stands under a headline: under a note, for
-- instance, its content is one part and its folder of aliases another.
-- A view says, for each kind of headline, which parts stand under it,
-- in order (a 'Sentence'). This one says that two parts stand under a
-- flock folder: the note's followees, then the followers it does not
-- follow:
--
-- > flock ==> [ members followees, followersOnly ]
data Part = Part
  { draws        :: Draws
    -- ^ What the part puts under the headline: notes, a folder, or
    -- text that is no note.
  , readBack     :: Maybe Window
    -- ^ Into which of the note's lists a save writes what the user
    -- leaves in this part ('members'); 'Nothing' if the part is only
    -- shown.
  , appears      :: Appears
    -- ^ When the part is drawn: always, on request, or on a condition.
  , editableHere :: Bool
    -- ^ 'editably': drawn only under an editable note, where each note
    -- the part draws may be editable too.
  , depthLimit   :: Maybe Int
    -- ^ How many levels of notes the part draws ('toDepth'); 'Nothing'
    -- for no limit.
  , cutFollows   :: Bool
    -- ^ 'followedWhenCut'.
  , nowOnly      :: Bool
    -- ^ 'fromNowOnly'.
  , staysEmpty   :: Bool
    -- ^ 'keptEmpty'.
  , forgets      :: Maybe (SitedVnode -> Gnode -> Q Bool)
    -- ^ 'forgetting': for a folder, which of the members a refresh
    -- finds standing in it that claim nothing and that the graph no
    -- longer puts there go, rather than staying unwarranted (⊥).
  }

-- | A part drawing D, every default taken: always drawn,
-- write-protected, read back by no save, with no depth limit.
part :: Draws -> Part
part d = Part { draws = d, readBack = Nothing, appears = Always
              , editableHere = False, depthLimit = Nothing, cutFollows = False
              , nowOnly = False, staysEmpty = False, forgets = Nothing }

-- | F, a folder that stays drawn at a refresh when it would hold
-- nothing. Without it, a folder the buffer had that would now hold
-- nothing goes, unless a save reads its members.
keptEmpty :: Part -> Part
keptEmpty f = f { staysEmpty = True }

-- | F, a folder, in which a member that claims nothing and that the
-- graph no longer puts there goes at a refresh where TEST holds of the
-- folder's vnode and the member's note, rather than staying,
-- unwarranted (⊥). (Without it, every such member stays: see
-- 'Skg.Lang.Draw.redraw'.) A relation TEST asks reads from the
-- folder's note, as any relation asked at a folder does.
forgetting :: Part -> (SitedVnode -> Gnode -> Q Bool) -> Part
forgetting f test = f { forgets = Just test }

-- | F, a folder in which every member that claims nothing and that the
-- graph no longer puts there goes at a refresh: its members are
-- derived, so such a member stands for nothing the graph says.
forgettingAll :: Part -> Part
forgettingAll f = f `forgetting` \_ _ -> pure True

-- | P, a folder, drawn only when the user asks for it under the
-- headline. A request names the folder, so only a folder can be asked
-- for: any other part is refused.
onRequest :: Part -> Part
onRequest p = case draws p of
  AFolder _ -> p { appears = OnRequest }
  _ -> error "onRequest: only a folder can be asked for"

-- | P, drawn when TEST holds of the vnode it is drawn under.
whenever :: Part -> (SitedVnode -> Q Bool) -> Part
whenever p test = p { appears = Whenever test }

infixl 5 `whenever`

-- | P, drawn when it holds something.
unlessEmpty :: Part -> Part
unlessEmpty p = p { appears = UnlessEmpty }

--
-- Members: windows on what a note stores
--

-- | The part of a note's list W shows, as members: drawn as W shows
-- it, and read back by a save, which makes that part of the list what
-- the user leaves there, in the order they leave it. What W does not
-- show keeps its place in the list. Anything not a member is only
-- shown.
members :: Window -> Part
members w = (shownBy w) { readBack = Just w }

-- | Whether a save reads back what P draws.
claims :: Part -> Bool
claims = maybe False (const True) . readBack

-- | W, as members, edited in place: drawn only under an editable note,
-- and each note it draws editable where the view allows (no more than
-- one occurrence of a note: see 'Editing'). A note's own content is
-- drawn so.
editably :: Window -> Part
editably w = (members w) { editableHere = True }

-- | The notes R reaches, drawn only under an editable note, each
-- editable where the view allows, as a member "as such": it is edited
-- in place (its own title, body and content), but no save reads the
-- list back, so moving or deleting it changes no relationship.
editableAsSuch :: Relation -> Part
editableAsSuch r = r { editableHere = True }

-- | P, drawn from the graph now only, even in a view drawn across HEAD
-- ('acrossHead'): what it reaches is not compared with HEAD, so its
-- notes carry no tag of a gained or lost membership. For what a view
-- computes from the change itself, which HEAD alone does not have.
fromNowOnly :: Part -> Part
fromNowOnly p = p { nowOnly = True }

-- | P, under a member of a flock folder: cutting a child from it makes
-- the note follow the member, if it did not. (So a follower shown as
-- such becomes a followee when the user cuts from it. This is the one
-- thing a save does that 'Skg.Lang.Save.savedAsShown' does not
-- explain: see "simplifications" in dsl/README.org.)
followedWhenCut :: Part -> Part
followedWhenCut p = p { cutFollows = True }

-- | What a stored list's name can be: a window on it (which 'members'
-- takes), or a plain part that draws it (anywhere else). So 'content'
-- is one word for both.
class Listed r where
  listed :: List -> Part -> r
instance Listed Part where
  listed :: List -> Part -> Part
  listed _ p = p
instance Listed Window where
  listed :: List -> Part -> Window
  listed l p = Window l p

--
-- Relations
--

-- | A relation: from where a headline stands, a set of notes, in
-- order. It is also a part: in a sentence, it draws the notes it
-- reaches, each a headline. (So the algebra below works on parts; on a
-- part that draws no notes, such as a folder, it finds nothing.)
type Relation = Part

-- | What can be narrowed: a relation, a window (which stays a window
-- on the same list), or a search ('Skg.Lang.Search').
class Narrowable r where
  narrowed :: (Relation -> Relation) -> r -> r
instance Narrowable Part where
  narrowed :: (Relation -> Relation) -> Part -> Part
  narrowed f = f
instance Narrowable Window where
  narrowed :: (Relation -> Relation) -> Window -> Window
  narrowed f w = w { shownBy = f (shownBy w) }

-- | The 'Rel' a relation follows; a part that draws no notes reaches
-- nothing.
relOf :: Relation -> Rel
relOf p = case draws p of
  Notes r -> r
  Chain r -> r
  _ -> Rel (const (pure []))

-- | What R reaches from V.
relate :: Relation -> SitedVnode -> Q [Gnode]
relate = relFn . relOf

-- | The relation reaching what F does from a vnode.
fromRel :: (SitedVnode -> Q [Gnode]) -> Relation
fromRel f = part (Notes (Rel f))

-- | Both, each note once, A's first.
instance Semigroup Part where
  (<>) :: Part -> Part -> Part
  a <> b = fromRel
    (\h -> (\xs ys -> nub (xs ++ ys)) <$> relate a h <*> relate b h)

-- | A relation of one gnode, read from the gnode at the vnode
-- ('nearestAncestorGnode').
relation :: (Gnode -> Q [Gnode]) -> Relation
relation f = fromRel (maybe (pure []) f . nearestAncestorGnode)

-- | The graph's relations, by their usual names. 'content', 'hidden'
-- and 'followees' are lists the note stores, so each is also a window
-- ('Listed'); the rest are relations only.
content :: Listed r => r
content    = listed Content (relation G.content)
containers :: Relation
containers = relation G.containers
mentions :: Relation
mentions   = relation G.mentions
mentioners :: Relation
mentioners = relation G.mentioners
hidden :: Listed r => r
hidden     = listed Hidden (relation G.hides)
hiders :: Relation
hiders     = relation G.hiders
followees :: Listed r => r
followees  = listed Followees (relation G.follows)
followers :: Relation
followers  = relation G.followers

-- | The notes the view shows at the vnode and at its ancestors. (Not
-- everything drawn above it in the buffer: only its ancestors.)
shownByAncestors :: Relation
shownByAncestors = fromRel (pure . mapMaybe (gnodeOf . vnode) . ancestors)

-- | The note the vnode itself shows, if it shows one: none at a folder
-- or a value. (Unlike 'itself', which there reads the nearest
-- ancestor's.) 'fromAncestor 1 noteHere' is the viewparent's note, if
-- the viewparent is a note.
noteHere :: Relation
noteHere = fromRel (pure . maybeToList . gnodeOf . vnode)

-- | The note the vnode's parent shows; or, if the parent is one of
-- FOLDERS, the note the folder's parent shows. Under any other folder,
-- none.
parentNoteThrough :: [Folder] -> Relation
parentNoteThrough folders = fromRel $ \v -> pure $ case vnode <$> ancestor 1 v of
  Just (GnodeVnode g) -> [g]
  Just (FolderVnode f) | f `elem` folders -> maybeToList (ancestor 2 v >>= gnodeOf . vnode)
  _ -> []

-- | What the old view held at the vnode: in a redraw, the notes the
-- buffer's headline there held, in the order the buffer had them; on
-- a fresh drawing, nothing. This is how a view's own words read the old
-- view ('Skg.Lang.Draw.redraw').
formerly :: Relation
formerly = fromRel (pure . heldBefore)

-- | R, filled in: of what the old view held here ('formerly'), what R
-- still reaches, in the order the user left it; then what R newly
-- reaches, in R's order. "Ensure this collection has what it needs,
-- filling in what is missing, preserving its extant order." For a
-- relation whose members no file orders (containers, mentioners,
-- hiders), so that a refresh keeps the user's order. Drawn afresh, R.
-- An ordinary function: to keep order otherwise, write another.
fillingIn :: Relation -> Relation
fillingIn r = fromRel $ \v -> do
  now <- relate r v
  before <- relate formerly v
  pure ([ m | m <- before, m `elem` now ] ++ [ m | m <- now, m `notElem` before ])

-- | The gnode at the vnode ('nearestAncestorGnode').
itself :: Relation
itself = fromRel (pure . maybeToList . nearestAncestorGnode)

-- | The notes above the vnode: the note at it and the note of each of
-- its ancestors, up to the root; then, from the root's note, its one
-- container, and that one's, for as long as each has exactly one. (Where
-- the containerward path forks, which of its branches a note belongs
-- to is unclear, so none is followed.) Nearest first.
upward :: Relation
upward = fromRel $ \v -> do
  let inView = nub (mapMaybe (gnodeOf . vnode) (ancestors v))
  beyond <- case reverse inView of
    [] -> pure []
    (top : _) -> linear inView top
  pure (inView ++ beyond)
  where
    linear seen g = G.containers g >>= \cs -> case cs of
      [c] | c `notElem` seen -> (c :) <$> linear (c : seen) c
      _ -> pure []

-- | 'minus', on relations only.
minusRel :: Relation -> Relation -> Relation
minusRel a b = fromRel
  (\h -> (\xs ys -> filter (`notElem` ys) xs) <$> relate a h <*> relate b h)

-- | What A reaches and B does not.
minus :: Narrowable r => r -> Relation -> r
minus a b = narrowed (`minusRel` b) a

-- | 'within', on relations only.
withinRel :: Relation -> Relation -> Relation
withinRel a b = fromRel
  (\h -> (\xs ys -> filter (`elem` ys) xs) <$> relate a h <*> relate b h)

-- | What A reaches and B reaches too, in A's order.
within :: Narrowable r => r -> Relation -> r
within a b = narrowed (`withinRel` b) a

-- | 'keeping', on relations only.
keepingRel :: Relation -> (Gnode -> Q Bool) -> Relation
keepingRel r t = fromRel (\h -> relate r h >>= filterM t)

-- | What R reaches that passes TEST.
keeping :: Narrowable r => r -> (Gnode -> Q Bool) -> r
keeping r t = narrowed (`keepingRel` t) r

-- | 'dropping', on relations only.
droppingRel :: Relation -> (Gnode -> Q Bool) -> Relation
droppingRel r t = fromRel (\h -> relate r h >>= filterM (fmap not . t))

-- | What R reaches that fails TEST.
dropping :: Narrowable r => r -> (Gnode -> Q Bool) -> r
dropping r t = narrowed (`droppingRel` t) r

-- | What R reaches from each note S reaches, each once:
-- 'content `ofEach` followers' is the followers' content.
ofEach :: Relation -> Relation -> Relation
ofEach r s = fromRel
  (\v -> relate s v >>= fmap nub . concatMapM (\x -> relate r (x `showingUnder` v)))

infixl 8 `ofEach`
infixl 7 `minus`, `within`, `keeping`, `dropping`

-- | R, read from the vnode's ancestor N levels up rather than from the
-- vnode: under a member of a flock folder, 'fromAncestor 2 hidden' is
-- what the flock's note hides (the member is 0, the flock folder 1,
-- its note 2). This is how a sentence reads a vnode's relatives, under
-- a folder or a note alike.
fromAncestor :: Int -> Relation -> Relation
fromAncestor n r = fromRel (maybe (pure []) (relate r) . ancestor n)

-- | The gnodes R reaches from V, level by level (each level's questions
-- asked together), each once, at most LIMIT levels out. Each is read
-- from as if drawn under V.
levels :: Relation -> SitedVnode -> Maybe Int -> Q [Gnode]
levels r v limit0 = go limit0 Set.empty [v] []
  where
    go (Just 0) _ _ found = pure (reverse found)
    go _ _ [] found = pure (reverse found)
    go limit seen frontier found = do
      next <- concatMapM (relate r) frontier
      let fresh = nub [ x | x <- next, not (Set.member x seen) ]
          seen' = foldr Set.insert seen fresh
      go (subtract 1 <$> limit) seen' (map (`showingUnder` v) fresh) (reverse fresh ++ found)

-- | Every note R reaches, then what R reaches from those, and so on,
-- each once, nearest first. The start is among them only if R leads
-- back to it.
recursively :: Relation -> Relation
recursively r = fromRel (\v -> levels r v Nothing)

-- | As 'recursively', at most K steps out.
upTo :: Int -> Relation -> Relation
upTo k r = fromRel (\v -> levels r v (Just k))

-- | The notes R reaches, each holding what R reaches from it, and so
-- on, a note never under itself: the containerward chain is
-- 'chainOf containers'.
chainOf :: Relation -> Part
chainOf r = part (Chain (relOf r))

--
-- Values
--

-- | Text that is no note, one headline each: F of the note it stands
-- under.
values :: (Gnode -> Q [String]) -> Part
values f = valuesAt (maybe (pure []) f . nearestAncestorGnode)

-- | Text that is no note, one headline each: F of the headline it
-- stands under, which sees where that headline stands.
valuesAt :: (SitedVnode -> Q [String]) -> Part
valuesAt f = part (Values f)

-- | The note's aliases.
aliases :: Listed r => r
aliases = listed Aliases (values G.aliases)

-- | The note's IDs other than its primary one (which a note gains when
-- it acquires another by a merge).
ids :: Part
ids = values G.extraIds

-- | The note's flags.
flags :: Part
flags = values G.flags

--
-- Tests
--

-- | Whether R reaches anything from V.
has :: Relation -> SitedVnode -> Q Bool
has r v = not . null <$> relate r v

-- | Whether the note is the user's own: homed in a skgrepo the user owns.
mine :: Gnode -> Q Bool
mine = G.isMine

-- | Whether the note's home is one of these skgrepos.
homedIn :: [String] -> Gnode -> Q Bool
homedIn repos n = (`elem` repos) . G.skgrepoName <$> G.home n

-- | Whether TEST holds for any gnode R reaches from the gnode.
anyOf :: Relation -> (Gnode -> Q Bool) -> Gnode -> Q Bool
anyOf r t g = relate r (rootShowing g) >>= anyM t

--
-- Folders
--

-- | A folder holding whatever the view says stands under it, in a
-- sentence about the folder (see 'Sentence'):
--
-- > flock = folder "flock"
-- > flock ==> [ members followees, ... ]
folder :: IsFolder f => f -> Part
folder f = part (AFolder (FolderDef (Folder f) BySentence))

-- | A folder of the notes R reaches, each drawn as the view draws a
-- note.
folderOf :: IsFolder f => f -> Relation -> Part
folderOf f r = part (AFolder (FolderDef (Folder f) (Listed (relOf r))))

-- | A user's folder: the notes R finds, drawn in SHAPE, write-protected,
-- holding nothing but what the shape draws.
userFolder :: IsFolder f => f -> Shape -> Relation -> Part
userFolder f shape r = part (AFolder (FolderDef (Folder f) (Found shape (relOf r))))

-- | Each note found, directly in the folder.
flat :: Shape
flat = Flat

-- | Each note found under the notes whose content leads to it from the
-- note the folder is under, a path two of them share drawn once.
inContext :: Shape
inContext = InContext

--
-- Sentences
--

-- | Which vnodes a sentence is about, by what they and their ancestors
-- show ('fits'). Where two sentences fit a vnode, the more specific one
-- speaks for it ('specificity').
data Pattern
  = AnyNote               -- ^ every vnode that shows a gnode ('note')
  | Root                  -- ^ a root of the view ('root')
  | MemberOf [Folder]     -- ^ a vnode showing a gnode, under one of these folders ('memberOf')
  | FolderItself Folder   -- ^ a folder's own vnode (a folder as a subject: 'Subject')
  deriving (Eq, Show)

-- | How specific P is: of the sentences that fit a vnode, the one
-- whose pattern is most specific speaks for it.
specificity :: Pattern -> Int
specificity p = case p of
  AnyNote -> 0
  Root -> 1
  FolderItself _ -> 1
  MemberOf _ -> 2

-- | Whether P is about V.
fits :: Pattern -> SitedVnode -> Bool
fits p v = case p of
  AnyNote -> showsGnode
  Root -> showsGnode && isNothing (parent v)
  MemberOf fs -> showsGnode && any (\f -> fmap vnode (ancestor 1 v) == Just (FolderVnode f)) fs
  FolderItself f -> vnode v == FolderVnode f
  where showsGnode = isJust (gnodeOf (vnode v))

-- | Every vnode that shows a gnode.
note :: Pattern
note = AnyNote

-- | A vnode that shows a gnode and has no parent: a root of the view.
root :: Pattern
root = Root

-- | One folder, or several.
class Folders fs where
  foldersIn :: fs -> [Folder]

instance Folders Part where
  foldersIn :: Part -> [Folder]
  foldersIn p = case draws p of
    AFolder d -> [whichFolder d]
    _ -> []

instance Folders [Part] where
  foldersIn :: [Part] -> [Folder]
  foldersIn = concatMap foldersIn

-- | A vnode that shows a gnode, whose parent (ancestor 1) is one of
-- FOLDERS.
memberOf :: Folders fs => fs -> Pattern
memberOf fs = MemberOf (foldersIn fs)

-- | What a sentence can be about: a 'Pattern', or a folder, meaning
-- every headline of that folder. A part that is no folder is refused.
class Subject s where
  pattern :: s -> Pattern

instance Subject Pattern where
  pattern :: Pattern -> Pattern
  pattern = id

instance Subject Part where
  pattern :: Part -> Pattern
  pattern p = case draws p of
    AFolder d -> FolderItself (whichFolder d)
    _ -> error "(==>): a sentence's subject must be a pattern or a folder"

-- | What stands under a kind of headline: its parts, in order.
data Sentence = Sentence Pattern [Part]

-- | A sentence: what stands under each headline SUBJECT names.
(==>) :: Subject s => s -> [Part] -> Sentence
s ==> parts = Sentence (pattern s) parts

infix 1 ==>

-- | PARTS, each drawing what it draws N levels deep and no deeper: a
-- note it draws N levels down holds nothing. Folders do not count.
toDepth :: [Part] -> Int -> [Part]
toDepth parts n = [ p { depthLimit = Just n } | p <- parts ]

infixl 2 `toDepth`

--
-- Views
--

-- | Which notes a view edits in place: a note an 'editably' part draws
-- under an editable note.
data Editing
  = NothingEditable
    -- ^ Nothing: the whole view is write-protected (a search's).
  | OneOccurrencePerNote
    -- ^ Each note at the first place it is drawn (nearest the root
    -- first), while the view's node limit lasts. Elsewhere it is
    -- write-protected.
  | OneOccurrenceEachOf (Q [Gnode])
    -- ^ Each of these notes at the first place it is drawn, however
    -- many there are; every other note is write-protected, unless the
    -- user asks for it. (The diff view's: 'Skg.Lang.Diff.extended'.)

-- | The content view's rule: see 'OneOccurrencePerNote'.
oneOccurrencePerNote :: Editing
oneOccurrencePerNote = OneOccurrencePerNote

-- | The rule that edits these notes only: see 'OneOccurrenceEachOf'.
oneOccurrenceEachOf :: Q [Gnode] -> Editing
oneOccurrenceEachOf = OneOccurrenceEachOf

-- | Which of a note's mirrors stands in its place, seen from a
-- perspective (a skgrepo): 'Skg.Lang.Content.mirrorShown'.
type MirrorRule = G.Skgrepo -> Gnode -> Q Gnode

-- | A view: its sentences, which of its notes are edited in place, and
-- which mirror of a note is drawn in its place, if any is.
data View = View
  { sentences   :: [Sentence]
  , editingRule :: Editing
  , mirrorRule  :: Maybe MirrorRule
  , overHead    :: Bool
  }

-- | A view of these sentences, nothing in it editable until 'editing'
-- says what is, and every note drawn as itself until 'substituting'
-- says otherwise.
view :: [Sentence] -> View
view ss = View { sentences = ss, editingRule = NothingEditable, mirrorRule = Nothing
               , overHead = False }

-- | V, its notes made editable as RULE says.
editing :: View -> Editing -> View
editing v rule = v { editingRule = rule }

-- | V, drawing in a note's place the mirror RULE picks, where it draws
-- content in place and at its roots.
substituting :: View -> MirrorRule -> View
substituting v rule = v { mirrorRule = Just rule }

-- | V, drawn across HEAD: each part draws what it reaches now and what
-- it reached at the last commit, each note tagged with how it changed
-- ('Skg.Lang.Draw.Tag'). The diff view is drawn so ('Skg.Lang.Diff').
acrossHead :: View -> View
acrossHead v = v { overHead = True }

infixl 0 `editing`, `substituting`

-- | V, with each of FOLDERS available under every note, on request.
withFolders :: View -> [Part] -> View
withFolders v fs = v { sentences = map add (sentences v) ++ ownSentences }
  where
    add (Sentence p parts) | p == note = Sentence p (parts ++ map onRequest fs)
    add s = s
    ownSentences = []
