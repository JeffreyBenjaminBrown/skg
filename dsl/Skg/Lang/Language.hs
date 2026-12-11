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
-- * what a save may not do ('Skg.Lang.Rules');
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
-- * Which note 'theNote' is: the one whose folder the headline stands
--   in, or, under a note, the same note as for that one.
-- * How deep 'toDepth' counts: notes only; folders take no level.
-- * That a chain ('chainOf') never draws a note under itself.
-- * How a request is matched: by the note's gnid and the part's name
--   ('partName'), so it holds at every occurrence of the note, and two
--   parts of one name answer one request.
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
-- * The kinds a sentence can be about ('Kind'): a note, or a folder
--   by name. There is no other kind to make, and a value ('values')
--   has none: no sentence can be about an alias.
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
-- * Where a headline stands ('Here'): its note, and the note whose
--   folder it is in. A relation reads them; their meaning is fixed.
-- * The questions the graph answers ('Skg.Core.Graph'): every relation
--   and test is built from those, and no other.
-- * What a drawn view is ('Skg.Lang.Draw.Drawn'): notes, folders and
--   values, each note editable or not, claiming or not.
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
  ( -- * Where a headline stands
    Here (..)
  , Test
  , Rel (..)
    -- * Parts
  , Shape (..)
  , Members (..)
  , Folder (..)
  , Draws (..)
  , Appears (..)
  , List (..)
  , Window (..)
  , Part (..)
  , partName
  , onRequest
  , whenever
  , unlessEmpty
    -- * Members: windows on what a note stores
  , members
  , claims
  , editably
  , followedWhenCut
  , Listed (..)
    -- * Relations
  , Relation
  , Narrowable (..)
  , relOf
  , relate
  , relationName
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
  , minus
  , within
  , keeping
  , dropping
  , ofEach
  , ofTheNote
  , recursively
  , upTo
  , chainOf
    -- * Values: what is not a note
  , values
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
  , Kind (..)
  , Pattern (..)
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
  , View (..)
  , view
  , editing
  , withFolders
  ) where

import Data.List (nub)
import qualified Data.Set as Set
import Skg.Core.Graph (Node (..), Q)
import qualified Skg.Core.Graph as G
import Skg.Core.Query (anyM, concatMapM, filterM)

--
-- Where a headline stands
--

-- | Where a headline stands: the note it shows, or, for a folder, the
-- note it describes; and the note whose folder it stands in, if any.
data Here = Here
  { this    :: Node
  , theNote :: Maybe Node
  }

-- | A question about one note.
type Test = Node -> Q Bool

-- | A way from where a headline stands to a list of notes, by name:
-- "content" leads from a note to what it contains. ('Relation', below,
-- makes one usable in a view.)
data Rel = Rel
  { relName :: String
  , relFn   :: Here -> Q [Node]
  }

--
-- Parts
--

-- | How a user's folder (one the user defines: 'userFolder') draws the
-- notes it finds: each alone, or where it sits.
data Shape = Flat | InContext
  deriving (Eq, Show)

-- | What a folder holds.
data Members
  = BySentence              -- ^ what the view says stands under this folder ('folder')
  | Listed Rel              -- ^ the notes a 'Rel' reaches, each drawn as the view draws a note
  | Found Shape Rel         -- ^ a user's folder: what a 'Rel' finds, drawn whole, in a 'Shape'

-- | A folder: a headline that groups what it holds.
data Folder = Folder
  { folderName    :: String
  , folderMembers :: Members
  }

-- | What a part puts under a headline.
data Draws
  = Notes Rel              -- ^ the notes a 'Rel' reaches, each a headline
  | Chain Rel              -- ^ the same, each holding what the 'Rel' reaches from it, and so on ('chainOf')
  | AFolder Folder         -- ^ a folder
  | Values String (Node -> Q [String])  -- ^ text that is no note, such as aliases

-- | When a part is drawn.
data Appears
  = Always
  | OnRequest                -- ^ when the user asks for it under the headline
  | Whenever (Here -> Q Bool)  -- ^ when this holds where the headline stands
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
  }

-- | A part drawing D, every default taken: always drawn,
-- write-protected, read back by no save, with no depth limit.
part :: Draws -> Part
part d = Part { draws = d, readBack = Nothing, appears = Always
              , editableHere = False, depthLimit = Nothing, cutFollows = False }

-- | The name a request for a part uses: its folder's, or its relation's.
partName :: Part -> String
partName p = case draws p of
  Notes r -> relName r
  Chain r -> "chain of " ++ relName r
  AFolder f -> folderName f
  Values name _ -> name

-- | P, drawn only when the user asks for it under the headline.
onRequest :: Part -> Part
onRequest p = p { appears = OnRequest }

-- | P, drawn when TEST holds where the headline above it stands.
whenever :: Part -> (Here -> Q Bool) -> Part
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
  _ -> Rel (partName p) (const (pure []))

-- | What R reaches from where the headline stands.
relate :: Relation -> Here -> Q [Node]
relate = relFn . relOf

-- | The relation of this name, reaching what F does from where a
-- headline stands.
fromRel :: String -> (Here -> Q [Node]) -> Relation
fromRel name f = part (Notes (Rel name f))

-- | A relation's name: what a request for it uses ('partName').
relationName :: Relation -> String
relationName = relName . relOf

-- | Both, each note once, A's first.
instance Semigroup Part where
  (<>) :: Part -> Part -> Part
  a <> b = fromRel (relationName a ++ " and " ++ relationName b)
                   (\h -> (\xs ys -> nub (xs ++ ys)) <$> relate a h <*> relate b h)

-- | A relation of the note a headline shows.
relation :: String -> (Node -> Q [Node]) -> Relation
relation name f = fromRel name (f . this)

-- | The graph's relations, by their usual names. 'content', 'hidden'
-- and 'followees' are lists the note stores, so each is also a window
-- ('Listed'); the rest are relations only.
content :: Listed r => r
content    = listed Content (relation "content" G.content)
containers :: Relation
containers = relation "containers" G.containers
mentions :: Relation
mentions   = relation "mentions"   G.mentions
mentioners :: Relation
mentioners = relation "mentioners" G.mentioners
hidden :: Listed r => r
hidden     = listed Hidden (relation "hidden" G.hides)
hiders :: Relation
hiders     = relation "hiders"     G.hiders
followees :: Listed r => r
followees  = listed Followees (relation "followees" G.follows)
followers :: Relation
followers  = relation "followers"  G.followers

-- | The note itself.
itself :: Relation
itself = fromRel "itself" (\h -> pure [this h])

-- | 'minus', on relations only.
minusRel :: Relation -> Relation -> Relation
minusRel a b = fromRel (relationName a ++ " minus " ++ relationName b)
  (\h -> (\xs ys -> filter (`notElem` ys) xs) <$> relate a h <*> relate b h)

-- | What A reaches and B does not.
minus :: Narrowable r => r -> Relation -> r
minus a b = narrowed (`minusRel` b) a

-- | 'within', on relations only.
withinRel :: Relation -> Relation -> Relation
withinRel a b = fromRel (relationName a ++ " within " ++ relationName b)
  (\h -> (\xs ys -> filter (`elem` ys) xs) <$> relate a h <*> relate b h)

-- | What A reaches and B reaches too, in A's order.
within :: Narrowable r => r -> Relation -> r
within a b = narrowed (`withinRel` b) a

-- | 'keeping', on relations only.
keepingRel :: Relation -> Test -> Relation
keepingRel r t = fromRel (relationName r ++ ", kept") (\h -> relate r h >>= filterM t)

-- | What R reaches that passes TEST.
keeping :: Narrowable r => r -> Test -> r
keeping r t = narrowed (`keepingRel` t) r

-- | 'dropping', on relations only.
droppingRel :: Relation -> Test -> Relation
droppingRel r t = fromRel (relationName r ++ ", some dropped")
  (\h -> relate r h >>= filterM (fmap not . t))

-- | What R reaches that fails TEST.
dropping :: Narrowable r => r -> Test -> r
dropping r t = narrowed (`droppingRel` t) r

-- | What R reaches from each note S reaches, each once:
-- 'content `ofEach` followers' is the followers' content.
ofEach :: Relation -> Relation -> Relation
ofEach r s = fromRel (relationName r ++ " of each of " ++ relationName s)
  (\h -> relate s h >>= fmap nub . concatMapM (\x -> relate r h { this = x }))

infixl 8 `ofEach`
infixl 7 `minus`, `within`, `keeping`, `dropping`

-- | R, from the note whose folder the headline stands in, rather than
-- from the headline's own note: under a member of a flock folder,
-- 'ofTheNote hidden' is what the flock's note hides.
ofTheNote :: Relation -> Relation
ofTheNote r = fromRel (relationName r ++ " of the note")
  (\h -> maybe (pure []) (\n -> relate r (Here n Nothing)) (theNote h))

-- | The notes R reaches from H's note, level by level (each level's
-- questions asked together), each once, at most LIMIT levels out.
levels :: Relation -> Here -> Maybe Int -> Q [Node]
levels r h limit0 = go limit0 Set.empty [this h] []
  where
    go (Just 0) _ _ found = pure (reverse found)
    go _ _ [] found = pure (reverse found)
    go limit seen frontier found = do
      next <- concatMapM (\x -> relate r h { this = x }) frontier
      let fresh = nub [ x | x <- next, not (Set.member x seen) ]
          seen' = foldr Set.insert seen fresh
      go (subtract 1 <$> limit) seen' fresh (reverse fresh ++ found)

-- | Every note R reaches, then what R reaches from those, and so on,
-- each once, nearest first. The start is among them only if R leads
-- back to it.
recursively :: Relation -> Relation
recursively r = fromRel ("all " ++ relationName r) (\h -> levels r h Nothing)

-- | As 'recursively', at most K steps out.
upTo :: Int -> Relation -> Relation
upTo k r = fromRel (relationName r ++ ", up to " ++ show k ++ " steps")
                   (\h -> levels r h (Just k))

-- | The notes R reaches, each holding what R reaches from it, and so
-- on, a note never under itself: the containerward chain is
-- 'chainOf containers'.
chainOf :: Relation -> Part
chainOf r = part (Chain (relOf r))

--
-- Values
--

-- | Text that is no note, one headline each.
values :: String -> (Node -> Q [String]) -> Part
values name f = part (Values name f)

-- | The note's aliases.
aliases :: Listed r => r
aliases = listed Aliases (values "aliases" G.aliases)

-- | The note's IDs other than its primary one (which a note gains when
-- it acquires another by a merge).
ids :: Part
ids = values "ids" G.extraIds

-- | The note's flags.
flags :: Part
flags = values "flags" G.flags

--
-- Tests
--

-- | Whether R reaches anything from where the headline stands.
has :: Relation -> Here -> Q Bool
has r h = not . null <$> relate r h

-- | Whether the note is the user's own: homed in a skgrepo the user owns.
mine :: Test
mine = G.isMine

-- | Whether the note's home is one of these skgrepos.
homedIn :: [String] -> Test
homedIn repos n = (`elem` repos) . G.skgrepoName <$> G.home n

-- | Whether TEST holds for any note R reaches from the note.
anyOf :: Relation -> Test -> Test
anyOf r t n = relate r (Here n Nothing) >>= anyM t

--
-- Folders
--

-- | A folder holding whatever the view says stands under it, in a
-- sentence about the folder (see 'Sentence'):
--
-- > flock = folder "flock"
-- > flock ==> [ members followees, ... ]
folder :: String -> Part
folder name = part (AFolder (Folder name BySentence))

-- | A folder of the notes R reaches, each drawn as the view draws a
-- note.
folderOf :: String -> Relation -> Part
folderOf name r = part (AFolder (Folder name (Listed (relOf r))))

-- | A user's folder: the notes R finds, drawn in SHAPE, write-protected,
-- holding nothing but what the shape draws.
userFolder :: String -> Shape -> Relation -> Part
userFolder name shape r = part (AFolder (Folder name (Found shape (relOf r))))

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

-- | What kind of headline one is: a note's, or a folder's, by the
-- folder's name.
data Kind = NoteKind | FolderKind String
  deriving (Eq, Show)

-- | Which headlines a sentence is about, by the kinds of the headline
-- and of those above it, nearest first. Where two sentences fit a
-- headline, the more specific one speaks for it.
data Pattern = Pattern
  { patternName :: String
  , specificity :: Int
  , fits        :: [Kind] -> Bool
  }

-- | Every note's headline.
note :: Pattern
note = Pattern "note" 0 (\ks -> take 1 ks == [NoteKind])

-- | A headline with nothing above it: a root of the view.
root :: Pattern
root = Pattern "root" 1 (== [NoteKind])

-- | One folder, or several.
class Folders fs where
  folderNames :: fs -> [String]

instance Folders Part where
  folderNames :: Part -> [String]
  folderNames p = case draws p of
    AFolder f -> [folderName f]
    _ -> []

instance Folders [Part] where
  folderNames :: [Part] -> [String]
  folderNames = concatMap folderNames

-- | The notes standing directly in one of FOLDERS.
memberOf :: Folders fs => fs -> Pattern
memberOf fs = Pattern ("member of " ++ unwords names) 2 fit
  where
    names = folderNames fs
    fit (NoteKind : FolderKind f : _) = f `elem` names
    fit _ = False

-- | What a sentence can be about: a 'Pattern', or a folder, meaning
-- every headline of that folder.
class Subject s where
  pattern :: s -> Pattern

instance Subject Pattern where
  pattern :: Pattern -> Pattern
  pattern = id

instance Subject Part where
  pattern :: Part -> Pattern
  pattern p = case draws p of
    AFolder f -> Pattern (folderName f) 1 (\ks -> take 1 ks == [FolderKind (folderName f)])
    _ -> Pattern (partName p) 1 (const False)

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

-- | The content view's rule: see 'OneOccurrencePerNote'.
oneOccurrencePerNote :: Editing
oneOccurrencePerNote = OneOccurrencePerNote

-- | A view: its sentences, and which of its notes are edited in place.
data View = View
  { sentences   :: [Sentence]
  , editingRule :: Editing
  }

-- | A view of these sentences, nothing in it editable until 'editing'
-- says what is.
view :: [Sentence] -> View
view ss = View { sentences = ss, editingRule = NothingEditable }

-- | V, its notes made editable as RULE says.
editing :: View -> Editing -> View
editing v rule = v { editingRule = rule }

infixl 0 `editing`

-- | V, with each of FOLDERS available under every note, on request.
withFolders :: View -> [Part] -> View
withFolders v fs = v { sentences = map add (sentences v) ++ ownSentences }
  where
    add (Sentence p parts) | patternName p == "note" = Sentence p (parts ++ map onRequest fs)
    add s = s
    ownSentences = []
