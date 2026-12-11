{-# LANGUAGE FlexibleInstances #-}
-- | The view language: for each kind of headline, one sentence saying
-- what stands under it.
--
-- > flock ==>
-- >   [ claiming followees
-- >   , followersOnly
-- >   , indirect
-- >   , unlessEmpty hiddenOutside ]
--
-- reads "a flock folder holds the note's followees, which claim, then
-- its other followers, then its indirect members, then, unless it is
-- empty, the folder of what the note hides outside them". A view is a
-- list of such sentences ('Skg.View.Content' is skg's own content view),
-- and a user's folder is one more ('Skg.View.MyFolders').
--
-- The sentences say nothing of how a view is drawn. That is the
-- engine's ('Skg.View.Draw'); the two lists below say where the line
-- falls.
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
--   which is the caller's ('Skg.View.Draw.draw'), not the view's. Every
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
-- * How a refresh keeps what a buffer already shows (still to come).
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
-- * What 'claiming' does. A view says which parts claim, but what a
--   save makes of a claiming part is the save's: the language cannot
--   say how it is read back.
-- * Where a headline stands ('Here'): its note, and the note whose
--   folder it is in. A relation reads them; their meaning is fixed.
-- * The questions the graph answers ('Skg.Core.Graph'): every relation
--   and test is built from those, and no other.
-- * What a drawn view is ('Skg.View.Draw.Drawn'): notes, folders and
--   values, each note editable or not, claiming or not.
--
-- Defaults are the common case, so only the exceptions are written.
-- A part is drawn in the graph's order, always, write-protected, and
-- claiming nothing. 'claiming' says what a save reads back; 'onRequest',
-- 'whenever' and 'unlessEmpty' say when a part is drawn; 'editably'
-- marks the content that is edited in place; and 'toDepth' says how
-- far down a sentence's parts go.
--
-- The relations ('content', 'followers' and the rest) are an algebra:
-- '<>' joins two, 'minus' takes one from another, 'within' keeps what
-- both reach, 'ofEach' composes, and 'recursively' follows one all the
-- way.
--
-- (Within a file, callers precede callees: read from the top.)
module Skg.View.Language
  ( -- * Views
    View (..)
  , view
  , editing
  , Editing (..)
  , oneOccurrencePerNote
  , withFolders
    -- * Sentences
  , Sentence (..)
  , (==>)
  , toDepth
  , Subject (..)
  , Pattern (..)
  , Kind (..)
  , note
  , memberOf
  , Folders (..)
    -- * Parts
  , Part (..)
  , Draws (..)
  , Appears (..)
  , claiming
  , editably
  , onRequest
  , whenever
  , unlessEmpty
  , partName
    -- * Folders
  , Folder (..)
  , Members (..)
  , folder
  , folderOf
  , userFolder
  , Shape (..)
  , flat
  , inContext
    -- * Relations
  , Relation
  , Rel (..)
  , relate
  , relOf
  , relationName
  , Here (..)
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
    -- * Tests
  , Test
  , has
  , mine
  , homedIn
  , anyOf
  ) where

import Data.List (nub)
import qualified Data.Set as Set
import Skg.Core.Graph (Node (..), Q)
import qualified Skg.Core.Graph as G
import Skg.Core.Query (anyM, concatMapM, filterM)

--
-- Views
--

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

-- | Which notes a view edits in place: a note an 'editably' part draws
-- under an editable note.
data Editing
  = NothingEditable
    -- | Each note at the first place it is drawn (nearest the root
    -- first), while the view's node limit lasts. Elsewhere it is
    -- write-protected.
  | OneOccurrencePerNote

oneOccurrencePerNote :: Editing
oneOccurrencePerNote = OneOccurrencePerNote

-- | V, with each of FOLDERS available under every note, on request.
withFolders :: View -> [Part] -> View
withFolders v fs = v { sentences = map add (sentences v) ++ ownSentences }
  where
    add (Sentence p parts) | patternName p == "note" = Sentence p (parts ++ map onRequest fs)
    add s = s
    ownSentences = []

--
-- Sentences
--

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

-- | What a sentence can be about: a 'Pattern', or a folder, meaning
-- every headline of that folder.
class Subject s where
  pattern :: s -> Pattern

instance Subject Pattern where
  pattern = id

instance Subject Part where
  pattern p = case draws p of
    AFolder f -> Pattern (folderName f) 1 (\ks -> take 1 ks == [FolderKind (folderName f)])
    _ -> Pattern (partName p) 1 (const False)

-- | Which headlines a sentence is about, by the kinds of the headline
-- and of those above it, nearest first. Where two sentences fit a
-- headline, the more specific one speaks for it.
data Pattern = Pattern
  { patternName :: String
  , specificity :: Int
  , fits        :: [Kind] -> Bool
  }

data Kind = NoteKind | FolderKind String
  deriving (Eq, Show)

-- | Every note's headline.
note :: Pattern
note = Pattern "note" 0 (\ks -> take 1 ks == [NoteKind])

-- | The notes standing directly in one of FOLDERS.
memberOf :: Folders fs => fs -> Pattern
memberOf fs = Pattern ("member of " ++ unwords names) 2 fit
  where
    names = folderNames fs
    fit (NoteKind : FolderKind f : _) = f `elem` names
    fit _ = False

-- | One folder, or several.
class Folders fs where
  folderNames :: fs -> [String]

instance Folders Part where
  folderNames p = case draws p of
    AFolder f -> [folderName f]
    _ -> []

instance Folders [Part] where
  folderNames = concatMap folderNames

--
-- Parts
--

-- | One part of a sentence: what it draws, and how.
data Part = Part
  { draws        :: Draws
  , claims       :: Bool
    -- ^ Whether a save reads what it draws back, as the relation it
    -- shows ('claiming').
  , appears      :: Appears
  , editableHere :: Bool
    -- ^ 'editably': drawn only under an editable note, where each note
    -- it draws may be editable too.
  , depthLimit   :: Maybe Int
  }

data Draws
  = Notes Rel              -- ^ the notes a relation reaches, each a headline
  | Chain Rel              -- ^ the same, each holding its own, and so on ('chainOf')
  | AFolder Folder         -- ^ a folder
  | Values String (Node -> Q [String])  -- ^ text that is no note, such as aliases

data Appears
  = Always
  | OnRequest                -- ^ when the user asks for it under the headline
  | Whenever (Here -> Q Bool)
  | UnlessEmpty

-- | The name a request for a part uses: its folder's, or its relation's.
partName :: Part -> String
partName p = case draws p of
  Notes r -> relName r
  Chain r -> "chain of " ++ relName r
  AFolder f -> folderName f
  Values name _ -> name

-- | A save reads what P draws back: in the note's file, as the relation
-- P shows. Anything not claiming is only shown.
claiming :: Part -> Part
claiming p = p { claims = True }

-- | P is the note's own content, edited in place: drawn under an
-- editable note, claiming, each note it draws editable where the
-- view's 'Editing' rule allows.
editably :: Part -> Part
editably p = p { claims = True, editableHere = True }

onRequest :: Part -> Part
onRequest p = p { appears = OnRequest }

-- | P, drawn when TEST holds for the headline that holds it.
whenever :: Part -> (Here -> Q Bool) -> Part
whenever p test = p { appears = Whenever test }

infixl 5 `whenever`

-- | P, drawn when it holds something.
unlessEmpty :: Part -> Part
unlessEmpty p = p { appears = UnlessEmpty }

part :: Draws -> Part
part d = Part { draws = d, claims = False, appears = Always
              , editableHere = False, depthLimit = Nothing }

--
-- Folders
--

-- | A folder: a headline that groups what it holds.
data Folder = Folder
  { folderName    :: String
  , folderMembers :: Members
  }

data Members
  = BySentence              -- ^ what its own sentence says ('folder')
  | Listed Rel              -- ^ the notes of a relation, each held as its own sentence says
  | Found Shape Rel         -- ^ a user's folder: what a relation finds, drawn whole

-- | A folder whose sentence says what it holds:
--
-- > flock = folder "flock"
-- > flock ==> [ claiming followees, ... ]
folder :: String -> Part
folder name = part (AFolder (Folder name BySentence))

-- | A folder of the notes R reaches, each as its own sentence says.
folderOf :: String -> Relation -> Part
folderOf name r = part (AFolder (Folder name (Listed (relOf r))))

-- | A user's folder: the notes R finds, drawn in SHAPE, write-protected,
-- holding nothing but what the shape draws.
userFolder :: String -> Shape -> Relation -> Part
userFolder name shape r = part (AFolder (Folder name (Found shape (relOf r))))

-- | How a user's folder draws what it finds.
data Shape = Flat | InContext
  deriving (Eq, Show)

-- | Each note found, directly in the folder.
flat :: Shape
flat = Flat

-- | Each note found under the notes whose content leads to it from the
-- note the folder is under, a path two of them share drawn once.
inContext :: Shape
inContext = InContext

--
-- Relations
--

-- | Where a headline stands: the note it shows, or, for a folder, the
-- note it describes; and the note whose folder it stands in, if any.
data Here = Here
  { this    :: Node
  , theNote :: Maybe Node
  }

-- | A relation: from where a headline stands, a set of notes, in
-- order. It is also a part: in a sentence, it draws the notes it
-- reaches, each a headline. (So the algebra below works on parts; on a
-- part that draws no notes, such as a folder, it finds nothing.)
type Relation = Part

-- | What a relation reaches, by name.
data Rel = Rel
  { relName :: String
  , relFn   :: Here -> Q [Node]
  }

-- | What R reaches from where the headline stands.
relate :: Relation -> Here -> Q [Node]
relate = relFn . relOf

relOf :: Relation -> Rel
relOf p = case draws p of
  Notes r -> r
  Chain r -> r
  _ -> Rel (partName p) (const (pure []))

-- | The relation of this name, reaching what F does from where a
-- headline stands.
fromRel :: String -> (Here -> Q [Node]) -> Relation
fromRel name f = part (Notes (Rel name f))

-- | Both, each note once, A's first.
instance Semigroup Part where
  a <> b = fromRel (relationName a ++ " and " ++ relationName b)
                   (\h -> (\xs ys -> nub (xs ++ ys)) <$> relate a h <*> relate b h)

relationName :: Relation -> String
relationName = relName . relOf

-- | A relation of the note a headline shows.
relation :: String -> (Node -> Q [Node]) -> Relation
relation name f = fromRel name (f . this)

content :: Relation
content    = relation "content"    G.content
containers :: Relation
containers = relation "containers" G.containers
mentions :: Relation
mentions   = relation "mentions"   G.mentions
mentioners :: Relation
mentioners = relation "mentioners" G.mentioners
hidden :: Relation
hidden     = relation "hidden"     G.hides
hiders :: Relation
hiders     = relation "hiders"     G.hiders
followees :: Relation
followees  = relation "followees"  G.follows
followers :: Relation
followers  = relation "followers"  G.followers

-- | The note itself.
itself :: Relation
itself = fromRel "itself" (\h -> pure [this h])

-- | What A reaches and B does not.
minus :: Relation -> Relation -> Relation
minus a b = fromRel (relationName a ++ " minus " ++ relationName b)
  (\h -> (\xs ys -> filter (`notElem` ys) xs) <$> relate a h <*> relate b h)

-- | What A reaches and B reaches too, in A's order.
within :: Relation -> Relation -> Relation
within a b = fromRel (relationName a ++ " within " ++ relationName b)
  (\h -> (\xs ys -> filter (`elem` ys) xs) <$> relate a h <*> relate b h)

-- | What R reaches that passes TEST.
keeping :: Relation -> Test -> Relation
keeping r t = fromRel (relationName r ++ ", kept") (\h -> relate r h >>= filterM t)

-- | What R reaches that fails TEST.
dropping :: Relation -> Test -> Relation
dropping r t = fromRel (relationName r ++ ", some dropped")
  (\h -> relate r h >>= filterM (fmap not . t))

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

-- | Every note R reaches, then what R reaches from those, and so on,
-- each once, nearest first. The start is among them only if R leads
-- back to it.
recursively :: Relation -> Relation
recursively r = fromRel ("all " ++ relationName r) (\h -> levels r h Nothing)

-- | As 'recursively', at most K steps out.
upTo :: Int -> Relation -> Relation
upTo k r = fromRel (relationName r ++ ", up to " ++ show k ++ " steps")
                   (\h -> levels r h (Just k))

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
aliases :: Part
aliases = values "aliases" G.aliases

--
-- Tests
--

-- | A question about one note.
type Test = Node -> Q Bool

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
