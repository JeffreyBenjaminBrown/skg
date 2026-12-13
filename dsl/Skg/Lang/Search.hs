-- | Text search, in skg's language: what a search finds ('Search'),
-- what it asks first ('defaultSearch', 'interactiveSearch'), and what
-- it draws ('searchView').
--
-- A search is narrowed with the words a relation is: 'keeping',
-- 'dropping', 'minus' and 'within'. So
--
-- > search "heron" `keeping` homedIn ["public"]
--
-- finds the notes about herons that are homed in the skgrepo "public",
-- and
--
-- > search "heron" `within` recursively content
--
-- those that the note at point contains, at any depth.
--
-- What this hides from whoever writes a search: how hits are ranked
-- (best first; notes that are roots, in cycles, linked to, or
-- contained more than once rank higher); how terms are split into
-- words, by each 'Reading'; and what an over-private telescope is
-- drawn as when it is excluded (a tombstone).
--
-- What it shows them but does not let them change: what a search can
-- match (titles and aliases, and bodies if asked), the readings
-- ('Reading'), and that the hits are the roots of a view no part of
-- which is editable.
module Skg.Lang.Search
  ( -- * Searches
    Search (..)
  , Reading (..)
  , search
  , hits
  , leftOut
  , answer
    -- * What a search draws
  , searchView
    -- * What a search asks first
  , defaultSearch
  , interactiveSearch
  , searchOptions
  , privacy
    -- * Searches a user might add
  , searchWhose
  , searchUnderPoint
  ) where

import Data.Char (isAlphaNum)
import Skg.Core.Graph (Hit (..), Gnode, Q, matching)
import Skg.Core.Query (filterM)
import qualified Skg.Core.Graph as G
import Skg.Lang.Ask
import Skg.Lang.Content
import Skg.Lang.Language
import Skg.Lang.Request (Request (..))

--
-- Searches
--

-- | How a search reads its terms.
data Reading
  = Literally
    -- ^ Each word, as typed; every one required.
  | AsPatterns Bool
    -- ^ Each word a regular expression; with the operators (AND, OR,
    -- NOT, +, -, and quotes for phrases) if True.
  | WithOperators
    -- ^ Words as typed, combined by the operators.
  | LiterallyThenAsPatterns
    -- ^ The literal hits, then those the patterns (with operators)
    -- find that the literal search did not: the default.
  deriving (Eq, Show)

-- | A search: its terms, how they are read, and how its hits are
-- narrowed.
data Search = Search
  { terms           :: String
  , reading         :: Reading
  , inBodies        :: Bool
    -- ^ Bodies are searched too (titles and aliases always are).
  , longTitles      :: Int
    -- ^ A hit whose title has at least this many words more than the
    -- terms is left out ('leftOut').
  , overPrivateText :: Bool
    -- ^ Over-private telescopes are among the hits ('privacy').
  , narrowing       :: Relation -> Relation
    -- ^ How the hits are narrowed ('keeping', 'within' and the rest).
  }

-- | The default search for TERMS: titles and aliases, read both
-- ways, long titles left out, nothing narrowed.
search :: String -> Search
search t = Search
  { terms = t, reading = LiterallyThenAsPatterns, inBodies = False
  , longTitles = 8, overPrivateText = True, narrowing = id }

instance Narrowable Search where
  narrowed :: (Relation -> Relation) -> Search -> Search
  narrowed f s = s { narrowing = f . narrowing s }

-- | The words of a title or of terms: each run without whitespace that
-- holds a letter or a digit. ("C++" is a word; a lone "-" is none.)
wordsOf :: String -> [String]
wordsOf = filter (any isAlphaNum) . words

-- | Whether S leaves out a hit: found by its title (not an alias), and
-- the title has at least 'longTitles' words more than the terms.
leftOut :: Search -> Hit -> Q Bool
leftOut s h
  | throughAlias h = pure False
  | otherwise = (\t -> length (wordsOf t) >= length (wordsOf (terms s)) + longTitles s)
                <$> G.title (hitNote h)

-- | What S finds, from where it was asked: as a relation, so that its
-- narrowing reads like any other.
hits :: Search -> Relation
hits s = narrowing s found
  where
    found = relation $ \_ ->
      matching (wordsOf (terms s)) (inBodies s)
        >>= fmap (map hitNote) . filterM (fmap not . leftOut s)

-- | What S answers when asked at the note POINT (if any): its hits,
-- the roots of the view it draws ('searchView'), each with what it
-- asks to have drawn there: the alias folder, for a hit found through
-- an alias. ('Skg.Lang.Draw.drawAsking' draws it.)
answer :: Search -> Maybe Gnode -> Q [(Gnode, [Request])]
answer s point = do
  found <- matching (wordsOf (terms s)) (inBodies s)
  kept <- relate (hits s) (rootShowing (maybe nowhere id point))
  pure [ (k, [ ShowFolder (Folder AliasFolder)
             | h <- found, hitNote h == k, throughAlias h ])
       | k <- kept ]
  where nowhere = G.Gnode ""

--
-- What a search draws
--

-- | The search view: each hit a root, write-protected, holding its
-- containers (each with its own, up to the roots), its follow
-- partners if it has any (each with its containers), and, if asked
-- for, its aliases.
searchView :: View
searchView = view
  [ root ==>
      [ containersFolder
      , flock `whenever` has partners
      , onRequest aliasFolder ]

  , flock ==>
      [ followees, followersOnly, indirect ]

  , memberOf flock ==>
      [ containersFolder ]

  , memberOf containersFolder ==>
      [ chainOf containers ]

  , aliasFolder ==>
      [ aliases ] ]

--
-- What a search asks first
--

-- | The options 'interactiveSearch' offers, each by its letter.
searchOptions :: [(Char, String)]
searchOptions =
  [ ('r', "regex"), ('b', "body"), ('t', "tantivy syntax")
  , ('n', "title length threshold") ]

-- | S, asking first whether to include over-private telescopes: only
-- under a skgrepo restriction, and only if the index holds any.
-- (With no restriction they are included, and the answer warns so.)
privacy :: Search -> Ask Search
privacy s = do
  restricted <- isItSo UnderASkgrepoRestriction
  indexed <- isItSo OverPrivateTextIndexed
  include <- if restricted && indexed
    then askOneOf "Over-private telescopes: " [("include", True), ("exclude", False)]
    else pure True
  pure s { overPrivateText = include }

-- | C-c f m: the terms, and nothing else.
defaultSearch :: Ask Search
defaultSearch = askText "Search: " >>= privacy . search

-- | C-c f a: the terms, then the options, then, if option n was
-- chosen, the threshold.
interactiveSearch :: Ask Search
interactiveSearch = do
  t <- askText "Search: "
  options <- askLetters "Type a character for each search option: " searchOptions
  let chose c = c `elem` options
  threshold <- if chose 'n'
    then fromInteger <$> askNumber "Title-length threshold: leave out titles with at least this many words more than the search: "
    else pure (longTitles (search t))
  privacy (search t)
    { reading = case (chose 'r', chose 't') of
        (True, operators) -> AsPatterns operators
        (False, True) -> WithOperators
        (False, False) -> Literally
    , inBodies = chose 'b'
    , longTitles = threshold }

--
-- Searches a user might add
--

-- | First whose notes, then what to look for in them. "Whose" is a
-- list of skgrepos, named in the user's file.
searchWhose :: Ask Search
searchWhose = do
  repos <- askOneOf "Whose notes? "
    [ ("Claude's", ["claude-public", "claude-private"])
    , ("mine", ["public", "personal"]) ]
  t <- askText "Search them for: "
  pure (search t `keeping` homedIn repos)

-- | What the note at point contains, at any depth.
searchUnderPoint :: Ask Search
searchUnderPoint = do
  t <- askText "Search under this note for: "
  pure (search t `within` recursively content)
