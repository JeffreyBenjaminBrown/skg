-- | A herald: text, each character in a style. Literals are heralds
-- (with OverloadedStrings), '<>' joins two, 'spaced' a list.
--
-- > count mine <> "/" <> count cs <> letter "C"
--
-- A style is named as in 'shared/herald-styles.json' ("high", "stop",
-- "message", ...): 'styled' takes one by name, 'styledAs' the one a
-- kind of herald is drawn in there ('node_heralds'), 'letter' the one
-- relationship letters are drawn in. A herald with no text ('none')
-- leaves the headline's metadata showing.
module Skg.Herald.Text
  ( Herald
  , none
  , styled
  , styledAs
  , letter
  , count
  , spaced
  , restyled
    -- * For the library
  , fromStyled
  , renderHerald
  ) where

import Data.List (intercalate)
import Data.String (IsString (..))
import qualified Skg.Herald.Styled as S
import Skg.Herald.Styled (Style, Styled)
import Skg.Herald.Tables

-- | Text whose styles may depend on the tables of 'shared/'.
newtype Herald = Herald (Tables -> Styled)

instance IsString Herald where
  fromString text = Herald (const (S.plain text))

instance Semigroup Herald where
  Herald a <> Herald b = Herald (\t -> a t ++ b t)

instance Monoid Herald where
  mempty = Herald (const [])

-- | No herald: the headline's metadata shows.
none :: Herald
none = mempty

-- | TEXT in the style named STYLE.
styled :: Style -> String -> Herald
styled style text = Herald (const (S.styled style text))

-- | TEXT in the style 'node_heralds' gives KEY (plain when it gives
-- none): 'styledAs "writeProtected" "☮"'.
styledAs :: String -> String -> Herald
styledAs key text = Herald $ \t ->
  maybe (S.plain text) (`S.styled` text) (nodeHeraldStyle t key)

-- | TEXT in the style of a relationship letter.
letter :: String -> Herald
letter text = Herald (\t -> S.styled (relationshipStyle t "letter") text)

-- | How many XS there are, as text.
count :: [a] -> Herald
count = fromString . show . length

-- | The heralds with a space between each two, the empty ones left out.
spaced :: [Herald] -> Herald
spaced heralds = Herald $ \t ->
  intercalate (S.plain " ") (filter (not . null) [h t | Herald h <- heralds])

-- | The herald with every character in STYLE.
restyled :: Style -> Herald -> Herald
restyled style (Herald h) = Herald (map (\(c, _) -> (c, Just style)) . h)

fromStyled :: Styled -> Herald
fromStyled text = Herald (const text)

renderHerald :: Tables -> Herald -> Styled
renderHerald t (Herald h) = h t
