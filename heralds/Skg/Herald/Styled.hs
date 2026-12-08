-- | Styled text: what a herald is. Each character carries the style it
-- is drawn in, or none ('Nothing', drawn plain), as the clients draw a
-- herald: one face per style, by its name in 'shared/herald-styles.json'
-- ("high", "stop", ...).
module Skg.Herald.Styled
  ( Style
  , Styled
  , styled
  , plain
  , runs
  , unstyledText
  ) where

import Data.Function (on)
import Data.List (groupBy)

-- | A style's name, lowercase, as in 'shared/herald-styles.json'.
type Style = String

type Styled = [(Char, Maybe Style)]

-- | TEXT in STYLE.
styled :: Style -> String -> Styled
styled style = map (\c -> (c, Just style))

-- | TEXT drawn plain.
plain :: String -> Styled
plain = map (\c -> (c, Nothing))

-- | The text as runs of one style each, as the protocol sends it.
runs :: Styled -> [(String, Maybe Style)]
runs = map (\run -> (map fst run, foldr (const . snd) Nothing run)) . groupBy ((==) `on` snd)

unstyledText :: Styled -> String
unstyledText = map fst
