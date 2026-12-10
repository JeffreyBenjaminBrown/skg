-- | Colors, for headlines ('runSchemesColoring'): 'rgb' makes one,
-- 'gradient' blends several.
module Skg.Herald.Color
  ( Color
  , rgb
  , gradient
    -- * For the library
  , hexColor
  ) where

import Text.Printf (printf)

-- | A color: red, green and blue, each from 0 to 255.
data Color = Color Int Int Int
  deriving (Eq, Show)

-- | The color of RED, GREEN and BLUE, each from 0 to 255.
rgb :: Int -> Int -> Int -> Color
rgb r g b = Color (clamp r) (clamp g) (clamp b)
  where clamp = max 0 . min 255

-- | The color at FRACTION, from 0 to 1, of the way along COLORS,
-- spaced evenly and blended between: 'gradient [red, green, blue] 0.5'
-- is green. Black when COLORS is empty.
gradient :: [Color] -> Double -> Color
gradient [] _ = Color 0 0 0
gradient [c] _ = c
gradient cs fraction =
  let f = max 0 (min 1 fraction) * fromIntegral (length cs - 1)
      i = min (length cs - 2) (floor f)
      Color r1 g1 b1 = cs !! i
      Color r2 g2 b2 = cs !! (i + 1)
      t = f - fromIntegral i
      mix a b = round (fromIntegral a + t * fromIntegral (b - a))
  in Color (mix r1 r2) (mix g1 g2) (mix b1 b2)

-- | "#rrggbb", as the clients take it.
hexColor :: Color -> String
hexColor (Color r g b) = printf "#%02x%02x%02x" r g b
