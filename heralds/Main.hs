{-# LANGUAGE OverloadedStrings #-}
-- | The herald schemes skg draws headlines with, unless the config's
-- 'herald_schemes' names another script. Copy this file to make your
-- own (the vocabulary is in 'Skg/Herald.hs'): each scheme is a
-- function from a headline to its herald, and "default" draws a buffer
-- until you pick another with 'skg-heralds-cycle-scheme'. 'rainbow'
-- colors each headline's stars and title, whatever the scheme.
module Main (main) where

import Skg.Herald

main :: IO ()
main = runSchemesColoring rainbow
  [ ("default", defaultScheme)

    -- Only the relationship heralds and the property counts: "2/5M3 A2".
  , ("relationships", \v -> pure (relationshipHeralds v))

    -- The default heralds, each in one style: what they say, without
    -- telling one kind from another by color.
  , ("monochrome", \v -> pure (restyled "normal" (defaultHerald v)))

    -- Before the default heralds, "MINE/ALL C NEAR/FAR": of the node's
    -- containers, how many are the user's, of how many; of its
    -- content, how many link to one of the three nearest nodes above
    -- it in the view, and how many do not.
  , ("ownership", \v -> case node v of
      Nothing -> pure (defaultHerald v)
      Just n -> do
        cs <- containers n
        mine <- filterM isMine cs
        kids <- content n
        let near = take 3 (ancestorNodes v)
        linking <- filterM (\k -> anyM (linksTo k) near) kids
        let others = filter (`notElem` linking) kids
        pure (spaced [ count mine <> "/" <> count cs <> letter "C"
                       <> count linking <> "/" <> count others
                     , defaultHerald v ])) ]

-- | A wheel of sixteen colors that repeats down the view: a headline
-- with no parent is red, its children red-orange, theirs orange, and
-- so on through red, orange, yellow, green, indigo, blue, purple and
-- pink, with a color halfway between each two neighbors (halfway in
-- hue, not a blend, which goes gray); the seventeenth level is red
-- again. Give 'Nothing' to leave a headline the color of its level;
-- C-c v r turns the colors off and on.
rainbow :: Viewnode -> Maybe Color
rainbow v = Just (wheel !! ((depth v - 1) `mod` length wheel))
  where
    wheel = [ rgb 255  85  85   -- red
            , rgb 255 125  60
            , rgb 255 165  40   -- orange
            , rgb 255 205  50
            , rgb 245 240  70   -- yellow
            , rgb 170 235  60
            , rgb  80 225  90   -- green
            , rgb  60 210 190
            , rgb 110  95 255   -- indigo
            , rgb  85 140 255
            , rgb  60 185 255   -- blue
            , rgb 150 150 255
            , rgb 185  90 245   -- purple
            , rgb 225  95 230
            , rgb 255 120 200   -- pink
            , rgb 255 100 140 ]
