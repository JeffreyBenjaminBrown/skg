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

-- | Red at the view's top headlines, green halfway down, blue at its
-- deepest: red, green, blue, the spectrum without its purple. How far down is the whole view's measure ('depthFraction'),
-- so the deepest headline of a short branch stays nearer red. Give
-- 'Nothing' to leave a headline the color of its level; C-c v r turns
-- the colors off and on.
rainbow :: Viewnode -> Maybe Color
rainbow v = Just (gradient [red, green, blue] (depthFraction v))
  where
    red = rgb 255 96 96
    green = rgb 96 230 96
    blue = rgb 110 140 255
