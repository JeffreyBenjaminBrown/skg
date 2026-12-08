-- | The herald schemes skg draws headlines with, unless the config's
-- 'herald_schemes' names another script. Copy this file to make your
-- own: each scheme is a function from the tables and a headline to its
-- herald ('Skg.Herald.Scheme'), and "default" draws a buffer until you
-- pick another with 'skg-heralds-cycle-scheme'.
module Main (main) where

import Skg.Herald

main :: IO ()
main = runSchemes
  [ ("default", defaultScheme)
    -- Only the relationship heralds and the property counts: "2/5M3 A2".
  , ("relationships", \tables headline ->
      relationshipHeralds tables (headlineMetadata headline))
    -- The default rules, each herald in one style: what the rules
    -- emit, without telling one kind of glyph from another by color.
  , ("monochrome", \tables headline ->
      map (\(c, _) -> (c, Just "normal")) <$> defaultScheme tables headline) ]
