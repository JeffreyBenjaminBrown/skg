{-# LANGUAGE OverloadedStrings #-}
-- | Schemes that misbehave, for 'tests/unit/herald_schemes.rs': one
-- asks more questions than a headline may, one fails.
module Main (main) where

import Skg.Herald

main :: IO ()
main = runSchemes
  [ ("default", defaultScheme)
    -- One question after another, each about the content of the last
    -- answer's first node, for ever.
  , ("greedy", \v -> case node v of
      Nothing -> pure none
      Just n -> let go m = content m >>= \cs -> go (case cs of (c : _) -> c; [] -> m)
                in go n)
  , ("failing", \_ -> error "this scheme fails") ]
