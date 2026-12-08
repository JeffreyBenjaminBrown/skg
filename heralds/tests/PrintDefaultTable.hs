-- | Prints the default scheme's rule table as the s-expression the
-- server serves ('herald_rules_sexp' in 'server/heralds.rs'), styles
-- read from the 'herald-styles.json' named by its argument. The test
-- 'the_default_table_is_the_served_one' compares the two.
module Main (main) where

import System.Environment (getArgs)
import Skg.Herald

main :: IO ()
main = do
  [stylesPath] <- getArgs
  styles <- readFile stylesPath
  case tablesFrom [ ("herald-styles.json", styles), ("relations.json", "{}")
                  , ("metadata-fields.json", "{}") ] [] of
    Left err -> error err
    Right tables -> putStrLn (renderSexp (ruleSexp (nodeHeraldStyle tables) defaultTable))
