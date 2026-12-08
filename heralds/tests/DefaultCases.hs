-- | Draws each case of 'tests/shared/herald-rendering-cases.txt' with
-- the default scheme and prints the ones it draws otherwise, then how
-- many failed. Run from the repository's root:
--
-- > runghc -iheralds heralds/tests/DefaultCases.hs
module Main (main) where

import Data.List (isPrefixOf)
import System.Exit (exitFailure)
import Skg.Herald.Default (defaultText)
import Skg.Herald.Protocol (readLabels)
import Skg.Herald.Sexp (parseSexp)
import Skg.Herald.Styled (runs)
import Skg.Herald.Tables (tablesFrom)
import Skg.Herald.View (FolderChange (..))

data Case = Case String String String String String

main :: IO ()
main = do
  shared <- mapM (\n -> (,) n <$> readFile ("shared/" ++ n))
              ["herald-styles.json", "relations.json", "metadata-fields.json"]
  labelsText <- readFile "tests/shared/herald-skgrepo-labels.sexp"
  casesText <- readFile "tests/shared/herald-rendering-cases.txt"
  labels <- either fail (pure . readLabels) (parseSexp labelsText)
  tables <- either fail pure (tablesFrom shared labels)
  let cases = parseCases (lines casesText)
  failures <- fmap concat $ mapM (\(Case name meta context text' styles) -> do
    sexp <- either fail pure (parseSexp meta)
    let (detach, change) = case context of
          "pendingDetachment" -> (True, Nothing)
          "folderChange processed" -> (False, Just Processed)
          "folderChange unprocessed" -> (False, Just Unprocessed)
          _ -> (False, Nothing)
        drawn = defaultText tables detach change sexp
        (gotText, gotStyles) = case drawn of
          Nothing -> ("", "")
          Just d -> ( concatMap fst (runs d)
                    , unwords [ maybe "-" id style ++ "*" ++ show (length t) | (t, style) <- runs d ] )
    if (gotText, gotStyles) == (text', styles) then return [] else do
      putStrLn ("==== " ++ name ++ "\n" ++ meta
                ++ "\n  want: " ++ text' ++ "\n        " ++ styles
                ++ "\n  got:  " ++ gotText ++ "\n        " ++ gotStyles)
      return [name]) cases
  putStrLn (show (length failures) ++ " of " ++ show (length cases) ++ " cases failed")
  if null failures then return () else exitFailure

parseCases :: [String] -> [Case]
parseCases (l : meta : rest)
  | Just name <- strip "==== " l =
      let (context, rest') = case rest of
            (c : more) | Just c' <- strip "---- context: " c -> (c', more)
            _ -> ("", rest)
      in case rest' of
           (t : s : more)
             | Just t' <- strip "---- text:" t, Just s' <- strip "---- styles:" s ->
                 Case name meta context (dropSpace t') (dropSpace s') : parseCases more
           _ -> parseCases rest'
parseCases (_ : rest) = parseCases rest
parseCases [] = []

strip :: String -> String -> Maybe String
strip prefix s = if prefix `isPrefixOf` s then Just (drop (length prefix) s) else Nothing

dropSpace :: String -> String
dropSpace (' ' : s) = s
dropSpace s = s
