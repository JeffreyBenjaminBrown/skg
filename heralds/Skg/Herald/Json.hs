-- | Just enough JSON to read the tables of 'shared/' the server hands
-- a herald script: objects, arrays, strings, numbers, booleans, null.
module Skg.Herald.Json
  ( Json (..)
  , parseJson
  , field
  , path
  , text
  , texts
  ) where

import Data.Char (isDigit, isHexDigit, isSpace, chr)
import Numeric (readHex)

data Json
  = JObject [(String, Json)]
  | JArray [Json]
  | JString String
  | JNumber Double
  | JBool Bool
  | JNull
  deriving (Eq, Show)

parseJson :: String -> Either String Json
parseJson input = case value (dropWhile isSpace input) of
  Right (json, rest) | all isSpace rest -> Right json
  Right (_, rest) -> Left ("text after the JSON value: " ++ take 40 rest)
  Left err -> Left err

value :: String -> Either String (Json, String)
value ('{' : rest) = members [] (skip rest)
  where
    members acc ('}' : more) = Right (JObject (reverse acc), more)
    members acc more = do
      (key, afterKey) <- stringBody (expect '"' more)
      (item, afterItem) <- value (skip (expect ':' (skip afterKey)))
      case skip afterItem of
        (',' : next) -> members ((key, item) : acc) (skip next)
        ('}' : next) -> Right (JObject (reverse ((key, item) : acc)), next)
        other -> Left ("expected , or } at " ++ take 20 other)
value ('[' : rest) = elements [] (skip rest)
  where
    elements acc (']' : more) = Right (JArray (reverse acc), more)
    elements acc more = do
      (item, afterItem) <- value more
      case skip afterItem of
        (',' : next) -> elements (item : acc) (skip next)
        (']' : next) -> Right (JArray (reverse (item : acc)), next)
        other -> Left ("expected , or ] at " ++ take 20 other)
value ('"' : rest) = do
  (s, more) <- stringBody rest
  Right (JString s, more)
value ('t' : 'r' : 'u' : 'e' : rest) = Right (JBool True, rest)
value ('f' : 'a' : 'l' : 's' : 'e' : rest) = Right (JBool False, rest)
value ('n' : 'u' : 'l' : 'l' : rest) = Right (JNull, rest)
value text@(c : _)
  | isDigit c || c == '-' =
      let (number, rest) = span (`elem` "-+.eE0123456789") text
      in Right (JNumber (readNumber number), rest)
value other = Left ("no JSON value at " ++ take 20 other)

readNumber :: String -> Double
readNumber ('-' : digits) = negate (readNumber digits)
readNumber digits = case reads (case digits of ('.' : _) -> '0' : digits; _ -> digits) of
  [(n, "")] -> n
  _ -> 0

-- | A string's body, after its opening quote.
stringBody :: String -> Either String (String, String)
stringBody = go ""
  where
    go acc ('"' : rest) = Right (reverse acc, rest)
    go acc ('\\' : 'u' : a : b : c : d : rest)
      | all isHexDigit [a, b, c, d] =
          case readHex [a, b, c, d] of
            ((code, _) : _) -> go (chr code : acc) rest
            [] -> Left "bad \\u escape"
    go acc ('\\' : c : rest) = go (unescape c : acc) rest
    go acc (c : rest) = go (c : acc) rest
    go _ [] = Left "unclosed JSON string"
    unescape 'n' = '\n'
    unescape 't' = '\t'
    unescape 'r' = '\r'
    unescape 'b' = '\b'
    unescape 'f' = '\f'
    unescape c = c

skip :: String -> String
skip = dropWhile isSpace

-- | Drops the expected character, if it is there.
expect :: Char -> String -> String
expect c (d : rest) | c == d = rest
expect _ text = text

-- | The value at a path of keys.
path :: [String] -> Json -> Maybe Json
path keys json = foldl (\found key -> found >>= field key) (Just json) keys

-- | An object's member KEY.
field :: String -> Json -> Maybe Json
field key (JObject members) = lookup key members
field _ _ = Nothing

-- | A string's text.
text :: Json -> Maybe String
text (JString s) = Just s
text _ = Nothing

-- | The strings of an array.
texts :: Json -> [String]
texts (JArray items) = [s | JString s <- items]
texts _ = []
