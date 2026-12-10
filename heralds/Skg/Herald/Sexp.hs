-- | S-expressions: a headline's '(skg ...)' metadata, as Emacs's
-- 'read' reads it, and the lines of the protocol between the server
-- and a herald script ('Skg.Herald.Protocol'). An atom keeps its text
-- (a number is an atom whose text is digits); a string is apart, since
-- the rules tell a string from a symbol.
module Skg.Herald.Sexp
  ( Sexp (..)
  , parseSexp
  , renderSexp
  , atomInteger
  , label
  , children
  , childrenLabeled
  , firstChildLabeled
  , hasAtom
  ) where

import Data.Char (isDigit, isSpace)

data Sexp
  = Atom String
  | Str String
  | List [Sexp]
  deriving (Eq, Ord, Show)

-- | The one s-expression in the text, or why it is none.
parseSexp :: String -> Either String Sexp
parseSexp text = case expression (skipSpace text) of
  Left err -> Left err
  Right (sexp, rest)
    | all isSpace rest -> Right sexp
    | otherwise -> Left ("text after the expression: " ++ take 40 rest)

expression :: String -> Either String (Sexp, String)
expression ('(' : rest) = items [] (skipSpace rest)
  where
    items acc (')' : more) = Right (List (reverse acc), more)
    items _ [] = Left "unclosed list"
    items acc more = do
      (item, after) <- expression more
      items (item : acc) (skipSpace after)
expression ('"' : rest) = string "" rest
  where
    string acc ('"' : more) = Right (Str (reverse acc), more)
    string acc ('\\' : c : more) = string (unescape c : acc) more
    string acc (c : more) = string (c : acc) more
    string _ [] = Left "unclosed string"
    unescape 'n' = '\n'
    unescape 't' = '\t'
    unescape c = c
expression [] = Left "no expression"
expression (')' : _) = Left "unexpected )"
expression text =
  let (name, rest) = break (\c -> isSpace c || c `elem` "()\"") text
  in Right (Atom (unescapeSymbol name), rest)

-- | A symbol's backslashes escape the character after them, as in
-- Emacs's reader.
unescapeSymbol :: String -> String
unescapeSymbol ('\\' : c : rest) = c : unescapeSymbol rest
unescapeSymbol (c : rest) = c : unescapeSymbol rest
unescapeSymbol [] = []

skipSpace :: String -> String
skipSpace = dropWhile isSpace

-- | The s-expression on one line: a string's backslash, double quote
-- and newline escaped, so that the protocol's one-line framing holds.
renderSexp :: Sexp -> String
renderSexp (Atom name) = name
renderSexp (Str text) = '"' : concatMap escape text ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape c = [c]
renderSexp (List items) = "(" ++ unwords (map renderSexp items) ++ ")"

-- | The integer an atom of digits reads as.
atomInteger :: Sexp -> Maybe Integer
atomInteger (Atom ('-' : digits@(_ : _))) | all isDigit digits = Just (negate (read digits))
atomInteger (Atom digits@(_ : _)) | all isDigit digits = Just (read digits)
atomInteger _ = Nothing

-- | The first child list labeled NAME, as Emacs's 'assq' finds it.
firstChildLabeled :: String -> Sexp -> Maybe Sexp
firstChildLabeled name sexp = case childrenLabeled name sexp of
  (child : _) -> Just child
  [] -> Nothing

-- | The children of a list that are lists labeled NAME.
childrenLabeled :: String -> Sexp -> [Sexp]
childrenLabeled name sexp = [child | child <- children sexp, label child == Just name]

-- | A list's label: its first element, when that is an atom.
label :: Sexp -> Maybe String
label (List (Atom name : _)) = Just name
label _ = Nothing

-- | Whether the atom NAME is among a list's children.
hasAtom :: String -> Sexp -> Bool
hasAtom name sexp = Atom name `elem` children sexp

-- | Everything after a list's first element.
children :: Sexp -> [Sexp]
children (List (_ : rest)) = rest
children _ = []
