-- | Applying a rule table ('Skg.Herald.Rule') to a headline's metadata:
-- the tokens it emits, in the table's order, and the text they make.
-- The engine of 'elisp/skg-sexpr/skg-lens.el', which drew the heralds
-- before this library; its docstring has worked examples.
module Skg.Herald.Lens
  ( Token (..)
  , applyTable
  , tokensText
  ) where

import Data.Char (isAlphaNum)
import Data.List (intercalate)
import Skg.Herald.Rule
import Skg.Herald.Sexp
import Skg.Herald.Styled

-- | A token: styled text, and whether it joins the token before it
-- with no space.
data Token = Token
  { tokenText :: Styled
  , tokenAbut :: Bool
  } deriving (Eq, Show)

-- | The tokens the table ROOT emits for OBJECT: none unless OBJECT is
-- a list labeled as ROOT is.
applyTable :: (String -> Maybe Style) -> Rule -> Sexp -> [Token]
applyTable nodeHeralds root object
  | label object == ruleLabel root && ruleLabel root /= Nothing =
      from nodeHeralds object root Nothing
  | otherwise = []

-- | Literal children make a prefix: put before each token the rule's
-- nested rules emit, or emitted alone when they emit none.
from :: (String -> Maybe Style) -> Sexp -> Rule -> Maybe Style -> [Token]
from nh object r current =
  let style = orElse (ruleStyleName nh r) current
      prefix = concat [t | Lit t <- ruleChildren r]
      results = concat [dispatch nh object sub style | Sub sub <- ruleChildren r]
  in if null prefix then results
     else if null results then [Token (inStyle style prefix) False]
     else map (prepend (inStyle style prefix)) results

prepend :: Styled -> Token -> Token
prepend [] token = token
prepend prefix (Token t _) = Token (prefix ++ t) False

dispatch :: (String -> Maybe Style) -> Sexp -> Rule -> Maybe Style -> [Token]
dispatch nh object r current
  | Just sep <- ruleInterc r = interc nh object r sep current
  | not (null (ruleWhen r)) && ruleStyle r == Nothing =
      if any present (ruleWhen r) then from nh object r current else []
  | any isSub (ruleChildren r) =
      concat [from nh match r current | Just l <- [ruleLabel r], match <- childrenLabeled l object]
  | ruleLabel r == Just "ANY" = anyLeaf
  | otherwise = atomicLeaf
  where
    present kind = hasAtom kind object || not (null (childrenLabeled kind object))
    style = orElse (ruleStyleName nh r) current
    tokens = [c | c <- ruleChildren r, not (isSub c)]
    abut = ruleAbut r
    anyLeaf
      | null tokens = []
      | It `elem` tokens =
          [ Token (joined [if c == It then Right value else Left c | c <- tokens]) abut
          | value <- children object ]
      | otherwise = [Token (joined (map Left tokens)) abut]
    atomicLeaf
      | null tokens = []
      | otherwise =
          [ Token (joined (map Left tokens)) abut
          | Just l <- [ruleLabel r], element <- children object, element == Atom l ]
    joined parts = inStyle style (intercalate ":" (map part parts))
    part (Left (Lit t)) = t
    part (Left _) = ""
    part (Right value) = princ value

interc :: (String -> Maybe Style) -> Sexp -> Rule -> String -> Maybe Style -> [Token]
interc nh object r sep current =
  [ token | target <- targets, Just token <- [build target] ]
  where
    style = orElse (ruleStyleName nh r) current
    prefix = concat [t | Lit t <- ruleChildren r]
    targets = case ruleLabel r of
      Just l -> childrenLabeled l object
      Nothing -> [object]
    build target =
      let slots = [ concatTokens (dispatch nh target sub style) | Sub sub <- ruleChildren r ]
          full = filter (not . null . tokenText) slots
      in if null full then Nothing
         else Just (concatTokens (Token (inStyle style prefix) False
                                  : intersperseTokens (Token (inStyle style sep) False) full))
    intersperseTokens _ [] = []
    intersperseTokens _ [x] = [x]
    intersperseTokens between (x : xs) = x : between : intersperseTokens between xs

-- | Tokens joined with no separator, as Emacs's 'concat' joins
-- strings: the first nonempty one's ABUT holds.
concatTokens :: [Token] -> Token
concatTokens tokens = Token (concatMap tokenText tokens) abut
  where
    abut = case filter (not . null . tokenText) tokens of
      (first : _) -> tokenAbut first
      [] -> False

-- | TEXT in STYLE, or plain when there is none.
inStyle :: Maybe Style -> String -> Styled
inStyle (Just style) = styled style
inStyle Nothing = plain

-- | A value as Emacs's 'format "%s"' prints it.
princ :: Sexp -> String
princ (Atom name) = name
princ (Str t) = t
princ (List items) = "(" ++ unwords (map princ items) ++ ")"

isSub :: Child -> Bool
isSub (Sub _) = True
isSub _ = False

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just a) _ = Just a
orElse Nothing b = b

-- | The tokens as one herald: separated by a space, but a token that
-- abuts, and the first, take none; each token's structural colons
-- removed ('stripStructuralColons').
tokensText :: [Token] -> Styled
tokensText = foldl add []
  where
    add out (Token t abut) =
      out ++ (if null out || abut then [] else plain " ") ++ stripStructuralColons t

-- | The token with its structural colons removed: the colons the
-- engine puts between a leaf's parts, where a character beside the
-- colon is not alphanumeric. A colon stays after a ⌂ ("⌂:LABEL") and
-- before a ~ ("request:~NAME"), and beside a letter, digit, +, - or
-- space on both sides. The scan reads as Emacs's regexp
--   \([^[:alnum:]+ ⌂-]\):\|\([^⌂]\|\`\):\([^[:alnum:]+ ~-]\)
-- does, each match replaced by its groups, left to right.
stripStructuralColons :: Styled -> Styled
stripStructuralColons = go True
  where
    go _ [] = []
    go atStart text@(c : rest)
      | (prev : (':', _) : after) <- text, firstAlt prev = prev : go False after
      | (prev : (':', _) : next : after) <- text, fst prev /= '⌂', secondAlt next =
          prev : next : go False after
      | atStart, ((':', _) : next : after) <- text, secondAlt next = next : go False after
      | otherwise = c : go False rest
    firstAlt (c, _) = not (isAlphaNum c || c `elem` "+ ⌂-")
    secondAlt (c, _) = not (isAlphaNum c || c `elem` "+ ~-")
