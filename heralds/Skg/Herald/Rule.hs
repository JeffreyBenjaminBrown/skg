-- | A herald rule table, the core of the herald language. A rule
-- matches a part of a headline's metadata by the labels on the way to
-- it, and emits tokens of styled text; the table's order is the order
-- the tokens are shown in. 'Skg.Herald.Lens' applies a table.
--
-- The grammar (each rule a list in the s-expression the table prints
-- as, 'ruleSexp'):
--
-- >  rule        ::= when-body | [style] (interc-body | simple-body)
-- >  interc-body ::= INTERC sep [label] [child...]
-- >  when-body   ::= WHEN label... [child...]
-- >  simple-body ::= label [ABUT] [child...]
-- >  child       ::= "literal" | IT | rule
--
-- Capitals are keywords, written as shown, as bare atoms (INTERC, WHEN,
-- ABUT, IT; ANY is a label that matches anything). A lowercase name
-- stands for what its own line, or this paragraph, says: a style is
-- a style's name in capitals (MESSAGE), as a bare atom; a sep and a
-- literal are quoted strings; a label is a bare atom. "a | b" is one
-- of a and b; "[x]" is x or nothing; "x..." is one x or more, so
-- "[x...]" is any number of them; parentheses group. A rule is a list
-- of what its body says, in that order:
-- (MESSAGE INTERC "; " otherChanges (contentOrder "...") ...).
--
-- A simple rule whose children hold no rule is a leaf: it emits its
-- literals, joined by ":", once per atom 'label' among the children of
-- the list it is applied to (with the label ANY, once per child, IT
-- ('It') standing for that child, or once in all when it has no IT). A
-- simple rule with nested rules applies them to each child list
-- labeled 'label', its literals a prefix to each token they emit. An
-- INTERC rule makes one token of its children's outputs, joined by
-- 'sep'. A WHEN rule applies its children to the list itself when that
-- list holds an element labeled one of its labels. ABUT joins a token
-- to the one before it with no space.
--
-- A rule's style is named by a key of 'node_heralds' in
-- 'shared/herald-styles.json' ('ruleStyleKey'), or given directly
-- ('ruleStyle'), and holds for the rules nested in it that name none.
module Skg.Herald.Rule
  ( Rule (..)
  , Child (..)
  , StyleRef (..)
  , rule
  , crule
  , cruleStyledAs
  , cruleIn
  , when
  , leaf
  , leafStyledAs
  , leafIn
  , vac
  , leafAbut
  , leafAbutStyledAs
  , anyAbutStyledAs
  , intercStyledAs
  , anyR
  , anyStyledAs
  , s
  , ruleSexp
  , ruleStyleName
  ) where

import Data.Char (toUpper)
import Skg.Herald.Sexp (Sexp (..))
import Skg.Herald.Styled (Style)

-- | Where a rule's style comes from.
data StyleRef
  = NodeHeralds String -- ^ the key of 'node_heralds' naming it
  | Direct Style       -- ^ the style itself
  deriving (Eq, Show)

data Rule = Rule
  { ruleStyle :: Maybe StyleRef
  , ruleInterc :: Maybe String -- ^ an INTERC rule's separator
  , ruleWhen :: [String]       -- ^ a WHEN rule's kinds
  , ruleLabel :: Maybe String
  , ruleAbut :: Bool
  , ruleChildren :: [Child]
  } deriving (Eq, Show)

data Child
  = Lit String -- ^ a literal string
  | It         -- ^ the matched value, in an ANY leaf
  | Sub Rule   -- ^ a nested rule
  deriving (Eq, Show)

plainRule :: Rule
plainRule = Rule Nothing Nothing [] Nothing False []

-- | (label children...)
rule :: String -> [Child] -> Child
rule l cs = Sub plainRule { ruleLabel = Just l, ruleChildren = cs }

-- | (STYLE label children...), STYLE from 'node_heralds' under the label.
crule :: String -> [Child] -> Child
crule l = cruleStyledAs l l

-- | (STYLE label children...), STYLE from 'node_heralds' under KEY.
cruleStyledAs :: String -> String -> [Child] -> Child
cruleStyledAs key l cs =
  Sub plainRule { ruleStyle = Just (NodeHeralds key), ruleLabel = Just l, ruleChildren = cs }

-- | (STYLE label children...), with STYLE given directly.
cruleIn :: Style -> String -> [Child] -> Child
cruleIn style l cs =
  Sub plainRule { ruleStyle = Just (Direct style), ruleLabel = Just l, ruleChildren = cs }

-- | (WHEN kinds... children...): the children applied to a headline
-- whose kind is one of the kinds.
when :: [String] -> [Child] -> Child
when kinds cs = Sub plainRule { ruleWhen = kinds, ruleChildren = cs }

-- | (STYLE label "text"), a one-token leaf.
leaf :: String -> String -> Child
leaf l t = crule l [s t]

-- | (STYLE label "text"), STYLE from 'node_heralds' under KEY.
leafStyledAs :: String -> String -> String -> Child
leafStyledAs key l t = cruleStyledAs key l [s t]

-- | (STYLE label "text"), with STYLE given directly.
leafIn :: Style -> String -> String -> Child
leafIn style l t = cruleIn style l [s t]

-- | (label): matches and emits nothing; says the table knows the atom.
vac :: String -> Child
vac l = rule l []

-- | (STYLE label ABUT "text")
leafAbut :: String -> String -> Child
leafAbut l = leafAbutStyledAs l l

-- | (STYLE label ABUT "text"), STYLE from 'node_heralds' under KEY.
leafAbutStyledAs :: String -> String -> String -> Child
leafAbutStyledAs key l t =
  Sub plainRule { ruleStyle = Just (NodeHeralds key), ruleLabel = Just l
                , ruleAbut = True, ruleChildren = [s t] }

-- | (STYLE ANY ABUT "text"), STYLE from 'node_heralds' under KEY.
anyAbutStyledAs :: String -> String -> Child
anyAbutStyledAs key = leafAbutStyledAs key "ANY"

-- | (STYLE INTERC "sep" label children...), STYLE from 'node_heralds'
-- under KEY: one token, each child's output a slot in its own style.
intercStyledAs :: String -> String -> String -> [Child] -> Child
intercStyledAs key sep l cs =
  Sub plainRule { ruleStyle = Just (NodeHeralds key), ruleInterc = Just sep
                , ruleLabel = Just l, ruleChildren = cs }

-- | (ANY children...)
anyR :: [Child] -> Child
anyR = rule "ANY"

-- | (STYLE ANY children...), STYLE from 'node_heralds' under KEY.
anyStyledAs :: String -> [Child] -> Child
anyStyledAs key = cruleStyledAs key "ANY"

s :: String -> Child
s = Lit

-- | A rule's style, given 'node_heralds' as a lookup.
ruleStyleName :: (String -> Maybe Style) -> Rule -> Maybe Style
ruleStyleName nodeHeralds r = case ruleStyle r of
  Just (NodeHeralds key) -> nodeHeralds key
  Just (Direct style) -> Just style
  Nothing -> Nothing

-- | The rule as the s-expression the served table spells it in, each
-- style in capitals.
ruleSexp :: (String -> Maybe Style) -> Rule -> Sexp
ruleSexp nodeHeralds r = List (concat
  [ maybe [] (\style -> [Atom (map toUpper style)]) (ruleStyleName nodeHeralds r)
  , maybe [] (\sep -> [Atom "INTERC", Str sep]) (ruleInterc r)
  , if null (ruleWhen r) then [] else Atom "WHEN" : map Atom (ruleWhen r)
  , maybe [] (\l -> [Atom l]) (ruleLabel r)
  , [Atom "ABUT" | ruleAbut r]
  , map child (ruleChildren r) ])
  where
    child (Lit t) = Str t
    child It = Atom "IT"
    child (Sub sub) = ruleSexp nodeHeralds sub
