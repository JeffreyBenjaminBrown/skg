-- | The relationship heralds and property counts: "2/5M3", "aC",
-- "A2". Rendered from the facts the server writes in a headline's
-- '(view ...)': its '(rels ...)', '(birth ...)' and '(props ...)'.
-- 'docs/heralds.org' ("Relationship heralds") states the rules: a
-- side's tier is shown by its carrier, which is its numeral if it shows
-- one, else its ancestor flags; every other glyph shows its floor,
-- except the slash, which shows the side's tier.
module Skg.Herald.Relationships
  ( relationshipText
  , relationText
  , propertyCountsText
  ) where

import Data.List (intercalate, nub, sort, (\\))
import Data.Maybe (isJust, mapMaybe)
import Skg.Herald.Sexp
import Skg.Herald.Styled
import Skg.Herald.Tables

-- | The relations in display order, then the property counts, each a
-- token, separated by spaces; Nothing when there is none.
relationshipText :: Tables -> Sexp -> Maybe Styled
relationshipText t sexp
  | not (isJust rels || isJust props) = Nothing
  | null tokens = Nothing
  | otherwise = Just (intercalate (plain " ") tokens)
  where
    view = firstChildLabeled "view" sexp
    rels = view >>= firstChildLabeled "rels"
    props = view >>= firstChildLabeled "props"
    tokens = mapMaybe (relationText t sexp) (relationsInDisplayOrder t)
             ++ propertyCountsText t sexp

-- | One relation's herald, as "2/5C3": Nothing when the metadata says
-- nothing of it.
relationText :: Tables -> Sexp -> String -> Maybe Styled
relationText t sexp rel =
  if isJust form || (rel == "follows" && inPlaceOf)
  then relToken t rel form birth writeProtected inPlaceOf
  else Nothing
  where
    view = firstChildLabeled "view" sexp
    form = view >>= firstChildLabeled "rels" >>= firstChildLabeled rel
    birth = maybe [] children (view >>= firstChildLabeled "birth")
    writeProtected = hasAtom "writeProtected" sexp
    inPlaceOf = isJust (firstChildLabeled "inPlaceOf" sexp)

-- | The property counts: "A2" aliases, "I1" extra IDs, "F3" flags.
propertyCountsText :: Tables -> Sexp -> [Styled]
propertyCountsText t sexp =
  [ styled (relationshipStyle t "property_counts") (letter ++ show k)
  | (key, letter) <- [("aliases", "A"), ("extraIds", "I"), ("flags", "F")]
  , Just form <- [props >>= firstChildLabeled key]
  , (value : _) <- [children form]
  , Just k <- [atomInteger value] ]
  where
    props = firstChildLabeled "view" sexp >>= firstChildLabeled "props"

relToken :: Tables -> String -> Maybe Sexp -> [Sexp] -> Bool -> Bool -> Maybe Styled
relToken t rel form birth writeProtected inPlaceOf
  | null inSide && null outSide && not showsInPlaceOf = Nothing
  | otherwise = Just (inSide ++ letter ++ hat ++ outSide)
  where
    inSide = sideText t rel "in" form birth writeProtected
    outSide = sideText t rel "out" form birth writeProtected
    showsInPlaceOf = rel == "follows" && inPlaceOf
    letter = styled (relationshipStyle t (if bornOf then "birth_letter" else "letter"))
                    (relationLetter t rel)
    bornOf = any ((== Just rel) . label) birth
    hat = if showsInPlaceOf then styled (relationshipStyle t "in_place_of") "ĥ" else []

-- | A side's count, its ancestor generations, and its sub-forms.
data Side = Side Integer [Integer] [Sexp]

sideText :: Tables -> String -> String -> Maybe Sexp -> [Sexp] -> Bool -> Styled
sideText t rel side form birth writeProtected = case sideFacts form side of
  Nothing -> []
  Just (Side count ancestors parts) ->
    let tier
          | birthExplained rel side count ancestors birth = relationshipStyle t "birth_explained_side"
          | rel == "contains" && side == "out" && writeProtected = sideTier t rel "out_write_protected"
          | otherwise = sideTier t rel side
        subsetKey = case (rel, side) of
          ("contains", "out") -> Just "unintegrated"
          ("mentions", "in") -> Just "substantive"
          ("contains", "in") -> Just "foreign"
          ("hides", "in") -> Just "foreign"
          _ -> Nothing
        subset = do
          key <- subsetKey
          sub <- case [p | p <- parts, label p == Just key] of
            (p : _) -> Just p
            [] -> Nothing
          Just (key, firstInteger (children sub), ancestorsIn (children sub))
    in case subset of
      Just (key, numerator, numeratorGens) ->
        fractionText t count ancestors numerator numeratorGens tier
          (case key of
             "unintegrated" -> sideTier t rel "out_unintegrated"
             "substantive" -> sideTier t rel "in_substantive"
             _ -> tier)
      Nothing -> plainSideText t count ancestors tier

sideFacts :: Maybe Sexp -> String -> Maybe Side
sideFacts form side = do
  f <- form
  s <- firstChildLabeled side f
  let parts = children s
  Just (Side (firstInteger parts) (ancestorsIn parts) parts)

firstInteger :: [Sexp] -> Integer
firstInteger parts = case mapMaybe atomInteger parts of
  (n : _) -> n
  [] -> 0

ancestorsIn :: [Sexp] -> [Integer]
ancestorsIn parts = case [a | a <- parts, label a == Just "ancestors"] of
  (a : _) -> mapMaybe atomInteger (children a)
  [] -> []

-- | Whether the side's only members are ancestors its birth accounts for.
birthExplained :: String -> String -> Integer -> [Integer] -> [Sexp] -> Bool
birthExplained rel side count ancestors birth =
  not (null ancestors)
  && count == fromIntegral (length (gens ancestors))
  && all explained ancestors
  where
    explained g = any (fact g) birth
    fact g (List (Atom r : Atom s' : rest)) =
      r == rel && s' == side && case rest of
        (n : _) -> atomInteger n == Just g
        [] -> False
    fact _ _ = False

-- | A side with a subset of its own tier: NUMERATOR of TOTAL. The
-- slash shows the side's tier.
fractionText :: Tables -> Integer -> [Integer] -> Integer -> [Integer] -> Style -> Style -> Styled
fractionText t total totalGens numerator numeratorGens sideT subsetT
  | numerator > total = error ("Herald subset " ++ show numerator ++ " exceeds total " ++ show total)
  | total == 0 = []
  | numerator == 0 = plainSideText t total tg sideT
  | otherwise =
      partText t numerator ng subsetT Nothing
      ++ styled sideT "/"
      ++ (if numerator == total then []
          else partText t total (tg \\ ng) sideT (Just tg))
  where
    tg = gens totalGens
    ng = gens numeratorGens

plainSideText :: Tables -> Integer -> [Integer] -> Style -> Styled
plainSideText t count ancestors tier
  | count == 0 && null ancestors = []
  | otherwise = partText t count ancestors tier Nothing

-- | COUNT then its ancestor flags, carrying TIER. The numeral is left
-- out when it equals the number of ancestor members, MEMBERS (by
-- default the flags'); then the flags carry the tier.
partText :: Tables -> Integer -> [Integer] -> Style -> Maybe [Integer] -> Styled
partText t count ancestors tier members =
  let gs = gens ancestors
      membersGens = gens (case members of
                            Just ms | not (null ms) -> ms
                            _ -> ancestors)
      showNumeral = count /= fromIntegral (length membersGens)
  in (if showNumeral then styled tier (show count) else [])
     ++ ancestorText t gs (if showNumeral then Nothing else Just tier)

ancestorText :: Tables -> [Integer] -> Maybe Style -> Styled
ancestorText t gs carrier = concatMap flag (gens gs)
  where
    flag g =
      let floor' = floorStyle t (if g == 1 then "ancestor_a" else "ancestor_b_and_higher")
      in styled (maybe floor' (maxTier t floor') carrier) (glyph g)
    glyph g
      | g >= 1 && g <= 26 = [toEnum (fromEnum 'a' + fromIntegral g - 1)]
      | otherwise = "{" ++ show g ++ "}"

-- | Sorted distinct generations.
gens :: [Integer] -> [Integer]
gens = sort . nub
