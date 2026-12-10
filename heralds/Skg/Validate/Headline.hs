{-# LANGUAGE LambdaCase #-}
-- | DRAFT. Reading a headline's metadata as validation needs it. All
-- of this the herald DSL can already say; it is gathered here so the
-- rules read as rules.
module Skg.Validate.Headline
  ( -- * Kinds
    isOccurrence
  , isWriteProtected
  , isEditable
  , isVognode
  , vognodes
  , members
  , membersOrGhosts
  , relationFolders
  , mirroredContentKinds
    -- * Requests
  , requests
  , mergeTarget
  , viewRequests
    -- * Parts
  , inPlaceOf
  , nodeRepo
  , collected
    -- * Place
  , claims
  , parentKind
  , siblingsOfKind
  , ancestorsOf
  , inContainerwardChain
  , preorder
    -- * Comparing with the baseline
  , sameSubtree
  ) where

import Control.Applicative ((<|>))
import Skg.Herald.Query (Node (..))
import Skg.Herald.Sexp (Sexp (..), firstChildLabeled, hasAtom)
import Skg.Herald.View (Viewnode, children, kind, metadata, node, parent)
import Skg.Validate.Vocabulary (headlineBody, headlineTitle)

isOccurrence, isWriteProtected, isEditable, isVognode :: Viewnode -> Bool
isOccurrence v = kind v == "node"
isWriteProtected v = hasAtom "writeProtected" (metadata v)
isEditable v = isOccurrence v && not (isWriteProtected v)
isVognode v = kind v `elem` vognodes

vognodes, members, membersOrGhosts, relationFolders, mirroredContentKinds :: [String]
vognodes = ["node", "ghost", "restricted", "unknown"]
members = ["node", "tombstone", "restricted", "unknown"]
membersOrGhosts = "ghost" : members
relationFolders = ["hiderFolder", "hiddenFolder", "containerFolder", "mentionerFolder"]
mirroredContentKinds = ["mirroredContentFolder", "hiddenMirroredContentFolder", "integratedMirroredContentFolder"]

-- | The folders whose members claim nothing ('folderIsWriteProtected'
-- in the herald tables).
writeProtectedFolders :: [String]
writeProtectedFolders =
  mirroredContentKinds ++
  [ "idFolder", "flagsFolder", "acquiredByFolder", "acquiredFolder", "illegalEditFolder"
  , "integratedElsewhereFolder", "hiddenInFollowPartnerFolder", "hiddenByFollowerFolder" ]

isFolderKind :: String -> Bool
isFolderKind k = k `elem` writeProtectedFolders ++ relationFolders ++
  ["aliasFolder", "flockFolder", "hiddenOutsideOfFollowPartnersFolder"]

editRequest :: Viewnode -> Maybe Sexp
editRequest v = firstChildLabeled "editRequest" (metadata v) >>= \case
  List [_, request] -> Just request
  _ -> Nothing

-- | Whether its edit request is WHAT: "delete", "merge", "relRepo", ...
requests :: String -> Viewnode -> Bool
requests what v = case editRequest v of
  Just (Atom a) -> a == what
  Just (List (Atom a : _)) -> a == what
  _ -> False

idIn :: Sexp -> Maybe Node
idIn = \case
  Atom g -> Just (Node g)
  Str g -> Just (Node g)
  _ -> Nothing

mergeTarget :: Viewnode -> Maybe Node
mergeTarget v = editRequest v >>= \case
  List [Atom "merge", g] -> idIn g
  _ -> Nothing

viewRequests :: Viewnode -> [String]
viewRequests v = [ a | Just (List (_ : as)) <- [firstChildLabeled "viewRequests" (metadata v)]
                     , Atom a <- as ]

inPlaceOf :: Viewnode -> Maybe Node
inPlaceOf v = firstChildLabeled "inPlaceOf" (metadata v) >>= \case
  List [_, g] -> idIn g
  _ -> Nothing

nodeRepo :: Viewnode -> Maybe String
nodeRepo v = do
  repos <- firstChildLabeled "skgRepos" (metadata v)
  List [_, Atom r] <- firstChildLabeled "nodeRepo" repos
  pure r

-- | The node a claiming child adds to its parent's list: the original a
-- mirror stands in place of, else its own.
collected :: Viewnode -> Maybe Node
collected v = inPlaceOf v <|> node v

-- | Whether it claims membership in its parent: no 'noClaim', and a
-- parent that reads its children's claims. (Simplified: the library
-- computes this privately in 'View.hs'.)
claims :: Viewnode -> Bool
claims v = not (hasAtom "noClaim" (metadata v)) && maybe False readsClaims (parent v)
  where
    readsClaims p
      | isEditable p = True
      | kind p `elem` writeProtectedFolders = False
      | otherwise = isFolderKind (kind p) && maybe False isEditable (parent p)

parentKind :: Viewnode -> Maybe String
parentKind = fmap kind . parent

-- | Its parent's children of its own kind, itself among them.
siblingsOfKind :: Viewnode -> [Viewnode]
siblingsOfKind v = [ c | Just p <- [parent v], c <- children p, kind c == kind v ]

ancestorsOf :: Viewnode -> [Viewnode]
ancestorsOf v = maybe [] (\p -> p : ancestorsOf p) (parent v)

-- | Whether the diff view draws it as a link of the containerward
-- chain: an atom the draft assumes the server would write.
inContainerwardChain :: Viewnode -> Bool
inContainerwardChain v = maybe False (hasAtom "containerwardChain") (firstChildLabeled "view" (metadata v))

preorder :: [Viewnode] -> [Viewnode]
preorder = concatMap (\v -> v : preorder (children v))

-- | The same subtree, once what writes nothing is set aside: viewnode
-- IDs, fold and focus, statistics and warrants, view requests.
sameSubtree :: Viewnode -> Viewnode -> Bool
sameSubtree x y = compared x == compared y
  && length (children x) == length (children y)
  && and (zipWith sameSubtree (children x) (children y))
  where
    compared v = (kind v, node v, kept (metadata v), headlineTitle v, headlineBody v)
    kept (List (_ : parts)) = filter (not . ignored) parts
    kept _ = []
    ignored (Atom a) = a `elem` ["focused", "folded", "bodyFolded"]
    ignored (List (Atom l : _)) = l `elem` ["vnid", "view", "viewRequests"]
    ignored _ = False
