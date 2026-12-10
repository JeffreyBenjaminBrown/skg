-- | PROPOSAL. A rewrite of heralds/Skg/Herald (which is production:
-- the server builds it with GHC and runs it per view) on this
-- language's core, per Jeff's "rewrite the herald code however you
-- want in light of new information".
--
-- HERALDS: the short marks the client draws before a headline's title
-- ("2/5C3 M1 A2", "☮", "⌂:pub", "request:delete").
--
-- What changes from production, and why:
--
-- 1. TYPED METADATA. Production reads each headline's metadata as an
--    s-expression and finds atoms by name ('say t "delete" "delete"
--    "request:delete" r': look for the atom 'delete' among the
--    children of 'editRequest'). Here the metadata is
--    'Skg.Core.Buffer.Meta', so a herald reads a field: a misspelt atom
--    is a type error, not a silently missing herald, and the tests that
--    exist to catch such misspellings (tests/shared/herald-rendering-
--    cases.txt, in part) have less to catch.
--
-- 2. THE TABLE IS DATA. Production's 'byKind' is a function with a
--    case per kind; catalog D's section 3.2 shows it is a table of
--    WHEN-clauses: "when the headline is of these kinds, emit these
--    tokens, in this order". Here it is a list of 'Clause's
--    ('defaultScheme'), and a user's scheme is another list: drop a
--    clause, add one, reorder them. Nothing else to write.
--
-- 3. THE SAME MONAD AS EVERYTHING ELSE. A token that needs the graph
--    (the relation counts, a link's status) is a 'Q' question, so a
--    view's heralds batch with each other ('Skg.Core.Query'), as
--    production's 'Query' already does; it is the same monad now, not
--    a second one.
--
-- What stays the client's: the joining (one space between tokens,
-- none before an ABUT token) and the styling of each token by its
-- key (the theme). 'joinTokens' states the first.
module Skg.Domain.Heralds
  ( -- * Heralds
    Token (..)
  , Herald
  , Scheme
  , Clause (..)
  , heraldOf
  , joinTokens
    -- * The default scheme
  , defaultScheme
    -- * Pieces, for other schemes
  , positionGlyphs
  , writeProtectedGlyph
  , relationCounts
  , homeBoundary
  , editRequestTokens
  , viewRequestTokens
  , diffTokens
  , folderLabel
  ) where

import Data.Maybe (maybeToList)
import Skg.Core.Buffer
import Skg.Core.Graph

-- | One mark: its text, the key the theme styles it by, and whether it
-- joins the mark before it with no space.
data Token = Token
  { tokenText :: String
  , tokenKey :: String
  , abuts :: Bool
  } deriving (Eq, Show)

-- | A headline's herald: its tokens.
type Herald = [Token]

-- | When a clause applies, and what it emits. Its emission may ask the
-- graph.
data Clause = When
  { whenKind :: Kind -> Bool
  , emit :: InContext -> Q [Token]
  }

-- | A scheme is its clauses, in order. A headline's herald is every
-- applicable clause's tokens, in clause order.
type Scheme = [Clause]

heraldOf :: Scheme -> InContext -> Q Herald
heraldOf scheme c =
  concat <$> traverse (`emit` c) [ cl | cl <- scheme, whenKind cl (kind (meta (here c))) ]

-- | How the client joins tokens: one space between each two, none
-- before one that abuts.
joinTokens :: Herald -> String
joinTokens = foldl add ""
  where add out t = out ++ (if null out || abuts t then "" else " ") ++ tokenText t

--------------------------------------------------------------------------
-- The default scheme: catalog D, section 3.2, as a table.

defaultScheme :: Scheme
defaultScheme =
  [ When anyKind (pure . positionGlyphs)
  , When isFolder' (pure . folderLabel)
  , When (`elem` [AliasMember, IdMember, FlagMember]) (pure . memberLabel)
  , When isChange' (pure . changeLabel)
  , When (== Tombstone) (\_ -> pure [tok "tombstone" "something stood here"])
  , When (== Unknown) (\_ -> pure [tok "unknown" "Reference to unknown node."])
  , When (== Restricted) (\_ -> pure [tok "restricted" "restricted"])
  , When (`elem` [Occurrence, Ghost]) (pure . writeProtectedGlyph)
  , When (== Occurrence) (pure . viewFactTokens)
  , When (== Occurrence) relationCounts
  , When (== Occurrence) homeBoundary
  , When anyKind (pure . editRequestTokens)
  , When (`elem` [Occurrence, Ghost]) (pure . viewRequestTokens)
  , When anyKind (pure . diffTokens)
  ]
  where
    anyKind = const True
    isFolder' k = case k of
      Folder _ -> True
      _ -> False
    isChange' k = case k of
      Change _ -> True
      _ -> False

--------------------------------------------------------------------------
-- The pieces.

-- | ᗣ on a ghost and on what only HEAD warrants; ⊥ on what nothing
-- warrants any more.
positionGlyphs :: InContext -> [Token]
positionGlyphs c =
  [ tok "ghost" "ᗣ" | k == Ghost ]
  ++ case warrant (viewFacts m) of
       ByHead -> [tok "ghostWarrant" "ᗣ"]
       NoWarrant -> [tok "noWarrant" "⊥"]
       ByGraph -> []
  where
    m = meta (here c)
    k = kind m

-- | ☮, abutting, on what may not be edited here.
writeProtectedGlyph :: InContext -> [Token]
writeProtectedGlyph c = [ abut "writeProtected" "☮" | writeProtected (meta (here c)) ]

-- | B (abutting) for an omitted body; ⟳ for a note that is its own
-- ancestor; ≡ for a followed note.
viewFactTokens :: InContext -> [Token]
viewFactTokens c =
  [ abut "omittedBody" "B" | omittedBody f ]
  ++ [ tok "cycle" "⟳" | cycleFact f ]
  ++ [ tok "followed" "≡" | followedFact f ]
  where f = viewFacts (meta (here c))

-- | DF1: per relation, "IN/OUT" and its letter: "2/5C3" is two
-- containers, five contents; three links in. Counted in the graph
-- under the restriction, so it asks.
relationCounts :: InContext -> Q [Token]
relationCounts c = case standsFor (meta (here c)) of
  Nothing -> pure []
  Just g -> do
    let n = Node g
    sides <- traverse (\r -> (,,) r <$> visible r In n <*> visible r Out n) orderedRelations
    pure [ tok "relationships" (unwords [ shown r i o | (r, i, o) <- sides, i + o > 0 ]) | any nonzero sides ]
  where
    visible r d n = length <$> (related r d n >>= filterShown)
    filterShown ns = map fst . filter snd <$> traverse (\x -> (,) x <$> (home x >>= shownNow)) ns
    nonzero (_, i, o) = i + o > 0
    shown r i o = show i ++ "/" ++ show o ++ letter r
    letter r = case r of
      Contains -> "C"
      LinksTo -> "M"
      Follows -> "F"
      Hides -> "H"

-- | DF16: "⌂:LABEL" where a note's home differs from its viewparent's.
homeBoundary :: InContext -> Q [Token]
homeBoundary c
  | not (repoBoundary (viewFacts (meta (here c)))) = pure []
  | otherwise = pure [ tok "repoBoundary" ("⌂:" ++ skgrepoName r) | r <- maybeToList (nodeRepo (meta (here c))) ]

-- | One token per edit request.
editRequestTokens :: InContext -> [Token]
editRequestTokens c = concatMap one (editRequests (meta (here c)))
  where
    one r = case r of
      DeleteReq -> [tok "delete" "request:delete"]
      MergeReq g -> [tok "merge" ("request:merge:" ++ g)]
      SetFlagReq f True -> [tok "editRequest_flag" ("request:flag:" ++ f)]
      SetFlagReq f False -> [tok "editRequest_flag" ("request:unflag:" ++ f)]
      StripAttributionReq -> [tok "stripAttribution" "request:strip attribution"]
      RestoreNodeReq -> [tok "restoreNode" "request:restore node"]
      RestoreRelReq -> [tok "restoreRel" "request:restore membership"]
      ProcessedReq ls -> [ tok "processedRequest" ("request:processed:" ++ l) | l <- ls ]
      UnprocessedReq ls -> [ tok "processedRequest" ("request:unprocessed:" ++ l) | l <- ls ]

-- | One token per view request.
viewRequestTokens :: InContext -> [Token]
viewRequestTokens c = map one (viewRequests (meta (here c)))
  where
    one r = tok "viewRequests" $ case r of
      FolderOf x -> "req:folder:" ++ x
      EditableView -> "req:editable"
      WriteProtectedView -> "req:write-protected"
      WriteProtectedSubtreeView -> "req:write-protected-subtree"
      FlagsView -> "req:flags"
      FollowRequest -> "req:follow"

-- | DF19-DF22: the diff view's marks. On a note, ∃+ / ∃- for the note
-- itself and ~+ / ~- for its membership; Δ for changed properties; ✓
-- (abutting) for what is processed.
diffTokens :: InContext -> [Token]
diffTokens c = case diffFacts (meta (here c)) of
  Nothing -> []
  Just d ->
    existence "existence" "∃" (nodeChange d)
    ++ [ tok "properties" "Δ" | propertiesChanged d ]
    ++ existence "relExistence" "~" (relChange d)
    ++ [ abut "processed" "✓" | not (null (processed d)) ]
  where
    existence key glyph e = case e of
      Just Added -> [tok key (glyph ++ "+")]
      Just Removed -> [tok key (glyph ++ "-")]
      _ -> []

-- | A folder's label is its kind's, from the folder table the client
-- has (shared/metadata-fields.json). A user's folder kind gets its
-- atom as its label until the table names it.
folderLabel :: InContext -> [Token]
folderLabel c = case kind (meta (here c)) of
  Folder (FolderKind a) -> [tok a (maybe a id (lookup a folderLabels))]
  _ -> []

folderLabels :: [(String, String)]
folderLabels =
  [ ("aliasFolder", "aliases"), ("idFolder", "IDs"), ("flagsFolder", "flags")
  , ("flockFolder", "follows"), ("containerFolder", "containers"), ("mentionerFolder", "mentioners")
  , ("hiderFolder", "hiders"), ("hiddenFolder", "hidden")
  , ("mirroredContentFolder", "mirrored content"), ("illegalEditFolder", "illegal edits") ]

memberLabel :: InContext -> [Token]
memberLabel c = case kind (meta (here c)) of
  AliasMember -> [tok "alias" "alias"]
  IdMember -> [tok "id" "ID"]
  FlagMember -> [abut "writeProtected" "☮"]
  _ -> []

changeLabel :: InContext -> [Token]
changeLabel c = case kind (meta (here c)) of
  Change OldText -> [tok "oldText" "old text"]
  Change BodyDiff -> [tok "bodyDiff" "body diff"]
  Change HomeSkgrepoMove -> [tok "homeSkgrepoMove" "⌂"]
  Change RelRepoMove -> [tok "relRepoMove" "relationship moved"]
  Change ChangesetMarker -> [tok "changesetMarker" "its content changed"]
  Change OtherChanges -> [tok "otherChanges" "other changes"]
  _ -> []

tok :: String -> String -> Token
tok key text = Token text key False

abut :: String -> String -> Token
abut key text = Token text key True
