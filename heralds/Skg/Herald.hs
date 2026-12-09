-- | Herald schemes for skg: how each headline of a view is drawn. A
-- herald script is a Haskell program whose 'main' is 'runSchemes'
-- applied to its schemes, by name; the one named "default" draws a
-- buffer unless the user picks another (see 'docs/heralds.org',
-- "Herald schemes"). With 'runSchemesColoring' it also says what
-- color each headline's stars and title are drawn in.
--
-- A scheme is a function from a headline ('Viewnode') to its herald
-- ('Herald'), in 'Query', so that it may ask about the graph:
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > import Skg.Herald
-- >
-- > main = runSchemes
-- >   [ ("default", defaultScheme)
-- >   , ("containers", \v -> case node v of
-- >       Nothing -> pure none
-- >       Just n -> do
-- >         cs <- containers n
-- >         mine <- filterM isMine cs
-- >         pure (count mine <> "/" <> count cs <> letter "C")) ]
module Skg.Herald
  ( -- * Schemes
    Scheme
  , runSchemes
  , runSchemesColoring
  , Coloring
    -- * Headline colors ('Skg.Herald.Color')
  , Color
  , rgb
  , gradient
    -- * The view ('Skg.Herald.View')
  , Viewnode
  , vnid
  , metadata
  , parent
  , children
  , kind
  , node
  , has
  , fact
  , ancestors
  , ancestorNodes
  , root
  , siblings
  , depth
  , viewDepth
  , depthFraction
  , isFolder
  , pendingDetachment
  , FolderChange (..)
  , folderChange
    -- * The graph ('Skg.Herald.Query')
  , Node (..)
  , Query
  , containers
  , content
  , mentions
  , mentioners
  , hides
  , hiders
  , follows
  , followers
  , mirrors
  , linksTo
  , skgrepo
  , isMine
  , title
  , aliases
  , extraIds
  , flags
  , hasBody
  , anyM
  , allM
  , filterM
    -- * Heralds ('Skg.Herald.Text')
  , Herald
  , none
  , styled
  , styledAs
  , letter
  , count
  , spaced
  , restyled
    -- * The default's pieces ('Skg.Herald.Default')
  , defaultScheme
  , defaultHerald
  , relationshipHeralds
  , relationHerald
  , propertyCounts
  , homeRepo
    -- * Metadata
  , Sexp (..)
  ) where

import Control.Monad (filterM)
import Skg.Herald.Color
import Skg.Herald.Default
import Skg.Herald.Protocol
import Skg.Herald.Query
import Skg.Herald.Scheme
import Skg.Herald.Sexp (Sexp (..))
import Skg.Herald.Text
import Skg.Herald.View
