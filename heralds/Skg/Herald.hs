-- | Herald schemes for skg: how each headline of a view is drawn. A
-- herald script is a Haskell program whose 'main' is 'runSchemes'
-- applied to its schemes, by name; the one named "default" draws a
-- buffer unless the user picks another (see 'docs/heralds.org',
-- "Herald schemes").
--
-- > import Skg.Herald
-- > main = runSchemes [ ("default", defaultScheme)
-- >                   , ("relationships only", \t h -> relationshipHeralds t (headlineMetadata h)) ]
module Skg.Herald
  ( module Skg.Herald.Default
  , module Skg.Herald.Lens
  , module Skg.Herald.Protocol
  , module Skg.Herald.Relationships
  , module Skg.Herald.Rule
  , module Skg.Herald.Scheme
  , module Skg.Herald.Sexp
  , module Skg.Herald.Styled
  , module Skg.Herald.Tables
  ) where

import Skg.Herald.Default
import Skg.Herald.Lens
import Skg.Herald.Protocol
import Skg.Herald.Relationships
import Skg.Herald.Rule
import Skg.Herald.Scheme
import Skg.Herald.Sexp
import Skg.Herald.Styled
import Skg.Herald.Tables
