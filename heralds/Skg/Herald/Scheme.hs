-- | A herald scheme: how each headline of a view is drawn. Given a
-- headline ('Skg.Herald.View'), it may ask the server about the graph
-- ('Skg.Herald.Query'), and gives the headline's herald
-- ('Skg.Herald.Text'), or 'none', when its metadata shows as it is.
module Skg.Herald.Scheme
  ( Scheme
  ) where

import Skg.Herald.Query (Query)
import Skg.Herald.Text (Herald)
import Skg.Herald.View (Viewnode)

type Scheme = Viewnode -> Query Herald
