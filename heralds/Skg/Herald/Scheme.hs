-- | A herald scheme: how a headline is drawn. A scheme is a function
-- from the tables ('Skg.Herald.Tables') and a headline to its herald,
-- or to none, when the headline's metadata shows as it is.
module Skg.Herald.Scheme
  ( Scheme
  , Headline (..)
  , Context (..)
  , FolderChange (..)
  , noContext
  ) where

import Skg.Herald.Sexp (Sexp)
import Skg.Herald.Styled (Styled)
import Skg.Herald.Tables (Tables)

type Scheme = Tables -> Headline -> Maybe Styled

-- | A headline: its '(skg ...)' metadata, and what the client knows of
-- it from the headlines around it, which its metadata cannot say.
data Headline = Headline
  { headlineMetadata :: Sexp
  , headlineContext :: Context
  }

data Context = Context
  { -- | The headline is 'noClaim', warranted, and under an editable
    -- parent: the next save detaches it.
    contextPendingDetachment :: Bool
    -- | The headline is a folder some member of which carries a change
    -- of its relationship: every such change processed, or not.
  , contextFolderChange :: Maybe FolderChange
  }

data FolderChange = Processed | Unprocessed
  deriving (Eq, Show)

noContext :: Context
noContext = Context False Nothing
