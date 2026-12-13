-- | What can be wrong with the user's data, in skg's language: each
-- problem a sentence about a note, judged at startup and reported.
--
-- These are not what a save may not do ('Skg.Lang.SaveMayNot'): a
-- save cannot make them. They come from files written by hand, or
-- pulled from elsewhere, and skg reports them rather than repair them.
-- Nor are they content: a view does not draw them
-- ('Skg.Lang.Content').
--
-- What this hides from whoever writes a rule: when it is judged
-- (once per note, at startup and after files change on disk). How
-- the user is told is 'Skg.Lang.Report''s: one warning per problem,
-- naming its note by a link ('Skg.Lang.Report.fromProblem'). What it
-- shows them but does not let them change: what a problem names
-- ('Problem').
module Skg.Lang.DataProblems
  ( Problem (..)
  , problems
  , illegalEdits
  ) where

import Skg.Core.Graph (Gnode, Q, Section (..), Skgrepo (..))
import qualified Skg.Core.Graph as G
import Skg.Core.Query (filterM)

-- | A problem with a note's data: what it says, and the note.
data Problem = Problem
  { problem :: String
  , aboutNote :: Gnode
  } deriving (Eq, Show)

-- | Every problem with N.
problems :: Gnode -> Q [Problem]
problems n = concat <$> traverse ($ n) [ illegalEdits ]

-- | A section of another's note in one of the user's skgrepos: one the
-- user wrote into someone else's note ('docs/telescopes.org', "Illegal
-- edits"). It is no part of the note, so no view shows it; the user is
-- told, once per section. (One in a foreign skgrepo is ignored.)
illegalEdits :: Gnode -> Q [Problem]
illegalEdits n = do
  theirs <- G.home n >>= G.isForeign
  mineToo <- if theirs then G.sections n >>= filterM (G.owned . sectionRepo) else pure []
  pure [ Problem ("An illegal edit to another's note, in " ++ skgrepoName (sectionRepo s)
                  ++ ": move what it says into a note of your own, and delete the file.") n
       | s <- mineToo ]
