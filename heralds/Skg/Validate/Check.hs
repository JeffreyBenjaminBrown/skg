-- | DRAFT. The monad rules are written in: it reads the save, asks the
-- graph, and collects refusals. A rule is a 'Check ()'.
--
-- > multipleDefiningViewnodes = perNode isEditable $ \n vs ->
-- >   refuseAllIf (length vs > 1) vs ("Node " ++ gnid n ++ " has more than one editable occurrence.")
--
-- Its applicative combinators ('forEach', 'everywhere', ...) ask the
-- questions of every element together, as a herald's 'traverse' does,
-- so a rule over a whole buffer costs a few round trips.
module Skg.Validate.Check
  ( -- * Rules
    Check
  , Rule
  , Problem (..)
  , runCheck
    -- * Reading the save and the graph
  , fromSave
  , graph
    -- * Refusing
  , refuse
  , refuseIf
  , refuseAll
  , refuseAllIf
    -- * Traversing
  , forEach
  , everywhere
  , everywhereIn
  , everywhereWith
  , onlyWhere
  , perNode
  ) where

import Data.Foldable (traverse_)
import Data.List (nub)
import Data.Maybe (isJust, mapMaybe)
import Skg.Herald.Query (Node (..), Query)
import Skg.Herald.View (Viewnode, children, node)
import Skg.Validate.Vocabulary (Save, saved)

-- | What a rule finds: the headlines to name, and what to say.
data Problem = Problem
  { problemAt :: [Viewnode]
  , problemSays :: String
  }

-- | Reads the save, asks the graph, and collects 'Problem's.
newtype Check a = Check (Save -> Query ([Problem], a))

type Rule = Check ()

runCheck :: Check a -> Save -> Query [Problem]
runCheck (Check c) s = fst <$> c s

instance Functor Check where
  fmap f (Check c) = Check (fmap (fmap f) . c)

instance Applicative Check where
  pure a = Check (const (pure ([], a)))
  Check f <*> Check a = Check $ \s ->
    (\(p, g) (q, x) -> (p ++ q, g x)) <$> f s <*> a s

instance Monad Check where
  Check a >>= k = Check $ \s -> do
    (p, x) <- a s
    let Check b = k x
    (q, y) <- b s
    pure (p ++ q, y)

instance Semigroup a => Semigroup (Check a) where
  a <> b = (<>) <$> a <*> b

instance Monoid a => Monoid (Check a) where
  mempty = pure mempty

-- | Something the save holds: 'fromSave writes'.
fromSave :: (Save -> a) -> Check a
fromSave f = Check (\s -> pure ([], f s))

-- | Ask the graph.
graph :: Query a -> Check a
graph q = Check (const ((,) [] <$> q))

refuse :: Viewnode -> String -> Check ()
refuse v = refuseAll [v]

refuseAll :: [Viewnode] -> String -> Check ()
refuseAll vs why = Check (const (pure ([Problem vs why], ())))

-- | Refuse when the condition holds.
refuseIf :: Bool -> Viewnode -> String -> Check ()
refuseIf c v why = if c then refuse v why else pure ()

refuseAllIf :: Bool -> [Viewnode] -> String -> Check ()
refuseAllIf c vs why = if c then refuseAll vs why else pure ()

-- | Check each, asking all their questions together.
forEach :: [a] -> (a -> Check ()) -> Check ()
forEach xs f = traverse_ f xs

-- | Check every headline of the saved buffer that satisfies P, in
-- buffer order, parents before children.
everywhere :: (Viewnode -> Bool) -> (Viewnode -> Check ()) -> Check ()
everywhere = everywhereIn saved

-- | As 'everywhere', of another forest of the save ('baseline').
everywhereIn :: (Save -> [Viewnode]) -> (Viewnode -> Bool) -> (Viewnode -> Check ()) -> Check ()
everywhereIn forest p f = do
  roots <- fromSave forest
  forEach (filter p (preorder roots)) f
  where preorder = concatMap (\v -> v : preorder (children v))

-- | Check every headline of the saved buffer F finds something in,
-- with what it finds: 'everywhereWith node (\\v n -> ...)'.
everywhereWith :: (Viewnode -> Maybe a) -> (Viewnode -> a -> Check ()) -> Check ()
everywhereWith f k = everywhere (isJust . f) (\v -> maybe (pure ()) (k v) (f v))

-- | What F finds, only where P holds: 'everywhereWith (node `onlyWhere` isEditable)'.
onlyWhere :: (Viewnode -> Maybe a) -> (Viewnode -> Bool) -> Viewnode -> Maybe a
onlyWhere f p v = if p v then f v else Nothing

-- | Check each node the saved buffer's headlines satisfying P show,
-- with those headlines, in buffer order.
perNode :: (Viewnode -> Bool) -> (Node -> [Viewnode] -> Check ()) -> Check ()
perNode p f = do
  roots <- fromSave saved
  let hs = filter p (preorder roots)
  forEach (nub (mapMaybe node hs)) (\n -> f n [ v | v <- hs, node v == Just n ])
  where preorder = concatMap (\v -> v : preorder (children v))
