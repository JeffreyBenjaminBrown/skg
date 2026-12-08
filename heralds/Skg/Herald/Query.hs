-- | Questions about the graph, which the server answers: a herald that
-- needs to know more of a node than its headline's metadata says asks
-- them in 'Query'.
--
-- > mine <- filterM isMine =<< containers n
--
-- The server answers from the graph as it stands after the last save,
-- showing only what the view's skgrepo restriction shows. Questions
-- that do not depend on each other's answers are asked together:
-- 'filterM', 'traverse' and '<*>' ask all theirs at once, and the
-- server asks the questions of every headline it draws in one batch,
-- so a view's heralds cost a few round trips, however many headlines
-- it has. A headline that asks more than 'questionBudget' questions
-- is cut off ('Skg.Herald.Protocol').
module Skg.Herald.Query
  ( Node (..)
  , Query
    -- * The graph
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
    -- * Asking several
  , anyM
  , allM
    -- * For the protocol
  , Step (..)
  , step
  , ask
  , questionBudget
  , questionNode
  ) where

import Skg.Herald.Sexp

-- | A node of the graph, by its ID (its gnid).
newtype Node = Node { gnid :: String }
  deriving (Eq, Ord, Show)

-- | A computation that may ask the server questions about the graph.
-- 'Done' has its answer; 'Blocked' waits on questions, then goes on
-- with their answers, in the order asked.
data Query a
  = Done a
  | Blocked [Sexp] ([Sexp] -> Query a)

instance Functor Query where
  fmap f (Done a) = Done (f a)
  fmap f (Blocked qs k) = Blocked qs (fmap f . k)

-- | Independent queries ask their questions together.
instance Applicative Query where
  pure = Done
  Done f <*> x = fmap f x
  Blocked qs k <*> Done a = Blocked qs (fmap ($ a) . k)
  Blocked qs1 k1 <*> Blocked qs2 k2 =
    Blocked (qs1 ++ qs2) $ \answers ->
      let (as1, as2) = splitAt (length qs1) answers
      in k1 as1 <*> k2 as2

instance Monad Query where
  Done a >>= f = f a
  Blocked qs k >>= f = Blocked qs (\answers -> k answers >>= f)

-- | Where a query stands: done, or waiting on questions.
data Step a = Finished a | Waiting [Sexp] ([Sexp] -> Query a)

step :: Query a -> Step a
step (Done a) = Finished a
step (Blocked qs k) = Waiting qs k

-- | Ask QUESTION; read its answer with READ.
ask :: Sexp -> (Sexp -> a) -> Query a
ask question readAnswer = Blocked [question] $ \answers -> case answers of
  (answer : _) -> Done (readAnswer answer)
  [] -> Done (readAnswer (Atom "nil"))

-- | The most questions one headline's herald may ask.
questionBudget :: Int
questionBudget = 1000

-- | The node a question asks about, which the server records: a
-- herald that asked nothing of a node a save touched cannot have
-- changed.
questionNode :: Sexp -> Maybe String
questionNode (List (Atom _ : Str g : _)) = Just g
questionNode _ = Nothing

about :: String -> Node -> Sexp
about question (Node g) = List [Atom question, Str g]

nodesAnswer :: Sexp -> [Node]
nodesAnswer (List items) = [Node g | Str g <- items]
nodesAnswer _ = []

stringsAnswer :: Sexp -> [String]
stringsAnswer (List items) = [t | Str t <- items]
stringsAnswer _ = []

stringAnswer :: Sexp -> String
stringAnswer (Str t) = t
stringAnswer _ = ""

boolAnswer :: Sexp -> Bool
boolAnswer (Atom "t") = True
boolAnswer _ = False

-- | The nodes that contain N.
containers :: Node -> Query [Node]
containers = nodes "containers"

-- | N's content, in its order.
content :: Node -> Query [Node]
content = nodes "content"

-- | The nodes N's title or body links to.
mentions :: Node -> Query [Node]
mentions = nodes "mentions"

-- | The nodes whose title or body links to N.
mentioners :: Node -> Query [Node]
mentioners = nodes "mentioners"

-- | The nodes N hides from its followers.
hides :: Node -> Query [Node]
hides = nodes "hides"

-- | The nodes that hide N.
hiders :: Node -> Query [Node]
hiders = nodes "hiders"

-- | The nodes N follows.
follows :: Node -> Query [Node]
follows = nodes "follows"

-- | The nodes that follow N.
followers :: Node -> Query [Node]
followers = nodes "followers"

-- | N's mirrors: the other notes that stand for the same thing in
-- other skgrepos.
mirrors :: Node -> Query [Node]
mirrors = nodes "mirrors"

nodes :: String -> Node -> Query [Node]
nodes question n = ask (about question n) nodesAnswer

-- | Whether A's title or body links to B.
linksTo :: Node -> Node -> Query Bool
linksTo a b = elem b <$> mentions a

-- | The skgrepo N lives in.
skgrepo :: Node -> Query String
skgrepo n = ask (about "skgrepo" n) stringAnswer

-- | Whether N lives in a skgrepo the user owns.
isMine :: Node -> Query Bool
isMine n = ask (about "isMine" n) boolAnswer

title :: Node -> Query String
title n = ask (about "title" n) stringAnswer

aliases :: Node -> Query [String]
aliases n = ask (about "aliases" n) stringsAnswer

-- | N's IDs other than its gnid.
extraIds :: Node -> Query [String]
extraIds n = ask (about "extraIds" n) stringsAnswer

flags :: Node -> Query [String]
flags n = ask (about "flags" n) stringsAnswer

hasBody :: Node -> Query Bool
hasBody n = ask (about "hasBody" n) boolAnswer

-- | Whether P holds for any of XS; the questions asked together.
anyM :: (a -> Query Bool) -> [a] -> Query Bool
anyM p xs = or <$> traverse p xs

-- | Whether P holds for all of XS; the questions asked together.
allM :: (a -> Query Bool) -> [a] -> Query Bool
allM p xs = and <$> traverse p xs
