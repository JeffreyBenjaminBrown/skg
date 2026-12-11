{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE GADTs #-}
-- | What a command asks the user before it runs: first this, then
-- that, in the minibuffer. A later question may depend on an earlier
-- answer, so 'Ask' is a monad, written with @do@:
--
-- > interactiveSearch = do
-- >   terms   <- askText "Search for: "
-- >   options <- askLetters "Type a character for each search option: " searchOptions
-- >   ...
--
-- A command may also depend on what is so, without asking: 'isItSo'
-- (whether a skgrepo restriction is in force, say) lets it ask a
-- question only when it matters.
--
-- What this hides from whoever writes a command: how each question
-- is shown, and edited (the client's: Emacs's minibuffer, Neovim's
-- prompt); that C-g abandons the command at any question; and that an
-- answer which is not of the kind asked for (a number, say) is asked
-- for again, saying what kind it must be.
--
-- What it shows them but does not let them change: the kinds of
-- question there are ('Question'), and the facts a command can know
-- without asking ('Fact').
module Skg.Lang.Ask
  ( Ask (..)
  , Question (..)
  , Fact (..)
  , askText
  , askNumber
  , askLetters
  , askOneOf
  , askYesNo
  , isItSo
  ) where

-- | What a command can know without asking.
data Fact
  = UnderASkgrepoRestriction
    -- ^ Some of the user's skgrepos are hidden from view for now.
  | OverPrivateTextIndexed
    -- ^ The search index holds a telescope whose title or body is
    -- more private than its note's home ('docs/telescopes.org').
  deriving (Eq, Show)

-- | The kinds of question.
data Question a where
  -- | Any text, after a prompt.
  Text :: String -> Question String
  -- | A whole number, 0 or more.
  Number :: String -> Question Integer
  -- | Any of these letters, each an option, in any order: the letters
  -- typed. A letter not offered is ignored.
  Letters :: String -> [(Char, String)] -> Question [Char]
  -- | One of these, by its name, with completion.
  OneOf :: String -> [(String, b)] -> Question b
  YesNo :: String -> Question Bool
  -- | Not a question: what is so, which the command learns unasked.
  Known :: Fact -> Question Bool

-- | A command's questions, and what it makes of the answers.
data Ask a where
  Done   :: a -> Ask a
  Asking :: Question b -> (b -> Ask a) -> Ask a

instance Functor Ask where
  fmap :: (a -> b) -> Ask a -> Ask b
  fmap f (Done a) = Done (f a)
  fmap f (Asking q k) = Asking q (fmap f . k)

instance Applicative Ask where
  pure :: a -> Ask a
  pure = Done
  (<*>) :: Ask (a -> b) -> Ask a -> Ask b
  af <*> ax = af >>= \f -> fmap f ax

instance Monad Ask where
  (>>=) :: Ask a -> (a -> Ask b) -> Ask b
  Done a >>= f = f a
  Asking q k >>= f = Asking q (\b -> k b >>= f)

ask :: Question a -> Ask a
ask q = Asking q Done

askText :: String -> Ask String
askText = ask . Text

askNumber :: String -> Ask Integer
askNumber = ask . Number

askLetters :: String -> [(Char, String)] -> Ask [Char]
askLetters prompt options = ask (Letters prompt options)

askOneOf :: String -> [(String, b)] -> Ask b
askOneOf prompt choices = ask (OneOf prompt choices)

askYesNo :: String -> Ask Bool
askYesNo = ask . YesNo

isItSo :: Fact -> Ask Bool
isItSo = ask . Known
