-- | What skg tells the user, in skg's language: every error, warning,
-- notice and success, from any event (a save, a reload of files
-- changed on disk, a search, startup, ...), in one buffer of messages.
--
-- The rules:
--
-- * One buffer holds every message ('render'). Its top-level headlines
--   are its kinds, in the order 'Kind' lists them: errors first, then
--   warnings, then notices, then successes; a kind with no message has
--   no headline.
-- * Messages accumulate: each event's messages are prepended, so the
--   newest stand first under each kind ('accumulate'). The user clears
--   the buffer.
-- * The echo area only restates: of an event's messages, those raised
--   as worth restating that fit on one line ('restatedNow'), or, where
--   an event raised a problem, that the buffer holds it. Nothing is
--   said only there.
-- * A message names a note by a link the user can follow, never by its
--   ID and title in prose ('Piece').
-- * A problem with the user's data is one message per problem
--   ('fromProblem').
--
-- A buffer that waits for the user's answer (the follow confirmation,
-- the import preview, the warning before references to an absent note
-- are removed) is no part of this: it is a confirmation, a kind of its
-- own. Nor is the answer to a question the user asked, such as what
-- git history says of an unknown note.
--
-- Emacs keeps this buffer ('skg-report', in elisp/skg-messages.el).
--
-- What this hides from whoever raises a message: how a message reaches
-- the client, and what the buffer is called. What it shows them but
-- does not let them change: the kinds and their order, and how a note
-- is named.
module Skg.Lang.Report
  ( -- * Messages
    Kind (..)
  , kindTitle
  , Event (..)
  , eventTitle
  , Piece (..)
  , Message (..)
  , message
  , restating
    -- * The buffer
  , Buffer
  , accumulate
  , render
  , restatedNow
    -- * From the data's problems
  , fromProblem
  , startupMessages
  ) where

import Skg.Core.Graph (Gnode (..), Q)
import qualified Skg.Core.Graph as G
import Skg.Lang.DataProblems (Problem (..), problems)

--
-- Messages
--

-- | What kind of news a message is. The buffer shows the kinds in this
-- order.
data Kind = Error | Warning | Notice | Success
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The headline the buffer gathers a kind under.
kindTitle :: Kind -> String
kindTitle k = case k of
  Error -> "Errors"
  Warning -> "Warnings"
  Notice -> "Notices"
  Success -> "Successes"

-- | What raised a message.
data Event
  = Startup | Reload | Save | View | DiffView | Search | Import | Export
  | Rerender | Follow | Commit | Cleanup
  deriving (Eq, Show)

-- | How a message's headline names its event.
eventTitle :: Event -> String
eventTitle e = case e of
  DiffView -> "Diff view"
  _ -> show e

-- | A piece of what a message says: words, or a note, named by a link.
data Piece = Words String | Note Gnode
  deriving (Eq, Show)

-- | One message.
data Message = Message
  { kind     :: Kind
  , event    :: Event
  , says     :: [Piece]
  , restated :: Bool   -- ^ worth restating in the echo area
  } deriving (Eq, Show)

-- | A message of this kind, raised by this event, saying this; not
-- restated.
message :: Kind -> Event -> [Piece] -> Message
message k e ps = Message k e ps False

-- | M, restated in the echo area when it fits on one line.
restating :: Message -> Message
restating m = m { restated = True }

--
-- The buffer
--

-- | Every message the user has been shown since the buffer was last
-- cleared, newest first.
type Buffer = [Message]

-- | The buffer after an event raised NEW, which stand before what it
-- held, in the order the event raised them.
accumulate :: [Message] -> Buffer -> Buffer
accumulate new old = new ++ old

-- | The buffer as org text: a headline per kind with any message, in
-- kind order; under it, each message of that kind, newest first, as a
-- headline naming its event, each note a link.
render :: Buffer -> Q [String]
render b = concat <$> traverse section [minBound .. maxBound]
  where
    section k = case filter ((== k) . kind) b of
      [] -> pure []
      ms -> (("* " ++ kindTitle k) :) <$> traverse line ms
    line m = (\t -> "** " ++ eventTitle (event m) ++ ": " ++ t) <$> spell link (says m)
    link n t = "[[id:" ++ G.gnid n ++ "][" ++ t ++ "]]"

-- | What the echo area restates of an event's messages NEW: each raised
-- as worth restating that fits on one line, a note by its title.
restatedNow :: [Message] -> Q [String]
restatedNow new = filter oneLine <$> traverse (spell (\_ t -> t) . says) (filter restated new)
  where oneLine t = '\n' `notElem` t

-- | The pieces as text, each note spelled by LINK from its title.
spell :: (Gnode -> String -> String) -> [Piece] -> Q String
spell link ps = concat <$> traverse piece ps
  where
    piece (Words w) = pure w
    piece (Note n) = link n <$> G.title n

--
-- From the data's problems
--

-- | A problem with the user's data, as a startup warning about its
-- note.
fromProblem :: Problem -> Message
fromProblem p = message Warning Startup [Note (aboutNote p), Words (": " ++ problem p)]

-- | The startup warnings about NOTES: one per problem.
startupMessages :: [Gnode] -> Q [Message]
startupMessages notes = map fromProblem . concat <$> traverse problems notes
