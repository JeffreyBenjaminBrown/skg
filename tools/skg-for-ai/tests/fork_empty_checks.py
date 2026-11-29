"""The checks of 'test_skg_for_ai.py' on the ninth scratch server, over
mail ('MAIL_FIXTURE_FILES'): 'fork-empty'."""

import os
import re

from harness import (
  CaseFailure, require_equal, run_tool, skg_files, skg_lines, skg_list )

# ============================================================
# The mail: fred's mailboxes 'box' (holding 'letter' and 'aside') and
# 'box2' (holding 'aside'), which the reader's 'boxfork' and
# 'boxfork2', in the owned 'mine', fork; 'loner' is in no mailbox.
# The reader also owns 'private'.
# ============================================================

MAIL_FIXTURE_FILES = {
  "skgconfig.toml" :
    'tantivy_folder = ".index.tantivy"\nport = 0\ntiming_log = false\n'
    'beep_when_server_becomes_available = false\n\n'
    '[[repos]]\nname = "fred"\npath = "fred/public"\nforeign = true\n\n'
    '[[repos]]\nname = "mine"\npath = "me/mine"\n\n'
    '[[repos]]\nname = "private"\npath = "me/private"\n',
  "fred/public/box.skg" :
    "pid: box\ntitle: the box\ncontains:\n- letter\n- aside\n",
  "fred/public/box2.skg" : "pid: box2\ntitle: the other box\ncontains:\n- aside\n",
  "fred/public/letter.skg" : "pid: letter\ntitle: a letter\n",
  "fred/public/aside.skg" : "pid: aside\ntitle: an aside\n",
  "fred/public/loner.skg" : "pid: loner\ntitle: a loner\n",
  "me/mine/boxfork.skg" : "pid: boxfork\ntitle: my box\nforks:\n- box\n",
  "me/mine/boxfork2.skg" : "pid: boxfork2\ntitle: my other box\nforks:\n- box2\n",
  "me/private/secret.skg" : "pid: secret\ntitle: a secret\n" }

def write_mail_fixture (data_root):
  for relative_path, text in MAIL_FIXTURE_FILES . items ():
    path = os . path . join (data_root, relative_path)
    os . makedirs ( os . path . dirname (path), exist_ok = True )
    with open (path, "w", encoding = "utf-8") as fixture_file:
      fixture_file . write (text)

def require_lines_in (completed, lines, returncode = 0, stderr_text = ""):
  """COMPLETED exited RETURNCODE, printing each of LINES, and STDERR_TEXT
  on standard error."""
  printed = completed . stdout . split ("\n")
  if ( completed . returncode != returncode
       or stderr_text not in completed . stderr
       or any ( line not in printed for line in lines ) ):
    raise CaseFailure (
      f"exit {completed . returncode}, printed:\n{completed . stdout}stderr: "
      f"{completed . stderr}\nexpected exit {returncode}, the lines {lines!r} "
      f"and on stderr {stderr_text!r}" )

def failures_of_fork_empty (scratch, data_root):
  """'fork-empty ID --into REPO' without '--yes' prints what it would
  do and writes nothing; without '--into' it names the choices and the
  suggestion; with both it makes a note in REPO that forks ID with its
  title, containing and hiding nothing, and writes its view, which
  shows ID's content under ID in the forks folder. The reader's
  'boxfork' already forks 'box': that is said, and allowed."""
  context = { "scratch" : scratch, "data_root" : data_root,
              "main_repo" : os . path . join (data_root, "me", "mine") }
  try:
    check_fork_empty (context)
  except CaseFailure as failure:
    return [ "check_fork_empty: " + str (failure) ]
  return []

def check_fork_empty (context):
  lines = [
    "Makes an empty fork of 'the box' (box, of 'fred') in 'mine': a new "
    "note with its title and body, which contains nothing and hides "
    "nothing, so its content stands under it in the new note's forks folder.",
    "Records, as a fork does, that it came from 'fred' (its attribution).",
    "You already fork it, in 'my box' (boxfork); this is another fork of it." ]
  files_before = skg_files (context)
  require_lines_in ( run_tool ([ "fork-empty", "box", "--into", "mine" ]),
    [ "Not written. The empty fork would do this; run again with '--yes':" ]
    + lines )
  require_equal ( "the owned files after the preview",
                  skg_files (context), files_before )
  require_lines_in (
    run_tool ([ "fork-empty", "box", "--yes" ]), [], 1,
    "Run again with '--into' one of: mine, private (the fork operation "
    "would suggest mine)." )
  folder = os . path . join ( context [ "scratch" ], "fork-empty" )
  completed = run_tool ([ "fork-empty", "box", "--into", "mine", "--yes",
                          "--out-dir", folder, "--no-summary" ])
  require_lines_in (completed, lines)
  made = re . search ( r"^Server: made the empty fork (\S+)\.$",
                       completed . stdout, re . MULTILINE )
  if made is None:
    raise CaseFailure ( f"it printed {completed . stdout!r}" )
  fork_id = made . group (1)
  compact_path = os . path . join ( folder, "view_" + fork_id + ".compact.org" )
  require_lines_in ( completed, [ compact_path ] )
  require_equal ( "the fork's forks", skg_list (context, fork_id, "forks"),
                  [ "box" ] )
  require_equal ( "the fork's content and hides",
                  ( skg_list (context, fork_id, "contains"),
                    skg_list (context, fork_id, "hides") ), ( [], [] ) )
  if ( "title: the box" not in skg_lines (context, fork_id)
       or "attribution:" not in skg_lines (context, fork_id) ):
    raise CaseFailure ( "the fork's file is:\n" +
                        "\n" . join ( skg_lines (context, fork_id) ))
  with open (compact_path, encoding = "utf-8") as compact_file:
    compact = compact_file . read () . split ("\n")
  stars = lambda line : len (line) - len ( line . lstrip ("*") )
  box_at = next ( ( index for index, line in enumerate (compact)
                    if line . startswith ("*** the box") ), None )
  if box_at is None:
    raise CaseFailure ( "the view lacks the box in the forks folder:\n" +
                        "\n" . join (compact) )
  under_box = []
  for line in compact [ box_at + 1 : ]:
    if line . startswith ("*") and stars (line) <= 3:
      break
    if line . startswith ("**** "):
      under_box . append ( line [ len ("**** ") : ] . split (" ⟨") [0] )
  require_equal ( "what stands under the box", under_box,
                  [ "a letter", "an aside" ] )
