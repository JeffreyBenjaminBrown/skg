"""The checks of 'test_skg_for_ai.py' that need no server: the
perspective's names, the followed-and-followers folder's claims, chains, what heralds
mean, the save envelope, a commit's result text, the preview, no
default port, 'python3 -I', link annotations, the title matching of
retyped headlines, the report of a save's changes, the shared
herald rendering cases, the process a command's views belong to, and
what a daemon remembers of files it found clean."""

import json
import os
import shutil
import socket
import subprocess
import sys
import tempfile
import time

import sexp
import server_connection
import full_view
import compact_view
import heralds
import views
import edited_compact_view
import outline_words
import save
import save_dialogue
import retyped_headlines
import view_commands
import diff_and_commit
import headline_commands
import skg_for_ai
import processes
import daemon
import since_digest

from harness import (
  SHARED_HERALD_CASES, SHARED_HERALD_RULES, SHARED_SKGREPO_LABELS,
  TOOL_FOLDER, read_file, run_tool )

# ============================================================
# The perspective's names
# ============================================================

def failures_of_perspective_names ():
  """A sidecar's perspective is read by the server's names: 'skgrepo
  NAME' as it is; none, 'root homes', and the older forms ('user',
  'owner of NAME', 'root authors'), as the root homes. The command
  line's words are joined, and none means 'next'."""
  failures = []
  for recorded, read in [ ( "skgrepo main", "skgrepo main" ),
                          ( "root homes", "root homes" ),
                          ( "user", "root homes" ),
                          ( "owner of tracy", "root homes" ),
                          ( "root authors", "root homes" ),
                          ( None, "root homes" ) ]:
    sidecar = {} if recorded is None else { "perspective" : recorded }
    if views . perspective_of_sidecar (sidecar) != read:
      failures . append ( f"a sidecar recording {recorded!r} is read as "
                          f"{views . perspective_of_sidecar (sidecar)!r}, not {read!r}" )
  for words, name in [ ( [], "next" ), ( [ "next" ], "next" ),
                       ( [ "root", "homes" ], "root homes" ),
                       ( [ "skgrepo main" ], "skgrepo main" ),
                       ( [ "skgrepo", "main" ], "skgrepo main" ) ]:
    if view_commands . perspective_of_argument (words) != name:
      failures . append ( f"the words {words!r} name "
                          f"{view_commands . perspective_of_argument (words)!r}, not {name!r}" )
  return failures

# ============================================================
# The followed-and-followers folder's claims
# ============================================================

def failures_of_follows_folder_claims ():
  """In a followed-and-followers folder a member claims exactly when the folder's
  viewparent follows it. One claiming nothing is a pending detachment
  only when the viewparent still follows it (a detached followee or
  mutual, whose '(rels (follows (in ...)))' names ancestor generation
  2), not a follower the viewparent does not follow; and 'relRepo:NAME' is
  refused on it, since such a follower records its follower in its own
  file, while a claiming member takes it."""
  full = ( "* (skg (vnid 0a) node (gnid n) (skgRepos (nodeRepo main))) n\n"
           "** (skg (vnid 0b) followsFolder)\n"
           "*** (skg (vnid 0c) node (gnid f) (skgRepos (nodeRepo main)) noClaim writeProtected "
           "(view (rels (follows (out 1 (ancestors 2)))) (birth (follows out 2)))) f\n"
           "*** (skg (vnid 0d) node (gnid e) (skgRepos (nodeRepo main)) noClaim writeProtected "
           "(view (rels (follows (in 1 (ancestors 2)))) (birth (follows in 2)))) e\n"
           "*** (skg (vnid 0e) node (gnid m) (skgRepos (nodeRepo main)) noClaim writeProtected "
           "(view (rels (follows (in 1 (ancestors 2)) (out 1 (ancestors 2)))) "
           "(birth (follows in 2) (follows out 2)))) m\n"
           "*** (skg (vnid 0g) node (gnid k) (skgRepos (nodeRepo main)) writeProtected "
           "(view (rels (follows (in 1 (ancestors 2)))) (birth (follows in 2)))) k\n" )
  compact = ( "* n ⟨0a⟩\n** ⟨0b⟩\n*** f ⟨0c relRepo:main⟩\n"
              "*** e ⟨0d⟩\n*** m ⟨0e⟩\n*** k ⟨0g relRepo:main⟩\n" )
  headline_of_handle = views . headlines_by_viewnode_id (
    full_view . parse_full_view (full) )
  edited = edited_compact_view . parse_edited_compact_view (compact)
  def metadata (handle):
    return headline_of_handle [handle] . metadata
  failures = []
  for handle, pending in [ ( "0c", False ), ( "0d", True ), ( "0e", True ) ]:
    if heralds . is_pending_detachment (
        metadata (handle), metadata ("0b"), metadata ("0a") ) != pending:
      failures . append ( f"the followed-and-followers folder's member {handle} should "
                          f"{'' if pending else 'not '}be a pending detachment" )
  refusal = outline_words . relRepo_problems (
    edited, 2, headline_of_handle, { "main" : True } )
  if not ( len (refusal) == 1 and "claims nothing" in refusal [0] ):
    failures . append ( f"'relRepo:main' on a follower claiming nothing gave {refusal!r}" )
  allowed = outline_words . relRepo_problems (
    edited, 5, headline_of_handle, { "main" : True } )
  if allowed:
    failures . append ( f"'relRepo:main' on a claiming followee gave {allowed!r}" )
  # The folder's label asks for nothing: of its handle's words, only
  # those typed after it do.
  for text, asked in [
      ( "** ⟨0b Its mirrors are these.⟩", ( [], [], [], False ) ),
      ( "** ⟨0b Its mirrors are these. relRepo:main subtree⟩",
        ( [], [], [ "relRepo:main" ], True ) ) ]:
    folder = edited_compact_view . parse_edited_compact_view (text) [0]
    found = ( folder . repo_words (), folder . view_request_words (),
              folder . edit_request_words (), folder . asks_subtree () )
    if found != asked:
      failures . append ( f"the handle of {text!r} asks {found!r}, not {asked!r}" )
  return failures

# ============================================================
# The recursive words' reach through followed-and-followers folders
# ============================================================

# Jeff's example, as 'test-skg-recursive-reach.el' has it: his x; its
# followed-and-followers folder; your x', which follows x and contains your y; y's followed-and-followers
# folder; his y', which follows y. x' copied x's child a, a
# write-protected repeat under it.
RECURSIVE_REACH_VIEW = """* (skg (vnid 0a) node (gnid x) (skgRepos (nodeRepo mine))) x
** (skg (vnid 0b) node (gnid a) (skgRepos (nodeRepo mine))) a
** (skg (vnid 0c) followsFolder)
*** (skg (vnid 0d) node (gnid x2) (skgRepos (nodeRepo yours)) noClaim) x'
**** (skg (vnid 0e) node (gnid a) (skgRepos (nodeRepo mine)) writeProtected) a
**** (skg (vnid 0f) node (gnid y) (skgRepos (nodeRepo yours))) y
***** (skg (vnid 0g) followsFolder)
****** (skg (vnid 0h) node (gnid y2) (skgRepos (nodeRepo mine)) noClaim) y'
* (skg (vnid 0i) node (gnid other) (skgRepos (nodeRepo mine))) other
"""
RECURSIVE_REACH_COMPACT = ( "* x ⟨0a WORD subtree⟩\n** a ⟨0b⟩\n** ⟨0c⟩\n*** x' ⟨0d⟩\n"
                            "**** a ⟨0e⟩\n**** y ⟨0f⟩\n***** ⟨0g⟩\n****** y' ⟨0h⟩\n"
                            "* other ⟨0i⟩\n" )

def failures_of_recursive_reach ():
  """'delete subtree' and 'repo:NAME subtree' from x reach y', past
  x' and y, which they leave untouched; the delete skips the
  write-protected repeat of a; each notes that y' is reached through
  a followed-and-followers folder. A processed 'subtree' walks the followed-and-followers folder under
  a new node handed to the server."""
  ownership = { "mine" : True, "private" : True, "yours" : False }
  headline_of_handle = views . headlines_by_viewnode_id (
    full_view . parse_full_view (RECURSIVE_REACH_VIEW) )
  failures = []
  for word, expected, note in [
      ( "delete", [ 1, 7 ],
        "'delete subtree' on ⟨0a⟩ deletes 3 notes; of them, 1 reached through "
        "a followed-and-followers folder (a mirror, or what stands under one); 2 foreign notes "
        "passed through untouched." ),
      ( "repo:private", [ 1, 7 ],
        "'repo:private subtree' on ⟨0a⟩ moves 3 notes; of them, 1 reached "
        "through a followed-and-followers folder (a mirror, or what stands under one)." ) ]:
    edited = edited_compact_view . parse_edited_compact_view (
      RECURSIVE_REACH_COMPACT . replace ("WORD", word) )
    check = outline_words . OutlineWordCheck ()
    outline_words . expand_subtree_words (edited, headline_of_handle, ownership, check)
    given = [ index for index, headline in enumerate (edited)
              if word in headline . subtree_words ]
    if given != expected:
      failures . append ( f"'{word} subtree' reached {given!r}, not {expected!r}" )
    if note not in check . note_lines:
      failures . append ( f"'{word} subtree' noted {check . note_lines!r}, not {note!r}" )
  handed_view = """* (skg (vnid 0a) node (gnid x) (skgRepos (nodeRepo mine)) (diff (properties changed) (leaves 1 node))) x
** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) n
*** (skg (vnid 0c) node (gnid n2) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) n2
*** (skg (vnid 0d) followsFolder)
**** (skg (vnid 0e) node (gnid m) (skgRepos (nodeRepo mine)) noClaim (diff (node added) (rel added) (leaves 2 node rel))) m
***** (skg (vnid 0f) node (gnid m2) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) m2
****** (skg (vnid 0g) node (gnid m3) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) m3
"""
  handed_headlines = views . headlines_by_viewnode_id (
    full_view . parse_full_view (handed_view) )
  edited = edited_compact_view . parse_edited_compact_view (
    "* x ⟨0a⟩\n** n ⟨0b⟩\n*** n2 ⟨0c⟩\n*** ⟨0d⟩\n**** m ⟨0e⟩\n"
    "***** m2 ⟨0f⟩\n****** m3 ⟨0g⟩\n" )
  requests = outline_words . processed_requests_of_gesture (
    edited, 0, [ "node", "rel" ], "newContent", handed_headlines )
  expected_requests = [ ( 0, [ "node" ] ), ( 1, [ "node", "rel", "newContent" ] ),
                        ( 4, [ "node", "rel" ] ), ( 5, [ "node", "rel", "newContent" ] ) ]
  if requests != expected_requests:
    failures . append ( f"a processed 'subtree' under a new node gave {requests!r}, "
                        f"not {expected_requests!r}" )
  return failures

# ============================================================
# Chains ('chain VIEW HANDLE')
# ============================================================

# Jeff's example: a contains b, whose followed-and-followers folder holds c, which b
# follows; a mentioner folder's member, born of its link though it also
# contains the note; a mirror joined to its folder's note by no edge;
# n2, shown in place of n, which b contains and n2 follows, with k under
# it and n in its followed-and-followers folder; and s, shown in place of t, which no
# one follower joins it to.
CHAIN_VIEW = """* (skg (vnid 0a) node (gnid a)) a
** (skg (vnid 0b) node (gnid b) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) b
*** (skg (vnid 0c) followsFolder)
**** (skg (vnid 0d) node (gnid c) (view (rels (follows (in 1 (ancestors 2)))) (birth (follows in 2)))) c
**** (skg (vnid 0e) node (gnid m) (view (rels (follows (in 1))))) m
*** (skg (vnid 0f) mentionerFolder)
**** (skg (vnid 0g) node (gnid r) (view (rels (contains (out 1 (ancestors 2))) (linksTo (out 1 (ancestors 2)))) (birth (linksTo out 2)))) r
***** (skg (vnid 0h) node (gnid h) (view (rels (hides (out 1 (ancestors 1)))))) h
*** (skg (vnid 0m) node (gnid n2) (inPlaceOf n) (view (rels (follows (out 1))) (birth (follows out)))) n's follower
**** (skg (vnid 0n) node (gnid k) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) k
**** (skg (vnid 0p) followsFolder)
***** (skg (vnid 0q) node (gnid n) (view (rels (follows (in 1 (ancestors 2)))) (birth (follows in 2)))) n
*** (skg (vnid 0o) node (gnid s) (inPlaceOf t) (view (rels (follows (out 1))))) s
"""

def failures_of_chains ():
  """A chain joins each note to the one above it by the edge its
  metadata records, folders skipped, shows a follower followed by content
  by one side, and refuses a step no edge joins and a chain reaching a
  note twice; 'chain' prints it."""
  headlines = [ line for line in full_view . parse_full_view (CHAIN_VIEW)
                if line . is_headline ]
  def chain_of (handle):
    index = next ( i for i, line in enumerate (headlines)
                   if full_view . headline_viewnode_id (line . metadata) == handle )
    try:
      return headline_commands . chain_text (headlines, index)
    except server_connection . SkgToolError as error:
      return "refused: " + str (error)
  failures = []
  for handle, expected in [
      ( "0a", "[[id:a][a]]" ),
      ( "0d", "[[id:a][a]] / [[id:b][b]] ~ [[id:c][c]]" ),
      ( "0g", "[[id:a][a]] / [[id:b][b]] <- [[id:r][r]]" ),
      ( "0h", "[[id:a][a]] / [[id:b][b]] <- [[id:r][r]] is hidden by [[id:h][h]]" ),
      ( "0e", "refused: No edge of the graph joins 'm' to 'b', the note above "
              "it in this view, so no chain runs through them." ),
      ( "0n", "[[id:a][a]] / [[id:b][b]] / [[id:n][n's follower]] ~/ [[id:k][k]]" ),
      ( "0m", "[[id:a][a]] / [[id:b][b]] / [[id:n][n's follower]] ~ "
              "[[id:n2][n's follower]]" ),
      ( "0q", "refused: No chain runs through this headline: it is not a "
              "line: it reaches n (\"n\") twice." ),
      ( "0o", "refused: No edge of the graph joins 's' to 'b', the note above "
              "it in this view, so no chain runs through them." ) ]:
    if chain_of (handle) != expected:
      failures . append ( f"the chain of {handle} is {chain_of (handle)!r}, not {expected!r}" )
  folder = tempfile . mkdtemp ( prefix = "skg-for-ai-chain-" )
  for name, text in [ ( "v.full.org", CHAIN_VIEW ), ( "v.compact.org", "" ),
                      ( "v.view.json", json . dumps ({ "full_view" : "v.full.org",
                                                       "compact_view" : "v.compact.org" }) ) ]:
    with open ( os . path . join (folder, name), "w", encoding = "utf-8" ) as file:
      file . write (text)
  printed = run_tool ([ "chain", os . path . join (folder, "v.full.org"), "0d" ])
  if printed . stdout . strip () != "[[id:a][a]] / [[id:b][b]] ~ [[id:c][c]]":
    failures . append ( f"'chain' printed {printed . stdout!r} {printed . stderr!r}" )
  shutil . rmtree (folder, ignore_errors = True)
  return failures + failures_of_chain_display ()

def failures_of_chain_display ():
  """Which follows a chain's display shortens, as the clients'
  'skg--linkstack-chain-display' does ('test-skg-linkstack-chain-display-rules'
  in 'tests/elisp/test-skg-push-ancestry.el')."""
  failures = []
  for chain, expected in [
      ( [ ( "n", "N", None ), ( "m", "M", "/" ), ( "m2", "M two", "~" ), ( "o", "O", "/" ) ],
        "[[id:n][N]] / [[id:m][M]] ~/ [[id:o][O]]" ),
      ( [ ( "m", "M", None ), ( "m2", "M", "~" ), ( "m3", "M", "~" ), ( "o", "O", "/" ) ],
        "[[id:m][M]] ~~/ [[id:o][O]]" ),
      ( [ ( "n", "N", None ), ( "m", "M", "/" ), ( "m2", "M", "~" ) ],
        "[[id:n][N]] / [[id:m][M]] ~ [[id:m2][M]]" ),
      ( [ ( "m", "M", None ), ( "m2", "M", "~" ), ( "m3", "M", "~" ) ],
        "[[id:m][M]] ~ [[id:m2][M]] ~ [[id:m3][M]]" ),
      ( [ ( "m", "M", None ), ( "m2", "M", "~" ), ( "o", "O", "\\" ) ],
        "[[id:m][M]] ~ [[id:m2][M]] \\ [[id:o][O]]" ),
      ( [ ( "a", "A", None ), ( "b", "B", "/" ), ( "b2", "B", "~" ),
          ( "c", "C", "/" ), ( "c2", "C", "~" ), ( "d", "D", "/" ) ],
        "[[id:a][A]] / [[id:b][B]] ~/ [[id:c][C]] ~/ [[id:d][D]]" ) ]:
    shown = headline_commands . chain_display_text (chain)
    if shown != expected:
      failures . append ( f"the chain {chain!r} shows as {shown!r}, not {expected!r}" )
  return failures

def failures_of_linkstack_files ():
  """The linkstack's file holds a headline of ordinary metadata per
  entry, and reads back as it was written; a file in the old form (the
  ID in the body), a headline below another, text below one, or a
  headline naming no note is refused, naming its line. A link whose
  label holds a newline, which would write a file the next read refuses,
  is not pushed."""
  failures = []
  folder = tempfile . mkdtemp ( prefix = "skg-for-ai-linkstack-" )
  path = os . path . join (folder, headline_commands . LINKSTACK_FILE_NAME)
  try:
    stack = [ ( "id-2", "second" ), ( "id-1", "first" ) ]
    headline_commands . write_linkstack (path, stack)
    written = read_file (path)
    if written != ( "* (skg node (gnid id-2) writeProtected) second\n"
                    "* (skg node (gnid id-1) writeProtected) first\n" ):
      failures . append ( f"the linkstack file reads {written!r}" )
    if headline_commands . read_linkstack (path) != stack:
      failures . append ( f"the linkstack file reads back as "
                          f"{headline_commands . read_linkstack (path)!r}" )
    for text, line_number in [
        ( "* the label\nthe-id\n", 1 ),
        ( "* (skg node (gnid a)) a\n** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 1)))))) b\n", 2 ),
        ( "* (skg node (gnid a)) a\nbody\n", 2 ),
        ( "* (skg node (gnid a)) a\n* (skg folded) b\n", 2 ),
        ( "* (skg node (gnid a))\n", 1 ) ]:
      with open ( path, "w", encoding = "utf-8" ) as file:
        file . write (text)
      try:
        headline_commands . read_linkstack (path)
        failures . append ( f"the linkstack file {text!r} was not refused" )
      except server_connection . SkgToolError as error:
        if not str (error) . startswith ( f"Line {line_number} of {path} is not an entry" ):
          failures . append ( f"the linkstack file {text!r} was refused as {error}" )
    try:
      headline_commands . linkstack_entry_to_push ( "[[id:x][a\nb]]", None )
      failures . append ( "a link whose label holds a newline was pushed" )
    except server_connection . SkgToolError as error:
      if "newline" not in str (error):
        failures . append ( f"a label with a newline was refused as {error}" )
  finally:
    shutil . rmtree (folder, ignore_errors = True)
  return failures

# ============================================================
# What heralds mean ('describe VIEW HANDLE')
# ============================================================

def failures_of_describe_requests ():
  """'describe' sends the headline's metadata as the full view holds
  it, with 'pendingDetachment' on a pending detachment."""
  view = full_view . parse_full_view (
    CHAIN_VIEW + "** (skg (vnid 0i) node (gnid d) noClaim) d\n" )
  failures = []
  for handle, expected in [
      ( "0d", '((request . "describe heralds") (metadata . "(skg (vnid 0d) '
              'node (gnid c) (view (rels (follows (in 1 (ancestors 2)))) '
              '(birth (follows in 2))))"))' ),
      ( "0i", '((request . "describe heralds") (metadata . "(skg (vnid 0i) '
              'node (gnid d) noClaim pendingDetachment)"))' ) ]:
    actual = headline_commands . describe_request_line (view, handle)
    if actual != expected:
      failures . append ( f"the describe request of {handle} is {actual!r}, not {expected!r}" )
  return failures

# ============================================================
# The save envelope
# ============================================================

def failures_of_save_envelope ():
  """A save's envelope carries the saved buffer, its baseline (the
  text the server last drew for it), and the other views, each string
  quoted."""
  envelope = server_connection . save_envelope_text (
    '* edited "λ"\n', '* drawn "λ"\n', "()" )
  expected = ( '((saved-buffer "* edited \\"λ\\"\n") '
               '(baseline "* drawn \\"λ\\"\n") (other-views ()))' )
  return ( [] if envelope == expected
           else [ f"the save envelope is {envelope!r}, not {expected!r}" ] )

def failures_of_commit_result_text ():
  """A commit's line names each node left because it changed in a way
  no mark covers, with how, and says what can commit it."""
  response = sexp . parse_sexp (
    '((commits (("main" "9c1e40d2"))) (committed-nodes 1) (left-nodes 2)'
    ' (waiting ()) (unmarkable (("h" "H" ("its file changed in a way the diff view does not show (formatting, say)"))'
    ' ("t" "T" ("its file changed in a way the diff view does not show (formatting, say)"))))'
    ' (errors ()) (warnings ()))' )
  text = diff_and_commit . commit_result_text (response)
  expected = ( "Committed 1 node, in main (9c1e40d2). 2 changed nodes are left;"
               " 2 of them changed in ways no mark covers, which 'commit --all'"
               " or Git can commit: 'H' (its file changed in a way the diff view does not show (formatting, say));"
               " 'T' (its file changed in a way the diff view does not show (formatting, say))." )
  return ( [] if text == expected
           else [ f"the commit's line is {text!r}, not {expected!r}" ] )

def failures_of_preview_support ():
  """A dry run previews a save only on a server whose answer to "verify
  connection" names "save preview": an older one ignores the preview
  field, and would save."""
  class Answering:
    def __init__ (self, answer):
      self . answer = answer
    def request (self, line):
      return sexp . parse_sexp (self . answer)
  old = Answering ( '((response-type verify-connection) (content "This is '
                    'the skg server verifying the connection."))' )
  new = Answering ( '((response-type verify-connection) (content "x") '
                    '(supports ("save preview")))' )
  failures = []
  if save_dialogue . server_supports (old, "save preview"):
    failures . append ( "an older server was taken to support the preview" )
  if not save_dialogue . server_supports (new, "save preview"):
    failures . append ( "a server naming the preview was taken not to support it" )
  return failures

# Commands that need a server, each run with no port, no sidecar and
# no daemon: 'commit --all --yes' wrote the user's unfinished changes
# to his own server when a default port named it.
PORTLESS_SERVER_COMMANDS = [
  [ "commit", "A message", "--all", "--yes" ],
  [ "view", "root-id" ],
  [ "raw", "(repos)" ],
  [ "daemon" ],
  [ "linkstack", "push", "root-id" ] ]

def failures_of_no_default_port ():
  """There is no default port. A command that needs a server, given no
  port by '--port' or SKG_PORT, no sidecar and no daemon in its
  folder, is refused, exit 1, with one line on stderr, before it
  connects to anything or writes anything; 'linkstack show', which
  needs no server, still runs."""
  failures = []
  expected_stderr = "skg_for_ai: " + server_connection . NO_PORT_MESSAGE + "\n"
  connections = []
  def refuse_to_connect (*arguments, **keywords):
    connections . append (arguments)
    raise ConnectionRefusedError ( "the test forbids connecting" )
  original_create_connection = socket . create_connection
  original_connect = socket . socket . connect
  socket . create_connection = refuse_to_connect
  socket . socket . connect = refuse_to_connect
  folder = tempfile . mkdtemp ( prefix = "skg-for-ai-test-no-port-" )
  try:
    for command in PORTLESS_SERVER_COMMANDS:
      argv = command + ( [] if command [0] in ( "commit", "raw" )
                         else [ "--out-dir", folder ] )
      described = "'" + " " . join (argv) + "'"
      del connections [ : ]
      try:
        skg_for_ai . main (argv)
        failures . append ( f"{described} without a port was not refused" )
      except server_connection . SkgToolError as error:
        if str (error) != server_connection . NO_PORT_MESSAGE:
          failures . append ( f"{described} without a port said {error}" )
      if connections:
        failures . append ( f"{described} without a port tried to connect" )
      completed = run_tool (argv, port = None, bypassing_daemons = True)
      if ( completed . returncode != 1 or completed . stdout != ""
           or completed . stderr != expected_stderr ):
        failures . append (
          f"{described} without a port: exit {completed . returncode}, "
          f"stdout {completed . stdout!r}, stderr {completed . stderr!r}" )
    if os . listdir (folder):
      failures . append ( f"commands without a port wrote {os . listdir (folder)}" )
    completed = run_tool ( [ "linkstack", "show", "--out-dir", folder ],
                           port = None, bypassing_daemons = True )
    if ( completed . returncode != 0
         or completed . stdout != "The linkstack is empty.\n" ):
      failures . append (
        f"'linkstack show' without a port: exit {completed . returncode}, "
        f"stdout {completed . stdout!r}, stderr {completed . stderr!r}" )
  finally:
    socket . create_connection = original_create_connection
    socket . socket . connect = original_connect
    shutil . rmtree (folder, ignore_errors = True)
  return failures

def failures_of_isolated_run ():
  """Under 'python3 -I', which leaves the script's folder off
  'sys.path', and from another folder, the tool still finds its
  modules: '--help' exits 0 and prints its usage."""
  folder = tempfile . mkdtemp ( prefix = "skg-for-ai-test-isolated-" )
  try:
    completed = subprocess . run (
      [ sys . executable, "-I", os . path . join (TOOL_FOLDER, "skg_for_ai.py"),
        "--help" ],
      capture_output = True, text = True, cwd = folder )
  finally:
    shutil . rmtree (folder, ignore_errors = True)
  if completed . returncode != 0 or not completed . stdout . startswith ("usage:"):
    return [ f"'python3 -I skg_for_ai.py --help': exit {completed . returncode}, "
             f"stdout {completed . stdout!r}, stderr {completed . stderr!r}" ]
  return []

def failures_of_link_annotation_round_trip ():
  """A save strips exactly the link annotations a view wrote, even one
  quoting a target title that holds '⟦', '⟧', '→', '✗' and '⌂', so an
  unedited body or title saves unchanged."""
  title = ( 'The AI reader writes "⟦not held here⟧" where it now writes '
            '"⟦✗ missing⟧", for a link whose target this server holds no '
            'node of. ⟦→ x ⌂:y⟧' )
  statuses = {
    "odd-id"  : { "status" : "resolved", "pid" : "odd-id",
                  "label" : "cl⟧eo", "title" : title },
    "gone-id" : { "status" : "missing" } }
  failures = []
  for text in [ "See [[id:odd-id][the note]] and [[id:gone-id][gone]].",
                "[[id:odd-id][[Claude] a title]] and [[id:gone-id][a ] b]].",
                "[[id:odd-id]] then [[id:odd-id][again ⟦→ typed⟧]]⟦→ typed⟧" ]:
    annotated = compact_view . annotate_links (text, statuses)
    stripped = edited_compact_view . strip_link_annotations (annotated)
    if stripped != text:
      failures . append (
        f"annotating then stripping {text!r} gives {stripped!r}" )
  return failures

# (the server's entry for a link's target, the annotation it gets)
LINK_ANNOTATION_CASES = [
  ( { "status" : "resolved", "pid" : "t", "label" : "main",
      "title" : "The target" }, "⟦→ The target ⌂:main⟧" ),
  ( { "status" : "missing" }, "⟦not held here⟧" ),
  ( { "status" : "restricted" }, "⟦✗ restricted⟧" ),
  ( None, "⟦✗ lookup failed⟧" ) ]

def failures_of_link_annotations ():
  """Each status gets its annotation, and a save strips each of them,
  and the '⟦✗ missing⟧' of views written before '⟦not held here⟧'."""
  failures = []
  # A label may hold a single ']', as a link to "[Claude] a title" does.
  resolved, resolved_annotation = LINK_ANNOTATION_CASES [0]
  bracketed = "[[id:t][[Claude] a title]] and [[id:t][a ] b]]."
  annotated = compact_view . annotate_links ( bracketed, { "t" : resolved } )
  expected = ( "[[id:t][[Claude] a title]]" + resolved_annotation
               + " and [[id:t][a ] b]]" + resolved_annotation + "." )
  if annotated != expected:
    failures . append ( f"{bracketed!r} is annotated as {annotated!r}" )
  if edited_compact_view . strip_link_annotations (annotated) != bracketed:
    failures . append ( f"{annotated!r} does not strip to {bracketed!r}" )
  pushed = headline_commands . linkstack_entry_to_push (
    "[[id:x][[Claude] a title]]", None )
  if pushed != ( "x", "[Claude] a title" ):
    failures . append ( f"a link with a ']' in its label pushes {pushed!r}" )
  link = "[[id:t][a label]]"
  for entry, annotation in LINK_ANNOTATION_CASES:
    if compact_view . link_annotation (entry) != annotation:
      failures . append (
        f"the link annotation of {entry} is "
        f"{compact_view . link_annotation (entry)!r}, not {annotation!r}" )
  for annotation in ( [ annotation for _, annotation in LINK_ANNOTATION_CASES ]
                      + [ "⟦✗ missing⟧" ] ):
    text = "see " + link + annotation + ", then more"
    stripped = edited_compact_view . strip_link_annotations (text)
    if stripped != "see " + link + ", then more":
      failures . append ( f"{annotation!r} after a link strips to "
                          f"{stripped!r}" )
  if edited_compact_view . strip_link_annotations ("⟦not held here⟧ alone") \
     != "⟦not held here⟧ alone":
    failures . append ( "'⟦not held here⟧' after no link is stripped" )
  return failures

# ============================================================
# Retyped headlines: the title normalizer and the fuzzy match
# ============================================================

# (TITLE, its normalized words)
NORMALIZED_TITLES = [
  ( "A save writes the skg files", [ "sav", "writ", "skg", "fil" ] ),
  ( "Saving: it's what the server does!", [ "sav", "server" ] ),
  ( "Fixing the stale-save check", [ "fix", "stal", "sav", "check" ] ),
  ( "Boxes, classes and the class", [ "box", "class", "class" ] ),
  ( "Really quickly used", [ "real", "quick", "used" ] ),
  ( "Is it a thing of theirs?", [ "thing" ] ),
  ( "", [] ) ]

# (NEW TITLE, REMOVED TITLE, whether the fuzzy match asks about them)
TITLE_MATCH_CASES = [
  # Reworded: the same statement
  ( "A save writes the skg files", "Saving writes skg files", True ),
  ( "Foreign repos are removed from the privacy ladder",
    "Foreign repos leave the privacy ladder", True ),
  ( "Fixing the stale save check", "Fix the stale-save check", True ),
  ( "Retyping a headline loses the node ID",
    "A retyped headline loses its ID", True ),
  ( "The handle is the viewnode ID", "Handles are viewnode IDs", True ),
  ( "Watching each repo directory for changes",
    "Watch every repo directory for changes", True ),
  ( "The background worker commits Tantivy",
    "Tantivy commits in the background", True ),
  ( "Ask Jeff about the port", "Ask Jeff about ports", True ),
  # Unrelated
  ( "The diff view shows every change",
    "Foreign repos leave the privacy ladder", False ),
  ( "Sell the car", "Buy milk", False ),
  ( "Tests must not share fixture directories", "Tests run in parallel", False ),
  ( "Tantivy updates after a save", "Tantivy commits in the background", False ),
  ( "Annual budget audit", "Quarterly budget review", False ),
  # Equal titles are the exact case, not the fuzzy one
  ( "Fred likes apples", "Fred likes apples", False ),
  # At the thresholds: Dice 0.6 (ratio 0.70) asks, Dice 0.57 (ratio
  # 0.69) does not; ratio 0.75 (Dice 0) asks, ratio 0.69 does not;
  # Dice 0.5 with ratio 0.61 does not
  ( "one two three six seven", "one two three four five", True ),
  ( "red green yellow purple", "red green blue", False ),
  ( "abcdefxy kmn pqr", "abcdefgh kmo pqs", True ),
  ( "abcdexyz kmn pqr", "abcdefgh kmo pqs", False ),
  ( "Second child", "First child", False ),
  # The ratio alone counts only when each title has three normalized
  # words: misspellings in three words ask (Dice 0.5 and 0.33, ratio
  # 0.93 and 0.9), in two do not (ratio 0.92), nor two words beside
  # three (ratio 0.87), nor the short titles that prompted the rule
  # (Dice 0.5, ratio 0.76), nor one word (ratio 0.75)
  ( "Recieve the quarterly budjet report",
    "Receive the quarterly budget report", True ),
  ( "Recieve the budjet report", "Receive the budget report", True ),
  ( "budjet report", "budget reports", False ),
  ( "Recieve the budjet report", "Receive the budgetreport", False ),
  ( "Budget meeting", "Budget notes", False ),
  ( "abcdefxy", "abcdefgh", False ) ]

def failures_of_title_matching ():
  failures = []
  for title, words in NORMALIZED_TITLES:
    if retyped_headlines . normalized_title_words (title) != words:
      failures . append (
        f"{title!r} normalizes to "
        f"{retyped_headlines . normalized_title_words (title)}, not {words}" )
  for new_title, removed_title, asks in TITLE_MATCH_CASES:
    if retyped_headlines . titles_probably_reworded (new_title, removed_title) != asks:
      failures . append (
        f"{new_title!r} / {removed_title!r}: the fuzzy match "
        + ( "does not ask" if asks else "asks" ) + ", with (Dice, ratio) "
        f"{retyped_headlines . title_similarity (new_title, removed_title)}" )
  dice, ratio = retyped_headlines . title_similarity (
    "one two three six seven", "one two three four five" )
  if dice != 0.6 or ratio >= retyped_headlines . REWORDED_RATIO_THRESHOLD:
    failures . append ( f"the Dice threshold case gives {( dice, ratio )}" )
  dice, ratio = retyped_headlines . title_similarity (
    "abcdefxy kmn pqr", "abcdefgh kmo pqs" )
  if dice != 0 or ratio != 0.75:
    failures . append ( f"the ratio threshold case gives {( dice, ratio )}" )
  return failures + failures_of_reworded_pairing ()

def failures_of_reworded_pairing ():
  """Pairs are one to one, best first: each new headline gets its best
  removed one still unpaired, and names the others it resembles. A
  headline marked '⟨new⟩' is never paired, and carries no other word."""
  original = [ edited_compact_view . OutlineHeadline ( handle, 1, title, [], None )
               for handle, title in [ ( "0a", "Fred likes apples and pears" ),
                                      ( "0b", "Fred likes apples" ),
                                      ( "0c", "Unrelated" ) ] ]
  edited = edited_compact_view . parse_edited_compact_view (
    "* Unrelated ⟨0c⟩\n"
    "* Fred likes apples and plums\n"
    "* Fred likes apples, pears\n"
    "* Fred likes pears and apples ⟨new⟩\n"
    "* Fred likes plums ⟨new delete⟩\n" )
  failures = []
  pairs = [ ( pair . new_index, pair . removed_handle,
              pair . other_removed_handles )
            for pair in retyped_headlines . reworded_headline_pairs (edited, original) ]
  if pairs != [ ( 1, "0b", [ "0a" ] ), ( 2, "0a", [ "0b" ] ) ]:
    failures . append ( f"the reworded pairs are {pairs}" )
  errors = edited_compact_view . handle_error_lines (
    edited [ 1 : ], { "0c" : original [2] } )
  if errors != [ "Error: ⟨new⟩ on line 5 of the compact view carries "
                 "'delete'; it takes no other word but one 'repo:NAME'." ]:
    failures . append ( f"the '⟨new⟩' errors are {errors}" )
  return failures

# ============================================================
# The report of a save's changes ('change_report_lines'): the kinds
# of line no save on a scratch server reaches ('Reordered:',
# 'Repeated:', a move between levels under one parent) and the
# variants of the others, each edit read against one full view.
# ============================================================

CHANGE_REPORT_FULL_VIEW = (
  "* (skg (vnid 0a) node (gnid a)) A\n"
  "** (skg (vnid 0b) node (gnid b)) B\n"
  "*** (skg (vnid 0c) node (gnid c)) C\n"
  "** (skg (vnid 0d) node (gnid d)) D\n"
  "** (skg (vnid 0e) node (gnid e)) E\n"
  "* (skg (vnid 0f) node (gnid f)) F\n" )

# (WHAT THE EDIT DOES, THE EDITED COMPACT VIEW, THE REPORT'S LINES)
CHANGE_REPORT_CASES = [
  ( "nothing",
    "* A ⟨0a⟩\n** B ⟨0b⟩\n*** C ⟨0c⟩\n** D ⟨0d⟩\n** E ⟨0e⟩\n* F ⟨0f⟩\n",
    [] ),
  ( "C a level deeper under B, D before B, and E again under F",
    "* A ⟨0a⟩\n** D ⟨0d⟩\n** B ⟨0b⟩\n**** C ⟨0c⟩\n** E ⟨0e⟩\n"
    "* F ⟨0f⟩\n** E ⟨0e⟩\n",
    [ "Moved: ⟨0c⟩ 'C', from level 3 to level 4, still under ⟨0b⟩ 'B'.",
      "Reordered: the children of ⟨0a⟩ 'A'.",
      "Repeated: ⟨0e⟩ 'E', again under ⟨0f⟩ 'F': a second occurrence "
      "of the same node." ] ),
  ( "F before A",
    "* F ⟨0f⟩\n* A ⟨0a⟩\n** B ⟨0b⟩\n*** C ⟨0c⟩\n** D ⟨0d⟩\n** E ⟨0e⟩\n",
    [ "Reordered: the top-level headlines." ] ),
  ( "C under a new headline under F, and B to the top level",
    "* A ⟨0a⟩\n** D ⟨0d⟩\n** E ⟨0e⟩\n* F ⟨0f⟩\n** New parent\n"
    "*** C ⟨0c⟩\n* B ⟨0b⟩\n",
    [ "Moved: ⟨0c⟩ 'C', from under ⟨0b⟩ 'B' to under the new headline "
      "'New parent'.",
      "Moved: ⟨0b⟩ 'B', from under ⟨0a⟩ 'A' to the top level.",
      "New: 'New parent', under ⟨0f⟩ 'F'." ] ),
  ( "B, with C below it, and D removed, and a new child of F with a body",
    "* A ⟨0a⟩\n** E ⟨0e⟩\n* F ⟨0f⟩\n** Note\nbody one\nbody two\n",
    [ "Removed: ⟨0b⟩ 'B', from under ⟨0a⟩ 'A' (and 1 headline below it).",
      "Removed: ⟨0d⟩ 'D', from under ⟨0a⟩ 'A'.",
      "New: 'Note', under ⟨0f⟩ 'F' (with a 2-line body)." ] ) ]

def failures_of_change_report_lines ():
  """Each edit of 'CHANGE_REPORT_CASES' is reported in exactly its
  lines, in their order."""
  parsed = full_view . parse_full_view (CHANGE_REPORT_FULL_VIEW)
  headline_of_handle = views . headlines_by_viewnode_id (parsed)
  failures = []
  for what, compact, expected in CHANGE_REPORT_CASES:
    reported = save . change_report_lines (
      edited_compact_view . parse_edited_compact_view (compact),
      edited_compact_view . outline_of_full_view (parsed),
      headline_of_handle )
    if reported != expected:
      failures . append ( f"the report of '{what}' is {reported!r}, "
                          f"not {expected!r}" )
  return failures

def failures_of_change_report_of_a_large_view ():
  """The report of a view of 12,000 headlines, 1,200 parents of nine
  children each, with the first two children of one parent exchanged,
  is that one reordering, and takes seconds, not minutes: a diff view
  can be that large, and the reorderings were once found by reading
  the whole outline once per headline."""
  parents, children = 1200, 9
  def lines (headline_text):
    result = []
    for parent in range (parents):
      result . append ( headline_text ( 1, f"p{parent}" ) )
      order = list ( range (children) )
      if headline_text is compact_line and parent == 700:
        order [0], order [1] = order [1], order [0]
      result += [ headline_text ( 2, f"p{parent}c{child}" ) for child in order ]
    return "\n" . join (result) + "\n"
  def full_line (level, handle):
    return f"{'*' * level} (skg (vnid {handle}) node (gnid g{handle})) T{handle}"
  def compact_line (level, handle):
    return f"{'*' * level} T{handle} ⟨{handle}⟩"
  parsed = full_view . parse_full_view ( lines (full_line) )
  started = time . monotonic ()
  reported = save . change_report_lines (
    edited_compact_view . parse_edited_compact_view ( lines (compact_line) ),
    edited_compact_view . outline_of_full_view (parsed),
    views . headlines_by_viewnode_id (parsed) )
  seconds = time . monotonic () - started
  failures = []
  if reported != [ "Reordered: the children of ⟨p700⟩ 'Tp700'." ]:
    failures . append ( f"the report of a large view is {reported [ : 5 ]!r}" )
  if seconds > 5:
    failures . append (
      f"the report of a view of 12,000 headlines took {seconds:.1f} s" )
  return failures

# ============================================================
# Heralds: every rendering case both clients' tests share, rendered
# as they render it, with the rule table and label table pinned in
# 'tests/shared/', and each case's context as they supply it.
# ============================================================

def failures_of_shared_herald_cases ():
  herald_tables = heralds . herald_tables_of_response (
    [ [ sexp . Symbol ("content"), read_file (SHARED_HERALD_RULES) ],
      sexp . parse_sexp ( read_file (SHARED_SKGREPO_LABELS) ) ] )
  failures = []
  cases = shared_herald_cases ()
  for name, metadata_text, text, context in cases:
    rendered = heralds . herald_text (
      sexp . parse_sexp (metadata_text), herald_tables,
      heralds . HeraldContext (
        { "folderChange processed" : True,
          "folderChange unprocessed" : False } . get (context),
        context == "pendingDetachment" ))
    if rendered != text:
      failures . append (
        f"herald case '{name}': rendered '{rendered}', expected '{text}'" )
  if len (cases) <= 40:
    failures . append ( f"only {len (cases)} shared herald cases were read" )
  return failures

def shared_herald_cases ():
  """[(NAME, METADATA, TEXT, CONTEXT)] for each case, read as the
  clients' tests read it: a case ends at its styles line, and CONTEXT
  is the text of its '---- context: ' line, or None."""
  cases = []
  name, metadata, text, context = None, None, None, None
  with open (SHARED_HERALD_CASES, encoding = "utf-8") as cases_file:
    for line in cases_file . read () . split ("\n"):
      if line . startswith ("==== "):
        name, metadata, text, context = line [ 5 : ], None, None, None
      elif line . startswith ("---- context: "):
        context = line [ 14 : ]
      elif line . startswith ("---- text: "):
        text = line [ 11 : ]
      elif line . startswith ("---- styles: "):
        cases . append (( name, metadata, text, context ))
        name = None
      elif name and metadata is None:
        metadata = line
  return cases

# ============================================================
# The process a command's views belong to
# ============================================================

OWNER_PRINTING_PROGRAM = (
  "import json, sys; sys.path.insert (0, sys.argv [1]); import processes; "
  "print ( json.dumps ( processes.owner_of_this_command () ))" )

def owner_a_command_finds (through_a_shell, environment_additions = None):
  """What 'owner_of_this_command' returns in a command this process
  runs, directly or THROUGH_A_SHELL that outlives it."""
  command = [ sys . executable, "-c", OWNER_PRINTING_PROGRAM, TOOL_FOLDER ]
  if through_a_shell:
    command = [ "sh", "-c", '"$@"; true', "sh" ] + command
  environment = dict (os . environ)
  environment . pop ( processes . OWNER_ENVIRONMENT_VARIABLE, None )
  environment . update ( environment_additions or {} )
  completed = subprocess . run (
    command, capture_output = True, text = True, env = environment )
  return ( json . loads (completed . stdout) if completed . returncode == 0
           else completed . stderr )

def failures_of_command_owner ():
  """The owner of a command's views is its nearest ancestor that is no
  shell: this process, whether it runs the command itself or through
  a shell. SKG_FOR_AI_OWNER names another, which lives until it is
  killed, and must be a process ID. Without '/proc' there is nothing
  to check."""
  if processes . process_facts ( os . getpid () ) is None:
    return []
  failures = []
  for through_a_shell in ( False, True ):
    owner = owner_a_command_finds (through_a_shell)
    if not ( isinstance (owner, dict) and owner [ "pid" ] == os . getpid ()
             and processes . process_is_alive (owner) ):
      failures . append (
        f"a command run {'through a shell' if through_a_shell else 'directly'} "
        f"finds the owner {owner!r}, not this process, {os . getpid ()}" )
  sleeper = subprocess . Popen ([ "sleep", "600" ])
  try:
    named = owner_a_command_finds (
      False, { processes . OWNER_ENVIRONMENT_VARIABLE : str (sleeper . pid) } )
    if not ( isinstance (named, dict) and named [ "pid" ] == sleeper . pid
             and named [ "name" ] == "sleep" and processes . process_is_alive (named) ):
      failures . append ( f"the named owner is found as {named!r}" )
    described = processes . described_process (named) if isinstance (named, dict) else None
    if described != f"process {sleeper . pid} (sleep)":
      failures . append ( f"the named owner is described as {described!r}" )
    sleeper . kill () # ended, and not yet waited for: it runs no more
    deadline = time . time () + 10
    while processes . process_is_alive (named) and time . time () < deadline:
      time . sleep (0.05)
    if processes . process_is_alive (named):
      failures . append ( "a killed owner still counts as alive" )
  finally:
    sleeper . kill ()
    sleeper . wait (timeout = 30)
  refusal = owner_a_command_finds (
    False, { processes . OWNER_ENVIRONMENT_VARIABLE : "claude" } )
  if "SKG_FOR_AI_OWNER must be a process ID, not 'claude'." not in str (refusal):
    failures . append ( f"an owner that is no process ID gives {refusal!r}" )
  return failures

# ============================================================
# What a daemon remembers of files it found clean
# ============================================================

def failures_of_clean_files_memory ():
  """'CleanFilesMemory' remembers that a view's three files held no
  unsaved edits only while none of them changes, and only of files
  last modified long enough ago: a file modified again without a new
  modification time would be read as it was."""
  failures = []
  folder = tempfile . mkdtemp ( prefix = "skg-for-ai-test-clean-files-" )
  stem = os . path . join (folder, "view_x")
  def write (suffix, text, seconds_ago):
    with open (stem + suffix, "w", encoding = "utf-8") as view_file:
      view_file . write (text)
    modified = time . time () - seconds_ago
    os . utime ( stem + suffix, ( modified, modified ) )
  def expect (what, actual, expected):
    if actual != expected:
      failures . append ( f"{what}: {actual!r}, not {expected!r}" )
  try:
    memory = daemon . CleanFilesMemory ()
    expect ( "the signature of files that are not there",
             daemon . files_signature (stem), None )
    for suffix in ( ".full.org", ".compact.org", ".view.json" ):
      write (suffix, "as written\n", 60)
    expect ( "whether unread files count as clean", memory . says_clean (stem), False )
    memory . remember_clean ( stem, daemon . files_signature (stem) )
    expect ( "whether files remembered clean count as clean",
             memory . says_clean (stem), True )
    write (".compact.org", "as edited\n", 30)
    expect ( "whether an edited compact view counts as clean",
             memory . says_clean (stem), False )
    memory . remember_clean ( stem, daemon . files_signature (stem) )
    write (".compact.org", "as edited, again\n", 0)
    memory . remember_clean ( stem, daemon . files_signature (stem) )
    expect ( "whether files modified just now are remembered clean",
             memory . says_clean (stem), False )
    write (".compact.org", "as edited, again\n", 60)
    memory . remember_clean ( stem, daemon . files_signature (stem) )
    memory . forget (stem)
    expect ( "whether forgotten files count as clean", memory . says_clean (stem), False )
  finally:
    shutil . rmtree (folder)
  return failures

# ============================================================
# A root's containers folder left out, and the digest since a time
# ============================================================

CONTAINERS_FULL_VIEW = "\n" . join ([
  "* (skg (vnid 0a) node (gnid r) (skgRepos (nodeRepo main))) The root",
  "The root's body.",
  "** (skg (vnid 0b) mirrorFolder)",
  "*** (skg (vnid 0c) node (gnid m) (skgRepos (nodeRepo theirs))) A mirror",
  "** (skg (vnid 0d) containerFolder)",
  "*** (skg (vnid 0e) node (gnid above) (skgRepos (nodeRepo main))) Above",
  "**** (skg (vnid 0f) containerFolder)",
  "** (skg (vnid 0g) node (gnid c) (skgRepos (nodeRepo main))) A child",
  "The child's body.",
  "*** (skg (vnid 0h) node (gnid g) (skgRepos (nodeRepo main))) A grandchild",
  "* (skg (vnid 0i) node (gnid r2) (skgRepos (nodeRepo main))) A second root",
  "** (skg (vnid 0j) containerFolder)",
  "*** (skg (vnid 0k) node (gnid above2) (skgRepos (nodeRepo main))) Above it" ])

def failures_of_left_out_containers ():
  """Each root's containers folder is found with the headline before
  it, a deeper folder of that kind belonging to it; the containers
  file reads back as written; and an edited compact view that left the
  folders out gets them back where the view has them, even under an
  anchor that has gained a child."""
  failures = []
  parsed = full_view . parse_full_view (CONTAINERS_FULL_VIEW)
  folders = compact_view . root_containers_folders (parsed)
  if folders != [ ( "0c", [ 5, 6, 7 ] ), ( "0i", [ 12, 13 ] ) ]:
    failures . append ( f"the roots' containers folders are {folders}" )
  sections = [ ( "0c", [ "** ⟨0d ☮ These also contain it.⟩",
                         "*** Above ⟨0e ☮ Cb⟩",
                         "**** ⟨0f ☮ These also contain it.⟩" ] ),
               ( "0i", [ "** ⟨0j ☮ These also contain it.⟩",
                         "*** Above it ⟨0k ☮ Cb⟩" ] ) ]
  text = compact_view . containers_file_text ("x.compact.org", sections)
  if compact_view . sections_of_containers_file (text) != sections:
    failures . append (
      "the containers file reads back as "
      f"{compact_view . sections_of_containers_file (text)}" )
  edited = edited_compact_view . with_left_out_containers (
    edited_compact_view . parse_edited_compact_view ( "\n" . join ([
      "* The root ⟨0a⟩",
      "** ⟨0b Its mirrors are these.⟩",
      "*** A mirror ⟨0c⟩",
      "**** typed under the mirror",
      "** A child ⟨0g⟩",
      "*** A grandchild ⟨0h⟩",
      "* A second root ⟨0i⟩" ])),
    text )
  placed = [ ( headline . level, headline . handle, headline . parent )
             for headline in edited ]
  expected = [ ( 1, "0a", None ), ( 2, "0b", 0 ), ( 3, "0c", 1 ),
               ( 4, None, 2 ), ( 2, "0d", 0 ), ( 3, "0e", 4 ),
               ( 4, "0f", 5 ), ( 2, "0g", 0 ), ( 3, "0h", 7 ),
               ( 1, "0i", None ), ( 2, "0j", 9 ), ( 3, "0k", 10 ) ]
  if placed != expected:
    failures . append ( f"the folders are put back as {placed}" )
  # A folder whose anchor is gone stays out.
  edited = edited_compact_view . with_left_out_containers (
    edited_compact_view . parse_edited_compact_view ("* The root ⟨0a⟩"), text )
  if [ headline . handle for headline in edited ] != [ "0a" ]:
    failures . append ( "a folder with no anchor was put back" )
  return failures

def failures_of_since_digest ():
  """A time is read as a date, a date and time (UTC unless it says
  otherwise) or an age. The digest shows a node whose file is newer
  than the time, with its body and the time, under its ancestors by
  their headlines alone, each once; it leaves out the containers
  folders, and counts the nodes with no file."""
  failures = []
  for text, expected in [ ( "2026-12-03", 1796256000 ),
                          ( "2026-12-03T14:05", 1796306700 ),
                          ( "2026-12-03T14:05Z", 1796306700 ),
                          ( "2026-12-03T14:05+02:00", 1796299500 ),
                          ( "90m", 1000000 - 5400 ),
                          ( "36h", 1000000 - 129600 ),
                          ( "2d", 1000000 - 172800 ) ]:
    read = since_digest . since_time_of_text ( text, now = 1000000 )
    if read != expected:
      failures . append ( f"'--since {text}' is read as {read}, not {expected}" )
  try:
    since_digest . since_time_of_text ("lately")
    failures . append ( "'--since lately' was read as a time" )
  except server_connection . SkgToolError:
    pass
  folder = tempfile . mkdtemp ( prefix = "skg-for-ai-test-since-" )
  try:
    for node_id, modified in [ ( "r", 100 ), ( "c", 100 ), ( "g", 300 ),
                               ( "above", 300 ), ( "above2", 300 ),
                               ( "r2", 300 ) ]:
      path = os . path . join ( folder, node_id + ".skg" )
      with open (path, "w") as skg_file:
        skg_file . write ("title: x\n")
      os . utime ( path, ( modified, modified ) )
    parsed = full_view . parse_full_view (CONTAINERS_FULL_VIEW)
    lines = since_digest . since_digest_lines (
      "then", 200, { "main" : folder }, [ ( line, "<" + line . text [ : 12 ] + ">" )
                                           for line in parsed ],
      "x.compact.org" )
  finally:
    shutil . rmtree (folder)
  expected = [
    "# For reading only: what changed in x.compact.org since "
    "1970-01-01 00:03Z ('--since then').",
    "# A headline ending in '◆ TIME' is a node whose file was modified "
    "then; its body follows it.",
    "# Every other headline is one of its ancestors in the view, shown by "
    "its title alone.",
    "# Nodes in the view 5 (the containers folders not counted), changed 2, "
    "with no file found 1.",
    "<* (skg (vnid>", "<** (skg (vni>",
    "<*** (skg (vn> ◆ 1970-01-01 00:05Z",
    "<* (skg (vnid> ◆ 1970-01-01 00:05Z" ]
  if lines != expected:
    failures . append ( "the digest's lines are:\n" + "\n" . join (lines) )
  return failures
