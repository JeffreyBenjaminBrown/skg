"""The daemon ('daemon --out-dir DIR'): one long-lived connection,
holding the views its commands write and rewriting their files when
the server rerenders them ('SkgForAiDaemon', 'DaemonConnection'). It
releases a view whose owner is gone, or that no command has named
for long ('release_forgotten_views'), and says after a save how many
it holds ('save_confirmation_line'); 'describe-views' lists them. How
a command reaches it is in 'daemon_client'."""

import collections
import contextlib
import io
import json
import os
import re
import select
import signal
import socket
import stat
import sys
import time
import traceback

import server_connection
from sexp import parse_sexp, quote_string, sexp_to_text
from server_connection import (
  FIRST_MESSAGE_TIMEOUT_SECONDS, NO_PORT_MESSAGE, SkgConnection,
  SkgConnectionClosedError, SkgServerQuietError, SkgToolError,
  UNPROMPTED_REPO_CHANGE_MESSAGE_START,
  repo_files_reloaded_count_clauses, request_line,
  require_response_type, response_field, response_type )
from full_view import headline_gnid, headline_kind, parse_full_view
from views import (
  RenderedView, SavedView, base_name_of_sidecar, close_view_on_server,
  mark_sidecar_closed, perspective_fields_of_sidecar, read_sidecar,
  shows_containers_of_sidecar, sidecar_path_of,
  sidecar_path_of_files_stem, write_view_files )
from save import compact_view_has_edits, current_buffer_of_edited_view
from daemon_client import (
  DAEMON_LOG_NAME, DAEMON_SOCKET_NAME, DEFAULT_RELEASE_AFTER_HOURS,
  SIDECAR_COMMANDS, daemon_reply,
  daemon_sidecar_argument, in_folder, port_daemon_socket_path,
  received_until_closed, stop_daemon )
from processes import described_process, process_is_alive, same_process
from command_line import parse_command_line, run_command

# How often the daemon's idle wait looks up from its sockets, to
# notice a stop signal.
DAEMON_IDLE_POLL_SECONDS = 0.5
# How long the daemon waits for a command's request to arrive whole.
DAEMON_CLIENT_TIMEOUT_SECONDS = 10
# How many changed nodes a log line names before it counts the rest.
LOGGED_CHANGED_NODES_LIMIT = 6
# How often an idle daemon looks for views to release; it also looks
# before each command.
RELEASE_CHECK_SECONDS = 60
# A file modified this recently may be modified again without its
# modification time changing, where the filesystem keeps time
# coarsely: what was read of it is not remembered.
UNSETTLED_FILE_SECONDS = 2

# ============================================================
# The daemon: one long-lived connection, holding the views its
# commands write
# ============================================================
# The messages that carry a view the server rerendered.
RERENDER_MESSAGE_TYPES = { "collateral-view", "rerender-view" }
RESPONSE_TYPE_PATTERN = re . compile ( r'^\(\(response-type ([^\s()]+)\)' )

def command_daemon (arguments):
  """Run a daemon for the folder '--out-dir' until it is stopped, or
  with '--stop' stop the one running there."""
  folder = os . path . realpath (arguments . out_dir)
  if arguments . stop:
    stop_daemon (folder)
    return
  if arguments . port is None:
    raise SkgToolError (NO_PORT_MESSAGE)
  os . makedirs (folder, exist_ok = True)
  SkgForAiDaemon ( folder, arguments . port,
                   arguments . release_after_hours * 3600 ) . run ()

class SkgForAiDaemon:
  """One connection to the server on PORT, kept until the daemon
  stops, holding every view its commands write, wherever they write
  it; a Unix socket in FOLDER and another for PORT, on which commands
  arrive. It runs them one at a time, on that connection. Between them
  it reads what the server sends unprompted, and handles what the
  commands' responses carried and the unprompted messages that
  arrived meanwhile: it rewrites the files of each view the server
  rerendered, asking for the rerender of the views a
  'repo-files-reloaded' message names, as the clients do, and logs
  each event to FOLDER's log. Before each command, and now and then
  while idle, it releases the views nobody uses any more
  ('release_forgotten_views'): one unnamed for
  RELEASE_AFTER_SECONDS, or whose owner is gone."""

  def __init__ (self, folder, port,
                release_after_seconds = DEFAULT_RELEASE_AFTER_HOURS * 3600):
    self . folder = folder
    self . port = port
    self . release_after_seconds = release_after_seconds
    self . release_checked_at = time . time ()
    self . socket_path = os . path . join (folder, DAEMON_SOCKET_NAME)
    self . port_socket_path = port_daemon_socket_path (port)
    self . log_path = os . path . join (folder, DAEMON_LOG_NAME)
    self . connection = None
    self . listeners = [] # (LISTENING SOCKET, ITS PATH)
    self . stopping = False
    self . stopped = False

  def run (self):
    replaced_stale_sockets = [
      socket_path for socket_path, what_it_serves in [
        ( self . socket_path, f"in {self . folder}" ),
        ( self . port_socket_path, f"for port {self . port}" ) ]
      if remove_stale_daemon_socket (socket_path, what_it_serves) ]
    self . connection = DaemonConnection (self . port, self . folder, self . log)
    server_connection . RUNNING_DAEMON = self
    try:
      self . log ( f"started: process {os . getpid ()}, server port {self . port}"
                   + "" . join ( f"; replaced the socket a dead daemon left at "
                                 f"{socket_path}"
                                 for socket_path in replaced_stale_sockets ))
      self . log_startup_warnings ()
      for socket_path in ( self . socket_path, self . port_socket_path ):
        self . listeners . append (
          ( listening_unix_socket (socket_path), socket_path ))
      for signal_number in ( signal . SIGTERM, signal . SIGINT ):
        signal . signal (signal_number, self . stop_at_next_pause)
      print ( f"The daemon listens on {self . socket_path} and, for every "
              f"command for port {self . port}, on {self . port_socket_path}; "
              f"it holds the views its commands write and logs to "
              f"{self . log_path}.", flush = True )
      self . serve_until_stopped ()
    finally:
      self . shut_down ()
      server_connection . RUNNING_DAEMON = None

  def stop_at_next_pause (self, signal_number, frame):
    self . stopping = True

  def log (self, text):
    """Append TEXT to the log as one timestamped line."""
    with open (self . log_path, "a", encoding = "utf-8") as log_file:
      log_file . write ( time . strftime ("%Y-%m-%d %H:%M:%S") + " " +
                         " | " . join ( text . splitlines () ) + "\n" )

  def log_startup_warnings (self):
    """The warnings the server raised as it started, which a client
    asks for once per connection."""
    response = self . connection . request ( request_line ("server warnings") )
    require_response_type (response, "server-warnings")
    for warning in response_field (response, "warnings") or []:
      self . log ( "warning: " + sexp_to_text (warning) )

  def serve_until_stopped (self):
    while not self . stopping and not self . connection . broken:
      try:
        self . handle_waiting_messages ()
        if self . stopping or self . connection . broken:
          break
        if self . connection . buffered:
          self . read_unrequested_message ()
          continue
        if time . time () - self . release_checked_at > RELEASE_CHECK_SECONDS:
          self . release_forgotten_views ()
        readable, _, _ = select . select (
          [ self . connection . socket ] +
          [ listener for listener, _ in self . listeners ], [], [],
          DAEMON_IDLE_POLL_SECONDS )
        if self . connection . socket in readable:
          self . read_unrequested_message ()
        else:
          for listener, _ in list (self . listeners):
            if listener in readable and not self . stopping:
              self . serve_one_request (listener)
      except SkgToolError as error:
        self . log ( "error: " + str (error) )
    if self . connection . broken:
      self . log ( "error: the connection to the server is lost; the daemon stops" )

  def read_unrequested_message (self):
    """Read a message the server sent between commands: an unprompted
    one, queued with the rest."""
    payload = self . connection . read_one_message (FIRST_MESSAGE_TIMEOUT_SECONDS)
    if payload . startswith (UNPROMPTED_REPO_CHANGE_MESSAGE_START):
      self . connection . handle_unprompted_message (payload)
      return
    self . connection . observe_message (payload)
    if payload_response_type (payload) not in RERENDER_MESSAGE_TYPES:
      self . log ( "error: the server sent, unasked: " + payload [ : 300 ] )

  def serve_one_request (self, listener):
    """Read one request from a socket LISTENER accepts, and answer it.
    A connection that sends nothing asks nothing."""
    client, _ = listener . accept ()
    with client:
      try:
        client . settimeout (DAEMON_CLIENT_TIMEOUT_SECONDS)
        request_bytes = received_until_closed (client)
        if not request_bytes:
          return
        request = json . loads ( request_bytes . decode ("utf-8") )
        client . settimeout (None)
      except ( OSError, ValueError ) as error:
        self . log ( f"error: a command arrived unreadable: {error}" )
        return
      reply = self . reply_to_request (request)
      try:
        client . sendall ( json . dumps (reply) . encode ("utf-8") )
      except OSError as error:
        self . log ( f"error: could not answer a command: {error}" )

  def reply_to_request (self, request):
    """Do what REQUEST asks: stop (before answering); describe this
    daemon, as a second one asks before it refuses to start; rerender
    the held buffers of the diff view, as a commit on another
    connection asks; or run a command, '{argv, cwd, named_port,
    owner}'. A command that saved is told, after its answer, how long
    that took, the rewriting of the views it changed included, and how
    many views the daemon holds ('save_confirmation_line')."""
    received_at = time . time ()
    if request . get ("stop"):
      self . shut_down ()
      return { "stdout" : f"Stopped the daemon in {self . folder}.\n",
               "stderr" : "", "exit_code" : 0 }
    if request . get ("describe"):
      return { "stdout" : "", "stderr" : "", "exit_code" : 0,
               "process" : os . getpid (), "folder" : self . folder,
               "port" : self . port }
    if request . get ("rerender_diffView_buffers"):
      self . rerender_held_diffView_buffers ( request [ "cause" ] )
      reply = { "stdout" : "", "stderr" : "", "exit_code" : 0 }
    else:
      reply = self . reply_to_command (
        request [ "argv" ], request [ "cwd" ], request . get ("named_port"),
        request . get ("owner") )
    # Before the answer, so that the files a command's save rerendered
    # are rewritten by the time it returns, and not while its caller
    # edits them.
    self . handle_waiting_messages ()
    if self . connection . save_succeeded_in_command:
      self . connection . save_succeeded_in_command = False
      reply [ "stderr" ] += self . save_confirmation_line (
        time . time () - received_at, request . get ("owner") ) + "\n"
    return reply

  def reply_to_command (self, argv, cwd, named_port, owner):
    """Run ARGV in the folder CWD, the sender's current one, on the
    port NAMED_PORT when the sender named one, for the process OWNER
    (None when the sender has none), which owns the views it writes
    or names; return what it printed and its exit code."""
    standard_output = io . StringIO ()
    standard_error = io . StringIO ()
    description = described_command (argv)
    daemon_cwd = os . getcwd ()
    self . connection . begin_command (description, owner)
    try:
      os . chdir (cwd)
      self . name_the_view_of_a_sidecar_command (argv)
      self . release_forgotten_views ()
      with contextlib . redirect_stdout (standard_output), \
           contextlib . redirect_stderr (standard_error):
        exit_code = self . exit_code_of_command (argv, named_port, description)
    except OSError as error:
      standard_error . write ( f"skg_for_ai: the daemon cannot run in {cwd}: {error}\n" )
      exit_code = 1
    finally:
      os . chdir (daemon_cwd)
      self . connection . end_command ()
    return { "stdout" : standard_output . getvalue (),
             "stderr" : standard_error . getvalue (),
             "exit_code" : exit_code }

  def exit_code_of_command (self, argv, named_port, description):
    """Run ARGV as a command run here would run, but on the daemon's
    connection; print as it prints."""
    try:
      arguments = parse_command_line (argv)
      if arguments . command == "daemon":
        raise SkgToolError ( f"A daemon already runs in {self . folder}." )
      self . use_own_port_unless_named (arguments, named_port)
      run_command (arguments)
      return 0
    except SkgToolError as error:
      print ( "skg_for_ai: " + str (error), file = sys . stderr )
      self . log ( f"error: '{description}' failed: {error}" )
      return 1
    except SystemExit as exit_request:
      # argparse's, for '--help' or a bad command line
      return ( exit_request . code if isinstance (exit_request . code, int)
               else 0 if exit_request . code is None else 1 )
    except Exception as error:
      traceback . print_exc ()
      self . log ( f"error: '{description}' failed: {error!r}" )
      return 1

  def name_the_view_of_a_sidecar_command (self, argv):
    """When ARGV is a command on a sidecar ('save', 'extend', 'close',
    'perspective') whose view the daemon holds for those files, the
    command names that view: it is its owner's now, and its age
    starts again. Whatever is wrong with the command line or the
    sidecar, the command itself says."""
    try:
      with contextlib . redirect_stdout ( io . StringIO () ), \
           contextlib . redirect_stderr ( io . StringIO () ):
        arguments = parse_command_line (argv)
      if arguments . command not in SIDECAR_COMMANDS:
        return
      sidecar_path = sidecar_path_of ( daemon_sidecar_argument (arguments) )
      view_id = read_sidecar (sidecar_path) . get ("view_id")
    except ( SkgToolError, SystemExit, OSError, ValueError, AttributeError ):
      return
    if ( self . connection . holds_view (view_id)
         and not self . connection . holds_view_for_other_files (
           view_id, os . path . dirname ( os . path . abspath (sidecar_path) ),
           base_name_of_sidecar (sidecar_path) )):
      self . connection . name_view (view_id)

  def release_forgotten_views (self):
    """Release each held view nobody uses any more: one whose owner,
    the process that last wrote or named it, is gone, or that no
    command has named for 'release_after_seconds'. It is released as
    'close' releases it: closed on the server, its sidecar marked
    closed, its files left as they are. A view whose compact view has
    unsaved edits stays held, and the log says so once."""
    self . release_checked_at = now = time . time ()
    connection = self . connection
    alive_by_owner = {}
    def owner_is_gone (owner):
      key = ( owner [ "pid" ], owner . get ("started") )
      if key not in alive_by_owner:
        alive_by_owner [key] = process_is_alive (owner)
      return not alive_by_owner [key]
    for view_id, files_stem in connection . held_views ():
      facts = connection . facts_of_held_view (view_id)
      if facts . owner is not None and owner_is_gone (facts . owner):
        why = f"its owner, {described_process (facts . owner)}, is gone"
      elif now - facts . named_at > self . release_after_seconds:
        why = ( "no command has named it for " +
                described_duration (self . release_after_seconds) )
      else:
        continue
      described_files = connection . described_view_files (files_stem)
      if connection . unsaved_edits_of_held_view (files_stem) is not None:
        if not facts . kept_for_its_edits:
          facts . kept_for_its_edits = True
          self . log ( f"kept {described_files}: {why}, but its compact "
                       "view has unsaved edits" )
        continue
      try:
        close_view_on_server (connection, view_id)
      except SkgToolError as error:
        self . log ( f"error: releasing {described_files}: {error}" )
        continue
      connection . mark_released (files_stem)
      connection . drop_held_view (view_id)
      self . log ( f"released {described_files}: {why}" )

  def save_confirmation_line (self, seconds, owner):
    """What a command that saved is told after its answer: how long
    the save took, how many views the daemon holds, and how many of
    them are the command's owner's."""
    held = self . connection . held_views ()
    owned_count = sum (
      1 for view_id, _ in held
      if same_process ( self . connection . facts_of_held_view (view_id) . owner,
                        owner ))
    return ( f"Save succeeded in {seconds:.1f} seconds with " +
             counted_open_views ( len (held), owned_count, owner ) +
             ". Run 'describe-views' for details." )

  def described_views (self):
    """What 'describe-views' prints: the daemon, when it releases a
    view, and a line for each view it holds, the one named last first:
    its files, its owner, when a command last named it, the size of
    its full view, and whether its compact view has unsaved edits."""
    connection = self . connection
    owner = connection . command_owner
    held = sorted (
      connection . held_views (),
      key = lambda held_view :
        - connection . facts_of_held_view ( held_view [0] ) . named_at )
    owned_count = sum (
      1 for view_id, _ in held
      if same_process ( connection . facts_of_held_view (view_id) . owner, owner ))
    now = time . time ()
    lines = [
      f"The daemon for port {self . port} (process {os . getpid ()}, in "
      f"{self . folder}) holds " +
      counted_open_views ( len (held), owned_count, owner ) + "." +
      ( f" You are {described_process (owner)}." if owner is not None
        else " This command has no owner process." ),
      "It releases a view that no command has named for " +
      described_duration (self . release_after_seconds) +
      ", and one whose owner is gone, unless its compact view has "
      "unsaved edits." ]
    for view_id, files_stem in held:
      facts = connection . facts_of_held_view (view_id)
      lines . append (
        connection . described_view_files (files_stem) + ": " +
        ( "no owner" if facts . owner is None
          else "yours" if same_process (facts . owner, owner)
          else described_process (facts . owner) +
               ( "" if process_is_alive (facts . owner) else ", gone" )) +
        "; named " + described_duration ( now - facts . named_at ) + " ago; " +
        described_size_of_full_view (files_stem) +
        ( "; unsaved edits"
          if connection . unsaved_edits_of_held_view (files_stem) is not None
          else "" ))
    return "\n" . join (lines)

  def use_own_port_unless_named (self, arguments, named_port):
    """A command the daemon runs talks to the port its sender named
    (NAMED_PORT, by '--port' or SKG_PORT), else to the daemon's
    server; 'save', 'extend', 'close' and 'perspective' talk to
    their sidecar's."""
    if named_port is not None:
      arguments . port = named_port
    elif arguments . command not in SIDECAR_COMMANDS:
      arguments . port = self . port

  def handle_waiting_messages (self):
    if self . connection . waiting_messages:
      # fetched afresh for each batch, as for each command
      self . connection . herald_tables = None
    while self . connection . waiting_messages and not self . connection . broken:
      payload, cause = self . connection . waiting_messages . popleft ()
      try:
        if payload . startswith (UNPROMPTED_REPO_CHANGE_MESSAGE_START):
          self . handle_repo_files_reloaded ( parse_sexp (payload) )
        else:
          self . rewrite_rerendered_view ( parse_sexp (payload), cause )
      except SkgToolError as error:
        self . log ( "error: " + str (error) )

  def handle_repo_files_reloaded (self, message):
    """Log the counts and the warnings, and ask for the rerender of
    each view named that the daemon holds and whose compact view has
    no unsaved edits, as the clients do ('Repo files reloaded' in
    'docs/api-and-formats.org')."""
    count_clauses = repo_files_reloaded_count_clauses (message)
    warnings = [ sexp_to_text (warning)
                 for warning in response_field (message, "warnings") or [] ]
    if count_clauses:
      self . log ( "changed on disk: " + "; " . join (count_clauses) )
    for warning in warnings:
      self . log ( "warning: " + warning )
    clean_view_ids = []
    for view_id in response_field (message, "view-ids") or []:
      view_id = sexp_to_text (view_id)
      files_stem = self . connection . files_stem_of_held_view . get (view_id)
      if files_stem is None:
        continue
      if self . connection . unsaved_edits_of_held_view (files_stem) is not None:
        self . log ( f"kept {self . connection . described_view_files (files_stem)}: "
                     "files changed on disk change a node it shows, but its "
                     "compact view has unsaved edits; its save is refused if it "
                     "would write a node that changed" )
        continue
      clean_view_ids . append (view_id)
    if clean_view_ids:
      self . request_rerender (
        clean_view_ids,
        "files changed on disk" + (
          " (" + "; " . join (count_clauses + warnings) + ")"
          if count_clauses or warnings else "" ))

  def rerender_held_diffView_buffers (self, cause):
    """Ask for the rerender of every held buffer of the diff view,
    because of CAUSE."""
    diffView_ids = [ view_id for view_id in self . connection . files_stem_of_held_view
                     if view_id . startswith ("diff-view:") ]
    if diffView_ids:
      self . request_rerender (diffView_ids, cause)

  def request_rerender (self, view_ids, cause):
    """Send "rerender all views" excluding every held view but
    VIEW_IDS, and read its stream; the rerendered views wait, with
    CAUSE, among the connection's messages."""
    excluded = [ view_id for view_id in self . connection . files_stem_of_held_view
                 if view_id not in view_ids ]
    self . connection . cause = cause
    try:
      self . connection . send_line (
        "((request . \"rerender all views\")" +
        ( " (exclude-view-ids" + "" . join ( " " + quote_string (view_id)
                                             for view_id in excluded ) + ")"
          if excluded else "" ) + ")" )
      while True:
        message = parse_sexp (
          self . connection . read_message (FIRST_MESSAGE_TIMEOUT_SECONDS) )
        kind = response_type (message)
        if kind == "rerender-done":
          return
        if kind == "overPrivateText-telescope-confirmation":
          self . log ( "error: the server withholds a rerender until over-private "
                       "text is approved, which the daemon does not do: " +
                       sexp_to_text ( response_field (message, "prompt") or "" ))
    finally:
      self . connection . cause = None

  def rewrite_rerendered_view (self, message, cause):
    """Write the view MESSAGE carries over its files, unless its compact
    view has unsaved edits, and log it with CAUSE and what changed."""
    view_id = sexp_to_text ( response_field (message, "view-id") )
    files_stem = self . connection . files_stem_of_held_view . get (view_id)
    if files_stem is None:
      return
    saved_view = self . held_saved_view (view_id, files_stem)
    if saved_view is None:
      return
    described_files = self . connection . described_view_files (files_stem)
    if compact_view_has_edits (saved_view):
      self . log ( f"kept {described_files}: the server rerendered it because "
                   f"{cause}, but its compact view has unsaved edits; its save "
                   "is refused if it would write a node that changed" )
      return
    content = sexp_to_text ( response_field (message, "content") )
    sidecar = saved_view . sidecar
    written_paths = write_view_files (
      self . connection,
      RenderedView (
        view_id  = view_id,
        command  = sidecar [ "command" ],
        request  = sidecar [ "request" ],
        content  = content,
        errors   = [],
        warnings = [],
        ** perspective_fields_of_sidecar (sidecar) ),
      saved_view . directory, saved_view . base_name, sidecar [ "summary" ],
      unless_compact_differs_from = saved_view . compact_text,
      show_containers = shows_containers_of_sidecar (sidecar) )
    if written_paths is None:
      self . log ( f"kept {described_files}: the server rerendered it because "
                   f"{cause}, but its compact view was edited meanwhile; its "
                   "save is refused if it would write a node that changed" )
      return
    self . log ( f"re-rendered {described_files} because {cause}; " +
                 changed_nodes_text (saved_view . full_text, content) )

  def held_saved_view (self, view_id, files_stem):
    """The files of the held view VIEW_ID, read back; None, and the
    view closed, when they cannot be read."""
    try:
      return SavedView ( sidecar_path_of_files_stem (files_stem) )
    except ( OSError, ValueError ) as error:
      self . log ( f"error: the files of "
                   f"{self . connection . described_view_files (files_stem)} "
                   f"cannot be read ({error}); the daemon closes its view" )
      close_view_on_server (self . connection, view_id)
      self . connection . forget_view (view_id)
      return None

  def shut_down (self):
    """Close every held view, marking its sidecar closed, then the
    connection and the sockets."""
    if self . stopped:
      return
    self . stopped = True
    self . stopping = True
    released_count = 0
    if self . connection is not None:
      for view_id, files_stem in list (
          self . connection . files_stem_of_held_view . items () ):
        try:
          if not self . connection . broken:
            close_view_on_server (self . connection, view_id)
          mark_sidecar_closed ( sidecar_path_of_files_stem (files_stem) )
        except ( SkgToolError, OSError, ValueError ) as error:
          self . log ( f"error: releasing "
                       f"{self . connection . described_view_files (files_stem)}: "
                       f"{error}" )
        released_count += 1
      self . connection . files_stem_of_held_view . clear ()
      self . connection . facts_by_held_view . clear ()
      self . connection . disconnect ()
    for listener, socket_path in self . listeners:
      listener . close ()
      if os . path . lexists (socket_path):
        os . remove (socket_path)
    self . listeners = []
    self . log ( f"stopped: released {released_count} "
                 f"view{'' if released_count == 1 else 's'}" )

def counted_open_views (held_count, owned_count, owner):
  """'14 open views, 9 of them yours'; without an OWNER, the count
  alone."""
  counted = f"{held_count} open view{'' if held_count == 1 else 's'}"
  if owner is None:
    return counted
  if held_count == 1:
    return counted + ( ", yours" if owned_count == 1 else ", not yours" )
  return counted + f", {owned_count} of them yours"

def described_duration (seconds):
  """SECONDS as a count of the largest unit that fits: '12 hours', '5
  minutes', '40 seconds'."""
  for unit, unit_seconds in [ ( "hour", 3600 ), ( "minute", 60 ) ]:
    if seconds >= unit_seconds:
      count = seconds / unit_seconds
      text = f"{count:.1f}" . rstrip ("0") . rstrip (".")
      return f"{text} {unit}{'' if text == '1' else 's'}"
  count = int (seconds)
  return f"{count} second{'' if count == 1 else 's'}"

def described_size_of_full_view (files_stem):
  """The size of the full view of FILES_STEM, as '84 KB'."""
  try:
    size = os . stat ( files_stem + ".full.org" ) . st_size
  except OSError:
    return "its full view is gone"
  return f"{max (1, round (size / 1024))} KB"

def files_signature (files_stem):
  """What tells whether the three files of FILES_STEM changed, without
  reading them: each one's size and modification time. None when one
  is missing."""
  try:
    stats = [ os . stat (files_stem + suffix)
              for suffix in ( ".full.org", ".compact.org", ".view.json" ) ]
  except OSError:
    return None
  return tuple ( ( file_stat . st_size, file_stat . st_mtime_ns )
                 for file_stat in stats )

def signature_is_settled (signature):
  """Whether every file of SIGNATURE was last modified long enough ago
  that a later modification must change its modification time
  (UNSETTLED_FILE_SECONDS)."""
  newest_ns = max ( modified_ns for _, modified_ns in signature )
  return time . time_ns () - newest_ns > UNSETTLED_FILE_SECONDS * 10 ** 9

class CleanFilesMemory:
  """Which views' files were read and found to hold no unsaved edits:
  each by its 'files_signature' then, so that the files are read
  again only once that differs. What was read of files modified
  within UNSETTLED_FILE_SECONDS is not remembered."""
  def __init__ (self):
    self . clean_signature_of_files = {} # {FILES STEM: SIGNATURE}

  def says_clean (self, files_stem):
    """Whether FILES_STEM's files are as they were when last
    remembered clean."""
    signature = files_signature (files_stem)
    return ( signature is not None
             and self . clean_signature_of_files . get (files_stem) == signature )

  def remember_clean (self, files_stem, signature):
    """FILES_STEM's files, whose signature was SIGNATURE before they
    were read, held no unsaved edits."""
    if signature is not None and signature_is_settled (signature):
      self . clean_signature_of_files [files_stem] = signature
    else:
      self . forget (files_stem)

  def forget (self, files_stem):
    self . clean_signature_of_files . pop (files_stem, None)

class HeldViewFacts:
  """What the daemon knows of a view it holds, beside its files: the
  process that owns it (None when it has none), when a command last
  wrote or named it, and whether the log already says it is kept only
  for its unsaved edits."""
  def __init__ (self, owner, named_at):
    self . owner = owner
    self . named_at = named_at
    self . kept_for_its_edits = False

def listening_unix_socket (socket_path):
  """A socket listening at SOCKET_PATH. It is bound under a temporary
  name in the same folder and then renamed, so the socket's name
  exists only once it listens."""
  folder = os . path . dirname (socket_path) or "."
  temporary_name = ( "." + os . path . basename (socket_path) + "." +
                     str ( os . getpid () ))
  temporary_path = os . path . join (folder, temporary_name)
  listener = socket . socket ( socket . AF_UNIX, socket . SOCK_STREAM )
  try:
    if os . path . lexists (temporary_path):
      os . remove (temporary_path)
    in_folder ( folder, lambda : listener . bind (temporary_name) )
    listener . listen (16)
    os . rename (temporary_path, socket_path)
  except BaseException:
    listener . close ()
    raise
  return listener

def remove_stale_daemon_socket (socket_path, what_it_serves):
  """Remove the daemon socket a dead daemon left at SOCKET_PATH, and say
  whether there was one. A socket a daemon answers on is refused: one
  daemon holds a folder's views, and one takes a port's commands.
  WHAT_IT_SERVES ('in FOLDER', 'for port PORT') says which."""
  try:
    mode = os . lstat (socket_path) . st_mode
  except FileNotFoundError:
    return False
  if not stat . S_ISSOCK (mode):
    raise SkgToolError ( f"{socket_path} exists and is not a socket." )
  try:
    running = daemon_reply (socket_path, { "describe" : True })
  except ConnectionRefusedError:
    os . remove (socket_path)
    return True
  except FileNotFoundError:
    return False
  raise SkgToolError (
    f"A daemon already runs {what_it_serves}: process {running [ 'process' ]}, "
    f"started with '--out-dir {running [ 'folder' ]} --port {running [ 'port' ]}'; "
    f"stop it with 'daemon --stop --out-dir {running [ 'folder' ]}'." )

def payload_response_type (payload):
  match = RESPONSE_TYPE_PATTERN . match (payload)
  return match . group (1) if match else None

def described_command (argv):
  """ARGV as the log names a command: each path by its last part."""
  return " " . join ( os . path . basename (token) if os . sep in token else token
                      for token in argv )

# ============================================================
# What a rerender changed, as the log says it
# ============================================================

def changed_nodes_text (old_full_text, new_full_text):
  """What a rerender changed, node by node, for the log: each node new
  to the view, gone from it, or changed in its title, body or
  metadata (its relationships, among others), by title."""
  old = node_renderings_by_gnid (old_full_text)
  new = node_renderings_by_gnid (new_full_text)
  descriptions = (
    [ "new " + quoted_title ( new [gnid] . title )
      for gnid in new if gnid not in old ] +
    [ "gone " + quoted_title ( old [gnid] . title )
      for gnid in old if gnid not in new ] +
    [ quoted_title ( new [gnid] . title ) + " changed: " +
      ", " . join ( changed_parts_of_rendering ( old [gnid], new [gnid] ))
      for gnid in new
      if gnid in old and changed_parts_of_rendering ( old [gnid], new [gnid] ) ])
  if not descriptions:
    return "no node changed"
  shown = descriptions [ : LOGGED_CHANGED_NODES_LIMIT ]
  hidden_count = len (descriptions) - len (shown)
  return "; " . join (shown) + (
    f"; and {hidden_count} more" if hidden_count else "" )

NodeRendering = collections . namedtuple (
  "NodeRendering", [ "title", "body", "metadata_text" ] )

def node_renderings_by_gnid (full_text):
  """{GNID: NodeRendering} of the first occurrence of each node in a
  full view, its metadata without the viewnode ID."""
  renderings = {}
  current_gnid = None
  body_lines = []
  def finish ():
    if current_gnid is not None:
      renderings [current_gnid] = renderings [current_gnid] . _replace (
        body = "\n" . join (body_lines) )
  for line in parse_full_view (full_text):
    if not line . is_headline:
      body_lines . append ( line . text )
      continue
    finish ()
    body_lines = []
    gnid = ( headline_gnid ( line . metadata )
             if line . metadata is not None
             and headline_kind ( line . metadata ) == "node" else None )
    current_gnid = gnid if gnid is not None and gnid not in renderings else None
    if current_gnid is not None:
      renderings [current_gnid] = NodeRendering (
        line . title, "",
        re . sub ( r'\(vnid [0-9a-z]+\) ?', "", line . metadata_text ))
  finish ()
  return renderings

def changed_parts_of_rendering (old, new):
  return ( ( [ "title, was " + quoted_title ( old . title ) ]
             if old . title != new . title else [] ) +
           ( [ "body" ] if old . body != new . body else [] ) +
           ( [ "metadata" ] if old . metadata_text != new . metadata_text else [] ))

def quoted_title (title):
  return "'" + title + "'"

# ============================================================
# The daemon's connection, and the views it holds
# ============================================================

class DaemonConnection (SkgConnection):
  """The daemon's connection, kept until the daemon stops. It holds
  every view written on it, wherever its files are, each view ID for
  one set of files, which it knows by their stem: their folder's real
  path joined to their base name. Of each it also knows its owner and
  when a command last named it ('HeldViewFacts'). The messages that carry a rerendered view, and the
  unprompted ones, wait among 'waiting_messages' for the daemon to
  handle between commands; the warnings of save results and rerender
  streams are logged as they are read."""

  def __init__ (self, port, folder, log):
    super () . __init__ (port)
    self . folder = folder
    self . log = log
    self . files_stem_of_held_view = {}
    self . facts_by_held_view = {} # {VIEW ID: HeldViewFacts}
    self . clean_files_memory = CleanFilesMemory ()
    self . command_owner = None # the process the running command belongs to
    self . runs_a_command = False
    self . save_succeeded_in_command = False
    self . views_written_by_command = set ()
    self . waiting_messages = collections . deque () # (PAYLOAD, CAUSE)
    self . cause = None # why the server rerenders what it sends now
    self . broken = False # whether a response was cut off or the server left

  def close (self):
    """A command's close leaves the daemon's connection open."""
    pass

  def disconnect (self):
    self . socket . close ()

  def receive_more (self):
    try:
      super () . receive_more ()
    except ( SkgServerQuietError, SkgConnectionClosedError ):
      self . broken = True
      raise

  def holds_views_it_writes (self):
    return True

  def holds_view (self, view_id):
    return view_id in self . files_stem_of_held_view

  def held_views (self):
    return list ( self . files_stem_of_held_view . items () )

  def facts_of_held_view (self, view_id):
    """The HeldViewFacts of VIEW_ID; a view held without any is the
    running command's, if one runs, and named now."""
    if view_id not in self . facts_by_held_view:
      self . facts_by_held_view [view_id] = HeldViewFacts (
        self . command_owner if self . runs_a_command else None,
        time . time () )
    return self . facts_by_held_view [view_id]

  def name_view (self, view_id):
    """A command names the held view VIEW_ID: it is the command's
    owner's now, and its age starts again."""
    self . facts_by_held_view [view_id] = HeldViewFacts (
      self . command_owner, time . time () )

  def drop_held_view (self, view_id):
    """Hold VIEW_ID no more; return the stem of its files, or None."""
    self . facts_by_held_view . pop (view_id, None)
    files_stem = self . files_stem_of_held_view . pop (view_id, None)
    if files_stem is not None:
      self . clean_files_memory . forget (files_stem)
    return files_stem

  def unsaved_edits_of_held_view (self, files_stem):
    """The SavedView of FILES_STEM when its compact view has unsaved
    edits; None when it has none, or its files cannot be read. That it
    has none is remembered ('CleanFilesMemory'), and the files are
    read again only once they change, so that a save does not parse
    every view the daemon holds."""
    if self . clean_files_memory . says_clean (files_stem):
      return None
    signature = files_signature (files_stem)
    self . clean_files_memory . forget (files_stem)
    try:
      saved_view = SavedView ( sidecar_path_of_files_stem (files_stem) )
    except ( OSError, ValueError ):
      return None
    if compact_view_has_edits (saved_view):
      return saved_view
    self . clean_files_memory . remember_clean (files_stem, signature)
    return None

  def held_views_with_unsaved_edits (self):
    return [ saved_view for saved_view in (
               self . unsaved_edits_of_held_view (files_stem)
               for _, files_stem in self . held_views () )
             if saved_view is not None ]

  def note_save_succeeded (self):
    self . save_succeeded_in_command = True

  def holds_view_for_other_files (self, view_id, directory, base_name):
    held_files_stem = self . files_stem_of_held_view . get (view_id)
    return ( held_files_stem is not None
             and held_files_stem != view_files_stem (directory, base_name) )

  def files_stem_of_view (self, view_id):
    """The stem of the files that show the held view VIEW_ID, or None."""
    return self . files_stem_of_held_view . get (view_id)

  def note_view_written (self, view_id, out_dir, base_name):
    """Hold VIEW_ID for the files BASE_NAME, written into OUT_DIR; a
    command that writes them names the view ('name_view'). A
    view ID shows one set of files, and a set of files one view: a
    later view under the same view ID releases the earlier files
    (their sidecar is marked closed), and a later view written over
    the same files closes the earlier view."""
    files_stem = view_files_stem (out_dir, base_name)
    self . views_written_by_command . add (view_id)
    if self . runs_a_command:
      # The daemon's own rewrite of a view the server rerendered names
      # nothing: only a command's writing says the view is in use.
      self . name_view (view_id)
    previous_files_stem = self . files_stem_of_held_view . get (view_id)
    if previous_files_stem == files_stem:
      return
    if previous_files_stem is not None:
      self . mark_released (previous_files_stem)
      self . log ( f"released {self . described_view_files (previous_files_stem)}: "
                   f"its view ID now shows {self . described_view_files (files_stem)}" )
    for other_view_id, other_files_stem in list (
        self . files_stem_of_held_view . items () ):
      if other_files_stem == files_stem and other_view_id != view_id:
        close_view_on_server (self, other_view_id)
        self . drop_held_view (other_view_id)
    self . files_stem_of_held_view [view_id] = files_stem
    self . log ( f"holding {self . described_view_files (files_stem)} "
                 f"(view ID {view_id})" )

  def forget_view (self, view_id):
    files_stem = self . drop_held_view (view_id)
    if files_stem is not None:
      self . log ( "closed " + self . described_view_files (files_stem) )

  def release_view_to_reopen (self, view_id):
    """Close the held view VIEW_ID, which a command is about to open
    again; its files are no longer held until the command writes the
    new view."""
    close_view_on_server (self, view_id)
    self . mark_released ( self . drop_held_view (view_id) )

  def mark_released (self, files_stem):
    """Mark the sidecar of FILES_STEM closed, if it is still there."""
    try:
      mark_sidecar_closed ( sidecar_path_of_files_stem (files_stem) )
    except ( OSError, ValueError ):
      pass

  def described_view_files (self, files_stem):
    """How the log names a view's files: by base name in the daemon's
    folder, by stem elsewhere."""
    return ( os . path . basename (files_stem)
             if os . path . dirname (files_stem) == self . folder
             else files_stem )

  def log_event (self, text):
    self . log (text)

  def log_view_event (self, verb, directory, base_name, suffix = ""):
    self . log ( verb + " " + self . described_view_files (
      view_files_stem (directory, base_name) ) + suffix )

  def handle_unprompted_message (self, payload):
    self . waiting_messages . append (( payload, None ))

  def other_views_text (self, saved_view_id):
    """Every held view but SAVED_VIEW_ID, as the clients list their
    other buffers ('skg--other-view-buffer-snapshots'): one whose
    compact view has unsaved edits is dirty, its baseline the full view
    and its current text the buffer its save would send; the server
    refuses a save that would change what a dirty view shows. One
    whose files cannot be read is left clean: the daemon closes it
    when it next rewrites it. Only a view whose files changed since
    they were last found clean is read ('unsaved_edits_of_held_view')."""
    entries = []
    for view_id, files_stem in self . files_stem_of_held_view . items ():
      if view_id == saved_view_id:
        continue
      saved_view = self . unsaved_edits_of_held_view (files_stem)
      if saved_view is None:
        entries . append ( "((view-id " + quote_string (view_id) + ") (dirty false))" )
        continue
      entries . append (
        "((view-id " + quote_string (view_id) + ") (dirty true) (baseline (present "
        + quote_string (saved_view . full_text) + ")) (current "
        + quote_string ( current_buffer_of_edited_view (saved_view) ) + "))" )
    return "(" + " " . join (entries) + ")"

  def observe_message (self, payload):
    kind = payload_response_type (payload)
    if kind in RERENDER_MESSAGE_TYPES:
      self . waiting_messages . append ((
        payload, self . cause or "the server rerendered it unasked" ))
    elif kind in ( "save-result", "rerender-done" ):
      for warning in response_field (
          parse_sexp (payload), "warnings" ) or []:
        self . log ( "warning: " + sexp_to_text (warning) )

  def begin_command (self, description, owner):
    self . command_owner = owner
    self . runs_a_command = True
    self . save_succeeded_in_command = False
    self . views_written_by_command . clear ()
    self . herald_tables = None # fetched afresh, once per command, as on a command's own connection
    self . cause = f"of '{description}' on the daemon's connection"

  def end_command (self):
    """Drop the waiting rerenders of the views the command itself
    wrote: it wrote them from what it read."""
    self . waiting_messages = collections . deque (
      ( payload, cause ) for payload, cause in self . waiting_messages
      if not ( payload_response_type (payload) in RERENDER_MESSAGE_TYPES
               and sexp_to_text ( response_field (
                     parse_sexp (payload), "view-id" ))
                   in self . views_written_by_command ))
    self . views_written_by_command . clear ()
    self . cause = None
    self . runs_a_command = False

def view_files_stem (directory, base_name):
  """The real path of DIRECTORY joined to BASE_NAME: what names a
  view's three files wherever they are reached from."""
  return os . path . join ( os . path . realpath (directory), base_name )
