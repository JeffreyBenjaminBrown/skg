"""Who a command belongs to: the process that owns the views it
writes through a daemon ('owner_of_this_command'), and whether such
a process still lives ('process_is_alive'). The daemon releases the
views of an owner that is gone ('daemon', "Which views it goes on
holding" in the README). Processes are read from '/proc'; where the
system has none, a command has an owner only when its environment
names one."""

import os

from server_connection import SkgToolError

# Names a process the owner of the views a command writes, by its
# process ID, in place of the one 'owner_of_this_command' would find.
OWNER_ENVIRONMENT_VARIABLE = "SKG_FOR_AI_OWNER"
# The programs a command is run by, or through, that end with the
# command or soon after it: shells, and the wrappers that start one
# program. Their life says nothing of whether the views are still
# wanted, so an owner is sought above them.
SHELLS_AND_COMMAND_WRAPPERS = frozenset ([
  "sh", "bash", "dash", "zsh", "fish", "ksh", "csh", "tcsh", "ash",
  "busybox", "timeout", "env", "nohup", "setsid", "nice", "ionice",
  "time", "stdbuf", "xargs", "sudo", "flock" ])
# The states '/proc' gives a process that has ended: a zombie, and
# dead.
ENDED_PROCESS_STATES = ( "Z", "X" )
# The first process, which every process descends from and which
# never ends: it owns nothing.
FIRST_PROCESS_ID = 1

def owner_of_this_command ():
  """The process that owns the views this command writes or names:
  '{"pid", "started", "name"}', or None when it has none. It is the
  process OWNER_ENVIRONMENT_VARIABLE names, else the nearest ancestor
  of this command that is neither a shell nor a wrapper that starts
  one program: an agent's harness, a terminal, a program that runs
  the tool. A command typed into a shell that the first process
  started has no owner."""
  named = os . environ . get (OWNER_ENVIRONMENT_VARIABLE)
  if named:
    if not ( named . isascii () and named . isdigit () ):
      raise SkgToolError (
        f"{OWNER_ENVIRONMENT_VARIABLE} must be a process ID, not {named!r}." )
    return process_identity ( int (named) )
  process_id = os . getppid ()
  while process_id > FIRST_PROCESS_ID:
    facts = process_facts (process_id)
    if facts is None:
      return None
    if facts [ "name" ] not in SHELLS_AND_COMMAND_WRAPPERS:
      return { "pid" : process_id, "started" : facts [ "started" ],
               "name" : facts [ "name" ] }
    process_id = facts [ "parent" ]
  return None

def process_identity (process_id):
  """'{"pid", "started", "name"}' of PROCESS_ID, as far as the system
  says: where it cannot say when the process started, or what it is
  called, those are None."""
  facts = process_facts (process_id) or {}
  return { "pid" : process_id, "started" : facts . get ("started"),
           "name" : facts . get ("name") }

def process_facts (process_id):
  """'{"parent", "started", "name"}' of the process PROCESS_ID, from
  '/proc/PROCESS_ID/stat': its parent's process ID, when it started
  (in the system's clock ticks since it booted, which tells it from a
  later process given the same ID) and its program's name. None when
  no such process runs (one that has ended, and whose parent has not
  yet asked how, runs no more), or the system has no '/proc'."""
  try:
    with open ( f"/proc/{process_id}/stat", encoding = "utf-8",
                errors = "replace" ) as stat_file:
      stat_text = stat_file . read ()
  except OSError:
    return None
  # The name stands in parentheses and may itself hold spaces and
  # parentheses; the fields after its last ')' are plain.
  name_start = stat_text . find ("(")
  name_end = stat_text . rfind (")")
  fields_after_name = stat_text [ name_end + 1 : ] . split ()
  if ( name_start < 0 or name_end < 0 or len (fields_after_name) < 20
       or fields_after_name [0] in ENDED_PROCESS_STATES ):
    return None
  return { "name"    : stat_text [ name_start + 1 : name_end ],
           "parent"  : int ( fields_after_name [1] ),
           "started" : int ( fields_after_name [19] ) }

def process_is_alive (identity):
  """Whether the process IDENTITY names still runs: one of its
  process ID exists, and started when IDENTITY's did. Where the
  system cannot say when (no '/proc'), whether a process of that ID
  takes a signal."""
  if identity . get ("started") is not None:
    facts = process_facts ( identity [ "pid" ] )
    return facts is not None and facts [ "started" ] == identity [ "started" ]
  try:
    os . kill ( identity [ "pid" ], 0 )
  except ProcessLookupError:
    return False
  except PermissionError:
    return True
  return True

def same_process (identity, other):
  return ( identity is not None and other is not None
           and identity [ "pid" ] == other [ "pid" ]
           and identity . get ("started") == other . get ("started") )

def described_process (identity):
  """How the tool names a process: 'process 123 (claude)'."""
  return ( f"process {identity [ 'pid' ]}" +
           ( f" ({identity [ 'name' ]})" if identity . get ("name") else "" ))
