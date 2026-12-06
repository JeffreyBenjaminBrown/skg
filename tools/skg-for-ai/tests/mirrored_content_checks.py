"""The checks of 'test_skg_for_ai.py' on the tenth scratch server,
over the data of the mirrored-content integration test: 'forest
mirroredContent', and what a save accepts and refuses in the two
folders it draws ('docs/follows.org', "Mirrored content, in one
folder"), the folder of what you keep elsewhere among them: a member
removed is hidden, the preview and the save printing the hide."""

import os
import shutil

from harness import (
  REPO_ROOT, CaseFailure, compact_line_starting, edit_compact,
  read_compact, read_file, require_equal, require_save_succeeds,
  require_tool_run, run_save, skg_list )

# ============================================================
# The data of the mirrored-content integration test: x, in owned
# skgrepo "main", follows N, contains a and hides w; p, in "main",
# contains v; N, in foreign skgrepo "theirs", contains a, y, w and v;
# T, in "theirs", follows N and contains z; y has a body and a child yc.
# So x's followed-and-followers folder lists N and T, and its mirrored-content folder
# first the folder of what x hides, with w, then the folder of what you
# keep elsewhere, with v (p keeps it; its containers folder names N and
# p), then z and y, in reverse priority order: one author's mirrors in
# the followed-and-followers folder's order, each read bottom up, so N's y stands last,
# next to a, x's content.
# ============================================================

MIRRORED_CONTENT_DATA = os . path . join (
  REPO_ROOT, "tests", "integration", "mirrored-content", "data" )
BASE_NAME = "forest-mirroredContent_x"
X_WITH_THE_FOLDERS = (
  "* x ⟨0a C1 K1 H1 ⌂:main⟩\n"
  "** ⟨0q Its mirrors are these.⟩\n"
  "*** N ⟨0r ☮ C1/4 2bK ⌂:theirs⟩\n"
  "*** T ⟨0s ☮ C1/ K1 ⌂:theirs⟩\n"
  "** ⟨0t Its mirrors contain these.⟩\n"
  "*** ⟨0u b hides these, which its mirrors contain.⟩\n"
  "**** w ⟨0v ☮ 1/C cH ⌂:theirs folded⟩\n"
  "*** ⟨0w ☮ Its mirrors contain these, and you keep them elsewhere.⟩\n"
  "**** v ⟨0x ☮ 1/2C ⌂:theirs folded⟩\n"
  "***** ⟨0y ☮ These also contain it.⟩\n"
  "****** N ⟨0z ☮ C4b 2K folded⟩\n"
  "****** p ⟨1a ☮ Cb ⌂:main folded⟩\n"
  "*** z ⟨1b ☮ 1/C ⌂:theirs⟩\n"
  "*** y ⟨1c ☮B 1/C1 ⌂:theirs⟩\n"
  "** a ⟨0p 1/2aC ⌂:theirs⟩\n" )

def copy_mirrored_content_fixture (data_root):
  """The integration test's data, with a config naming its owned
  skgrepo and its foreign one."""
  for folder in ( "main", "theirs" ):
    shutil . copytree ( os . path . join (MIRRORED_CONTENT_DATA, folder),
                        os . path . join (data_root, folder) )
  with open ( os . path . join (data_root, "skgconfig.toml"), "w",
              encoding = "utf-8" ) as config_file:
    config_file . write (
      'tantivy_folder = ".index.tantivy"\nport = 0\ntiming_log = false\n'
      'beep_when_server_becomes_available = false\n\n'
      '[[repos]]\nname = "main"\npath = "main"\n\n'
      '[[repos]]\nname = "theirs"\npath = "theirs"\nforeign = true\n' )

def failures_of_mirrored_content (scratch, data_root):
  context = { "scratch"   : scratch,
              "data_root" : data_root,
              "main_repo" : os . path . join (data_root, "main") }
  for case in [ check_forest_draws_both_folders,
                check_editable_on_the_folder_refused,
                check_relRepo_on_a_member_refused,
                check_a_removed_member_previewed_as_hidden,
                check_a_member_kept_elsewhere_removed_refused,
                check_a_member_moved_under_x_integrated,
                check_a_removed_member_hidden ]:
    try:
      case (context)
    except CaseFailure as failure:
      return [ case . __name__ + ": " + str (failure) ]
  return []

def fresh_forest (context, name):
  """'forest mirroredContent x' into a folder of its own, NAME."""
  folder = os . path . join ( context [ "scratch" ], "mirrored-content", name )
  require_tool_run ([ "forest", "mirroredContent", "x", "--out-dir", folder,
                      "--no-summary" ])
  return folder

def headlines (folder):
  """The compact view's headline lines, its comment lines left out."""
  return "" . join ( line + "\n"
                     for line in read_compact (folder, BASE_NAME) . split ("\n")
                     if line . startswith ("*") )

def every_skg_file (context):
  """{PATH: TEXT} of every '.skg' file of the data root."""
  files = {}
  for folder, _, names in os . walk ( context [ "data_root" ] ):
    for name in names:
      if name . endswith (".skg"):
        files [ os . path . join (folder, name) ] = read_file (
          os . path . join (folder, name) )
  return files

def append_word (folder, start, word):
  """Write WORD at the end of the handle of the compact headline that
  starts with START; its line number in the compact view."""
  line = compact_line_starting (folder, start, BASE_NAME)
  edit_compact ( folder, [ ( line, line [ : -1 ] + " " + word + "⟩" ) ],
                 BASE_NAME )
  return read_compact (folder, BASE_NAME) . split ("\n") . index (
    line [ : -1 ] + " " + word + "⟩" ) + 1

def require_refused (completed, error_text, context, files_before):
  """The save exited 1, printing ERROR_TEXT, and left every '.skg' file
  as it was."""
  if completed . returncode != 1 or error_text not in completed . stdout:
    raise CaseFailure (
      f"the save printed {completed . stdout!r}, {completed . stderr!r}, "
      f"exit {completed . returncode}" )
  require_equal ( "the files after the refused save",
                  every_skg_file (context), files_before )

def check_forest_draws_both_folders (context):
  """'forest mirroredContent x' draws, after x's followed-and-followers folder, whose
  members are write-protected and bare, the mirrored-content folder,
  last among x's folders: first in it the folder of what x hides, with
  w, then the folder of what you keep elsewhere, with v and its
  containers folder, then z and y, write-protected, each with its home
  herald, y next to a. The save that asks for it writes nothing."""
  files_before = every_skg_file (context)
  folder = fresh_forest (context, "drawn")
  require_equal ( "the view", headlines (folder), X_WITH_THE_FOLDERS )
  require_equal ( "the files after 'forest mirroredContent'",
                  every_skg_file (context), files_before )

def check_editable_on_the_folder_refused (context):
  """'editable' on the folder's handle is refused, as on any folder,
  before the save."""
  folder = fresh_forest (context, "editable-folder")
  line_number = append_word ( folder, "** ⟨0t ", "editable" )
  require_refused (
    run_save (folder, "--yes"),
    f"Error: ⟨0t⟩ on line {line_number} of the compact view carries 'editable', but "
    "is not a node occurrence; only a node takes it.",
    context, every_skg_file (context) )

def check_relRepo_on_a_member_refused (context):
  """'relRepo:NAME' on a member is refused before the save: the
  folder's membership is derived, and no record of it exists to
  move."""
  folder = fresh_forest (context, "relRepo")
  line_number = append_word ( folder, "*** y ⟨1c ", "relRepo:main" )
  require_refused (
    run_save (folder, "--yes"),
    f"Error: ⟨1c⟩ on line {line_number} of the compact view carries "
    "'relRepo:main', "
    "but stands in a mirroredContentFolder, whose membership is derived "
    "from the mirrors' contents, the note's hides and where you keep what "
    "they contain: no record of it exists to move.",
    context, every_skg_file (context) )

HIDES_Z = (
  "Hides 'z' from 'x', as content of 'T'. If you moved 'z' into another "
  "view rather than deleting it, unhide it: open a mirror holding it in "
  "the followed-and-followers folder of 'x' for editing, and move 'z' out of the folder of "
  "what 'x' hides in that mirror." )

def check_a_removed_member_hidden (context):
  """A member's handle removed, saved with '--yes': x hides it, the
  save prints the hide, and the redrawn folder lists it among what x
  hides, no more among the novel members."""
  folder = fresh_forest (context, "removed")
  line = compact_line_starting (folder, "*** z ⟨", BASE_NAME)
  edit_compact ( folder, [ ( line + "\n", "" ) ], BASE_NAME )
  completed = require_save_succeeds (folder)
  if HIDES_Z not in completed . stdout:
    raise CaseFailure ( "the save does not print the hide:\n" + completed . stdout )
  require_equal ( "x's hides", skg_list (context, "x", "hides"), [ "w", "z" ] )
  view = read_compact (folder, BASE_NAME)
  if "**** z ⟨" not in view or "*** z ⟨" in view . replace ("**** z ⟨", ""):
    raise CaseFailure ( "z does not stand among what x hides alone:\n" + view )

def check_a_removed_member_previewed_as_hidden (context):
  """The same, previewed (no '--yes'): the preview prints the hide the
  save would write, and writes nothing."""
  folder = fresh_forest (context, "removed-preview")
  line = compact_line_starting (folder, "*** z ⟨1b ", BASE_NAME)
  edit_compact ( folder, [ ( line + "\n", "" ) ], BASE_NAME )
  files_before = every_skg_file (context)
  completed = run_save (folder)
  if completed . returncode != 0 or HIDES_Z not in completed . stdout:
    raise CaseFailure (
      f"the preview printed {completed . stdout!r}, {completed . stderr!r}, "
      f"exit {completed . returncode}" )
  require_equal ( "the files after the preview", every_skg_file (context), files_before )

def check_a_member_moved_under_x_integrated (context):
  """A member moved directly under x is integrated: x contains it, and
  the redrawn folder no longer lists it."""
  folder = fresh_forest (context, "integrated")
  line = compact_line_starting (folder, "*** y ⟨1c ", BASE_NAME)
  edit_compact ( folder, [ ( line + "\n", "" ),
                           ( "** a ⟨0p 1/2aC ⌂:theirs⟩\n",
                             "** a ⟨0p 1/2aC ⌂:theirs⟩\n" + line [ 1 : ] + "\n" ) ],
                 BASE_NAME )
  require_save_succeeds (folder)
  require_equal ( "x's content", skg_list (context, "x", "contains"),
                  [ "a", "y" ] )
  if "*** y ⟨" in read_compact (folder, BASE_NAME):
    raise CaseFailure ( "the redrawn folder still lists y:\n"
                        + read_compact (folder, BASE_NAME) )

def check_a_removed_member_refused_in_the_preview (context):
  """The same, previewed (no '--yes'): the preview prints the server's
  refusal and ends saying nothing was saved, inviting no '--yes', which
  the server would refuse the same."""
  folder = fresh_forest (context, "removed-preview")
  line = compact_line_starting (folder, "*** z ⟨1b ", BASE_NAME)
  edit_compact ( folder, [ ( line + "\n", "" ) ], BASE_NAME )
  completed = run_save (folder)
  require_refused (
    completed,
    "The server would refuse this save:\nServer error: NOTHING WAS SAVED",
    context, every_skg_file (context) )
  if "'z' left the mirrored-content folder of 'x'." not in completed . stdout:
    raise CaseFailure ( "the preview does not name z:\n" + completed . stdout )
  if "--yes" in completed . stdout + completed . stderr:
    raise CaseFailure ( "the refused preview invites '--yes':\n"
                        + completed . stdout + completed . stderr )

def check_a_member_kept_elsewhere_removed_refused (context):
  """v's handle removed from the folder of what you keep elsewhere,
  with what stands under it, saved with '--yes', is refused by the
  server: that folder only shows where you keep it. Nothing is
  written."""
  folder = fresh_forest (context, "kept-removed")
  lines = [ compact_line_starting (folder, start, BASE_NAME)
            for start in [ "**** v ⟨0x ", "***** ⟨0y ", "****** N ⟨0z ",
                           "****** p ⟨1a " ] ]
  edit_compact ( folder, [ ( "\n" . join (lines) + "\n", "" ) ], BASE_NAME )
  require_refused (
    run_save (folder, "--yes"),
    "'v' left the folder of the mirrored content of 'x' you keep "
    "elsewhere. That folder only shows where you keep what its mirrors "
    "contain; nothing in it is saved. Change it where you keep it.",
    context, every_skg_file (context) )
