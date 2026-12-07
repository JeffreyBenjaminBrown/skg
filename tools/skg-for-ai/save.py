"""'save': 'command_save' and what it does with an edited outline.
It rebuilds the full buffer, reports the changes it would make,
places existing nodes, predicts follows, stops on retyped headlines,
answers the server's questions and writes the view the server
rerenders. Four modules beside it hold parts of that:
'placed_nodes' (a headline ending in '⟨node:ID⟩', and a merge's
acquiree), 'follow_prediction' (the followers the report says the save
makes), 'retyped_headlines' (a new headline whose title is, or
resembles, a removed one's) and 'save_dialogue' (the save sent, the
server's questions answered, its rerender written). Also what other
commands need of a save:
'register_view_by_saving_it_unchanged', 'compact_view_has_edits',
'refuse_while_held_views_have_edits'."""

import os
import re

from sexp import Symbol, render_sexp, top_level_elements_with_offsets
from server_connection import (
  SkgConnection, SkgToolError, connect_to_server, response_field,
  response_type )
from full_view import METADATA_PARTS, headline_node_repo
from compact_view import fetch_repo_ownership
from views import (
  load_saved_view, metadata_text_with_part, perspective_of_sidecar,
  require_port_of_sidecar )
from edited_compact_view import (
  MERGE_WORD_PREFIX, NEW_NODE_HANDLE_WORD, RELREPO_WORD_PREFIX,
  REPO_WORD_PREFIX, VIEW_REQUEST_TOKENS, WRITE_PROTECT_SUBTREE_REQUEST,
  compact_handle_text, edit_request_part_of_word, edited_outline,
  handle_bracket_title_error_lines, handle_error_lines,
  outline_of_full_view, word_parameter )
from outline_words import (
  OutlineWordCheck, descendant_indices, described_handle, edit_request_text,
  outline_word_check, processed_request_text, unmarked_leaf_count )
from retyped_headlines import (
  give_new_headlines_their_removed_handles, retyped_headline_error_lines,
  reworded_headline_pairs, reworded_question_lines )
from save_dialogue import (
  print_save_preview, send_save_and_write_its_rerender, server_supports )
from placed_nodes import (
  assign_placed_view_requests, resolve_merge_acquirees, resolve_placed_nodes )
from follow_prediction import PredictedFollows, predicted_follows

# What a client asks before a processed gesture that unmarks more
# than one leaf ('skg--processed-wide-unmark-question' in
# 'elisp/skg-processed.el').
WIDE_UNMARK_QUESTION = (
  "Unmarking this node processed will unmark every contributing "
  "decision. You might discard a lot of hard-won information. Continue?" )

def command_save (arguments):
  """Rebuild the full buffer from the edited compact view and print the
  changes it makes. With '--yes', and when the report finds no bad
  handle, no retyped headline and no unanswered question whether a new
  headline rewords a removed one (see "Retyped headlines" in the
  README), send the save (naming the buffer of the diff view, for
  one), print the server's answer and write its re-rendered view over
  the three files. The save carries the full view as its baseline,
  so the server refuses it if a node it would write changed since
  the view was drawn. A refused save leaves the files as they were.
  Without '--yes', the report ends with what the server says the save
  would hide and stop hiding, which it infers and no edit shows: the
  save is sent as a preview, which writes nothing ('print_save_preview').
  A placed node ('⟨node:ID⟩') takes its title from the server. When
  the save follows, the report says so; the server then answers with a
  follow confirmation, which the save prints and approves, as the
  clients' approval does, if it follows only what the report said. The
  server's other questions are printed, and answered as the command
  line says ('answer_save_question'): each answer sends the same save
  again, carrying it and the earlier ones. A save whose rerender the
  server withholds, as it does under a skgrepo restriction when that
  would show text from overPrivateText telescopes, has been written:
  '--show-overPrivateText' releases the rerender by asking for it, as
  the clients do ('release_withheld_save_rerender'), and never sends
  the save again."""
  saved_view = load_saved_view (arguments . view_files)
  require_port_of_sidecar (arguments . port, saved_view . sidecar)
  if NEW_NODE_HANDLE_WORD in saved_view . headline_of_handle:
    raise SkgToolError (
      f"The full view has a headline whose viewnode ID is "
      f"'{NEW_NODE_HANDLE_WORD}', which the compact view reads as the mark "
      "of a new node; view a smaller part of the graph." )
  edited = edited_outline (saved_view)
  original = outline_of_full_view (saved_view . parsed_view)
  report_head = (
    "Changes in " + os . path . basename (saved_view . compact_path) +
    ", against " + os . path . basename (saved_view . full_path) +
    " (view ID " + saved_view . sidecar [ "view_id" ] + "):" )
  title_errors = handle_bracket_title_error_lines (
    edited, saved_view . headline_of_handle )
  if title_errors:
    # Refused before connecting: such a title may already have been
    # misread, so nothing else in the report could be trusted.
    print (report_head)
    for line in title_errors:
      print (line)
    raise SkgToolError (
      "Nothing was saved: some titles hold a handle's bracket; see above." )
  connection = connection_for_saved_view (saved_view)
  try:
    report = save_report (connection, saved_view, edited, original, arguments)
    print (report_head)
    for line in report . error_lines + (
        report . change_lines + report . note_lines if report . change_lines
        else [] if report . error_lines
        else report . note_lines + [ "No changes." ] ):
      print (line)
    if report . error_lines:
      raise SkgToolError (
        "Nothing was saved: some handles are in error; see above." )
    if not report . change_lines:
      print ( "Nothing to save." )
      return
    if report . question_lines:
      print ( "Not saved. Answer the questions with '--keep-ids' or "
              "'--all-new', or on each new headline (its removed handle, or "
              "'⟨new⟩'), and run again with '--yes' to save." )
      if arguments . yes:
        raise SkgToolError (
          "Nothing was saved: the report asks whether new headlines reword "
          "removed ones; '--yes' does not answer that." )
      return
    buffer_text = rebuilt_full_buffer (
      edited, saved_view . headline_of_handle, saved_view . full_text )
    if not arguments . yes:
      if server_supports (connection, "save preview"):
        if print_save_preview ( connection . save_buffer (
            saved_view . sidecar [ "view_id" ], buffer_text,
            saved_view . full_text,
            saved_view . sidecar [ "request" ] . get ("buffer"), None,
            perspective_of_sidecar (saved_view . sidecar),
            preview = True ) [-1] ):
          raise SkgToolError (
            "Nothing was saved: the server would refuse this save; "
            "see above." )
      else:
        print ( "The server is too old to say what the save would hide; "
                "the save's answer will say what it hid." )
      print ( "Not saved. Run again with '--yes' to save." )
      return
    written_paths = send_save_and_write_its_rerender (
      connection, saved_view, buffer_text, arguments, report . follows )
  finally:
    connection . close ()
  for path in written_paths:
    print (path)

class SaveReport:
  """What 'save_report' finds in an edited compact view. 'error_lines'
  stop the save. 'change_lines' are the changes, then the followers
  ('follows', a 'PredictedFollows') and the questions; none when there are
  errors. 'question_lines' ask whether new headlines reword removed
  ones, and stop the save until answered. 'note_lines' say what the
  handles' words leave out."""
  def __init__ (self, error_lines, change_lines, question_lines,
                note_lines, follows):
    self . error_lines = error_lines
    self . change_lines = change_lines
    self . question_lines = question_lines
    self . note_lines = note_lines
    self . follows = follows

def save_report (connection, saved_view, edited, original, arguments):
  """Read EDITED, the edited compact view's outline, against ORIGINAL,
  the full view's: its errors, its changes, the followers it would make and
  the questions it raises, as a 'SaveReport'. It completes EDITED as
  the save needs it: a placed node's title and request, and with
  '--keep-ids' the removed handles of new headlines that reword
  removed ones. A placed node and a merge's acquiree are looked up
  on CONNECTION."""
  ownership = fetch_repo_ownership (connection)
  errors = handle_error_lines (edited, saved_view . headline_of_handle)
  word_check = ( OutlineWordCheck () if errors else outline_word_check (
    edited, saved_view . headline_of_handle, ownership ))
  errors = ( errors or word_check . error_lines
             or resolve_placed_nodes (connection, edited)
             or resolve_merge_acquirees (connection, edited)
             or retyped_headline_error_lines (
                  edited, original, saved_view . headline_of_handle ))
  assign_placed_view_requests (edited, saved_view . headline_of_handle)
  reworded_pairs = [] if errors else reworded_headline_pairs (edited, original)
  if arguments . keep_ids:
    give_new_headlines_their_removed_handles (edited, reworded_pairs)
  questions = (
    [] if arguments . keep_ids or arguments . all_new
    else reworded_question_lines (
           edited, reworded_pairs, saved_view . headline_of_handle ))
  changes = [] if errors else change_report_lines (
    edited, original, saved_view . headline_of_handle )
  follows = PredictedFollows () if errors else predicted_follows (
    edited, original, saved_view . headline_of_handle, ownership,
    arguments . follow_into )
  errors = errors + follows . error_lines
  changes = [] if errors else changes + follows . lines + questions
  return SaveReport ( error_lines = errors, change_lines = changes,
                      question_lines = questions,
                      note_lines = word_check . note_lines, follows = follows )

def register_view_by_saving_it_unchanged (connection, saved_view, refusal):
  """Save SAVED_VIEW's full view back unchanged, as the view it is (a
  buffer of the diff view, one drawn from a skgrepo's perspective), which
  writes nothing and leaves CONNECTION's server holding the view: a
  request that works on a held view can then follow. Return the save's
  answer; raise REFUSAL, with the server's errors, when the server
  refuses it, as it does when a node the view shows changed since it
  was drawn."""
  sidecar = saved_view . sidecar
  terminal = connection . save_buffer (
    sidecar [ "view_id" ], saved_view . full_text, saved_view . full_text,
    sidecar [ "request" ] . get ("buffer"),
    perspective = perspective_of_sidecar (sidecar) ) [-1]
  if ( response_type (terminal) != "save-result"
       or not isinstance ( response_field (terminal, "content"), str )
       or isinstance ( response_field (terminal, "content"), Symbol )):
    raise SkgToolError (
      refusal + " The server said: " + " " . join (
        response_field (terminal, "errors") or [ render_sexp (terminal) ] ))
  return terminal

def compact_view_has_edits (saved_view):
  """Whether the compact view differs from its full view in anything a
  save would send: a bad handle, a change, a request word."""
  edited = edited_outline (saved_view)
  return bool (
    handle_error_lines (edited, saved_view . headline_of_handle)
    or change_report_lines (
         edited, outline_of_full_view (saved_view . parsed_view),
         saved_view . headline_of_handle ))

def current_buffer_of_edited_view (saved_view):
  """The buffer a save of SAVED_VIEW's edited compact view would send,
  as far as the nodes it names go: what a client's dirty buffer holds.
  A placed node keeps its typed title; the words of 'subtree' are not
  given below. A compact view whose handles are in error has no such
  buffer, and is refused, naming it."""
  edited = edited_outline (saved_view)
  if handle_error_lines (edited, saved_view . headline_of_handle):
    raise SkgToolError (
      f"The held view {saved_view . compact_path} has edits in error, so the "
      "save cannot tell the server what it would change; fix them (its "
      "'save' says how), or 'close' it." )
  for headline in edited:
    if headline . is_placed ():
      headline . placed_pid = headline . placed_node_id
      headline . placed_title = headline . title
  return rebuilt_full_buffer (
    edited, saved_view . headline_of_handle, saved_view . full_text )

def connection_for_saved_view (saved_view):
  """The connection on which to save or extend SAVED_VIEW: the
  daemon's, when one runs this command and talks to the sidecar's
  server, unless it holds the sidecar's view ID for other files (a
  later view under the same view ID), in which case a connection of
  the command's own, as without a daemon."""
  port = saved_view . sidecar [ "port" ]
  connection = connect_to_server (port)
  if connection . holds_view_for_other_files (
      saved_view . sidecar [ "view_id" ], saved_view . directory,
      saved_view . base_name ):
    return SkgConnection (port)
  return connection

def refuse_while_held_views_have_edits (connection, what):
  """Refuse WHAT while a view CONNECTION holds has unsaved edits, as
  the clients refuse a request whose rerender would replace an unsaved
  buffer. A command's own connection holds none."""
  for saved_view in connection . held_views_with_unsaved_edits ():
    raise SkgToolError (
      f"Nothing was sent: {saved_view . compact_path} has unsaved edits, "
      f"which {what} would rerender away; save them, or undo them, first." )

# ============================================================
# Rebuilding the full buffer
# ============================================================

def rebuilt_full_buffer (edited, headline_of_handle, full_text):
  """Each headline at its edited level and title, with the metadata of
  the full-view headline its handle names, plus the '(editRequest ...)'
  its handle's tokens ask for; a headline without a handle bare, which
  the save reads as a new node; bodies as edited."""
  lines = []
  for headline in edited:
    lines . append ( rebuilt_headline_line (headline, headline_of_handle) )
    lines += headline . body
  text = "\n" . join (lines)
  return text + "\n" if full_text . endswith ("\n") else text

def rebuilt_headline_line (headline, headline_of_handle):
  stars = "*" * headline . level
  if headline . is_placed ():
    return stars + " " + placed_node_metadata_text (headline) + " " + (
      headline . placed_title )
  metadata_text = (
    None if headline . handle is None
    else headline_of_handle [ headline . handle ] . metadata_text )
  if metadata_text is None and headline . repo_words ():
    # a new headline given its home skgrepo, as 'skg-request-repo' gives
    # a headline without metadata ('skg--populate-minimal-node-metadata')
    metadata_text = "(skg node (skgRepos (nodeRepo " + word_parameter (
      headline . repo_words () [0] ) + ")))"
    return stars + " " + metadata_text + " " + headline . title
  if metadata_text is None:
    return stars + " " + headline . title
  if headline . repo_words ():
    metadata_text = metadata_text_with_nodeRepo (
      metadata_text, word_parameter ( headline . repo_words () [0] ))
  if "detach" in headline . claim_words ():
    metadata_text = metadata_text_with_part (
      metadata_text, "noClaim", metadata_parts_following ("noClaim") )
  if "attach" in headline . claim_words ():
    metadata_text = metadata_text_without_atom (metadata_text, "noClaim")
  view_requests = view_requests_text (headline)
  if view_requests:
    metadata_text = metadata_text_with_part (
      metadata_text, view_requests, metadata_parts_following ("viewRequests") )
  request = edit_request_text (
    headline, headline_of_handle [ headline . handle ] )
  if request:
    metadata_text = metadata_text_with_part (
      metadata_text, request, metadata_parts_following ("editRequest") )
  return ( stars + " " + metadata_text +
           ( " " + headline . title if headline . title else "" ))

def metadata_parts_following (part_name):
  """The names of the parts of '(skg ...)' the server writes after
  PART_NAME ('parts' in 'shared/metadata-fields.json'), a part
  written there going before the first of them that is present."""
  return tuple ( METADATA_PARTS [ METADATA_PARTS . index (part_name) + 1 : ] )

def metadata_text_with_nodeRepo (metadata_text, skgrepo):
  """METADATA_TEXT with its home skgrepo '(nodeRepo ...)' SKGREPO."""
  if re . search ( r'\(nodeRepo [^()\s]+\)', metadata_text ):
    return re . sub ( r'\(nodeRepo [^()\s]+\)', "(nodeRepo " + skgrepo + ")",
                      metadata_text, count = 1 )
  return metadata_text_with_part (
    metadata_text, "(skgRepos (nodeRepo " + skgrepo + "))",
    metadata_parts_following ("skgRepos") )

def metadata_text_without_atom (metadata_text, atom):
  """METADATA_TEXT without the bare atom ATOM at its top level."""
  for element_start, element in top_level_elements_with_offsets (metadata_text):
    if isinstance (element, Symbol) and element == atom:
      return ( metadata_text [ : element_start ] +
               metadata_text [ element_start + len (atom) : ] . lstrip (" ") )
  return metadata_text

def placed_node_metadata_text (headline):
  """The metadata the clients' 'skg-paste-node' writes
  ('skg--insert-node-from-entry' in 'elisp/skg-linkstack.el'): the ID,
  'writeProtected', and an editable-view request unless the buffer
  already holds an editable occurrence of the node."""
  return ( "(skg node (gnid " + headline . placed_pid + ") writeProtected" +
           ( " (viewRequests editableView)"
             if headline . placed_requests_editable else "" ) + ")" )

def view_requests_text (headline):
  """The '(viewRequests ...)' HEADLINE's tokens ask for, or None."""
  requests = [ ( WRITE_PROTECT_SUBTREE_REQUEST
                 if word == "write-protect" and headline . asks_subtree ()
                 else request )
               for word, request in VIEW_REQUEST_TOKENS
               if word in headline . view_request_words () ]
  return "(viewRequests " + " " . join (requests) + ")" if requests else None

# ============================================================
# The report of changes
# ============================================================

def change_report_lines (edited, original, headline_of_handle):
  """One line per change, by kind: the requests the handles' words ask
  for ('request_report_lines'), removals, moves, reorderings, new
  headlines, placed nodes, repeated handles, titles, then a count of
  changed bodies."""
  original_index_of_handle = { headline . handle : index
                               for index, headline in enumerate (original) }
  first_edited_index_of_handle = {}
  repeated_indices = []
  for index, headline in enumerate (edited):
    if headline . handle is None:
      continue
    if headline . handle in first_edited_index_of_handle:
      repeated_indices . append (index)
    else:
      first_edited_index_of_handle [ headline . handle ] = index
  def described (handle):
    return described_handle (handle, headline_of_handle)
  def edited_parent_key (index):
    """The parent's handle; ('new', INDEX) for a new parent; None at
    the top level."""
    parent = edited [index] . parent
    if parent is None:
      return None
    return ( edited [parent] . handle if edited [parent] . handle is not None
             else ( "new", parent ))
  def original_parent_key (index):
    parent = original [index] . parent
    return None if parent is None else original [parent] . handle
  def place (key):
    if key is None:
      return "the top level"
    if isinstance (key, tuple):
      return "under the new headline '" + edited [ key [1] ] . title + "'"
    return "under " + described (key)
  def edited_place (index):
    """Where the edited headline at INDEX stands, as the report says it."""
    key = edited_parent_key (index)
    return "at the top level" if key is None else place (key)
  def depth_below_parent (outline, index):
    parent = outline [index] . parent
    return outline [index] . level - (
      0 if parent is None else outline [parent] . level )
  def removal_lines ():
    removed_handles = { headline . handle for headline in original
                        if headline . handle not in first_edited_index_of_handle }
    lines = []
    for index, headline in enumerate (original):
      if ( headline . handle not in removed_handles
           or original_parent_key (index) in removed_handles ):
        continue
      removed_below = sum (
        1 for descendant in descendant_indices (original, index)
        if original [descendant] . handle in removed_handles )
      lines . append (
        "Removed: " + described (headline . handle) + ", from " +
        place ( original_parent_key (index) ) +
        ( f" (and {removed_below} headline"
          f"{'' if removed_below == 1 else 's'} below it)"
          if removed_below else "" ) + "." )
    return lines
  def move_lines ():
    lines = []
    for handle, index in first_edited_index_of_handle . items ():
      original_index = original_index_of_handle [handle]
      old_key = original_parent_key (original_index)
      new_key = edited_parent_key (index)
      if new_key != old_key:
        lines . append ( "Moved: " + described (handle) + ", from " +
                         place (old_key) + " to " + place (new_key) + "." )
      elif ( depth_below_parent (edited, index)
             != depth_below_parent (original, original_index) ):
        lines . append (
          "Moved: " + described (handle) +
          f", from level {original [original_index] . level} to level "
          f"{edited [index] . level}, still " + place (new_key) + "." )
    return lines
  def reorder_lines ():
    """A parent's kept children are the headlines under it in both the
    original and the edit. Each outline is read once, its kept
    children gathered by parent: asking every headline of both for
    each parent took seven seconds on a view of 6,400 headlines."""
    old_order_of_parent = {}
    for index, headline in enumerate (original):
      parent_key = original_parent_key (index)
      if ( headline . handle in first_edited_index_of_handle
           and edited_parent_key ( first_edited_index_of_handle [
                 headline . handle ] ) == parent_key ):
        old_order_of_parent . setdefault ( parent_key, [] ) . append (
          headline . handle )
    new_order_of_parent = {}
    for handle, index in first_edited_index_of_handle . items ():
      parent_key = edited_parent_key (index)
      if original_parent_key ( original_index_of_handle [handle] ) == parent_key:
        new_order_of_parent . setdefault ( parent_key, [] ) . append (handle)
    lines = []
    for parent_key in [ None ] + [ headline . handle for headline in original ]:
      if parent_key is not None and parent_key not in first_edited_index_of_handle:
        continue
      if ( old_order_of_parent . get ( parent_key, [] )
           != new_order_of_parent . get ( parent_key, [] ) ):
        lines . append (
          "Reordered: " + ( "the top-level headlines" if parent_key is None
                            else "the children of " + described (parent_key) )
          + "." )
    return lines
  def new_lines ():
    lines = []
    for index, headline in enumerate (edited):
      if headline . handle is not None or headline . is_placed ():
        continue
      body_lines = len (headline . body)
      lines . append (
        "New: " + ( "'" + headline . title + "'" if headline . title
                    else "an untitled headline" ) +
        ", " + edited_place (index) +
        ( f" (with a {body_lines}-line body)" if body_lines else "" ) + "." )
    return lines
  def placed_lines ():
    return [
      "Placed: " + compact_handle_text (headline) + " '" +
      headline . report_title () + "', " +
      edited_place (index) +
      ( ", write-protected, since the view already holds an editable "
        "occurrence of it"
        if headline . placed_pid is not None
        and not headline . placed_requests_editable else "" ) + "."
      for index, headline in enumerate (edited)
      if headline . is_placed () ]
  def repeated_lines ():
    return [ "Repeated: " + described ( edited [index] . handle ) + ", again " +
             edited_place (index) +
             ": a second occurrence of the same node."
             for index in repeated_indices ]
  def title_and_body_lines ():
    lines = []
    changed_bodies = []
    for handle, index in first_edited_index_of_handle . items ():
      old = original [ original_index_of_handle [handle] ]
      if edited [index] . title != old . title:
        lines . append ( f"Title: ⟨{handle}⟩ '{old . title}' → "
                         f"'{edited [index] . title}'." )
      if edited [index] . body != old . body:
        changed_bodies . append (handle)
    if changed_bodies:
      lines . append (
        f"Bodies changed: {len (changed_bodies)} (" +
        ", " . join ( f"⟨{handle}⟩" for handle in changed_bodies ) + ")." )
    return lines
  return ( request_report_lines (edited, headline_of_handle, described)
           + removal_lines () + move_lines () + reorder_lines ()
           + new_lines () + placed_lines () + repeated_lines ()
           + title_and_body_lines () )

def request_report_lines (edited, headline_of_handle, described):
  """The requests the handles' words ask for, by kind, each naming its
  headline through DESCRIBED; then, when the 'unprocessed' requests unmark
  more than one leaf, the question a client asks before such a
  gesture."""
  handled_headlines = [ headline for headline in edited
                        if headline . handle is not None ]
  def parent_text (headline):
    parent = headline . parent
    if parent is None:
      return "the top level"
    if edited [parent] . handle is not None:
      return described ( edited [parent] . handle )
    if edited [parent] . is_placed ():
      return compact_handle_text ( edited [parent] )
    return "the new headline '" + edited [parent] . title + "'"
  def with_word (word):
    return [ headline for headline in handled_headlines
             if word in headline . words () ]
  def with_word_prefix (prefix):
    return [ ( headline, word ) for headline in handled_headlines
             for word in headline . words () if word . startswith (prefix) ]
  lines = []
  for word, label, suffix in [
      ( "delete", "Delete", ", from the graph" ),
      ( "restoreNode", "Restore node", ", as HEAD has it" ),
      ( "restoreRel", "Restore membership", ", as HEAD has it" ),
      ( "stripAttribution", "Strip attribution",
        ": it no longer records the note it was followed from" ) ]:
    lines += [ label + ": " + described (headline . handle) + suffix + "."
               for headline in with_word (word) ]
  for headline, word in with_word_prefix (MERGE_WORD_PREFIX):
    acquiree = word_parameter (word)
    lines . append (
      "Merge: " + described (headline . handle) + " acquires ⟨node:" + acquiree
      + "⟩" + ( " '" + headline . merge_title + "'"
                if headline . merge_title is not None else "" )
      + ", as '(merge " + acquiree + ")': a nodeMerge makes the two one node, "
      "this one, with the relationships of both." )
  for headline, word in with_word_prefix (RELREPO_WORD_PREFIX):
    lines . append (
      "relRepo: " + described (headline . handle) + ", as '(relRepo " +
      word_parameter (word) + ")': its relationship to " +
      parent_text (headline) + " is recorded in '" + word_parameter (word) + "'." )
  for word, effect in [ ( "noSearchMatching", "no longer matches searches" ),
                        ( "searchMatching", "matches searches again" ) ]:
    lines += [ "Search matching: " + described (headline . handle) + ", as '" +
               edit_request_part_of_word (word) + "': the node " + effect + "."
               for headline in with_word (word) ]
  for headline, word in with_word_prefix (REPO_WORD_PREFIX):
    lines . append (
      "Repo: " + described (headline . handle) + ", from '" +
      str ( headline_node_repo (
        headline_of_handle [ headline . handle ] . metadata )) +
      "' to '" + word_parameter (word) + "': the node's home skgrepo moves." )
  lines += [ "Editable: " + described (headline . handle) +
             ", as '(viewRequests editableView)': the save makes it this "
             "view's editable occurrence of its node."
             for headline in with_word ("editable") ]
  lines += [ "Write-protect: " + described (headline . handle) +
             ( ", as '(viewRequests writeProtectedSubtreeView)': after saving "
               "the edits, the save makes it and every occurrence of its content "
               "subtree write-protected."
               if headline . asks_subtree () else
               ", as '(viewRequests writeProtectedView)': after saving its "
               "edits, the save makes it write-protected." )
             for headline in with_word ("write-protect") ]
  lines += [ "Detach: " + described (headline . handle) + ", from " +
             parent_text (headline) + ", as 'noClaim': the save takes it out "
             "of its parent's list, and the view still shows it."
             for headline in with_word ("detach") ]
  lines += [ "Attach: " + described (headline . handle) + ", to " +
             parent_text (headline) + ": the save puts it in its parent's list."
             for headline in with_word ("attach") ]
  for word, label in [ ( "processed", "Processed" ), ( "unprocessed", "Unprocessed" ) ]:
    for headline in handled_headlines:
      if headline . processed_words () != [ word ]:
        continue
      text = processed_request_text (
        headline, headline_of_handle [ headline . handle ] )
      lines . append ( label + ": " + described (headline . handle) +
                       ( ", as '" + text + "'." if text else
                         ", naming nothing on the headline itself." ))
  unmarked = sum ( unmarked_leaf_count (
                     headline, headline_of_handle [ headline . handle ] )
                   for headline in handled_headlines )
  if unmarked > 1:
    lines . append (
      f"Question: this unmarks {unmarked} changes. " + WIDE_UNMARK_QUESTION +
      " Saving with '--yes' answers yes." )
  return lines
