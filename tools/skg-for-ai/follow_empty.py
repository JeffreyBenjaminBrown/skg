"""'follow-empty': follows a note into a new note of yours with its title
and body, containing and hiding nothing, so that the note's content
stands under it in the new note's followed-and-followers folder, and writes the new
note's view; printing first what it would do."""

from sexp import sexp_to_text
from server_connection import (
  SkgToolError, connect_to_server, request_line, response_field,
  response_text_field, response_type )
from save import refuse_while_held_views_have_edits
from views import (
  fetch_single_root_view, release_view, require_view_has_headlines,
  write_view_files )
from view_commands import base_name_for

def command_follow_empty (arguments):
  """Send "follow-empty" for ID into the owned skgrepo '--into', as the
  Emacs command 'skg-follow-empty' does: the server writes a new note
  that follows ID, with its title and body, and contains and hides
  nothing, then rerenders the views that show ID. Without '--yes' it
  asks the server what it would do, and writes nothing. With '--yes'
  it then writes the new note's view as 'view' does, named by default
  'view_ID', so the edit-and-save loop continues from it. Without
  '--into' the server's refusal names the choices and the one the follow
  operation would suggest. Like the clients, it refuses while a view
  the daemon holds has unsaved edits."""
  fields = [ ( "id", arguments . id ) ]
  if arguments . into is not None:
    fields . append (( "into", arguments . into ))
  if not arguments . yes:
    fields . append (( "preview", "true" ))
  connection = connect_to_server (arguments . port)
  written_paths = []
  try:
    if arguments . yes:
      refuse_while_held_views_have_edits ( connection, "the empty follower" )
    response = connection . request_then_rerender_stream (
      request_line ( "follow-empty", *fields ))
    if response_type (response) != "follow-empty":
      raise SkgToolError (
        "The server refused: " + response_text_field (response, "content") )
    refusal = response_field (response, "refusal")
    if refusal is not None:
      raise SkgToolError ( "Nothing was written: " + sexp_to_text (refusal) +
                           follow_empty_choices_text (response) )
    if arguments . yes:
      follow_id = response_text_field (response, "follow-id")
      connection . log_event ( "made an empty follower " + follow_id +
                               " of " + arguments . id )
      view = fetch_single_root_view (
        connection, follow_id, arguments . show_overPrivateText )
      require_view_has_headlines (view)
      view . command = "view"
      written_paths = write_view_files (
        connection, view, arguments . out_dir,
        arguments . name or base_name_for ( "view", follow_id ),
        not arguments . no_summary )
      release_view (connection, view . view_id)
  finally:
    connection . close ()
  if arguments . yes:
    print ( "Server: made the empty follower " + follow_id + "." )
  else:
    print ( "Not written. The empty follower would do this; run again with '--yes':" )
  for line in response_field (response, "lines") or []:
    print ( sexp_to_text (line) )
  for path in written_paths:
    print (path)

def follow_empty_choices_text (response):
  """The skgrepos a refusal offers, and the one suggested, as a
  sentence, or ""."""
  skgrepos = response_field (response, "choose-skgrepo")
  if not skgrepos:
    return ""
  suggested = response_field (response, "suggested-skgrepo")
  return ( " Run again with '--into' one of: " +
           ", " . join ( sexp_to_text (s) for s in skgrepos ) +
           ( f" (the follow operation would suggest {sexp_to_text (suggested)})"
             if suggested is not None else "" ) + "." )
