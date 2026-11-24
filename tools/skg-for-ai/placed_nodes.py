"""Placed nodes, for a save: each headline ending in '⟨node:ID⟩' given
the ID and title the server has for ID ('resolve_placed_nodes'), and
whether it asks for an editable view ('assign_placed_view_requests');
also a merge's acquiree, looked up as a placed node is
('resolve_merge_acquirees')."""

from full_view import headline_gnid, headline_kind, metadata_has_atom
from compact_view import fetch_link_statuses_of_ids
from edited_compact_view import compact_handle_text

# ============================================================
# Placing an existing node: a headline ending in '⟨node:ID⟩'
# ============================================================

def resolve_placed_nodes (connection, edited):
  """Give each placed node of the edited outline the ID and the title
  the server has for it, as the link annotations ask: 'link statuses',
  then 'titles by ids'. The save needs the title: a write-protected
  occurrence whose title differs from the graph's refuses the save.
  Return an error line per placed node the graph lacks, the skgrepo
  restriction hides, or whose title the server does not give."""
  placed = [ headline for headline in edited if headline . is_placed () ]
  if not placed:
    return []
  statuses = fetch_link_statuses_of_ids (
    connection, list ( dict . fromkeys (
      headline . placed_node_id for headline in placed )) )
  errors = []
  for headline in placed:
    where = ( compact_handle_text (headline) + " on line " +
              f"{headline . compact_line_number} of the compact view" )
    entry = statuses . get ( headline . placed_node_id )
    if entry is None or entry [ "status" ] == "missing":
      errors . append ( f"Error: {where} names no node of the graph." )
    elif entry [ "status" ] != "resolved":
      errors . append (
        f"Error: {where} names a node the skgrepo restriction hides." )
    elif entry . get ("title") is None:
      errors . append (
        f"Error: {where} names a node whose title the server does not "
        "give yet (its search index may lag a save by a moment); try again." )
    else:
      headline . placed_pid = entry [ "pid" ]
      headline . placed_title = entry [ "title" ]
  return errors

def resolve_merge_acquirees (connection, edited):
  """Give each headline whose handle carries 'merge:ID' the title the
  server has for the acquiree ID, as 'resolve_placed_nodes' asks;
  return an error line per acquiree the graph lacks or the skgrepo
  restriction hides."""
  merging = [ headline for headline in edited if headline . merge_acquiree () ]
  if not merging:
    return []
  statuses = fetch_link_statuses_of_ids (
    connection, list ( dict . fromkeys (
      headline . merge_acquiree () for headline in merging )) )
  errors = []
  for headline in merging:
    where = ( f"⟨{headline . handle}⟩ on line {headline . compact_line_number} "
              "of the compact view" )
    entry = statuses . get ( headline . merge_acquiree () )
    if entry is None or entry [ "status" ] == "missing":
      errors . append ( f"Error: {where} carries 'merge:"
                        f"{headline . merge_acquiree ()}', which names no node "
                        "of the graph." )
    elif entry [ "status" ] != "resolved":
      errors . append ( f"Error: {where} carries 'merge:"
                        f"{headline . merge_acquiree ()}', which names a node "
                        "the skgrepo restriction hides." )
    else:
      headline . merge_title = entry . get ("title")
  return errors

def assign_placed_view_requests (edited, headline_of_handle):
  """Each resolved placed node asks for an editable view unless the
  rebuilt buffer already holds an editable occurrence of its node, or
  one that asks to be made editable: a buffer holds at most one, as
  'skg--buffer-has-editable-occurrence-p' in 'elisp/skg-linkstack.el'
  checks before a paste. Placed nodes are taken in order, so of two
  placements of one node the first asks."""
  for index, headline in enumerate (edited):
    if headline . is_placed () and headline . placed_pid is not None:
      headline . placed_requests_editable = not buffer_holds_editable_occurrence (
        edited, headline_of_handle, headline . placed_pid, index )

def buffer_holds_editable_occurrence (edited, headline_of_handle, pid,
                                      except_index):
  """Whether a headline of the edited outline but EXCEPT_INDEX is, or
  asks to become, an editable occurrence of the node PID."""
  for index, headline in enumerate (edited):
    if index == except_index:
      continue
    if headline . is_placed ():
      if headline . placed_pid == pid and headline . placed_requests_editable:
        return True
      continue
    view_line = ( headline_of_handle . get ( headline . handle )
                  if headline . handle is not None else None )
    if ( view_line is None or view_line . metadata is None
         or headline_kind ( view_line . metadata ) != "node"
         or headline_gnid ( view_line . metadata ) != pid ):
      continue
    if ( not metadata_has_atom ( view_line . metadata, "writeProtected" )
         or "editable" in headline . view_request_words () ):
      return True
  return False
