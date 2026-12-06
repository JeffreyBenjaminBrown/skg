"""Follow prediction, for a save's report: which nodes an edited compact
view follows, and where their clones go ('predicted_follows', a
'PredictedFollows'), as the server will detect them."""

from full_view import headline_gnid, headline_node_repo, metadata_has_atom
from views import node_occurrence_metadata
from outline_words import described_handle

# ============================================================
# Following: an edit of a foreign node, or the word 'follow'
# ============================================================

class PredictedFollows:
  """What the report says a save follows: 'error_lines' that stop it,
  'lines' a 'Follow:' line per follow, 'gnids' the ID of each node it
  follows, and 'clone_skgrepo', the owned skgrepo a clone goes to when
  the server leaves the choice to the client (None when no choice
  can be made: no skgrepo is owned, or several are and
  '--follow-into' names none)."""
  def __init__ (self):
    self . error_lines = []
    self . lines = []
    self . gnids = []
    self . clone_skgrepo = None

def predicted_follows (edited, original, headline_of_handle, ownership,
                     follow_into):
  """The followers the edited compact view asks for, as the server detects
  them ('apply_foreign_policy' in 'server/from_text/validate.rs'): an
  editable occurrence of a foreign node whose title, body or content
  differs from the full view's, and a node whose handle carries
  'follow', as the clients' 'skg-follow-node' marks one. OWNERSHIP is
  {SKGREPO: OWNED}; FOLLOW_INTO the '--follow-into' skgrepo or None. A
  'follow' may stand beside other edits, as in the clients: the clone
  is the node as it was last saved, and the edits go to the node. An
  edit of a write-protected occurrence of a
  foreign node is an error: the server refuses a changed title,
  ignores a body, and claims nothing for a child there, so it follows
  nothing; making it editable first ('editable', then a save) is the
  gesture, as 'docs/follows.org' says. Only an occurrence in content
  position (a root, or a node's child) follows: a member of a folder
  does not, and a foreign member as such of a followed-and-followers folder (a followee
  or follower as such), whose content is shown in part, takes no edit
  of its title or body."""
  follows = PredictedFollows ()
  original_index_of_handle = { headline . handle : index
                               for index, headline in enumerate (original) }
  seen_handles = set ()
  for index, headline in enumerate (edited):
    if headline . handle is None or headline . handle in seen_handles:
      continue
    seen_handles . add ( headline . handle )
    metadata = node_occurrence_metadata (headline_of_handle, headline . handle)
    if metadata is None:
      continue
    described = described_handle ( headline . handle, headline_of_handle )
    gnid = headline_gnid (metadata)
    if "follow" in headline . view_request_words ():
      follows . lines . append (
        f"Follow: {described}, by request: a new clone of it follows it." )
      follows . gnids . append (gnid)
      continue
    skgrepo = headline_node_repo (metadata)
    if ( ownership . get (skgrepo) is not False
         or not in_content_position (edited, index, headline_of_handle) ):
      continue
    write_protected = metadata_has_atom (metadata, "writeProtected")
    changed = changed_parts_of_node_occurrence (
      edited, index, original, original_index_of_handle [ headline . handle ],
      headline_of_handle, write_protected )
    if not changed:
      continue
    if write_protected:
      follows . error_lines . append (
        f"Error: {described}, of the foreign skgrepo '{skgrepo}', is "
        f"write-protected, and its {' and ' . join (changed)} changed. A "
        "write-protected occurrence saves nothing of its own, so this would "
        "follow nothing. To follow it, undo the edit, write 'editable' in its "
        "handle and save; then edit it and save again." )
      continue
    follows . lines . append (
      f"Follow: {described}, of the foreign skgrepo '{skgrepo}', whose "
      f"{' and ' . join (changed)} changed: the edit goes to a new clone of "
      "it, which follows it; the original stays as it is." )
    follows . gnids . append (gnid)
  if not follows . lines:
    return follows
  settle_clone_skgrepo (follows, ownership, follow_into)
  return follows

def settle_clone_skgrepo (follows, ownership, follow_into):
  """Set 'follows . clone_skgrepo', the owned skgrepo the clones of FOLLOWERS
  go to: FOLLOW_INTO if it names an owned one, else the one skgrepo this
  server owns. Where neither settles it, add an error line; where one
  does, a line saying which, and how. OWNERSHIP and FOLLOW_INTO are as
  'predicted_follows' takes them."""
  owned = [ name for name, is_owned in ownership . items () if is_owned ]
  if follow_into is not None:
    if follow_into in owned:
      follows . clone_skgrepo = follow_into
    else:
      follows . error_lines . append (
        f"Error: '--follow-into {follow_into}' names no owned skgrepo of this "
        "server; its owned ones are: " + ( ", " . join (owned) or "none" ) + "." )
  elif len (owned) == 1:
    follows . clone_skgrepo = owned [0]
  else:
    follows . error_lines . append (
      "Error: this save follows, and the clone needs an owned skgrepo: " +
      ( "this server owns none." if not owned else
        "this server owns several (" + ", " . join (owned) +
        "); name one with '--follow-into REPO'." ))
  if follows . clone_skgrepo is not None:
    follows . lines . append (
      f"Follow into: '{follows . clone_skgrepo}'" +
      ( ", as '--follow-into' says" if follow_into is not None
        else ", the one skgrepo this server owns" ) +
      ", unless the edit settles another. The server asks before following; "
      "'--yes' approves." )

def in_content_position (edited, index, headline_of_handle):
  """Whether the headline at INDEX of the edited outline stands where
  content does: at the top level, or under a node occurrence (one
  with a handle naming a node, a new headline, or a placed node)."""
  parent = edited [index] . parent
  if parent is None or edited [parent] . handle is None:
    return True
  return node_occurrence_metadata (
    headline_of_handle, edited [parent] . handle ) is not None

def changed_parts_of_node_occurrence (edited, edited_index, original,
                                      original_index, headline_of_handle,
                                      write_protected):
  """Which of 'title', 'body' and 'children' of a node occurrence the
  edit changed: its children as the save reads them, the node
  occurrences under it that claim membership, in order. Under a
  write-protected occurrence, where nothing claims, removing or
  reordering children changes nothing, so only an added one counts."""
  changed = []
  if edited [edited_index] . title != original [original_index] . title:
    changed . append ("title")
  if edited [edited_index] . body != original [original_index] . body:
    changed . append ("body")
  edited_children = claiming_children_keys ( edited, edited_index, headline_of_handle )
  original_children = claiming_children_keys ( original, original_index, headline_of_handle )
  if ( set (edited_children) - set (original_children) if write_protected
       else edited_children != original_children ):
    changed . append ("children")
  return changed

def claiming_children_keys (outline, index, headline_of_handle):
  """The children of OUTLINE's headline INDEX that are node
  occurrences claiming membership in it, in order: each by its handle,
  a placed node by ('node', ID), a new headline by ('new', INDEX). A
  child claims unless its metadata carries 'noClaim'; in the edited
  outline, 'detach' and 'attach' in its handle say otherwise."""
  keys = []
  for child_index, child in enumerate (outline):
    if child . parent != index:
      continue
    if child . is_placed ():
      keys . append (( "node", child . placed_node_id ))
      continue
    if child . handle is None:
      keys . append (( "new", child_index ))
      continue
    metadata = node_occurrence_metadata (headline_of_handle, child . handle)
    if ( metadata is not None
         and ( "attach" in child . claim_words () or
               ( "detach" not in child . claim_words ()
                 and not metadata_has_atom (metadata, "noClaim") ))):
      keys . append ( child . handle )
  return keys
