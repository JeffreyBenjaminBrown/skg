"""The commands about one headline or link, as the clients' 'C-c U',
'C-c h p' and 'C-c v s' do: 'chain' (a headline's ancestry as links),
'describe' (what its heralds mean) and 'linkstack' (the clients' stack
of links, kept in a file)."""

import os
import re

from sexp import metadata_form, sexp_to_text
from server_connection import (
  SkgConnection, SkgToolError, request_line, require_response_type,
  response_field )
from full_view import (
  headline_gnid, headline_kind, headline_viewnode_id, parse_full_view,
  relation_side )
from compact_view import LINK_LABEL_REGEX, fetch_link_statuses_of_ids
from heralds import herald_contexts
from views import (
  load_saved_view, read_text_file, require_port_of_sidecar,
  write_text_file )
from edited_compact_view import (
  PLACED_NODE_HANDLE_WORD, WORD_PARAMETER_PATTERN )

# The linkstack's file, in the folder '--out-dir' names: the stack as
# the clients' 'skg-view-linkstack' ('C-c v s') shows it, a headline
# per entry, its ordinary metadata naming its ID, then its label, the
# top first. It may be edited by hand, as that buffer may.
LINKSTACK_FILE_NAME = "skg-for-ai.linkstack.org"
LINK_WITH_LABEL_PATTERN = re . compile (
  r'\[\[id:([^\]\[]+)\](?:\[(' + LINK_LABEL_REGEX + r')\])?\]' )

def command_linkstack (arguments):
  """The clients' linkstack, kept in a file: 'push ID' ('C-c u') pushes
  the node ID with its title from the server, 'push [[id:ID][LABEL]]'
  the link's ID and label; 'show' ('C-c v s') prints the stack; 'paste
  id|link|node' ('C-c o i', 'o l', 'o n') prints, from the top entry,
  its ID, a link '[[id:ID][LABEL]]', or a headline's text 'LABEL
  ⟨node:ID⟩', which placed in a compact view puts that node there;
  'pop id|link|node' ('C-c O i', 'O l', 'O n') prints the same and
  removes the entry."""
  path = os . path . join (arguments . out_dir, LINKSTACK_FILE_NAME)
  stack = read_linkstack (path)
  if arguments . action == "show":
    if arguments . argument is not None:
      raise SkgToolError ( "'linkstack show' takes no argument." )
    print ( linkstack_text (stack) . rstrip ("\n") if stack
            else "The linkstack is empty." )
    return
  if arguments . action == "push":
    if arguments . argument is None:
      raise SkgToolError ( "'linkstack push' takes an ID or a link." )
    entry = linkstack_entry_to_push (arguments . argument, arguments . port)
    write_linkstack ( path, [ entry ] + stack )
    print ( f"Pushed: '{entry [1]}' ({entry [0]})." )
    return
  if arguments . argument not in ( "id", "link", "node" ):
    raise SkgToolError (
      f"'linkstack {arguments . action}' takes 'id', 'link' or 'node'." )
  if not stack:
    raise SkgToolError ( "The linkstack is empty." )
  gnid, label = stack [0]
  print ( { "id"   : gnid,
            "link" : f"[[id:{gnid}][{label}]]",
            "node" : f"{label} ⟨{PLACED_NODE_HANDLE_WORD}:{gnid}⟩" }
          [ arguments . argument ] )
  if arguments . action == "pop":
    write_linkstack ( path, stack [ 1 : ] )

# ============================================================
# The chain of a headline: its view-ancestry as links joined by the
# graph's edges, as the clients' 'skg-push-ancestry' ('C-c U') pushes
# it and 'skg-paste-link' pastes it ('elisp/skg-push-ancestry.el').
# ============================================================

# The relations an ancestry edge can be, in the order the edge prefers
# them when no birth fact chooses one; and what each reads as in a
# chain, between a note (first) and the one below it, by side: 'in'
# where the note above relates to the one below, 'out' the reverse.
ANCESTRY_RELATIONS = ( "contains", "follows", "mentions", "hides" )
ANCESTRY_EDGE_TEXTS = {
  "contains" : { "in" : "/",     "out" : "\\" },
  "follows"    : { "in" : "~",     "out" : "~" },
  "mentions" : { "in" : "->",    "out" : "<-" },
  "hides"    : { "in" : "hides", "out" : "is hidden by" } }

def command_chain (arguments):
  """Print the chain of the headline whose handle is HANDLE in VIEW:
  the notes from the view's top-level one down to it, folder
  headlines skipped, each a link '[[id:ID][TITLE]]', joined by the
  edge the metadata records between them ('ancestry_edge'); a mirror
  shown in place of a note is joined to it through that note
  ('steps_through_the_original'). A follower followed by a content step
  shows by one side ('chain_display_text'). Refuses, naming the two
  notes, where no edge joins a note to the one above, and, naming it,
  where the chain reaches a note twice ('require_a_line')."""
  parsed_view = load_saved_view (arguments . view_files) . parsed_view
  headlines = [ line for line in parsed_view if line . is_headline ]
  index = next ( ( i for i, line in enumerate (headlines)
                   if headline_viewnode_id (line . metadata) == arguments . handle ),
                 None )
  if index is None:
    raise SkgToolError ( f"No headline of the view has the handle {arguments . handle}." )
  if headline_gnid ( headlines [index] . metadata ) is None:
    raise SkgToolError ( f"The headline {arguments . handle} is no note: "
                         "a folder, say, which no chain can end in." )
  print ( chain_text ( headlines, index ))

def chain_text (headlines, index):
  """The chain of the headline HEADLINES [INDEX], root first, as a
  paste shows it ('chain_display_text'). Refuses a chain that reaches
  a note twice ('require_a_line')."""
  below = headlines [index]
  # Each note (GNID, TITLE, JOINER), the leaf first; JOINER is the
  # text of the edge joining it to the note above, None at the root.
  notes = []
  joined_below = ( headline_gnid (below . metadata), below . title )
  while True:
    found = nearest_note_above (headlines, headlines . index (below))
    if found is None:
      notes . append ( joined_below + ( None, ) )
      chain = list ( reversed (notes) )
      require_a_line (chain)
      return chain_display_text (chain)
    above, generation = found
    through_the_original = steps_through_the_original (below, generation)
    if through_the_original is not None:
      follow_text, original = through_the_original
      notes += [ joined_below + ( follow_text, ), original + ( "/", ) ]
    else:
      edge = ancestry_edge ( below . metadata, generation )
      if edge is None:
        raise SkgToolError (
          f"No edge of the graph joins '{below . title}' to '{above . title}', "
          "the note above it in this view, so no chain runs through them." )
      relation, sides = edge
      notes . append ( joined_below + ( ANCESTRY_EDGE_TEXTS [relation] [ sides [0] ], ) )
    below = above
    joined_below = ( headline_gnid (above . metadata), above . title )

def require_a_line (chain):
  """Refuse CHAIN, its notes (GNID, TITLE, JOINER) root first, when it
  reaches a note twice, as an ancestry through a cycle, or back to a
  note's own follow partner, does: it is no line, and the clients'
  'skg-push-ancestry' refuses it too ('skg--linkstack-tree-malformation')."""
  seen = set ()
  for gnid, title, joiner in chain:
    if gnid in seen:
      raise SkgToolError (
        f"No chain runs through this headline: it is not a line: it reaches "
        f"{gnid} (\"{title}\") twice." )
    seen . add (gnid)

def chain_display_text (chain):
  """CHAIN, its notes (GNID, TITLE, JOINER) root first, as links joined
  by their edges' texts, as the clients' 'skg-paste-link' pastes it
  ('skg--linkstack-chain-display'): a run of followers followed by a note
  its predecessor contains shows only the run's first note, then a '~'
  for each follower and the '/', so 'N / M ~ M2 / O' shows as 'N / M ~/ O'
  and 'M ~ M2 ~ M3 / O' as 'M ~~/ O'. A follower that ends the chain, or
  is followed by another edge, shows both its sides."""
  pieces = []
  follows = ""
  for position, ( gnid, title, joiner ) in enumerate (chain):
    if joiner == "~" and follows_lead_to_content ( chain [ position + 1 : ] ):
      follows += "~"
      continue
    link = f"[[id:{gnid}][{title}]]"
    pieces . append ( link if joiner is None else f"{follows}{joiner} {link}" )
    follows = ""
  return " " . join (pieces)

def follows_lead_to_content (rest):
  """Whether REST, a chain's notes after one joined to the note before
  it by a follower, are joined by follows alone and then by '/'."""
  for gnid, title, joiner in rest:
    if joiner != "~":
      return joiner == "/"
  return False

def steps_through_the_original (headline, generation):
  """For HEADLINE shown in place of a note N ('(inPlaceOf N)'), its
  viewparent GENERATION levels up: the text of the follower joining it to
  N, as its birth fact '(follows SIDE)' records it, and N as a note
  (GNID, TITLE), as 'skg--ancestry-steps-through-the-original' reads
  them. Its viewparent contains N: only content stands in another's
  place (docs/mirrors.org, "Mirror substitution"). N's title is not in
  the view, so N is labelled with HEADLINE's, the title shown where N
  stands. None when HEADLINE stands for itself, when the note above
  is not its viewparent, or when no one follower joins it to N (a mirror
  reaching N only through other mirrors has no birth fact)."""
  in_place_of = metadata_form (headline . metadata, "inPlaceOf")
  follow_birth = next (
    ( fact for fact in birth_facts (headline . metadata)
      if len (fact) == 2 and str ( fact [0] ) == "follows" ),
    None )
  if in_place_of is None or len (in_place_of) < 2 or follow_birth is None \
     or generation != 1:
    return None
  original = sexp_to_text ( in_place_of [1] )
  return ( ANCESTRY_EDGE_TEXTS [ "follows" ] [ str ( follow_birth [1] ) ],
           ( original, headline . title ) )

def nearest_note_above (headlines, index):
  """( HEADLINE, GENERATION ) of the nearest ancestor of HEADLINES
  [INDEX] that names a node, GENERATION levels up, counting the
  headlines between (folders) as ancestor generations do; None at the
  top."""
  level = len ( headlines [index] . stars . strip () )
  generation = 0
  for candidate in reversed ( headlines [ : index ] ):
    candidate_level = len ( candidate . stars . strip () )
    if candidate_level < level:
      generation += level - candidate_level
      level = candidate_level
      if headline_gnid (candidate . metadata) is not None:
        return ( candidate, generation )
  return None

def ancestry_edge (metadata, generation):
  """( RELATION, SIDES ) joining the headline of METADATA to its
  ancestor GENERATION levels up, as 'skg--ancestry-edge' reads it: a
  birth fact for GENERATION chooses the relation, else the first of
  ANCESTRY_RELATIONS whose '(rels ...)' sides name GENERATION. None
  if no relation does."""
  born = next ( ( fact for fact in birth_facts (metadata)
                  if len (fact) > 2 and fact [2] == generation ),
                None )
  relation = str ( born [0] ) if born else next (
    ( name for name in ANCESTRY_RELATIONS
      if ancestry_sides (metadata, name, generation) ), None )
  if relation is None:
    return None
  sides = ancestry_sides (metadata, relation, generation) or [ str ( born [1] ) ]
  if relation != "follows":
    sides = [ str ( born [1] ) ] if born else sides [ : 1 ]
  return ( relation, sides )

def birth_facts (metadata):
  """The facts of the headline's '(view (birth ...))', each a list
  '(RELATION SIDE [GENERATION])' ('docs/api-and-formats.org', "Stats
  metadata")."""
  view = metadata_form (metadata, "view")
  return [ fact for fact in ( metadata_form (view, "birth") or [] ) [ 1 : ]
           if isinstance (fact, list) ]

def ancestry_sides (metadata, relation, generation):
  return [ side for side in ( "in", "out" )
           if generation in ( relation_side (metadata, relation, side)
                              or ( 0, [] ) ) [1] ]

# ============================================================
# What a headline's heralds mean ('describe VIEW HANDLE'): the
# sentences the server writes ('server/herald_descriptions.rs') for
# the clients' 'skg-describe-at-point' ('C-c h p').
# ============================================================

def command_describe (arguments):
  """Print the sentences saying what the headline whose handle is
  HANDLE in VIEW is, when it is a folder, and what each of its heralds
  means, one a line, most informative first, from the server the
  view's sidecar names."""
  saved_view = load_saved_view (arguments . view_files)
  require_port_of_sidecar (arguments . port, saved_view . sidecar)
  connection = SkgConnection ( saved_view . sidecar [ "port" ] )
  try:
    response = connection . request (
      describe_request_line ( saved_view . parsed_view, arguments . handle ))
  finally:
    connection . close ()
  require_response_type (response, "describe-heralds")
  error = response_field (response, "error")
  if error is not None:
    raise SkgToolError ( "The server could not describe it: " + sexp_to_text (error) )
  lines = response_field (response, "lines") or []
  for line in ( lines if isinstance (lines, list) else [ lines ] ):
    print ( sexp_to_text (line) )

def describe_request_line (parsed_view, handle):
  """The "describe heralds" request for the headline of PARSED_VIEW
  whose handle is HANDLE: its metadata as the full view holds it, with
  'pendingDetachment' when it is a pending detachment, and, for a
  folder of the diff view whose members' relationships changed,
  whether every such change is processed ('herald_contexts')."""
  headline = next ( ( line for line in parsed_view
                      if line . is_headline and line . metadata is not None
                      and headline_viewnode_id (line . metadata) == handle ),
                    None )
  if headline is None:
    raise SkgToolError ( f"No headline of the view has the handle {handle}." )
  context = herald_contexts (parsed_view) [ headline . line_number ]
  metadata_text = headline . metadata_text
  if context . pending_detachment:
    metadata_text = metadata_text [ : -1 ] + " pendingDetachment)"
  fields = [ ( "metadata", metadata_text ) ]
  if context . folder_change is not None:
    fields . append ( ( "folder-change",
                        "processed" if context . folder_change else "unprocessed" ))
  return request_line ("describe heralds", *fields)

def linkstack_entry_to_push (argument, port):
  """(ID, LABEL) for ARGUMENT, a link (its label, else the node's title)
  or an ID (the node's title), the title from the server on PORT, which
  must know the node."""
  link = LINK_WITH_LABEL_PATTERN . fullmatch ( argument . strip () )
  gnid = link . group (1) if link else argument . strip ()
  if link and link . group (2):
    if "\n" in link . group (2):
      raise SkgToolError ( "A linkstack label is one line; this one holds a newline." )
    return ( gnid, link . group (2) )
  if not WORD_PARAMETER_PATTERN . fullmatch (gnid):
    raise SkgToolError ( f"'{argument}' is neither an ID nor a link '[[id:ID][LABEL]]'." )
  connection = SkgConnection (port)
  try:
    entry = fetch_link_statuses_of_ids (connection, [ gnid ]) . get (gnid)
  finally:
    connection . close ()
  if entry is None or entry [ "status" ] != "resolved" or entry . get ("title") is None:
    raise SkgToolError (
      f"The server gives no title for {gnid}: " +
      ( "it names no node of the graph." if entry is None
        or entry [ "status" ] == "missing"
        else "the skgrepo restriction hides it." if entry [ "status" ] != "resolved"
        else "its search index may lag a save by a moment; try again." ))
  return ( entry [ "pid" ], entry [ "title" ] )

def read_linkstack (path):
  """[(ID, LABEL)] of the linkstack file at PATH, the top first; [] when
  there is none. Each entry is a headline of ordinary metadata naming
  its note, then its label, as 'linkstack_text' writes it; a headline
  below another, or text below one, is refused, as is a headline naming
  no note: the tool's stack holds single notes."""
  try:
    text = read_text_file (path)
  except FileNotFoundError:
    return []
  stack = []
  for line in parse_full_view (text):
    if not line . text . strip ():
      continue
    gnid = ( headline_gnid (line . metadata)
             if line . is_headline and line . metadata is not None
             and headline_kind (line . metadata) == "node" else None )
    if line . stars != "*" or gnid is None or not line . title . strip ():
      raise SkgToolError (
        f"Line {line . line_number} of {path} is not an entry: a headline "
        "'* (skg node (gnid ID) writeProtected) LABEL'. Edit the file, or "
        "delete it to empty the stack." )
    stack . append (( gnid, line . title . strip () ))
  return stack

def linkstack_text (stack):
  """STACK, [(ID, LABEL)] the top first, as the linkstack file holds it:
  a headline per entry, its metadata only its ID and writeProtected,
  as the clients' stack buffer writes a note ('skg--linkstack-element-metadata')."""
  return "" . join ( f"* (skg node (gnid {gnid}) writeProtected) {label}\n"
                     for gnid, label in stack )

def write_linkstack (path, stack):
  os . makedirs ( os . path . dirname ( os . path . abspath (path) ), exist_ok = True )
  write_text_file ( path, linkstack_text (stack) )
