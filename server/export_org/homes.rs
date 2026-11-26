//! Homes: the file each exported node is rendered in
//! ('build_homes'), and the Org link that reaches it from any file
//! ('org_link_for_home').

use super::LINK_PATTERN;
use super::discover::ExportRoot;
use super::events::{Ev, EvKind};
use super::ExportGraph;
use crate::types::misc::ID;
use crate::types::nodes::complete::Graphnode;
use crate::types::links::replace_each_link_with_its_label;

use std::collections::{HashMap, HashSet};

/// A 'search' is the org search option addressing a heading within
/// its file: '*Heading' for a plain title, or '#PID' (the node's
/// CUSTOM_ID) where '*Heading' would miss: for a title containing a
/// link (org's '*' search cannot match a headline whose text includes
/// link markup), or for a title repeating an earlier headline's.
enum HomeKind {
  Root    { search : String }, // links to the file (top), or to search same-file
  Content { search : String }, // links to search (deep)
}

/// Where a node id lives in the export: which file, and how to
/// address it within / across files.
pub(super) struct Home {
  target : String,
  kind   : HomeKind,
}

pub(super) fn build_homes (
  roots       : &[&ExportRoot],
  root_events : &[(&ExportRoot, Vec<Ev>)],
  graph       : &ExportGraph,
) -> HashMap<ID, Home> {
  let by_pid : &HashMap<ID, &Graphnode> = &graph . by_pid;
  let mut homes : HashMap<ID, Home> = HashMap::new ();
  // A node that is itself a root always homes to its own file.
  for r in roots {
    let search : String = match by_pid . get (&r . root_pid) {
      Some (n) if r . root_headline => org_search_for_heading (graph, n),
      _ => String::new (), }; // no headline to search for
    homes . insert (
      r . root_pid . clone (),
      Home { target : r . target . clone (),
             kind   : HomeKind::Root { search } } ); }
  // Then non-root content nodes; first appearance (in target order)
  // wins. Org's '*Heading' search finds the first headline in the
  // file with that text, so a node whose plain title repeats an
  // earlier headline in its home file is addressed by CUSTOM_ID.
  for (root, events) in root_events {
    let mut earlier_anchors : HashSet<String> = HashSet::new ();
    for ev in events {
      if ! matches! (ev . kind, EvKind::Normal) { continue; }
      let node : &Graphnode = match by_pid . get (&ev . pid) {
        Some (n) => n,
        None     => continue, };
      let anchor_is_repeat : bool =
        ! title_has_link (graph, node) // such a headline never matches a '*' search
        && ! earlier_anchors . insert ( anchor_text (graph, node) );
      if homes . contains_key (&ev . pid) { continue; }
      let search : String =
        if anchor_is_repeat && own_custom_id (graph, node) . is_none () {
          format! ("#{}", node . pid) }
        else { org_search_for_heading (graph, node) };
      homes . insert (
        ev . pid . clone (),
        Home { target : root . target . clone (),
               kind   : HomeKind::Content { search } } ); }}
  homes }

pub(super) fn org_link_for_home (
  home           : &Home,
  current_target : &str,
  label          : &str,
) -> String {
  let same : bool = home . target == current_target;
  let destination : String = match &home . kind {
    HomeKind::Root { search } =>
      if same && ! search . is_empty () { search . clone () }
      else { relpath (current_target, &home . target) },
    HomeKind::Content { search } =>
      if same { search . clone () }
      else    { format! ("{}::{}",
                         relpath (current_target, &home . target),
                         search) }, };
  if label_is_a_link_to (label, &destination) {
    format! ("[[{}]]", label) }
  else { format! ("[[{}][{}]]", destination, label) }}

/// Whether 'label', read as an Org link destination, goes where
/// 'destination' does: a 'file:' or './' spelling of the same path and
/// search, or the same search. Such a link exports unlabeled, as Org
/// shows an unlabeled link's destination as its text; that is how the
/// importer labels one. A label merely naming the file, like 'x.org',
/// does not qualify: unlabeled, Org would read it as a text search.
fn label_is_a_link_to (
  label       : &str,
  destination : &str,
) -> bool {
  let label_is_a_file_link : bool =
    label . starts_with ("file:") || label . starts_with ("./")
    || label . starts_with ("../");
  let label_is_a_search : bool =
    label . starts_with ('*') || label . starts_with ('#');
  if label_is_a_search { return label == destination; }
  if ! label_is_a_file_link { return false; }
  let path : &str = label . strip_prefix ("file:") . unwrap_or (label);
  path . strip_prefix ("./") . unwrap_or (path)
    == destination . strip_prefix ("./") . unwrap_or (destination) }

/// Whether 'org_link_for_home' would address this home, the node
/// 'pid', by the CUSTOM_ID PID from a link in 'current_target'.
pub(super) fn link_uses_pid_as_custom_id (
  home           : &Home,
  current_target : &str,
  pid            : &ID,
) -> bool {
  let pid_search : String = format! ("#{}", pid);
  match &home . kind {
    HomeKind::Root { search } =>
      home . target == current_target && *search == pid_search,
    HomeKind::Content { search } => *search == pid_search, }}

/// Relative path from the file at `from_target` to the file at
/// `to_target` (both extension-less, '/'-separated, under the same
/// export base). Result carries the `.org` extension and a leading
/// `./` or `../`, matching the skgrepo's link style.
pub(super) fn relpath (
  from_target : &str,
  to_target   : &str,
) -> String {
  let from_dirs : Vec<&str> = {
    let mut v : Vec<&str> = from_target . split ('/') . collect ();
    v . pop (); // drop the filename component
    v };
  let to_comps : Vec<&str> = to_target . split ('/') . collect ();
  let to_dirs : &[&str] = &to_comps [.. to_comps . len () - 1];
  let common : usize = from_dirs . iter () . zip (to_dirs . iter ())
    . take_while ( |(a, b)| a == b )
    . count ();
  let ups : usize = from_dirs . len () - common;
  let mut parts : Vec<String> = Vec::new ();
  for _ in 0 .. ups { parts . push ( ".." . to_string () ); }
  for c in &to_comps [common ..] { parts . push ( c . to_string () ); }
  // Append .org to the final (filename) component.
  if let Some (last) = parts . last_mut () {
    last . push_str (".org"); }
  let joined : String = parts . join ("/");
  if ups == 0 { format! ("./{}", joined) } else { joined } }

/// Whether the title the export shows for 'node' has a link.
fn title_has_link (
  graph : &ExportGraph,
  node  : &Graphnode,
) -> bool {
  LINK_PATTERN . is_match ( graph . title_shown (node) ) }

/// A headline's own CUSTOM_ID, declared in a property drawer that
/// begins its body (as in an imported document), addresses it best;
/// failing that, its PID does when its title has a link. Each from the
/// text the export shows ('ExportGraph::title_shown', 'body_shown').
fn org_search_for_heading (
  graph : &ExportGraph,
  node  : &Graphnode,
) -> String {
  if let Some (custom_id) = own_custom_id (graph, node) {
    format! ("#{}", custom_id) }
  else if title_has_link (graph, node) { format! ("#{}", node . pid) }
  else { format! ("*{}", anchor_text (graph, node)) }}

/// The CUSTOM_ID in the property drawer that begins the body the export
/// shows for 'node', if any. Exported right after the headline, that
/// drawer is the headline's.
pub(super) fn own_custom_id (
  graph : &ExportGraph,
  node  : &Graphnode,
) -> Option<String> {
  let mut lines = graph . body_shown (node) ? . lines ()
    . skip_while ( |line| line . trim () . is_empty () );
  if ! lines . next () ? . trim () . eq_ignore_ascii_case (":PROPERTIES:") {
    return None; }
  for line in lines {
    let line : &str = line . trim ();
    if line . eq_ignore_ascii_case (":END:") { return None; }
    let Some (name) = line . get (.. ":CUSTOM_ID:" . len ()) else { continue; };
    if ! name . eq_ignore_ascii_case (":CUSTOM_ID:") { continue; }
    let value : &str = line [":CUSTOM_ID:" . len () ..] . trim ();
    if ! value . is_empty () { return Some (value . to_string ()); }}
  None }

/// The title the export shows for 'node', each link replaced by its
/// label: its headline as Org's '*' search matches it.
pub(super) fn anchor_text (
  graph : &ExportGraph,
  node  : &Graphnode,
) -> String {
  replace_each_link_with_its_label ( graph . title_shown (node) )
    . trim () . to_string () }
