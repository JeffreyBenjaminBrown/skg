//! Discovery: which nodes are export markers, and so which are export
//! roots, and where each root's file goes ('discover_roots').

use super::{EXPORT_MARKER_ID, LINK_PATTERN, resolve_pid};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

use std::collections::{HashMap, HashSet};

pub(super) struct ExportRoot {
  pub(super) root_pid      : ID,
  pub(super) target        : String, // relative, no extension, e.g. "docs/setup"
  pub(super) root_headline : bool, // see 'parse_root_headline'
}

/// What an export marker's body says.
struct MarkerInstructions {
  target           : String,
  root_headline    : bool,
}

/// Returns (root_pid -> ExportRoot, set of marker child pids).
///
/// A marker is a node whose title links to EXPORT_MARKER_ID and
/// whose body yields a `target_filepath` -- the precise definition
/// from the spec. A node that merely links to the instruction node
/// in its title for documentation (no target_filepath) is not a
/// marker: it renders as ordinary content. Marker pids are excluded
/// from rendered content; a node whose title links to the
/// instruction node but whose target_filepath is malformed is also
/// excluded (it is a broken marker, not content) and warned about,
/// but does not mark a parent for export.
///
/// A node is an export root iff one of its `contains` children (in
/// order) is a marker; that child's target_filepath is the file.
/// Given 'roots_in', only a node homed in that skgrepo is one.
pub(super) fn discover_roots (
  nodes        : &[Graphnode],
  alias_to_pid : &HashMap<ID, ID>,
  restriction  : &SkgrepoRestriction,
  roots_in     : Option<&SkgrepoName>,
  warnings     : &mut Vec<String>,
) -> (HashMap<ID, ExportRoot>, HashSet<ID>) {
  // Sorted, so warnings and "first wins" are deterministic.
  let mut sorted : Vec<&Graphnode> = nodes . iter () . collect ();
  sorted . sort_by ( |a, b| a . pid . cmp (&b . pid) );
  let (marker_pids, marker_instructions)
    : (HashSet<ID>, HashMap<ID, MarkerInstructions>) =
    markers_with_their_instructions (&sorted, alias_to_pid, warnings);
  let roots : HashMap<ID, ExportRoot> = roots_of_markers (
    &sorted, &marker_instructions, alias_to_pid, restriction,
    roots_in, warnings );
  (roots, marker_pids) }

/// The markers among 'sorted', each by its pid, and the instructions
/// of each well-formed one: a broken marker is among the pids, and
/// warned about, but has no instructions.
fn markers_with_their_instructions (
  sorted       : &[&Graphnode],
  alias_to_pid : &HashMap<ID, ID>,
  warnings     : &mut Vec<String>,
) -> (HashSet<ID>, HashMap<ID, MarkerInstructions>) {
  let marker_gnid : ID = ID::from (EXPORT_MARKER_ID);
  let mut marker_pids   : HashSet<ID> = HashSet::new ();
  let mut marker_instructions : HashMap<ID, MarkerInstructions> =
    HashMap::new ();
  for n in sorted {
    if ! title_links_to (n, &marker_gnid, alias_to_pid) { continue; }
    match parse_target_filepath (n . body . as_deref ()) {
      Ok (Some (target)) => {
        let root_headline : bool =
          parse_root_headline (n . body . as_deref ())
          . unwrap_or_else ( |e| {
            warnings . push ( format! (
              "export marker {}: {}; the root's title will be a \
               headline", n . pid, e ) );
            true } );
        marker_pids . insert (n . pid . clone ());
        marker_instructions . insert (
          n . pid . clone (),
          MarkerInstructions { target, root_headline } ); },
      Ok (None) => {}, // links to the instruction node, but is content
      Err (e) => {
        marker_pids . insert (n . pid . clone ());
        warnings . push ( format! (
          "node {} links to the export-instruction node but its \
           target_filepath is invalid: {}; it will not mark a \
           parent for export",
          n . pid, e ) ); }, }}
  (marker_pids, marker_instructions) }

/// Each node of 'sorted' with a marker child among the records the
/// skgrepo restriction shows, as an export root: the first such
/// child's target and headline choice. A root the restriction keeps
/// out, or whose target an earlier root claimed, is warned about and
/// skipped; one homed outside 'roots_in', if given, is skipped.
fn roots_of_markers (
  sorted              : &[&Graphnode],
  marker_instructions : &HashMap<ID, MarkerInstructions>,
  alias_to_pid        : &HashMap<ID, ID>,
  restriction         : &SkgrepoRestriction,
  roots_in            : Option<&SkgrepoName>,
  warnings            : &mut Vec<String>,
) -> HashMap<ID, ExportRoot> {
  let mut roots : HashMap<ID, ExportRoot> = HashMap::new ();
  let mut target_owner : HashMap<String, ID> = HashMap::new ();
  for parent in sorted {
    let marker_children : Vec<&MarkerInstructions> =
      parent . contains . iter ()
      . filter ( |m| SkgrepoRestriction::record_is_visible (restriction, &m . relRepo) )
      . map ( |m| &m . member )
      . filter_map ( |cid|
        marker_instructions . get (
          &resolve_pid (cid, alias_to_pid)) )
      . collect ();
    let marker : &MarkerInstructions =
      match marker_children . first () {
        Some (m) => m,
        None     => continue, };
    if roots_in . is_some_and ( |skgrepo| &parent . home_skgrepo != skgrepo ) {
      continue; }
    let (target, root_headline) : (String, bool) =
      (marker . target . clone (), marker . root_headline);
    if marker_children . len () > 1 {
      warnings . push ( format! (
        "node {} has more than one export-marker child; using the \
         first ({:?})",
        parent . pid, target ) ); }
    if SkgrepoRestriction::node_is_restricted (restriction, &parent . home_skgrepo) {
      warnings . push ( format! (
        "export root {} is in skgrepo {}, which the skgrepo restriction \
         {} keeps out; skipping",
        parent . pid, parent . home_skgrepo, restriction . most_private_shown ) );
      continue; }
    if let Some (owner) = target_owner . get (&target) {
      warnings . push ( format! (
        "target_filepath {:?} is claimed by both {} and {}; \
         keeping {}",
        target, owner, parent . pid, owner ) );
      continue; }
    target_owner . insert ( target . clone (), parent . pid . clone () );
    roots . insert (
      parent . pid . clone (),
      ExportRoot {
        root_pid : parent . pid . clone (),
        target,
        root_headline, } ); }
  roots }

/// True if any link in `node`'s title points (after alias
/// resolution) at `id`. Alias resolution matches the rewriting and
/// traversal paths, so an extra-id link to the instruction node is
/// still recognized.
fn title_links_to (
  node         : &Graphnode,
  gnid        : &ID,
  alias_to_pid : &HashMap<ID, ID>,
) -> bool {
  LINK_PATTERN . captures_iter (&node . title)
    . any ( |c| resolve_pid (&ID::from (&c[1]), alias_to_pid) == *gnid ) }

/// Tolerant parse of a marker body. Accepts `target_filepath = X`
/// where X is bare or quoted. A bare value with whitespace is
/// refused. Absolute paths and `.`/`..` components are refused
/// (so a target cannot escape the export directory). Returns the
/// relative path without extension, or None if no target_filepath
/// line is present.
pub(super) fn parse_target_filepath (
  body : Option<&str>,
) -> Result<Option<String>, String> {
  let body : &str = match body {
    Some (b) => b,
    None     => return Ok (None), };
  for line in body . lines () {
    let line : &str = line . trim ();
    if line . is_empty () || line . starts_with ('#') { continue; }
    let (key, rhs) : (&str, &str) = match line . split_once ('=') {
      Some (kv) => kv,
      None      => continue, };
    if key . trim () != "target_filepath" { continue; }
    let raw : &str = rhs . trim ();
    let (value, quoted) : (String, bool) =
      if raw . len () >= 2
         && ( ( raw . starts_with ('"')  && raw . ends_with ('"') )
              || ( raw . starts_with ('\'') && raw . ends_with ('\'') ) ) {
        ( raw [1 .. raw . len () - 1] . to_string (), true )
      } else {
        ( raw . to_string (), false ) };
    if ! quoted && value . chars () . any (|c| c . is_whitespace ()) {
      return Err ( format! (
        "target_filepath value {:?} contains whitespace but is not \
         quoted; write target_filepath = \"with space\" if intended",
        value ) ); }
    let value : &str =
      value . strip_prefix ("./") . unwrap_or (&value);
    if value . is_empty () {
      return Err ( "target_filepath is empty" . to_string () ); }
    for comp in value . split ('/') {
      if comp . is_empty () || comp == "." || comp == ".." {
        return Err ( format! (
          "target_filepath {:?} must be a relative path with no \
           empty, '.', or '..' components",
          value ) ); }}
    return Ok ( Some ( value . to_string () ) ); }
  Ok (None) }

/// Whether the export root's title is its file's top headline. A
/// marker body line 'root_headline = false' says no: the root's body
/// is then the file's opening text, and its children are the file's
/// top-level headlines. The Markdown/Org importer writes that line for
/// a document whose root it titled after the file, so such a document
/// exports with its original outline. Absent, it is true.
pub(super) fn parse_root_headline (
  body : Option<&str>,
) -> Result<bool, String> {
  for line in body . unwrap_or ("") . lines () {
    let Some ((key, value)) = line . trim () . split_once ('=')
      else { continue; };
    if key . trim () != "root_headline" { continue; }
    return match value . trim () {
      "true"  => Ok (true),
      "false" => Ok (false),
      other   => Err ( format! (
        "root_headline value {:?} is neither true nor false", other )), }; }
  Ok (true) }
