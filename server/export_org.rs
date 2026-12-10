//! Export .skg content to plain .org files.
//!
//! See the API doc's "Export to org". In brief:
//! every "export root" -- a node with a child whose title links to
//! the instruction node EXPORT_MARKER_ID and whose body yields a
//! `target_filepath` -- is written to
//! `<output_base>/<target_filepath>.org` as a recursive content
//! view, under a chosen skgrepo restriction, stripped of skg metadata,
//! with `[[id:..][label]]` links rewritten to relative org links.
//! A note that echoes its title or body shows the text it reads as
//! under that restriction ('text_of_note_under'), and links address
//! its headline by that text; the unreachable-text placeholder where
//! the restriction keeps out its follow chain.
//!
//! The core (`export_to_org`) takes nodes + an SkgrepoRestriction + an
//! output base (and, in 'export_to_org_with_roots_in', the one skgrepo
//! whose roots it exports), so it needs neither the live graph nor Tantivy and is
//! unit-testable. The server handler and the `export-org`
//! subcommand both call it.
//!
//! This file holds the entry points and the lookup tables every stage
//! reads ('ExportGraph'). The stages, in the order they run:
//! - 'discover': markers, and so export roots and their targets.
//! - 'events': one walk of each root's content tree.
//! - 'homes': the file each node is rendered in, and links to it.
//! - 'render': each root's events as the text of its file.
//! - 'header': the comment heading each file.

pub mod header;
mod discover;
mod events;
mod homes;
mod render;

use discover::{ExportRoot, discover_roots};
use events::{Ev, collect_events};
use header::export_header;
use homes::{Home, build_homes};
use render::{custom_id_link_targets, render_root};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::echoed_text::{NoteAsItReads, text_of_note_under};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

use regex::Regex;
use std::collections::{HashMap, HashSet};
use std::error::Error;
use std::fs;
use std::path::Path;
use std::sync::LazyLock;

/// A child whose title links to this node marks its parent as an
/// export root. (The node itself is documentation; it is never a
/// marker, since its title does not link to itself.)
pub const EXPORT_MARKER_ID : &str =
  "3d9aa9be-d95a-48bc-b362-33f9e7ebdf6f";

/// Broken links (whose target is not exported under the chosen
/// skgrepo-set) point at the export of this node.
pub const BROKEN_LINK_SINK_ID : &str =
  "9ff04e25-01e8-4634-8aa5-f5849bc1eb81";

static LINK_PATTERN : LazyLock<Regex> =
  LazyLock::new ( || Regex::new (
    r"\[\[id:(.*?)\]\[(.*?)\]\]" ) . unwrap () );

//
// Public types
//

pub struct ExportReport {
  pub output_base   : String,      // where files were written (display path)
  pub files_written : Vec<String>, // relative to output_base, e.g. "docs/setup.org"
  pub roots_found   : usize,
  pub broken_links  : usize,
  pub warnings      : Vec<String>,
}

impl ExportReport {
  /// A human-readable summary (the `content` field of the wire
  /// response, and what the CLI prints). Warnings are reported
  /// separately, via `self.warnings`.
  pub fn summary (
    &self,
  ) -> String {
    let mut s : String = String::new ();
    s . push_str ( & format! (
      "Exported {} file(s) from {} export root(s).\n",
      self . files_written . len (),
      self . roots_found ) );
    for f in &self . files_written {
      s . push_str ( & format! ("  {}/{}\n", self . output_base, f) ); }
    if self . broken_links > 0 {
      s . push_str ( & format! (
        "{} broken link(s) (pointed at the broken-link note, or \
         shown as plain text if that note is not exported).\n",
        self . broken_links ) ); }
    if ! self . warnings . is_empty () {
      s . push_str ( & format! (
        "{} warning(s):\n", self . warnings . len () ) );
      for w in &self . warnings {
        s . push_str ( & format! ("  - {}\n", w) ); }}
    s }
}

//
// Internal types
//

/// The lookup tables that every stage of an export reads: the nodes
/// by PID, the PID of each extra ID, the export roots and markers
/// ('discover_roots'), the skgrepo restriction, and the text each note
/// that echoes a field reads as under it ('echoed_text_under').
/// Rendering and link addressing read a node's text through
/// 'title_shown' and 'body_shown'; discovery reads the markers' stored
/// text, since a marker is what its own file holds.
struct ExportGraph<'a> {
  by_pid        : HashMap<ID, &'a Graphnode>,
  alias_to_pid  : HashMap<ID, ID>,
  roots_by_pid  : HashMap<ID, ExportRoot>,
  marker_pids   : HashSet<ID>,
  restriction   : &'a SkgrepoRestriction,
  echoed_text : HashMap<ID, NoteAsItReads>,
}

impl<'a> ExportGraph<'a> {
  /// Discovery's warnings go to 'warnings'.
  fn new (
    restriction : &'a SkgrepoRestriction,
    roots_in    : Option<&SkgrepoName>,
    nodes       : &'a [Graphnode],
    warnings    : &mut Vec<String>,
  ) -> ExportGraph<'a> {
    let by_pid : HashMap<ID, &Graphnode> = nodes_by_pid (nodes);
    let alias_to_pid : HashMap<ID, ID> = pid_of_each_extra_id (nodes);
    let (roots_by_pid, marker_pids) : (HashMap<ID, ExportRoot>,
                                       HashSet<ID>) =
      discover_roots (
        nodes, &alias_to_pid, restriction, roots_in, warnings );
    let echoed_text : HashMap<ID, NoteAsItReads> =
      echoed_text_under (restriction, nodes);
    ExportGraph { by_pid, alias_to_pid, roots_by_pid, marker_pids,
                  restriction, echoed_text } }

  fn resolve_pid (
    &self,
    gnid : &ID,
  ) -> ID {
    resolve_pid (gnid, &self . alias_to_pid) }

  /// The title the export shows for 'node': what it reads as under the
  /// export's restriction ('text_of_note_under').
  fn title_shown<'b> (
    &'b self,
    node : &'b Graphnode,
  ) -> &'b str {
    self . echoed_text . get (&node . pid)
      . map_or ( node . title . as_str (), |note| note . title . text . as_str () ) }

  /// The body the export shows for 'node': what it reads as under the
  /// export's restriction ('text_of_note_under').
  fn body_shown<'b> (
    &'b self,
    node : &'b Graphnode,
  ) -> Option<&'b str> {
    match self . echoed_text . get (&node . pid) {
      Some (note) => note . body . text . as_deref (),
      None        => node . body . as_deref (), }}
}

/// What each note of 'nodes' that echoes a field reads as under
/// 'restriction', by its PID, through a graph built from 'nodes'; built
/// only when one of them echoes a field. A note that echoes nothing
/// is not in it: its stored text is what it reads as.
fn echoed_text_under (
  restriction : &SkgrepoRestriction,
  nodes       : &[Graphnode],
) -> HashMap<ID, NoteAsItReads> {
  if nodes . iter () . all ( |node| node . echoed_fields . is_none () ) {
    return HashMap::new (); }
  let graph : InRustGraph = InRustGraph::from_graphnodes (nodes);
  nodes . iter ()
    . filter ( |node| ! node . echoed_fields . is_none () )
    . filter_map ( |node|
      text_of_note_under (&graph, &node . pid, Some (restriction))
      . map ( |reads| ( node . pid . clone (), reads )) )
    . collect () }

//
// Entry point
//

/// Render and write every export root reachable in `nodes` under
/// `restriction`, into `output_base`. Independent of the live graph and Tantivy; does
/// filesystem writes only under `output_base`.
pub fn export_to_org (
  restriction : &SkgrepoRestriction,
  nodes       : &[Graphnode],
  output_base : &Path,
) -> Result<ExportReport, Box<dyn Error>> {
  export_to_org_with_roots_in (restriction, None, nodes, output_base) }

/// 'export_to_org', exporting, given 'roots_in', only the roots homed
/// in that skgrepo: the rest of 'nodes' is read only as their content
/// (as bash/export-docs.sh exports skg-system's documents).
pub fn export_to_org_with_roots_in (
  restriction : &SkgrepoRestriction,
  roots_in    : Option<&SkgrepoName>,
  nodes       : &[Graphnode],
  output_base : &Path,
) -> Result<ExportReport, Box<dyn Error>> {
  let mut warnings : Vec<String> = Vec::new ();
  let graph : ExportGraph = ExportGraph::new (
    restriction, roots_in, nodes, &mut warnings );

  // Process roots in a deterministic order (by target), so that the
  // canonical home of a multiply-contained node is stable.
  let mut roots : Vec<&ExportRoot> =
    graph . roots_by_pid . values () . collect ();
  roots . sort_by ( |a, b| a . target . cmp (&b . target) );

  // One event stream per root, reused for both home-building and
  // rendering so anchors are guaranteed consistent.
  let root_events : Vec<(&ExportRoot, Vec<Ev>)> =
    roots . iter ()
    . map ( |r| ( *r, collect_events (r, &graph) ) )
    . collect ();

  let homes : HashMap<ID, Home> =
    build_homes (&roots, &root_events, &graph);
  let custom_id_targets : HashSet<ID> =
    custom_id_link_targets (&root_events, &homes, &graph);

  let mut report : ExportReport = ExportReport {
    output_base   : output_base . display () . to_string (),
    files_written : Vec::new (),
    roots_found   : roots . len (),
    broken_links  : 0,
    warnings,        // moved; further warnings push via report.warnings
  };
  for (root, events) in &root_events {
    let content : String = export_header (&root . root_pid) +
      &render_root (
        root, events, &homes, &custom_id_targets, &graph,
        &mut report . broken_links, &mut report . warnings );
    let rel : String = format! ("{}.org", root . target);
    let path : std::path::PathBuf = output_base . join (&rel);
    // Best-effort and non-destructive: a single bad target or
    // I/O error becomes a warning, not an abort, so one misconfigured
    // root cannot take down every other export.
    match write_export_file (&path, &content) {
      Ok (())  => report . files_written . push (rel),
      Err (e) => report . warnings . push ( format! (
        "could not write {} (root {}): {}", rel, root . root_pid, e )), }}
  report . files_written . sort ();
  Ok (report) }

/// PIDs whose title/body text can affect an export: every rendered event and
/// every marker whose title/body can determine whether a root exists and
/// where its file is written. This performs discovery only; it writes no
/// files and is therefore safe to use at the release preflight.
pub fn export_candidate_pids (
  restriction : &SkgrepoRestriction,
  roots_in    : Option<&SkgrepoName>,
  nodes       : &[Graphnode],
) -> Vec<ID> {
  let mut ignored_warnings : Vec<String> = Vec::new ();
  let graph : ExportGraph = ExportGraph::new (
    restriction, roots_in, nodes, &mut ignored_warnings );
  let mut candidates : HashSet<ID> = graph . marker_pids . clone ();
  for root in graph . roots_by_pid . values () {
    candidates . extend (
      collect_events (root, &graph)
      . into_iter ()
      . map ( |event| event . pid ) ); }
  let mut candidates : Vec<ID> = candidates . into_iter () . collect ();
  candidates . sort ();
  candidates
}

/// All currently valid export-root claims across configured skgrepos,
/// each a root's PID and its target. Import uses this read-only view
/// to reject a new automatic target that would compete with an
/// existing export root.
pub(crate) fn claimed_export_targets (
  nodes : &[Graphnode],
  config : &SkgConfig,
) -> Vec<(ID, String)> {
  let restriction : SkgrepoRestriction =
    SkgrepoRestriction::unrestricted (config);
  let mut warnings : Vec<String> = Vec::new ();
  ExportGraph::new (&restriction, None, nodes, &mut warnings) . roots_by_pid
    . into_values ()
    .map (|root| (root . root_pid, root . target)) . collect ()
}

fn write_export_file (
  path    : &Path,
  content : &str,
) -> Result<(), Box<dyn Error>> {
  if let Some (parent) = path . parent () {
    fs::create_dir_all (parent) ?; }
  fs::write (path, content) ?;
  Ok (()) }

//
// Small shared helpers
//

fn nodes_by_pid (
  nodes : &[Graphnode],
) -> HashMap<ID, &Graphnode> {
  nodes . iter ()
    . map ( |node| (node . pid . clone (), node) )
    . collect () }

/// Each extra ID of a node in 'nodes', mapped to that node's PID.
/// 'resolve_pid' reads it.
fn pid_of_each_extra_id (
  nodes : &[Graphnode],
) -> HashMap<ID, ID> {
  nodes . iter ()
    . flat_map ( |node| node . extra_ids . iter ()
                 . map ( |extra| (extra . clone (), node . pid . clone ()) ))
    . collect () }

fn resolve_pid (
  gnid           : &ID,
  alias_to_pid : &HashMap<ID, ID>,
) -> ID {
  alias_to_pid . get (gnid) . cloned () . unwrap_or_else (|| gnid . clone ()) }

#[cfg(test)]
#[path = "../tests/unit/export_org.rs"]
mod tests;
