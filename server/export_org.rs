//! Export .skg content to plain .org files.
//!
//! See the API doc's "Export to org". In brief:
//! every "export root" -- a node with a child whose title links to
//! the instruction node EXPORT_MARKER_ID and whose body yields a
//! `target_filepath` -- is written to
//! `<output_base>/<target_filepath>.org` as a recursive content
//! view, under a chosen skgrepo restriction, stripped of skg metadata,
//! with `[[id:..][label]]` links rewritten to relative org links.
//!
//! The core (`export_to_org`) takes nodes + an SkgrepoRestriction + an
//! output base, so it needs neither the live graph nor Tantivy and is
//! unit-testable. The server handler and the `export-org`
//! subcommand both call it.

use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::ID;
use crate::types::nodes::complete::Graphnode;
use crate::types::links::org_literal_ranges::org_literal_ranges;
use crate::types::links::{
  replace_each_link_with_its_label,
  links_with_wrapped_labels_and_ranges_from_text};

use regex::Regex;
use std::collections::{HashMap, HashSet};
use std::error::Error;
use std::ops::Range;
use std::fs;
use std::path::Path;
use std::sync::LazyLock;

/// A child whose title links to this node marks its parent as an
/// export root. (The node itself is documentation; it is never a
/// marker, since its title does not link to itself.)
pub const EXPORT_MARKER_ID : &str =
  "3d9aa9be-d95a-48bc-b362-33f9e7ebdf6f";

/// The comment heading each exported file, around its root's ID.
/// 'export_header' writes it; 'export_header_length' finds it, so that
/// the Markdown/Org importer can ignore it.
const EXPORT_HEADER_FIRST_LINE : &str =
  "# This file was generated from the skg node with this ID:";
const EXPORT_HEADER_LAST_LINE : &str =
  "# DON'T EDIT THIS FILE. Such edits would be clobbered by the next skg export.";

pub fn export_header (
  root_pid : &ID,
) -> String {
  format! ("{}\n# {}\n{}\n\n",
           EXPORT_HEADER_FIRST_LINE, root_pid, EXPORT_HEADER_LAST_LINE) }

/// Bytes of 'text' taken by a leading 'export_header' and the blank
/// lines after it; 0 if 'text' does not begin with one.
pub fn export_header_length (
  text : &str,
) -> usize {
  let mut lines = text . split_inclusive ('\n');
  let header_lines : [Option<&str>; 3] =
    [ lines . next (), lines . next (), lines . next () ];
  let [Some (first), Some (id), Some (last)] = header_lines else { return 0; };
  let id_is_one_word : bool = id . strip_prefix ("# ")
    . is_some_and (|rest| ! rest . trim () . is_empty ()
                          && ! rest . trim () . contains (char::is_whitespace));
  if first . trim_end () != EXPORT_HEADER_FIRST_LINE || ! id_is_one_word
     || last . trim_end () != EXPORT_HEADER_LAST_LINE { return 0; }
  let mut length : usize = first . len () + id . len () + last . len ();
  for blank in lines . take_while (|line| line . trim () . is_empty ()) {
    length += blank . len (); }
  length }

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

struct ExportRoot {
  root_pid      : ID,
  target        : String, // relative, no extension, e.g. "docs/setup"
  root_headline : bool, // see 'parse_root_headline'
}

/// What an export marker's body says.
struct MarkerInstructions {
  target        : String,
  root_headline : bool,
}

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
struct Home {
  target : String,
  kind   : HomeKind,
}

enum EvKind {
  Normal,   // an ordinary content node: headline + body, recurse
  LinkLeaf, // a nested export root, or a repeat already rendered in
            // this file (a diamond's later branch, or a cycle):
            // render as a link to its home, do not recurse
}

struct Ev {
  pid   : ID,
  depth : usize,
  kind  : EvKind,
}

/// The lookup tables that every stage of an export reads: the nodes
/// by PID, the PID of each extra ID, the export roots and markers
/// ('discover_roots'), and the skgrepo restriction.
struct ExportGraph<'a> {
  by_pid       : HashMap<ID, &'a Graphnode>,
  alias_to_pid : HashMap<ID, ID>,
  roots_by_pid : HashMap<ID, ExportRoot>,
  marker_pids  : HashSet<ID>,
  restriction  : &'a SkgrepoRestriction,
}

impl<'a> ExportGraph<'a> {
  /// Discovery's warnings go to 'warnings'.
  fn new (
    restriction : &'a SkgrepoRestriction,
    nodes       : &'a [Graphnode],
    warnings    : &mut Vec<String>,
  ) -> ExportGraph<'a> {
    let by_pid : HashMap<ID, &Graphnode> = nodes_by_pid (nodes);
    let alias_to_pid : HashMap<ID, ID> = pid_of_each_extra_id (nodes);
    let (roots_by_pid, marker_pids) : (HashMap<ID, ExportRoot>,
                                       HashSet<ID>) =
      discover_roots (
        nodes, &alias_to_pid, restriction, warnings );
    ExportGraph { by_pid, alias_to_pid, roots_by_pid, marker_pids,
                  restriction } }

  fn resolve_pid (
    &self,
    gnid : &ID,
  ) -> ID {
    resolve_pid (gnid, &self . alias_to_pid) }
}

//
// Entry point
//

/// Render and write every export root reachable in `nodes` under
/// `unrestricted`, into `output_base`. Independent of the live graph and Tantivy; does
/// filesystem writes only under `output_base`.
pub fn export_to_org (
  restriction : &SkgrepoRestriction,
  nodes       : &[Graphnode],
  output_base : &Path,
) -> Result<ExportReport, Box<dyn Error>> {
  let mut warnings : Vec<String> = Vec::new ();
  let graph : ExportGraph = ExportGraph::new (
    restriction, nodes, &mut warnings );

  // Process roots in a deterministic order (by target), so that the
  // canonical home of a multiply-contained node is stable.
  let mut roots : Vec<&ExportRoot> =
    graph . roots_by_pid . values () . collect ();
  roots . sort_by ( |a, b| a . target . cmp (&b . target) );

  // One event stream per root, reused for both home-building and
  // rendering so anchors are guaranteed consistent.
  let root_events : Vec<(&ExportRoot, Vec<Ev>)> =
    roots . iter ()
    . map ( |r| ( *r, collect_events (&r . root_pid, &graph) ) )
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
  nodes  : &[Graphnode],
) -> Vec<ID> {
  let mut ignored_warnings : Vec<String> = Vec::new ();
  let graph : ExportGraph = ExportGraph::new (
    restriction, nodes, &mut ignored_warnings );
  let mut candidates : HashSet<ID> = graph . marker_pids . clone ();
  for root in graph . roots_by_pid . values () {
    candidates . extend (
      collect_events (&root . root_pid, &graph)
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
  ExportGraph::new (&restriction, nodes, &mut warnings) . roots_by_pid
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
// Discovery
//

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
fn discover_roots (
  nodes        : &[Graphnode],
  alias_to_pid : &HashMap<ID, ID>,
  restriction  : &SkgrepoRestriction,
  warnings     : &mut Vec<String>,
) -> (HashMap<ID, ExportRoot>, HashSet<ID>) {
  let marker_gnid : ID = ID::from (EXPORT_MARKER_ID);
  // Sorted, so warnings and "first wins" are deterministic.
  let mut sorted : Vec<&Graphnode> = nodes . iter () . collect ();
  sorted . sort_by ( |a, b| a . pid . cmp (&b . pid) );

  let mut marker_pids   : HashSet<ID> = HashSet::new ();
  let mut marker_instructions : HashMap<ID, MarkerInstructions> =
    HashMap::new ();
  for n in &sorted {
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

  let mut roots : HashMap<ID, ExportRoot> = HashMap::new ();
  let mut target_owner : HashMap<String, ID> = HashMap::new ();
  for parent in &sorted {
    let marker_children : Vec<&MarkerInstructions> =
      parent . contains . iter ()
      . filter ( |m| SkgrepoRestriction::record_is_visible (restriction, &m . relRepo) )
      . map ( |m| &m . member )
      . filter_map ( |cid|
        marker_instructions . get (
          &resolve_pid (cid, alias_to_pid)) )
      . collect ();
    let (target, root_headline) : (String, bool) =
      match marker_children . first () {
        Some (m) => (m . target . clone (), m . root_headline),
        None     => continue, };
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
  (roots, marker_pids) }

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
fn parse_target_filepath (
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
fn parse_root_headline (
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

//
// Event collection (one DFS used for homes and rendering)
//

/// Preorder DFS over the content tree of one root, producing the
/// event stream rendered (and used to build homes). Iterative (an
/// explicit stack), so an arbitrarily deep outline cannot overflow
/// the call stack. A monotonic per-file `rendered` set means each
/// node's content is exported at most once per file: a node reached again
/// (whether as a diamond's later branch or as a cycle back to an
/// ancestor) becomes a LinkLeaf to its home rather than having
/// its content exported again -- so a wide DAG cannot blow up and content is not
/// duplicated within a file.
fn collect_events (
  root_pid : &ID,
  graph    : &ExportGraph,
) -> Vec<Ev> {
  let restriction : &SkgrepoRestriction = graph . restriction;
  let mut out : Vec<Ev> = Vec::new ();
  let mut rendered : HashSet<ID> = HashSet::new ();
  // (pid, depth, is_root)
  let mut stack : Vec<(ID, usize, bool)> =
    vec! [ (root_pid . clone (), 1, true) ];
  while let Some ((pid, depth, is_root)) = stack . pop () {
    let node : &Graphnode = match graph . by_pid . get (&pid) {
      Some (n) => n,
      None     => continue, };
    if ( ! is_root && graph . roots_by_pid . contains_key (&pid) )
       || rendered . contains (&pid) {
      out . push ( Ev { pid, depth, kind : EvKind::LinkLeaf } );
      continue; }
    rendered . insert ( pid . clone () );
    out . push ( Ev { pid, depth, kind : EvKind::Normal } );
    // Collect valid children in order, then push reversed so they
    // pop (and thus render) in forward order.
    let mut kids : Vec<ID> = Vec::new ();
    for member in node . contains . iter () {
      if ! SkgrepoRestriction::record_is_visible (restriction, &member . relRepo) { continue; } // the relationship's
        // skgrepo is restricted: the visible composition omits it, even when
        // the child's home is unrestricted.
      let cpid : ID = graph . resolve_pid (&member . member);
      if graph . marker_pids . contains (&cpid) { continue; } // markers never render
      let child : &Graphnode = match graph . by_pid . get (&cpid) {
        Some (c) => c,
        None     => continue, }; // dangling contains entry: silently skip
      if SkgrepoRestriction::node_is_restricted (restriction, &child . home_skgrepo) { continue; } // omit restricted (recursive)
      kids . push (cpid); }
    for cpid in kids . into_iter () . rev () {
      stack . push ( (cpid, depth + 1, false) ); }}
  out }

//
// Homes
//

fn build_homes (
  roots       : &[&ExportRoot],
  root_events : &[(&ExportRoot, Vec<Ev>)],
  graph       : &ExportGraph,
) -> HashMap<ID, Home> {
  let by_pid : &HashMap<ID, &Graphnode> = &graph . by_pid;
  let mut homes : HashMap<ID, Home> = HashMap::new ();
  // A node that is itself a root always homes to its own file.
  for r in roots {
    let search : String = match by_pid . get (&r . root_pid) {
      Some (n) if r . root_headline => org_search_for_heading (n),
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
        ! title_has_link (node) // such a headline never matches a '*' search
        && ! earlier_anchors . insert ( anchor_text (node) );
      if homes . contains_key (&ev . pid) { continue; }
      let search : String =
        if anchor_is_repeat && own_custom_id (node) . is_none () {
          format! ("#{}", node . pid) }
        else { org_search_for_heading (node) };
      homes . insert (
        ev . pid . clone (),
        Home { target : root . target . clone (),
               kind   : HomeKind::Content { search } } ); }}
  homes }

//
// Rendering
//

/// PIDs that some rendered link addresses by CUSTOM_ID. Only their
/// headlines get a ':CUSTOM_ID:' drawer. Mirrors what 'render_root'
/// emits: links in titles and bodies of Normal events (broken
/// ones going to the sink), and LinkLeaf headlines.
fn custom_id_link_targets (
  root_events  : &[(&ExportRoot, Vec<Ev>)],
  homes        : &HashMap<ID, Home>,
  graph        : &ExportGraph,
) -> HashSet<ID> {
  let by_pid : &HashMap<ID, &Graphnode> = &graph . by_pid;
  let sink_pid : ID = ID::from (BROKEN_LINK_SINK_ID);
  let mut targets : HashSet<ID> = HashSet::new ();
  for (root, events) in root_events {
    let mut linked : Vec<ID> = Vec::new ();
    for ev in events {
      match ev . kind {
        EvKind::LinkLeaf => linked . push (ev . pid . clone ()),
        EvKind::Normal => {
          let Some (node) = by_pid . get (&ev . pid) else { continue; };
          let title_is_shown : bool =
            root . root_headline || ev . pid != root . root_pid;
          let texts : [&str; 2] = [
            if title_is_shown { &node . title } else { "" },
            node . body . as_deref () . unwrap_or ("") ];
          for text in texts {
            for (_, link) in
              links_with_wrapped_labels_and_ranges_from_text (text) {
              let pid : ID = graph . resolve_pid (&link . gnid);
              linked . push (
                if homes . contains_key (&pid) { pid }
                else { sink_pid . clone () } ); }} }, }}
    for pid in linked {
      if let Some (home) = homes . get (&pid) {
        let drawer_declares_it : bool = by_pid . get (&pid)
          . is_some_and ( |node| own_custom_id (node) . is_some () );
        if link_uses_pid_as_custom_id (home, &root . target, &pid)
           && ! drawer_declares_it {
          targets . insert (pid); }}}}
  targets }

fn render_root (
  root         : &ExportRoot,
  events       : &[Ev],
  homes        : &HashMap<ID, Home>,
  custom_id_targets : &HashSet<ID>,
  graph        : &ExportGraph,
  broken       : &mut usize,
  warnings     : &mut Vec<String>,
) -> String {
  let target : &str = &root . target;
  let mut out : String = String::new ();
  for ev in events {
    let node : &Graphnode = match graph . by_pid . get (&ev . pid) {
      Some (n) => n,
      None     => continue, };
    let depth : usize = // the root, at depth 1, may have no headline
      if root . root_headline { ev . depth } else { ev . depth - 1 };
    let stars : String = "*" . repeat (depth);
    let label : String = anchor_text (node);
    match ev . kind {
      EvKind::LinkLeaf => {
        let link : String = match homes . get (&ev . pid) {
          Some (home) => org_link_for_home (home, target, &label),
          None        => label, }; // unreachable: link-leaf targets are homed
        out . push_str ( & format! ("{} {}\n", stars, link) ); },
      EvKind::Normal => {
        if depth > 0 {
          let headline : String = // keeps its links, rewritten like body links
            rewrite_links ( &node . title, target, homes,
                            graph, broken, warnings );
          out . push_str ( & format! ( // leading spaces, as in "*   x", are kept
            "{} {}\n", stars, headline . trim_end () ) );
          if custom_id_targets . contains (&node . pid) {
            out . push_str ( & format! (
              ":PROPERTIES:\n:CUSTOM_ID: {}\n:END:\n", node . pid ) ); }}
        if let Some (body) = node . body . as_deref () {
          if ! body . trim () . is_empty () {
            let body : String = defuse_headline_lines (
              & rewrite_links ( body, target, homes,
                                graph, broken, warnings ));
            out . push_str ( body . trim_end_matches ('\n') );
            out . push ('\n'); }} }, }}
  out }

/// Rewrite every `[[id:UID][label]]` in `text` to a relative org
/// link, resolving UID to its export home (or the broken-link sink).
fn rewrite_links (
  text           : &str,
  current_target : &str,
  homes          : &HashMap<ID, Home>,
  graph          : &ExportGraph,
  broken         : &mut usize,
  warnings       : &mut Vec<String>,
) -> String {
  let sink_pid : ID = ID::from (BROKEN_LINK_SINK_ID);
  let mut out : String = String::new ();
  let mut copied_up_to : usize = 0;
  for (range, link) in links_with_wrapped_labels_and_ranges_from_text (text) {
    out . push_str (&text [copied_up_to .. range . start]);
    copied_up_to = range . end;
    let label : &str = &link . label;
    let pid : ID = graph . resolve_pid (&link . gnid);
    out . push_str (& match homes . get (&pid) {
      Some (home) => org_link_for_home (home, current_target, label),
      None => {
        *broken += 1;
        match homes . get (&sink_pid) {
          Some (sink) =>
            org_link_for_home (sink, current_target, label),
          None => {
            warnings . push ( format! (
              "broken link to {} ({:?}): not exported under this \
               skgrepo restriction, and the broken-link note is not either; \
               emitting the label as plain text",
              pid, label ) );
            label . to_string () }, }}, } ); }
  out . push_str (&text [copied_up_to ..]);
  out }


fn org_link_for_home (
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
fn link_uses_pid_as_custom_id (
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
fn relpath (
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

/// A body line that Org would read as a headline ('*'s then a space)
/// would split the exported document. Inside a '#+begin_' block, Org's
/// own comma escape hides it; elsewhere, two leading spaces make it a
/// list item (for '* ') or plain text.
fn defuse_headline_lines (
  body : &str,
) -> String {
  let org_blocks : Vec<Range<usize>> = org_literal_ranges (body)
    . into_iter ()
    . filter ( |range| body [range . clone ()] . trim_start ()
                       . to_ascii_lowercase () . starts_with ("#+begin_") )
    . collect ();
  let mut out : String = String::new ();
  let mut line_start : usize = 0;
  for line in body . split_inclusive ('\n') {
    let looks_like_headline : bool = {
      let stars : usize = line . bytes () . take_while (|b| *b == b'*') . count ();
      stars > 0 && line [stars ..] . starts_with (' ') };
    if looks_like_headline {
      let in_org_block : bool = org_blocks . iter ()
        . any ( |range| range . start < line_start && line_start < range . end );
      out . push_str (if in_org_block { "," } else { "  " }); }
    out . push_str (line);
    line_start += line . len (); }
  out }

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

fn title_has_link (
  node : &Graphnode,
) -> bool {
  LINK_PATTERN . is_match (&node . title) }

/// A headline's own CUSTOM_ID, declared in a property drawer that
/// begins its body (as in an imported document), addresses it best;
/// failing that, its PID does when its title has a link.
fn org_search_for_heading (
  node : &Graphnode,
) -> String {
  if let Some (custom_id) = own_custom_id (node) {
    format! ("#{}", custom_id) }
  else if title_has_link (node) { format! ("#{}", node . pid) }
  else { format! ("*{}", anchor_text (node)) }}

/// The CUSTOM_ID in the property drawer that begins 'node''s body, if
/// any. Exported right after the headline, that drawer is the
/// headline's.
fn own_custom_id (
  node : &Graphnode,
) -> Option<String> {
  let mut lines = node . body . as_deref () ? . lines ()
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

fn anchor_text (
  node : &Graphnode,
) -> String {
  replace_each_link_with_its_label (&node . title)
    . trim () . to_string () }

#[cfg(test)]
#[path = "../tests/unit/export_org.rs"]
mod tests;
