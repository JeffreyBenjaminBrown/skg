//! Event collection: one preorder walk of a root's content tree
//! ('collect_events'), whose events both the homes and the rendering
//! read, so that every link agrees with what is rendered.

use super::ExportGraph;
use super::discover::ExportRoot;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::ID;
use crate::types::nodes::complete::Graphnode;

use std::collections::HashSet;

pub(super) enum EvKind {
  Normal,   // an ordinary content node: headline + body, recurse
  LinkLeaf, // a nested export root, or a repeat already rendered in
            // this file (a diamond's later branch, or a cycle):
            // render as a link to its home, do not recurse
  TitleOnly, // a note the restriction keeps out, of a skgrepo the
             // root's marker extends titles to: its headline alone,
             // no body, nothing beneath, and no home
}

pub(super) struct Ev {
  pub(super) pid   : ID,
  pub(super) depth : usize,
  pub(super) kind  : EvKind,
}

/// Preorder DFS over the content tree of one root, producing the
/// event stream rendered (and used to build homes). Iterative (an
/// explicit stack), so an arbitrarily deep outline cannot overflow
/// the call stack. A monotonic per-file `rendered` set means each
/// node's content is exported at most once per file: a node reached again
/// (whether as a diamond's later branch or as a cycle back to an
/// ancestor) becomes a LinkLeaf to its home rather than having
/// its content exported again -- so a wide DAG cannot blow up and content is not
/// duplicated within a file. A child the restriction keeps out is
/// omitted, with everything beneath it, unless its home skgrepo is one
/// the root's marker extends titles to: then it is a TitleOnly leaf.
pub(super) fn collect_events (
  root  : &ExportRoot,
  graph : &ExportGraph,
) -> Vec<Ev> {
  let restriction : &SkgrepoRestriction = graph . restriction;
  let mut out : Vec<Ev> = Vec::new ();
  let mut rendered : HashSet<ID> = HashSet::new ();
  // (pid, depth, is_root, title_only)
  let mut stack : Vec<(ID, usize, bool, bool)> =
    vec! [ (root . root_pid . clone (), 1, true, false) ];
  while let Some ((pid, depth, is_root, title_only)) = stack . pop () {
    let node : &Graphnode = match graph . by_pid . get (&pid) {
      Some (n) => n,
      None     => continue, };
    if title_only {
      out . push ( Ev { pid, depth, kind : EvKind::TitleOnly } );
      continue; }
    if ( ! is_root && graph . roots_by_pid . contains_key (&pid) )
       || rendered . contains (&pid) {
      out . push ( Ev { pid, depth, kind : EvKind::LinkLeaf } );
      continue; }
    rendered . insert ( pid . clone () );
    out . push ( Ev { pid, depth, kind : EvKind::Normal } );
    // Collect valid children in order, then push reversed so they
    // pop (and thus render) in forward order.
    let mut kids : Vec<(ID, bool)> = Vec::new ();
    for member in node . contains . iter () {
      if ! SkgrepoRestriction::record_is_visible (restriction, &member . relRepo) { continue; } // the relationship's
        // skgrepo is restricted: the visible composition omits it, even when
        // the child's home is unrestricted.
      let cpid : ID = graph . resolve_pid (&member . member);
      if graph . marker_pids . contains (&cpid) { continue; } // markers never render
      let child : &Graphnode = match graph . by_pid . get (&cpid) {
        Some (c) => c,
        None     => continue, }; // dangling contains entry: silently skip
      let restricted : bool =
        SkgrepoRestriction::node_is_restricted (restriction, &child . home_skgrepo);
      if restricted
         && ! root . titles_only_from . contains (&child . home_skgrepo)
      { continue; } // omit restricted (recursive)
      kids . push ((cpid, restricted)); }
    for (cpid, title_only) in kids . into_iter () . rev () {
      stack . push ( (cpid, depth + 1, false, title_only) ); }}
  out }
