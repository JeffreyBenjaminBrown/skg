//! Building a graph straddle: the before-graph read from HEAD and paired
//! with the live graph ('GraphStraddle::from_head_and_live'), and a
//! connection's straddle brought up to date, rebuilt only when HEAD
//! moved ('current_graph_straddle_in_slot').

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::complete_validation::validated_graph;
use crate::git_ops::changed_skg_paths::foreign_changed_node_count;
use crate::git_ops::git_snapshot::{
  owned_head_identity, read_owned_head_graph_snapshot_maybe_cached};
use crate::git_ops::git_snapshot_types::GraphSnapshot;
use crate::graph_straddle::types::GraphStraddle;
use crate::telescope::invariants::TelescopeViolation;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

use std::collections::HashSet;
use std::sync::Arc;

impl GraphStraddle {
  /// Read the before-graph from HEAD and pair it with the live graph.
  /// Refuses when an owned skgrepo is not in a gitrepo or has no HEAD
  /// commit, and when HEAD fails the usual whole-graph validation
  /// (e.g. a duplicate ID).
  pub fn from_head_and_live (
    config : &SkgConfig,
    live   : Arc<InRustGraph>,
  ) -> Result<GraphStraddle, String> {
    GraphStraddle::from_head_identity_and_live (
      config, owned_head_identity (config) ?, live ) }

  fn from_head_identity_and_live (
    config        : &SkgConfig,
    head_identity : String,
    live          : Arc<InRustGraph>,
  ) -> Result<GraphStraddle, String> {
    let git_snapshot : GraphSnapshot =
      read_owned_head_graph_snapshot_maybe_cached (
        config, &head_identity ) ?;
    let nodes : Vec<Graphnode> =
      git_snapshot . nodes . into_values () . collect ();
    let (before, _telescope_warnings, _follow_rule_warnings)
      : (InRustGraph, Vec<(ID, TelescopeViolation)>, Vec<String>) =
      validated_graph (config, &nodes)
      . map_err ( |e| format! ("At HEAD: {}", e) ) ?;
    Ok ( GraphStraddle::new (
      Arc::new (before), live, head_identity,
      foreign_changed_node_count (config),
      owned_skgrepos_of (config) )) }

  /// The same before-graph, paired with a newer live graph.
  pub fn with_after (
    &self,
    live : Arc<InRustGraph>,
  ) -> GraphStraddle {
    GraphStraddle::new (
      self . before . clone (), live, self . head_identity . clone (),
      self . foreign_changed_nodes, self . owned_skgrepos . clone () ) }
}

/// The names of the skgrepos 'config' owns.
pub fn owned_skgrepos_of (
  config : &SkgConfig,
) -> HashSet<SkgrepoName> {
  config . skgrepos . iter ()
    . filter ( |(_, skgrepo)| skgrepo . owned )
    . map ( |(name, _)| name . clone () )
    . collect () }

/// The graph straddle held in 'slot' (a connection's
/// 'ViewsState::graph_straddle'), brought up to date: rebuilt when an
/// owned skgrepo's HEAD moved (which a git-commit does), re-paired
/// when the live graph changed, otherwise reused.
pub fn current_graph_straddle_in_slot (
  slot   : &mut Option<Arc<GraphStraddle>>,
  config : &SkgConfig,
  live   : Arc<InRustGraph>,
) -> Result<Arc<GraphStraddle>, String> {
  let head_identity : String =
    owned_head_identity (config) ?;
  let straddle : Arc<GraphStraddle> =
    match slot . as_ref () {
      Some (straddle) if straddle . head_identity == head_identity
                      && Arc::ptr_eq (&straddle . after, &live) =>
        straddle . clone (),
      Some (straddle) if straddle . head_identity == head_identity =>
        Arc::new ( straddle . with_after (live) ),
      _ =>
        Arc::new ( GraphStraddle::from_head_identity_and_live (
          config, head_identity, live ) ? ), };
  *slot = Some (straddle . clone ());
  Ok (straddle) }
