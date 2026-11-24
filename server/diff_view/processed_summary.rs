//! The processed summary ('docs/diff-view.org', "The processed
//! summary"): the straddle's changes counted in changed nodes, the
//! unit a commit takes, by the rule a commit of the processed applies
//! ('processed_commit_choice'), so that it predicts what the commit
//! takes; a buffer's, which adds how many leaves it cannot edit
//! ('buffer_processed_summary_for'); and the response that reports one
//! ('processed_response_sexp').

use crate::diff_view::commit_choice::{CommitChoice, processed_commit_choice};
use crate::diff_view::processed_store::ProcessedStore;
use crate::diff_view::pruned_change_view::nodes_editable_in_diffView;
use crate::graph_straddle::types::GraphStraddle;
use crate::serve::util::format_string_list_sexp;
use crate::types::config::SkgConfig;
use crate::types::env::SkgEnv;
use crate::types::misc::ID;
use crate::types::tree::forest::ViewForest;

use sexp::{Atom, Sexp};
use std::collections::{BTreeSet, HashSet};
use std::sync::MutexGuard;

/// What the client shows after a save of a diff-view buffer, counted
/// in changed nodes ('ChangeLeaves::changed_nodes'), the unit a commit
/// takes. 'order_only_nodes' counts those whose only change is the
/// order of some list ('ChangeLeaves::order_only_pids'). The
/// changed nodes of the foreign skgrepos are counted apart, and never
/// processed. 'waiting_nodes' are processed nodes that a commit of the
/// processed would hold back ('CommitChoice').
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ProcessedSummary {
  pub processed_nodes       : usize,
  pub changed_nodes         : usize,
  pub foreign_changed_nodes : usize,
  pub order_only_nodes      : usize,
  pub waiting_nodes         : usize,
}

/// The processed summary a save of a diff-view buffer reports: that of the
/// whole changeset, and how many of its leaves are not editable in
/// the buffer (their recorder is not among the nodes
/// 'nodes_editable_in_diffView' returns for it).
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct BufferProcessedSummary {
  pub summary                   : ProcessedSummary,
  pub changes_not_editable_here : usize,
}

impl BufferProcessedSummary {
  /// '(processed-summary (processed N) (changed M) (foreign F)
  /// (order-only O) (waiting W) (notEditable K))'.
  pub fn to_sexp (
    &self,
  ) -> Sexp {
    let entry = |key : &str, count : usize| -> Sexp {
      Sexp::List ( vec! [ Sexp::Atom ( Atom::S ( key . to_string () )),
                          Sexp::Atom ( Atom::I ( count as i64 )) ] ) };
    Sexp::List ( vec! [
      Sexp::Atom ( Atom::S ( "processed-summary" . to_string () )),
      entry ( "processed",   self . summary . processed_nodes ),
      entry ( "changed",     self . summary . changed_nodes ),
      entry ( "foreign",     self . summary . foreign_changed_nodes ),
      entry ( "order-only",  self . summary . order_only_nodes ),
      entry ( "waiting",     self . summary . waiting_nodes ),
      entry ( "notEditable", self . changes_not_editable_here ), ] ) }
}

/// The response of a request that can report a processed summary:
///   (LEADING... (processed-summary ...) (errors (...)) (warnings (...)))
/// 'leading' are the request's own entries; the summary is there when
/// one is given.
pub fn processed_response_sexp (
  leading  : Vec<Sexp>,
  summary  : Option<&BufferProcessedSummary>,
  errors   : &[String],
  warnings : &[String],
) -> Sexp {
  Sexp::List (
    leading . into_iter ()
      . chain ( processed_response_trailing_entries (
        summary, errors, warnings ))
      . collect () ) }

/// The entries of 'processed_response_sexp' after the leading ones,
/// for a response whose leading entries are printed by hand.
pub fn processed_response_trailing_entries (
  summary  : Option<&BufferProcessedSummary>,
  errors   : &[String],
  warnings : &[String],
) -> Vec<Sexp> {
  summary . map ( |summary| summary . to_sexp () ) . into_iter ()
    . chain ( [ format_string_list_sexp ("errors", errors),
                format_string_list_sexp ("warnings", warnings) ] )
    . collect () }

/// The processed summary of the straddle's changes, in nodes. Its
/// 'waiting_nodes' come from the same rule a commit applies
/// ('processed_commit_choice').
pub fn processed_summary (
  config   : &SkgConfig,
  straddle : &GraphStraddle,
  store    : &ProcessedStore,
) -> ProcessedSummary {
  let choice : CommitChoice =
    processed_commit_choice (config, straddle, store, &BTreeSet::new ());
  ProcessedSummary {
    processed_nodes       : choice . processed . len (),
    changed_nodes         : choice . changed . len (),
    foreign_changed_nodes : straddle . foreign_changed_nodes,
    order_only_nodes      : straddle . order_only_pids () . len (),
    waiting_nodes         : choice . waiting . len (), } }

/// The processed summary, with the count of leaves whose recorder
/// is not among 'editable_here' (the nodes a buffer makes editable,
/// 'nodes_editable_in_diffView').
pub fn buffer_processed_summary (
  config        : &SkgConfig,
  straddle      : &GraphStraddle,
  store         : &ProcessedStore,
  editable_here : &HashSet<ID>,
) -> BufferProcessedSummary {
  BufferProcessedSummary {
    summary                   : processed_summary (config, straddle, store),
    changes_not_editable_here :
      straddle . change_leaves () . leaves_not_recorded_by (editable_here), } }

impl ProcessedSummary {
  /// Every changed node of the owned skgrepos is processed.
  pub fn is_complete (
    &self,
  ) -> bool {
    self . processed_nodes == self . changed_nodes }
}

/// The processed summary of a buffer of the diff view, from
/// 'straddle' and the marks in the store: the changeset's counts, and
/// how many leaves are recorded by a node that 'viewforest' does not
/// make editable ('nodes_editable_in_diffView').
pub fn buffer_processed_summary_for (
  env        : &SkgEnv,
  straddle   : &GraphStraddle,
  viewforest : &ViewForest,
) -> BufferProcessedSummary {
  let store : MutexGuard<ProcessedStore> =
    env . runtime . lock_processed_store ();
  buffer_processed_summary (
    &env . runtime_snapshot () . config, straddle, &store,
    &nodes_editable_in_diffView (viewforest) ) }
