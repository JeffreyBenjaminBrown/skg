//! The "mark reply swaths processed" request ('docs/diff-view.org',
//! "Marking reply swaths"): mark processed every leaf recorded by the
//! nodes of the reply swaths from one skgrepo to another
//! ('server/diff_view/reply_swaths.rs'), in the processed store, which
//! is then written to disk. The commit of the processed then takes
//! those nodes ('stage and commit' with '(processed-only . t)').
//!
//! Request:
//!   ((request . "mark reply swaths processed")
//!    (follower-skgrepo . "SKGREPO") (followee-skgrepo . "SKGREPO"))
//! Answer:
//!   ((replies R) (nodes N) (marked M) (processed-summary ...)
//!    (errors (...)) (warnings (...)))
//! R counts the replies, N the nodes of their swaths, M the leaves
//! newly marked. A rerender stream follows, as after a commit: one
//! view per open buffer of the diff view when some leaf was newly
//! marked, else empty.
//!
//! Refused unless the connection is unrestricted, as the diff view is,
//! and unless both skgrepos are configured and the follower's is
//! owned. The save's mutation gate is held while the marks are set,
//! so that they are set at the fingerprints of one graph.

use crate::diff_view::processed_store::ProcessedStore;
use crate::diff_view::processed_summary::{
  BufferProcessedSummary, ProcessedSummary, processed_response_sexp,
  processed_summary};
use crate::diff_view::reply_swaths::{ReplySwaths, reply_swaths};
use crate::graph_straddle::build::current_graph_straddle_in_slot;
use crate::graph_straddle::types::GraphStraddle;
use crate::serve::ViewsState;
use crate::serve::handlers::stage_and_commit::stream_rerender_diffView_views;
use crate::serve::protocol::TcpToClient;
use crate::serve::rerender_stream::stream_empty_rerender;
use crate::serve::util::{
  send_response_with_length_prefix, sexp_to_client_string,
  tag_sexp_response, value_from_request_sexp};
use crate::skgrepo_sets::{SkgrepoRestriction, require_unrestricted};
use crate::types::env::{MutationGate, RuntimeGeneration, SkgEnv};
use crate::types::misc::SkgrepoName;

use futures::executor::block_on;
use sexp::{Atom, Sexp};
use std::net::TcpStream;
use std::sync::{Arc, MutexGuard};

/// What marking the reply swaths did.
#[derive(Clone, Debug)]
pub struct MarkedReplySwaths {
  pub replies  : usize,
  pub nodes    : usize,
  /// The leaves marked that were not marked at their fingerprint.
  pub marked   : usize,
  pub summary  : ProcessedSummary,
  pub warnings : Vec<String>,
}

pub fn handle_mark_reply_swaths_request (
  stream              : &mut TcpStream,
  request             : &str,
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  let answer : Result<MarkedReplySwaths, String> =
    value_from_request_sexp ("follower-skgrepo", request)
    . and_then ( |follower|
      value_from_request_sexp ("followee-skgrepo", request)
      . map ( |followee| (follower, followee) ))
    . and_then ( |(follower, followee)| mark_reply_swaths_processed (
      env, views_state, skgrepo_restriction,
      &SkgrepoName::from (follower), &SkgrepoName::from (followee) ));
  send_response_with_length_prefix (
    stream, &tag_sexp_response (
      TcpToClient::MarkReplySwaths,
      &mark_reply_swaths_response_sexp (&answer) ));
  match answer {
    Ok (marked) if marked . marked > 0 =>
      stream_rerender_diffView_views (
        stream, env, views_state, skgrepo_restriction ),
    _ => stream_empty_rerender (stream), }}

/// See the module comment.
pub fn mark_reply_swaths_processed (
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
  follower_home       : &SkgrepoName,
  followee_home       : &SkgrepoName,
) -> Result<MarkedReplySwaths, String> {
  require_unrestricted ("Marking reply swaths", skgrepo_restriction) ?;
  let mutation_gate : MutationGate = env . mutation_gate ();
  let _mutation_guard = block_on ( mutation_gate . lock () );
  let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
  for skgrepo in [ follower_home, followee_home ] {
    if ! runtime . config . skgrepos . contains_key (skgrepo) {
      return Err ( format! ( "No skgrepo is named {}.", skgrepo )); }}
  if ! runtime . config . skgrepo_is_owned (follower_home) {
    return Err ( format! (
      "{} is not yours, so nothing in it is new.", follower_home )); }
  let straddle : Arc<GraphStraddle> = current_graph_straddle_in_slot (
    &mut views_state . graph_straddle, &runtime . config,
    runtime . graph . clone () )
    . map_err ( |e| format! ( "Cannot mark reply swaths: {}", e )) ?;
  let swaths : ReplySwaths =
    reply_swaths (&straddle, follower_home, followee_home);
  let mut store : MutexGuard<ProcessedStore> =
    env . runtime . lock_processed_store ();
  let mut marked : usize = 0;
  for key in &swaths . leaves {
    let fingerprint : u64 = straddle . change_leaves () . leaf_fingerprint (key)
      . expect ("a leaf of the forest");
    if ! store . is_processed (key, fingerprint) {
      store . mark ( key . clone (), fingerprint );
      marked += 1; }}
  let mut warnings : Vec<String> = Vec::new ();
  if swaths . replies . is_empty () {
    warnings . push ( format! (
      "No new note homed in {} follows a note homed in {}.",
      follower_home, followee_home )); }
  if marked > 0 {
    store . save ( &runtime . config . processed_marks_path () )
      . map_err ( |e| format! (
        "The marks were set, but not written to disk: {}", e )) ?; }
  let summary : ProcessedSummary =
    processed_summary (&runtime . config, &straddle, &store);
  Ok ( MarkedReplySwaths {
    replies : swaths . replies . len (),
    nodes   : swaths . nodes . len (),
    marked, summary, warnings } ) }

/// See the module comment.
pub fn mark_reply_swaths_response_sexp (
  answer : &Result<MarkedReplySwaths, String>,
) -> String {
  let count = |key : &str, n : usize| -> Sexp {
    Sexp::List ( vec! [ Sexp::Atom ( Atom::S ( key . to_string () )),
                        Sexp::Atom ( Atom::I ( n as i64 )) ] ) };
  sexp_to_client_string ( &match answer {
    Err (error) =>
      processed_response_sexp ( Vec::new (), None, &[ error . clone () ], &[] ),
    Ok (marked) => processed_response_sexp (
      vec! [ count ("replies", marked . replies),
             count ("nodes",   marked . nodes),
             count ("marked",  marked . marked) ],
      Some ( &BufferProcessedSummary {
        summary : marked . summary . clone (),
        changes_not_editable_here : 0 } ),
      &[], &marked . warnings ), } ) }
