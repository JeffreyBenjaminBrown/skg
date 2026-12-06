//! The "follow-empty" request ('docs/api-and-formats.org', "Follow
//! empty"): plan an empty follower ('server/follow_empty.rs'), and unless
//! the request is a preview, write it and rerender the open views
//! that show the note followed or a mirror of it. Every answer is a
//! "follow-empty" response followed by a rerender stream, empty for a
//! preview or a refusal. The request is itself the
//! approval of the follower, so no follow confirmation is asked.

use crate::dbs::in_rust_graph::mirrors::mirror_pids_ignoring_restriction;
use crate::dbs::in_rust_graph::new_handle;
use crate::follow_empty::{
  FollowEmptyPlan, FollowEmptyRefusal, FollowEmptyRequest, plan_follow_empty};
use crate::rerender_pass::DiffViewBufferRerender;
use crate::save::update_graph_minus_nodeMerges_with_hoist_approval;
use crate::serve::ViewsState;
use crate::serve::protocol::TcpToClient;
use crate::serve::rerender_stream::{
  PreparedRerenders, RerenderRequest, RerenderSelector,
  leave_out_views_needing_text_release, prepare_rerender_views,
  stream_empty_rerender, stream_prepared_rerenders};
use crate::serve::util::{
  format_string_list_sexp, send_response_with_length_prefix,
  sexp_to_client_string, string_entry_sexp, tag_sexp_response,
  value_from_request_sexp};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::env::SkgEnv;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::sexp::extract_string_list_from_sexp;
use crate::types::views_state::ViewforestId;

use futures::executor::block_on;
use sexp::Sexp;
use std::collections::HashSet;
use std::net::TcpStream;

pub fn handle_follow_empty_request (
  stream              : &mut TcpStream,
  request             : &str,
  env                 : &mut SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  let (follow_empty_request, preview, excluded) :
    (FollowEmptyRequest, bool, HashSet<ViewforestId>) =
    match follow_empty_request_from (request) {
      Ok (parsed) => parsed,
      Err (e) => return refuse (stream, &FollowEmptyRefusal::Plain (e)), };
  // Planning and writing are one mutation, so that the plan is the
  // graph's when it is written.
  let mutation_gate = env . mutation_gate ();
  let mutation_guard = block_on (mutation_gate . lock ());
  let runtime = env . runtime_snapshot ();
  let plan : FollowEmptyPlan = match plan_follow_empty (
    &runtime . graph, &runtime . config, skgrepo_restriction, &follow_empty_request )
  { Ok (plan) => plan,
    Err (refusal) => return refuse (stream, &refusal), };
  if preview {
    drop (mutation_guard);
    send_response_with_length_prefix (
      stream, &tag_sexp_response (
        TcpToClient::FollowEmpty, &plan_response (&plan, true) ));
    stream_empty_rerender (stream);
    return; }
  let working_graph = new_handle ( (*runtime . graph) . clone () );
  if let Err (e) = update_graph_minus_nodeMerges_with_hoist_approval (
    plan . node_instructions (), &[], (*runtime . config) . clone (),
    &runtime . tantivy_index, &working_graph, &HashSet::new () )
  { return refuse (stream, &FollowEmptyRefusal::Plain ( format! (
      "The empty follower's write failed, so nothing was written: {}", e ))); }
  env . runtime . swap_in (
    runtime . config . clone (), working_graph . load_full (),
    runtime . tantivy_index . clone ());
  drop (mutation_guard);
  send_response_with_length_prefix (
    stream, &tag_sexp_response (
      TcpToClient::FollowEmpty, &plan_response (&plan, false) ));
  stream_rerender_views_showing_the_follow (
    stream, env, views_state, skgrepo_restriction, &plan, &excluded ); }

/// The request's fields: '(id . ID)', and optionally '(into .
/// SKGREPO)', '(context . ID)', '(preview . "true")' and
/// '(exclude-view-ids "V" ...)', the views a rerender must leave
/// alone (the client's buffers with unsaved edits).
fn follow_empty_request_from (
  request : &str,
) -> Result<(FollowEmptyRequest, bool, HashSet<ViewforestId>), String> {
  let optional = |key : &str| -> Option<String> {
    value_from_request_sexp (key, request) . ok ()
      . filter ( |value| ! value . is_empty () ) };
  let original : ID = ID::from (
    optional ("id") . ok_or_else ( ||
      "A follow-empty request names the note to follow: (id . ID)." . to_string () ) ? );
  let parsed : Sexp = sexp::parse (request) . map_err ( |e| e . to_string () ) ?;
  let excluded : HashSet<ViewforestId> =
    if request . contains ("(exclude-view-ids") {
      extract_string_list_from_sexp (&parsed, "exclude-view-ids") ?
        . into_iter () . map (ViewforestId::from_client_string) . collect ()
    } else { HashSet::new () };
  Ok (( FollowEmptyRequest {
          original,
          into    : optional ("into") . map ( |s| SkgrepoName::from (s . as_str ()) ),
          context : optional ("context") . map (ID::from), },
        optional ("preview") . as_deref () == Some ("true"),
        excluded )) }

/// '((preview "true"|"false") (lines (...)) (follow-id ID))', with no
/// 'follow-id' for a preview, whose follower is not made.
fn plan_response (
  plan    : &FollowEmptyPlan,
  preview : bool,
) -> String {
  let mut entries : Vec<Sexp> = vec! [
    string_entry_sexp ( "preview", if preview { "true" } else { "false" } ),
    format_string_list_sexp ( "lines", &plan . lines ) ];
  if ! preview {
    entries . push ( string_entry_sexp ( "follow-id", plan . follow_pid () . as_str () )); }
  sexp_to_client_string ( &Sexp::List (entries) ) }

/// A refusal, and the empty rerender stream every answer is followed
/// by: '((refusal TEXT))', with '(choose-skgrepo (S ...))
/// (suggested-skgrepo S)' where the user must choose.
fn refuse (
  stream  : &mut TcpStream,
  refusal : &FollowEmptyRefusal,
) {
  let mut entries : Vec<Sexp> = vec! [ string_entry_sexp ("refusal", refusal . message ()) ];
  if let FollowEmptyRefusal::ChooseSkgrepo { choices, suggested, .. } = refusal {
    entries . push ( format_string_list_sexp (
      "choose-skgrepo",
      &choices . iter () . map ( |s| s . to_string () ) . collect::<Vec<String>> () ));
    entries . push ( string_entry_sexp ( "suggested-skgrepo", suggested . as_str () )); }
  send_response_with_length_prefix (
    stream, &tag_sexp_response (
      TcpToClient::FollowEmpty, &sexp_to_client_string ( &Sexp::List (entries) )));
  stream_empty_rerender (stream); }

/// Rerender the open views, but those excluded, that show the note
/// followed or a mirror of it: its followed-and-followers folder gains the follower, and
/// where the perspective ranks the follower first, the follower stands in its
/// place.
fn stream_rerender_views_showing_the_follow (
  stream              : &mut TcpStream,
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
  plan                : &FollowEmptyPlan,
  excluded            : &HashSet<ViewforestId>,
) {
  let runtime = env . runtime_snapshot ();
  let seeds : HashSet<ID> =
    [ plan . spec . original_gnid . clone (), plan . follow_pid () . clone () ]
    . into_iter () . collect ();
  let affected : HashSet<ID> =
    mirror_pids_ignoring_restriction (&runtime . graph, &seeds);
  let mut prepared : PreparedRerenders = prepare_rerender_views (
    env, runtime, views_state,
    RerenderRequest {
      restriction : skgrepo_restriction,
      selector    : RerenderSelector::Where ( Box::new (
        |viewforest_id, state| ! excluded . contains (viewforest_id)
          && state . pids . iter () . any ( |pid| affected . contains (pid) ))),
      diffView_buffer_rerender : DiffViewBufferRerender::RefreshOnly, } );
  leave_out_views_needing_text_release (
    &mut prepared, skgrepo_restriction, "follow-empty-rerender" );
  stream_prepared_rerenders (stream, views_state, prepared); }
