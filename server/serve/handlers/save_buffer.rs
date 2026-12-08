//! The "save buffer" request, skg's central write: a saved buffer
//! becomes a plan ('from_text.rs'), the plan is carried out
//! ('save.rs'), and the saved view and every other open view it
//! changed are rerendered and streamed back ('rerender_pass.rs').
//! 'handle_save_buffer_request' reads the request and sends the early
//! lock; 'update_from_and_rerender_buffer_with_approvals_or_preview'
//! runs the pipeline, and its shorter-named forms run it with defaults.
//! Instead of saving, the answer may be a preview or a confirmation to
//! ask for (follows, strandeds, deletes under a skgrepo restriction,
//! telescope hoists, overPrivateText text). The request's
//! fields and answers are 'docs/api-and-formats.org', "Save buffer".
//! The request's fields are read by 'save_buffer/request.rs' (the
//! answers to the confirmations as one 'SaveApprovals'), and the
//! answers built and sent by 'save_buffer/response.rs'. Stale
//! graphnodes are 'from_text/save_staleness.rs'; conflicting dirty views,
//! 'save_dependencies/'.

pub mod request;
pub mod response;

use request::{
  named_diffView_buffer_kind_from_request,
  parse_save_request_envelope,
  perspective_from_save_request,
  preview_from_request,
  save_approvals_from_request,
  save_point_position_from_request,
};
use response::{
  SaveResponse, send_preview_refusal, send_save_refusal, send_save_response };
use crate::dbs::in_rust_graph::{
  InRustGraph, InRustGraphHandle,
  in_rust_graph_coherent_with_nodeInstructions_in, new_handle };
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::echoed_text::title_of_note_under;
use crate::from_text::mirrored_content_edits::draw_afresh_the_flock_folders_beside_dismissed_folders;
use crate::from_text
  ::buffer_to_validated_saveplan_with_follow_skgrepos_in_graph;
use crate::from_text::strandeds::{
  StrandedsReview, StrandedRelationship,
  raised_relationship_warning, reset_to_default_relationships,
  stranded_relationships};
use crate::save::{PreparedSave, prepare_save_under_mutation_gate};
use crate::save::delete_propagation::{
  apply_delete_propagation_cleanup,
  DeleteFrom,
  restricted_records_naming_deleted_graphnodes,
};
use crate::serve::ViewsState;
use crate::skgrepo_sets::{SkgrepoRestriction, require_unrestricted};
use crate::serve::protocol::TcpToClient;
use crate::telescope::hoist::{
  HoistCandidate,
  candidates_from_disk as hoist_candidates_from_disk,
  needs_confirmation as hoist_needs_confirmation,
  repair_saves_for_unwritten_candidates,
};
use crate::diff_view::processed_requests::{
  consume_processed_requests, viewforest_has_processed_requests};
use crate::diff_view::restore_requests::{
  add_restore_instructions, viewforest_has_restore_requests};
use crate::graph_straddle::build::current_graph_straddle_in_slot;
use crate::graph_straddle::types::GraphStraddle;
use crate::serve::handlers::save_dependencies::{
  SaveAffectedIds, dirty_view_conflicts, format_conflict_error,
};
use crate::from_text::save_staleness::{
  WhatTheBaselineShows, left_as_the_graph_has_it_warning, stale_write_errors,
  what_the_baseline_shows};
use crate::serve::util::{
  viewforest_id_from_request,
  format_lock_views_sexp,
  read_length_prefixed_content,
  send_response_with_length_prefix,
  tag_sexp_response };
use crate::from_text::follow::build_follow_confirmation_buffer;
use crate::types::env::{RuntimeGeneration, SkgEnv};
use crate::types::errors::{BufferValidationError, SaveError, format_save_error_as_org};
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;
use crate::types::save::{
  Followspec, NodeInstruction, PostSkgsaveCommitNoticeCandidate, SavePlan,
  SkgrepoMove, UneditedStaleGraphnode };
use crate::types::tree::forest::ViewForest;
use crate::types::views_state::{DiffViewBufferKind, Perspective, ViewforestId, ViewnodeIdRecord};
use crate::rerender_pass::update_views_after_save;
use crate::view_snapshots::record_received;

use futures::executor::block_on;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::error::Error;
use std::io::BufReader;
use std::net::TcpStream;
use std::ops::ControlFlow;
use std::sync::Arc;


#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ClientViewSnapshot {
  pub viewforest_id : ViewforestId,
  pub dirty    : bool,
  pub baseline : Option<String>,
  pub current  : Option<String>,
}

pub struct SaveRequestEnvelope {
  pub saved_buffer : String,
  /// The saved buffer's baseline: its text as the server last drew it,
  /// before any edit. A new empty view's is the text the client
  /// created it with.
  pub baseline     : String,
  pub other_views  : Vec<ClientViewSnapshot>,
}

/// The user's answers to the confirmations a save can ask for, as the
/// request carries them ('save_approvals_from_request'). A save that
/// carries none ('SaveApprovals::default') asks each question it
/// meets; the client re-issues it with the answer once the user gives
/// it.
#[derive(Clone, Debug, Default)]
pub struct SaveApprovals {
  /// Following is gated on confirmation: the first save returns a
  /// follow-confirmation buffer, and the client re-issues the save with
  /// '(approved-follows . "true")' once the user approves (the same
  /// retry shape used by other request-scoped confirmations).
  pub approved_follows      : bool,
  /// The per-follow clone skgrepos the user chose in the confirmation
  /// buffer (keyed by N's pid), riding back on the approve re-save.
  /// Empty otherwise.
  pub follow_skgrepos       : HashMap<ID, SkgrepoName>,
  /// The PIDs whose title or body text, held in a skgrepo more private
  /// than the node's home, the user approved writing at home
  /// ('telescope/hoist.rs').
  pub approved_hoist_pids : HashSet<ID>,
  /// Which relationships a home skgrepo move strands the user chose to
  /// reset, once asked.
  pub strandeds_review    : StrandedsReview,
  /// Where the save's deletes may strip the deleted IDs, once asked.
  pub delete_from         : DeleteFrom,
}

#[derive(Clone)]
pub struct SavePointPosition {
  pub point_lines_below_focused_headline    : usize,
  pub point_column                          : usize,
  pub point_screen_lines_below_window_start : usize,
}


/// Handles save buffer requests from Emacs.
/// - Reads the buffer content (with length prefix).
/// - Sends the early broad lock (viewforest_ids_of_views_to_lock) before the slow pipeline.
/// - Runs 'update_from_and_rerender_buffer_with_approvals_or_preview' (parse + validate -> SavePlan, update
///   the graph, then rerender + stream the saved and collateral views).
/// - Responds to Emacs (with length prefix).
pub fn handle_save_buffer_request (
  reader     : &mut BufReader <TcpStream>,
  stream     : &mut TcpStream, // PITFALL: writes to the same TCP stream as 'reader'
  request    : &str,
  env        : &mut SkgEnv,
  views_state : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  let viewforest_id_from_request_result : Result<ViewforestId, String> =
    viewforest_id_from_request (request);
  let save_point_position : Option<SavePointPosition> =
    save_point_position_from_request (request);
  let approvals : SaveApprovals =
    save_approvals_from_request (request);
  let preview : bool = // only say what the save would hide; write nothing
    preview_from_request (request);
  let named_diffView_buffer_kind_result : Result<Option<DiffViewBufferKind>, String> =
    named_diffView_buffer_kind_from_request (request);
  let perspective_result : Result<Perspective, String> =
    perspective_from_save_request (
      request, & env . runtime_snapshot () . config );
  send_early_broad_save_lock (
    stream, &viewforest_id_from_request_result, views_state );
  match ( read_length_prefixed_content (reader)
            .and_then (|content| parse_save_request_envelope (
              &content, viewforest_id_from_request_result . as_ref () . ok ())),
          named_diffView_buffer_kind_result
            . and_then ( |kind| perspective_result
                         . map ( |followed| (kind, followed) )))
  {
    (Ok (_envelope), Err (error_msg)) if preview =>
      send_preview_refusal (stream, vec! [ error_msg ], Vec::new ()),
    (Ok (_envelope), Err (error_msg)) =>
      // The envelope was read, so the stream stays in step; the save is refused.
      send_save_refusal (stream, &error_msg, &[], &save_point_position),
    (Ok (envelope), Ok ((named_diffView_buffer_kind, perspective))) => {
      if let (Ok (viewforest_id), false) =
        (&viewforest_id_from_request_result, preview) {
        record_received (
          viewforest_id, &envelope . saved_buffer ); }
      { let _span : tracing::span::EnteredSpan = tracing::info_span!(
          "update_from_and_rerender_buffer" ). entered();
        match block_on(
          update_from_and_rerender_buffer_with_approvals_or_preview (
            stream,
            & envelope . saved_buffer,
            & envelope . baseline,
            env,
            &viewforest_id_from_request_result,
            views_state,
            skgrepo_restriction,
            &approvals,
            &envelope . other_views,
            named_diffView_buffer_kind,
            perspective,
            preview ))
        { Ok (mut save_response) => {
            save_response . save_point_position =
              save_point_position . clone ();
            send_save_response (stream, &save_response); }
          Err (err) if preview =>
            send_preview_refusal_of_pipeline_error (stream, &err),
          Err (err) =>
            send_save_refusal_of_pipeline_error (
              stream, &err, &save_point_position ), }}; }
    (Err (err), _) => {
      let error_msg : String =
        format! ("NOTHING WAS SAVED\n\nError reading save payload: {}", err );
      if preview {
        send_preview_refusal (stream, vec! [ error_msg ], Vec::new ());
      } else {
        tracing::error! ( "{}", error_msg );
        send_save_refusal (
          stream, &error_msg, &[], &save_point_position ); }}} }

/// Send the early broad lock before reading the buffer, so the client's
/// one-shot save-lock handler always fires exactly once and balances its
/// pending-count -- even when the read fails (otherwise only
/// save-result would arrive, leaving the count unbalanced and wedging the
/// next save's wait). save-result unlocks regardless. Conservative/broad
/// here: the SavePlan is not yet computed.
fn send_early_broad_save_lock (
  stream                            : &mut TcpStream,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                       : &ViewsState,
) {
  let viewforest_ids_to_lock : Vec<ViewforestId> =
    viewforest_ids_of_views_to_lock (
      viewforest_id_from_request_result, views_state );
  let lock_sexp : String =
    format_lock_views_sexp ( &viewforest_ids_to_lock );
  send_response_with_length_prefix (
    stream,
    & tag_sexp_response ( TcpToClient::SaveLock, &lock_sexp )); }

/// A preview the save would refuse: its errors, as a save's.
fn send_preview_refusal_of_pipeline_error (
  stream : &mut TcpStream,
  err    : &Box<dyn Error>,
) {
  let (error, warnings) : (String, Vec<String>) =
    error_and_warnings_of_pipeline_error (err);
  send_preview_refusal (stream, vec! [ error ], warnings); }

/// Refuse a save the pipeline failed, logging an error that is not a
/// 'SaveError'.
fn send_save_refusal_of_pipeline_error (
  stream              : &mut TcpStream,
  err                 : &Box<dyn Error>,
  save_point_position : &Option<SavePointPosition>,
) {
  let (error, warnings) : (String, Vec<String>) =
    error_and_warnings_of_pipeline_error (err);
  if err . downcast_ref::<SaveError>() . is_none () {
    tracing::error!("{}", error); }
  send_save_refusal (
    stream, &error, &warnings, save_point_position ); }

/// What the client is told of an error the pipeline failed with: a
/// 'SaveError' formatted for the client, with its warnings; any other
/// error as it reads, with none.
fn error_and_warnings_of_pipeline_error (
  err : &Box<dyn Error>,
) -> (String, Vec<String>) {
  match err . downcast_ref::<SaveError>() {
    Some (save_error) => (
      format_save_error_as_org (save_error),
      match save_error {
        // Warnings always accompany errors (decided 2026-06-12):
        // a failed validation carries the parse-time warnings it
        // collected before aborting.
        SaveError::BufferValidationErrors { warnings, .. } =>
          warnings . clone (),
        _ => Vec::new (), } ),
    None => ( format! ( "Error processing buffer content: {}", err ),
              Vec::new () ), } }

/// If 'err' is a buffer-validation SaveError that carries no warnings
/// of its own, attach the save's parse-time warnings so a failed save
/// still reports them. A no-op for other errors or when there are no
/// parse warnings.
fn backfill_parse_warnings (
  err            : Box<dyn Error>,
  parse_warnings : &[String],
) -> Box<dyn Error> {
  if parse_warnings . is_empty () { return err; }
  match err . downcast::<SaveError> () {
    Ok (boxed) => match *boxed {
      SaveError::BufferValidationErrors { errors, warnings } => {
        let warnings : Vec<String> =
          if warnings . is_empty () { parse_warnings . to_vec () }
          else { warnings };
        Box::new (SaveError::BufferValidationErrors { errors, warnings }) }
      other => Box::new (other), },
    Err (err) => err, } }

/// The pipeline ('update_from_and_rerender_buffer_with_approvals_or_preview')
/// for a buffer no server drew: an empty baseline, of the approvals
/// only the followers' ('SaveApprovals'), no other views, the root-homes
/// perspective. Tests call it.
pub async fn update_from_and_rerender_buffer (
  stream                      : &mut TcpStream,
  org_buffer_text             : &str,
  env                         : &mut SkgEnv,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                  : &mut ViewsState,
  skgrepo_restriction         : &SkgrepoRestriction,
  approved_follows              : bool, // true once the user has approved the followers (a re-issued save); false on the first save, which returns a follow-confirmation instead of committing.
  follow_skgrepos               : &HashMap<ID, SkgrepoName>, // per-follow clone skgrepos the user chose in the confirmation buffer (keyed by N's pid); empty otherwise.
) -> Result<SaveResponse, Box<dyn Error>> {
  let approvals : SaveApprovals = SaveApprovals {
    approved_follows,
    follow_skgrepos : follow_skgrepos . clone (),
    .. SaveApprovals::default () };
  update_from_and_rerender_buffer_with_approvals (
    stream, org_buffer_text,
    "", // the empty baseline: this entry point's buffers were drawn by no server, and an empty baseline writes nothing
    env,
    viewforest_id_from_request_result, views_state, skgrepo_restriction,
    &approvals, &[], None, Perspective::RootHomes ) . await
}

/// The pipeline ('update_from_and_rerender_buffer_with_approvals_or_preview')
/// as a save, not a preview. Tests call it.
pub async fn update_from_and_rerender_buffer_with_approvals (
  stream                      : &mut TcpStream,
  org_buffer_text             : &str,
  baseline                    : &str,
  env                         : &mut SkgEnv,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                  : &mut ViewsState,
  skgrepo_restriction         : &SkgrepoRestriction,
  approvals                   : &SaveApprovals,
  other_views               : &[ClientViewSnapshot],
  named_diffView_buffer_kind : Option<DiffViewBufferKind>,
  perspective                : Perspective,
) -> Result<SaveResponse, Box<dyn Error>> {
  update_from_and_rerender_buffer_with_approvals_or_preview (
    stream, org_buffer_text, baseline, env,
    viewforest_id_from_request_result, views_state, skgrepo_restriction,
    approvals, other_views, named_diffView_buffer_kind,
    perspective, false ) . await }

/// PURPOSE: Process the buffer that a user wants to save.
/// - "save": Update dbs and filesystem.
/// - "rerender": Create a new buffer for the user.
/// ERRORS: If the buffer is invalid.
/// COMPLEX:
/// - Validation must happen at many stages.
/// - NodeMerges must follow the execution of other nodeInstructions, because the user may have updated one of the nodes to be merged.
/// - The rerender is a refresh of each view ('refresh_viewforest', 'server/refresh/'): one level-order walk that runs the refresh's rungs at each parent, then a tail that sets the derived facts and prunes the childless tombstones.
/// When 'preview', stop once the plan is built and checked against the
/// stale buffer, writing nothing and asking nothing, and answer what
/// the save would hide and stop hiding ('SaveResponse::preview').
pub async fn update_from_and_rerender_buffer_with_approvals_or_preview (
  stream                      : &mut TcpStream,
  org_buffer_text             : &str,
  baseline                    : &str, // the buffer's text as the server last drew it
  env                         : &mut SkgEnv,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                  : &mut ViewsState,
  skgrepo_restriction         : &SkgrepoRestriction,
  approvals                   : &SaveApprovals,
  other_views               : &[ClientViewSnapshot],
  named_diffView_buffer_kind : Option<DiffViewBufferKind>, // the request's '(diff-view-buffer . "...")': the buffer of the diff view it saves, for a view the connection does not hold
  perspective                : Perspective, // the request's '(perspective . "...")': the perspective the buffer was drawn from
  preview                    : bool, // the request's '(preview . "true")'
) -> Result<SaveResponse, Box<dyn Error>> {
  error_unless_view_was_rendered_under_current_restriction (
    viewforest_id_from_request_result, views_state, skgrepo_restriction,
    & env . runtime_snapshot () . config ) ?;
  // Save-plan construction reads the current files and graph.  Hold the sole
  // writer gate from before those reads through the graph swap-in, or two requests
  // can serialize their writes yet still act on the same stale disk state.
  let mutation_gate = env . mutation_gate ();
  let mutation_guard = mutation_gate . lock () . await;
  let runtime = env . runtime_snapshot ();
  let working_graph = new_handle ((*runtime . graph) . clone ());
  let mut working_tantivy = runtime . tantivy_index . clone ();
  let is_diff_view : bool = // the saved buffer is one of the diff view's, held or named
    named_diffView_buffer_kind . is_some ()
    || viewforest_id_from_request_result . as_ref () . ok ()
       . and_then ( |viewforest_id| views_state . open_views
                    . diffView_buffer_kind_of_view (viewforest_id) )
       . is_some ();
  let baseline : WhatTheBaselineShows =
    // Its writes are its copies of the graphnodes changed since the
    // buffer was rendered. The plan builder leaves out the ones the
    // buffer did not edit; the stale check refuses the rest.
    what_the_baseline_shows (
      &runtime . graph, &runtime . config, skgrepo_restriction, baseline,
      is_diff_view )
    . map_err ( |error| refusal_with_parse_warnings (vec! [error], &[]) ) ?;
  let ( viewforest, save_plan, parse_warnings )
    : ( ViewForest, SavePlan, Vec<String> ) =
    { let _span : tracing::span::EnteredSpan = tracing::info_span!(
            "buffer_to_validated_saveplan"
          ) . entered();
        buffer_to_validated_saveplan_with_follow_skgrepos_in_graph (
          org_buffer_text, &runtime . graph, &runtime . config,
          skgrepo_restriction, &approvals . follow_skgrepos, &baseline, perspective . clone (),
          is_diff_view )
      } . map_err (
        |e| Box::new (e) as Box<dyn Error> ) ?;
  if viewforest . is_empty ()
    { return Err ( "Nothing to save found in org_buffer_text"
                   . into() ); }
  error_unless_unheld_buffer_leaves_room_past_its_viewnode_ids (
    &viewforest, viewforest_id_from_request_result, views_state,
    &parse_warnings ) ?;
  let SavePlan {
    node_instructions      : mut nonmerge_nodeInstructions,
    nodeMerge_pairs,
    skgrepo_moves,
    follow_specs,
    post_skgsave_commit_notice_candidates,
    unedited_stale_graphnodes,
    hide_report }
    = save_plan;
  error_if_buffer_writes_stale_graphnodes (
    &runtime . graph, skgrepo_restriction, &baseline . writes, &viewforest,
    &nonmerge_nodeInstructions, &follow_specs, &parse_warnings ) ?;
  error_unless_unrestricted_for_restore_and_processed_requests (
    &viewforest, skgrepo_restriction, &parse_warnings ) ?;
  if preview { // nothing below has run, so nothing is written or held
    return Ok ( SaveResponse::preview (parse_warnings, hide_report) ); }
  let restore_warnings : Vec<String> =
    add_restore_instructions_if_requested (
      &viewforest, &mut nonmerge_nodeInstructions,
      &mut views_state . graph_straddle, &runtime . graph, &runtime . config,
      &parse_warnings ) ?;
  let unrestricted : SkgrepoRestriction =
    SkgrepoRestriction::unrestricted (&runtime . config);
  let restricted_records_left : &SkgrepoRestriction =
    match propagate_deletes_unless_asking_where (
      &mut nonmerge_nodeInstructions, &working_graph, &runtime . config,
      skgrepo_restriction, &unrestricted, approvals . delete_from )
    { ControlFlow::Continue (restricted_records_left) => restricted_records_left,
      ControlFlow::Break (restricted_count) =>
        return Ok ( SaveResponse::delete_from_confirmation (
          parse_warnings, restricted_count )), };
  let strandeds_warnings : Vec<String> =
    match reset_strandeds_unless_asking (
      &mut nonmerge_nodeInstructions, &skgrepo_moves, &working_graph,
      &runtime . config, &approvals . strandeds_review )
    { ControlFlow::Continue (strandeds_warnings) => strandeds_warnings,
      ControlFlow::Break (asked) =>
        return Ok ( SaveResponse::strandeds_confirmation (
          parse_warnings, asked )), };
  let hoist_candidates : Vec<HoistCandidate> =
    hoist_candidates_from_disk (
      &nonmerge_nodeInstructions, &nodeMerge_pairs, &runtime . config ) ?;
  if hoist_needs_confirmation (
      &hoist_candidates, &approvals . approved_hoist_pids ) {
    return Ok ( SaveResponse::hoist_confirmation (
      parse_warnings, hoist_candidates )); }
  // In particular, make a dirty nodeMerge acquiree clean before the merge
  // copies its text into a fresh preservation node and deletes it.
  nonmerge_nodeInstructions . extend (
    repair_saves_for_unwritten_candidates (
      &hoist_candidates, &nonmerge_nodeInstructions, &runtime . config ) ? );
  if ! follow_specs . is_empty () && ! approvals . approved_follows {
    // A save that found follows but was not pre-approved skgsave-commits nothing.
    // Return a write-protected follow-confirmation buffer; the client shows it,
    // and on approval re-issues the save with (approved-follows . "true").
    // (The already-followed and skgrepo checks ran in
    // buffer_to_validated_saveplan, so every follower here is admissible.)
    return Ok ( follow_confirmation_response (parse_warnings, &follow_specs) ); }
  // Follows detected this save (approved, or none): editing a foreign node
  // N is a request to clone it. The clone C is skgsave-committed with the rest of the
  // save -- its 'follows = [N]' relationship rides in the same
  // NodeInstructions, so the follower rules' check of the touched notes (which reads the
  // simulated post-save graph) sees C before validating.
  let nonmerge_nodeInstructions : Vec<NodeInstruction> =
    with_follow_clones_saved (nonmerge_nodeInstructions, &follow_specs);

  let prepared_save : PreparedSave =
  { // Prepare every graph/filesystem phase while the writer gate is held.
    let _span : tracing::span::EnteredSpan = tracing::info_span!(
      "prepare_save" ). entered();
    prepare_save_under_mutation_gate (
      nonmerge_nodeInstructions . clone(),
      &nodeMerge_pairs,
      &skgrepo_moves,
      &runtime . config,
      &working_graph,
      &approvals . approved_hoist_pids,
      restricted_records_left )
    // Warnings always accompany errors: a post-parse validation
    // failure (e.g. the follower rules' check) back-fills the
    // save's parse-time warnings, which the error itself did not see.
    . map_err ( |e| backfill_parse_warnings (e, &parse_warnings) ) ? };
  let node_instructions : Vec<NodeInstruction> = // includes the nodeMerges
    { let _span : tracing::span::EnteredSpan = tracing::info_span!(
        "node_instructions_build" ). entered();
      nonmerge_nodeInstructions . iter () . cloned ()
      . chain ( prepared_save . nodeMerges () . iter ()
                . flat_map ( |nodeMerge| nodeMerge . to_vec () ))
    . collect () };
  let affected_gnids : SaveAffectedIds =
    SaveAffectedIds::from_prepared (&prepared_save);
  error_if_dirty_views_conflict (
    other_views, views_state, &affected_gnids, &prepared_save,
    &parse_warnings ) ?;
  // Known limit: only the saving connection's views are re-rendered.
  // Other connections to this server are not refreshed, because the
  // repo watcher drops the server's own writes (server/repo_watch/own_writes.rs).
  // With one person per server this does not bite; if two people ever
  // share a server, the save path, not the watcher, should re-render
  // the other connections' views.
  let mut collateral_viewforest_ids : Vec<ViewforestId> = viewforest_id_from_request_result . as_ref ()
    .map (|saved_viewforest_id| affected_gnids . collateral_viewforest_ids (
      saved_viewforest_id, other_views, views_state,
      prepared_save . graph_before_save (),
      prepared_save . final_candidate ()))
    .unwrap_or_default ();
  if viewforest_has_processed_requests (&viewforest) {
    if let Ok (saved_viewforest_id) = viewforest_id_from_request_result . as_ref () {
      add_diffView_buffers_the_marks_change (
        &mut collateral_viewforest_ids, saved_viewforest_id,
        other_views, views_state ); }}
  send_relaxed_lock_and_log_collateral_views (
    stream, &collateral_viewforest_ids, other_views );
  let writes_nothing : bool = prepared_save . writes_nothing ();
  { // Apply the already-checked preparation. Prominence sources are
    // computed from the post-save graph in the ordinary apply path.
    let _span : tracing::span::EnteredSpan = tracing::info_span!(
      "apply_prepared_save" ). entered();
    prepared_save . apply (
      (*runtime . config) . clone (), &mut working_tantivy, &working_graph )
    .map_err ( |e| backfill_parse_warnings (e, &parse_warnings) ) ? }
  let swapped_in : Arc<RuntimeGeneration> =
    // A save that writes nothing (one that only marks changes
    // processed, say) keeps the generation it read: its graph is the
    // one the connection's graph straddle is paired with, so the
    // straddle, and the change-forest and buffer sets it computed, still
    // serve ('current_graph_straddle_in_slot').
    if writes_nothing { runtime . clone () }
    else { env . runtime . swap_in (
      runtime . config . clone (), working_graph . load_full (), working_tantivy) };
  // Rerender reads the newly swapped-in graph but performs no authoritative
  // mutation, so it must not lengthen the writer critical section.
  drop (mutation_guard);
  views_state . heralds . note_save (
    runtime . generation, swapped_in . generation, affected_gnids . all_ids () );

  { let _span : tracing::span::EnteredSpan = tracing::info_span!(
      "coherence_debug_assert" ). entered();
    debug_assert! (
      // TODO | PITFALL: This is quite a weak assertion.
      // PURPOSE: The in-Rust graph must already reflect every Save and Delete in 'node_instructions' by the time this function runs. Violating this invariant (e.g. by reordering the save pipeline so that 'update_views_after_save' runs before the prepared graph swap-in) would let the rerender read stale Graphnodes from the in-Rust graph.
      in_rust_graph_coherent_with_nodeInstructions_in (
          &swapped_in . graph, &node_instructions
        ) . is_ok (),
      "update_views_after_save: in-Rust graph not coherent with node_instructions" ); }

  { let _span : tracing::span::EnteredSpan = tracing::info_span!(
      "update_views_after_save" ). entered();
    let processed_warnings : Vec<String> =
      // The graph edits succeeded, so the processed requests are consumed.
      consume_processed_requests (
        &viewforest, env, &swapped_in, &mut views_state . graph_straddle );
    let mut viewforest : ViewForest = viewforest;
    draw_afresh_the_flock_folders_beside_dismissed_folders (
      &mut viewforest, &runtime . graph, &baseline . mirrored_content ) ?;
    let mut response : SaveResponse =
      update_views_after_save (
        stream,
        viewforest,
        org_buffer_text,
        collateral_viewforest_ids,
        env,
        swapped_in . clone (),
        viewforest_id_from_request_result,
        views_state,
        skgrepo_restriction,
        &follow_specs,
        named_diffView_buffer_kind,
        perspective ) ?;
    response . warnings =
      save_warnings_in_the_order_shown (
        parse_warnings, response . warnings, strandeds_warnings,
        &unedited_stale_graphnodes, restore_warnings, processed_warnings,
        post_skgsave_commit_hiddenoutside_warnings (
          &swapped_in . graph, skgrepo_restriction,
          &post_skgsave_commit_notice_candidates ));
    response . hides = hide_report;
    Ok (response) } }

/// A buffer the connection does not hold keeps the viewnode IDs it
/// carries, and fresh ones are counted from past them: refused unless
/// they leave room for that.
fn error_unless_unheld_buffer_leaves_room_past_its_viewnode_ids (
  viewforest                        : &ViewForest,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                       : &ViewsState,
  parse_warnings                    : &[String],
) -> Result<(), Box<dyn Error>> {
  let held : bool = viewforest_id_from_request_result . as_ref () . ok ()
    . is_some_and ( |viewforest_id| views_state . open_views . views . contains_key (viewforest_id) );
  if ! held {
    ViewnodeIdRecord::error_unless_carried_viewnode_ids_leave_room (viewforest)
      . map_err ( |e| refusal_with_parse_warnings (
          vec! [ BufferValidationError::Other (e) ], parse_warnings )) ?; }
  Ok (( )) }

/// A node the buffer would write that changed after the buffer was
/// rendered refuses the whole save, before any confirmation is asked.
fn error_if_buffer_writes_stale_graphnodes (
  graph                     : &InRustGraph,
  skgrepo_restriction       : &SkgrepoRestriction,
  baseline_writes           : &BTreeMap<ID, Graphnode>,
  viewforest                : &ViewForest,
  nonmerge_nodeInstructions : &[NodeInstruction],
  follow_specs                : &[Followspec],
  parse_warnings            : &[String],
) -> Result<(), Box<dyn Error>> {
  let stale_errors : Vec<BufferValidationError> =
    stale_write_errors (
      graph, skgrepo_restriction, baseline_writes, viewforest,
      nonmerge_nodeInstructions, follow_specs );
  if ! stale_errors . is_empty () {
    return Err ( refusal_with_parse_warnings (stale_errors, parse_warnings) ); }
  Ok (( )) }

/// A save that found follows and was not approved: the write-protected
/// follow-confirmation buffer, and the prompt that goes with it.
fn follow_confirmation_response (
  parse_warnings : Vec<String>,
  follow_specs     : &[Followspec],
) -> SaveResponse {
  SaveResponse::follow_confirmation (
    parse_warnings,
    build_follow_confirmation_buffer (follow_specs),
    format! ( "{} node(s) will be followed. Save again to approve, \
               or kill this buffer to decline.",
              follow_specs . len () )) }

/// The save's nodeInstructions, then a Save of each follower's clone.
fn with_follow_clones_saved (
  nonmerge_nodeInstructions : Vec<NodeInstruction>,
  follow_specs                : &[Followspec],
) -> Vec<NodeInstruction> {
  let mut nodes : Vec<NodeInstruction> = nonmerge_nodeInstructions;
  for spec in follow_specs {
    nodes . push ( NodeInstruction::Save ( spec . clone . clone () )); }
  nodes }

/// Every warning of a saved save, in the order the user reads them.
/// Nonfatal parse warnings (e.g. discarded folder headline text)
/// precede the rerender's warnings.
fn save_warnings_in_the_order_shown (
  parse_warnings            : Vec<String>,
  rerender_warnings         : Vec<String>,
  strandeds_warnings        : Vec<String>,
  unedited_stale_graphnodes : &[UneditedStaleGraphnode],
  restore_warnings          : Vec<String>,
  processed_warnings        : Vec<String>,
  hiddenoutside_warnings    : Vec<String>,
) -> Vec<String> {
  let mut warnings : Vec<String> = parse_warnings;
  warnings . extend ( rerender_warnings );
  warnings . extend ( strandeds_warnings );
  warnings . extend ( unedited_stale_graphnodes . iter ()
                      . map (left_as_the_graph_has_it_warning) );
  warnings . extend ( restore_warnings );
  warnings . extend ( processed_warnings );
  warnings . extend ( hiddenoutside_warnings );
  warnings }

/// Restore and processed requests write or approve what a skgrepo
/// restriction may hide: refused unless the connection is
/// unrestricted.
fn error_unless_unrestricted_for_restore_and_processed_requests (
  viewforest          : &ViewForest,
  skgrepo_restriction : &SkgrepoRestriction,
  parse_warnings      : &[String],
) -> Result<(), Box<dyn Error>> {
  let unrestricted = |what : &str| -> Result<(), Box<dyn Error>> {
    require_unrestricted (what, skgrepo_restriction)
      . map_err ( |e| refusal_with_parse_warnings (
          vec! [ BufferValidationError::Other (e) ], parse_warnings )) };
  if viewforest_has_restore_requests (viewforest) {
    unrestricted ("A restore request") ?; }
  if viewforest_has_processed_requests (viewforest) {
    unrestricted ("A processed request") ?; }
  Ok (( )) }

/// A save that sets or clears processed marks changes what every buffer
/// of the diff view shows, though it may change no graphnode: add each
/// open one, but the saved view and those the client holds unsaved
/// edits in, to the collateral views, in the order they are kept.
fn add_diffView_buffers_the_marks_change (
  collateral_viewforest_ids : &mut Vec<ViewforestId>,
  saved_viewforest_id       : &ViewforestId,
  other_views               : &[ClientViewSnapshot],
  views_state               : &ViewsState,
) {
  for (viewforest_id, state) in &views_state . open_views . views {
    if state . diffView_buffer . is_some ()
       && viewforest_id != saved_viewforest_id
       && ! other_views . iter () . any ( |view| view . dirty
                                          && &view . viewforest_id == viewforest_id )
       && ! collateral_viewforest_ids . contains (viewforest_id) {
      collateral_viewforest_ids . push ( viewforest_id . clone () ); }}
  collateral_viewforest_ids . sort_by_key (ViewforestId::repr_in_client); }

/// The restore requests become more graph edits, written from the
/// before-graph of the graph straddle; built only when needed.
/// Returns the warnings of restoring.
fn add_restore_instructions_if_requested (
  viewforest                : &ViewForest,
  nonmerge_nodeInstructions : &mut Vec<NodeInstruction>,
  graph_straddle_slot       : &mut Option<Arc<GraphStraddle>>,
  live_graph                : &Arc<InRustGraph>,
  config                    : &SkgConfig,
  parse_warnings            : &[String],
) -> Result<Vec<String>, Box<dyn Error>> {
  if ! viewforest_has_restore_requests (viewforest) {
    return Ok (Vec::new ()); }
  let straddle : Arc<GraphStraddle> =
    current_graph_straddle_in_slot (
      graph_straddle_slot, config, live_graph . clone () )
    . map_err ( |e| refusal_with_parse_warnings (
        vec! [ BufferValidationError::Other (
          format! ( "The restore requests could not be applied: {}", e )) ],
        parse_warnings )) ?;
  Ok ( add_restore_instructions (
    viewforest, nonmerge_nodeInstructions, live_graph, &straddle, config )) }

/// Delete propagation adds collateral writes. Derive them before the
/// disk Hoist classification so "touched pids" means every telescope
/// this save will actually rewrite, not only what appeared in the buffer.
/// Where records the skgrepo restriction keeps out name a deleted
/// graphnode, the user chooses first whether they go too: unless
/// 'delete_from' says, this breaks with how many such records there
/// are, before propagating anything. Otherwise it continues with the
/// restriction whose hidden records the deletes leave in place.
fn propagate_deletes_unless_asking_where<'a> (
  nonmerge_nodeInstructions : &mut Vec<NodeInstruction>,
  working_graph             : &InRustGraphHandle,
  config                    : &SkgConfig,
  skgrepo_restriction       : &'a SkgrepoRestriction,
  unrestricted              : &'a SkgrepoRestriction,
  delete_from               : DeleteFrom,
) -> ControlFlow<usize, &'a SkgrepoRestriction> {
  let graph_snap : Arc<InRustGraph> = working_graph . load_full ();
  let restricted_count : usize =
    restricted_records_naming_deleted_graphnodes (
      nonmerge_nodeInstructions, &graph_snap, config,
      skgrepo_restriction );
  let restricted_records_left : &SkgrepoRestriction =
    match (restricted_count, delete_from) {
      (0, _) => unrestricted,
      (_, DeleteFrom::NotChosen) =>
        return ControlFlow::Break (restricted_count),
      (_, DeleteFrom::VisibleRecords) => skgrepo_restriction,
      (_, DeleteFrom::AllOwnedRecords) => unrestricted, };
  apply_delete_propagation_cleanup (
    nonmerge_nodeInstructions, &graph_snap, config,
    restricted_records_left );
  ControlFlow::Continue (restricted_records_left) }

/// What the home skgrepo moves strand (server/from_text/strandeds.rs). This
/// precedes the Hoist classification, which must see the recorders
/// that resetting strandeds to their defaults adds.
/// Unreviewed strandeds the user must be asked about break, before
/// anything is reset. Otherwise the reviewed ones the user chose and
/// the ones raised automatically are reset to their defaults, and this
/// continues with a warning for each one raised.
fn reset_strandeds_unless_asking (
  nonmerge_nodeInstructions : &mut Vec<NodeInstruction>,
  skgrepo_moves             : &[SkgrepoMove],
  working_graph             : &InRustGraphHandle,
  config                    : &SkgConfig,
  strandeds_review          : &StrandedsReview,
) -> ControlFlow<Vec<StrandedRelationship>, Vec<String>> {
  let graph_snap : Arc<InRustGraph> = working_graph . load_full ();
  let strandeds : Vec<StrandedRelationship> =
    stranded_relationships (
      skgrepo_moves, nonmerge_nodeInstructions,
      &graph_snap, config );
  let (raised, asked) : (Vec<&StrandedRelationship>,
                         Vec<&StrandedRelationship>) =
    strandeds . iter () . partition ( |stranded| stranded . raised_automatically );
  match strandeds_review {
    StrandedsReview::NotReviewed if ! asked . is_empty () =>
      return ControlFlow::Break (
        asked . into_iter () . cloned () . collect () ),
    StrandedsReview::NotReviewed => {},
    StrandedsReview::Reviewed (chosen) => {
      let chosen : Vec<&StrandedRelationship> = asked . into_iter ()
        . filter ( |stranded| chosen . contains (&stranded . relationship) )
        . collect ();
      reset_to_default_relationships (
        nonmerge_nodeInstructions, &chosen, &graph_snap ); }, }
  reset_to_default_relationships (
    nonmerge_nodeInstructions, &raised, &graph_snap );
  ControlFlow::Continue (
    raised . into_iter ()
    . map ( |stranded| raised_relationship_warning (stranded, &graph_snap) )
    . collect () ) }

/// Refuse the save if a dirty view the client holds shows something
/// the prepared save changes ('save_dependencies/').
fn error_if_dirty_views_conflict (
  other_views    : &[ClientViewSnapshot],
  views_state    : &ViewsState,
  affected_gnids : &SaveAffectedIds,
  prepared_save  : &PreparedSave,
  parse_warnings : &[String],
) -> Result<(), Box<dyn Error>> {
  let dirty_conflicts = dirty_view_conflicts (
    other_views, views_state, affected_gnids,
    prepared_save . graph_before_save (),
    prepared_save . final_candidate ())
    .map_err (|message| refusal_with_parse_warnings (
      vec! [ BufferValidationError::Other (message) ], parse_warnings )) ?;
  if ! dirty_conflicts . is_empty () {
    return Err ( refusal_with_parse_warnings (
      vec! [ BufferValidationError::Other (
        format_conflict_error (&dirty_conflicts)) ],
      parse_warnings )); }
  Ok (( )) }

/// Narrow the save's lock to the collateral views and the dirty ones,
/// and log which collateral views the save will rerender.
fn send_relaxed_lock_and_log_collateral_views (
  stream                    : &mut TcpStream,
  collateral_viewforest_ids : &[ViewforestId],
  other_views               : &[ClientViewSnapshot],
) {
  let mut narrowed_lock_viewforest_ids : Vec<ViewforestId> = collateral_viewforest_ids . to_vec ();
  narrowed_lock_viewforest_ids . extend (
    other_views . iter () . filter (|view| view . dirty)
      . map (|view| view . viewforest_id . clone ()));
  narrowed_lock_viewforest_ids . sort_by_key (ViewforestId::repr_in_client);
  narrowed_lock_viewforest_ids . dedup ();
  // The client keeps the saved view ID implicitly. Every dirty view stays locked
  // because its exact buffer snapshot was an input to the conflict decision,
  // though no dirty view is a collateral target, client-only or not.
  send_response_with_length_prefix (
    stream,
    & tag_sexp_response (
      TcpToClient::SaveRelaxLock,
      & format_lock_views_sexp (&narrowed_lock_viewforest_ids) ));
  if collateral_viewforest_ids . is_empty () {
    tracing::debug!("save preparation selected no collateral views");
  } else {
    tracing::info!(
      "save preparation selected {} collateral view(s): {:?}",
      collateral_viewforest_ids . len (),
      collateral_viewforest_ids . iter ()
        . map (ViewforestId::repr_in_client)
        . collect::<Vec<_>> ()); }}

/// Refuse a save of a view the connection holds that was last
/// rendered under a skgrepo restriction showing other skgrepos than
/// 'skgrepo_restriction', the connection's current one. The buffer
/// shows what that other restriction let it show, so its silence
/// about a graphnode means something else under this one. The
/// clients refuse to switch the restriction while a view has unsaved
/// edits; this makes the server independent of that, and covers any
/// change of the connection's restriction that rerenders no view. A
/// view the connection does not hold has no record to compare.
fn error_unless_view_was_rendered_under_current_restriction (
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                       : &ViewsState,
  skgrepo_restriction               : &SkgrepoRestriction,
  config                            : &SkgConfig, // orders the skgrepos the refusal names
) -> Result<(), Box<dyn Error>> {
  let Some (rendered_under) : Option<&SkgrepoRestriction> =
    viewforest_id_from_request_result . as_ref () . ok ()
    . and_then ( |viewforest_id| views_state . open_views . views . get (viewforest_id) )
    . map ( |state| &state . skgrepo_restriction_at_last_render )
    else { return Ok (( )); };
  if rendered_under . skgrepos == skgrepo_restriction . skgrepos {
    return Ok (( )); }
  Err ( refusal_with_parse_warnings (
    vec! [ BufferValidationError::RenderedUnderAnotherSkgrepoRestriction {
      skgrepos_then : skgrepos_in_config_order (config, &rendered_under . skgrepos),
      skgrepos_now  : skgrepos_in_config_order (config, &skgrepo_restriction . skgrepos), } ],
    &[] )) }

/// 'skgrepos' in the config's order ('ordered_skgrepos': the owned ones
/// most public first), then any the config does not name, by name.
fn skgrepos_in_config_order (
  config   : &SkgConfig,
  skgrepos : &BTreeSet<SkgrepoName>,
) -> Vec<SkgrepoName> {
  let named : Vec<SkgrepoName> = config . ordered_skgrepos ();
  named . iter ()
    . filter ( |skgrepo| skgrepos . contains (skgrepo) )
    . chain ( skgrepos . iter () . filter ( |skgrepo| ! named . contains (skgrepo) ))
    . cloned ()
    . collect () }

/// Turn a successfully skgsave-committed HiddenOutside addition into a message only
/// when the final graph classifies it as hidden *inside* a followee.  This is
/// intentionally downstream of graph/filesystem mutation: failure and every
/// confirmation return leave the candidate silent.
fn post_skgsave_commit_hiddenoutside_warnings (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction, // the save's: each node is named by the title it reads as under it
  candidates  : &[PostSkgsaveCommitNoticeCandidate],
) -> Vec<String> {
  let key = |gnid : &ID| -> ID {
    graph . pid_else_raw_id (gnid) };
  let label = |gnid : &ID| -> String {
    match ( graph . pid_of (gnid),
            title_of_note_under (graph, gnid, Some (restriction)) ) {
      ( Some (pid), Some (title) ) => format! ("{} ({})", title, pid),
      _ => gnid . to_string (), } };
  let mut warnings : Vec<String> = Vec::new ();
  for candidate in candidates {
    let PostSkgsaveCommitNoticeCandidate::HiddenOutsideAdded {
      follower, member } = candidate;
    let Some (follower_node) =
      graphnode_from_graph (graph, follower)
    else { continue; };
    let mut containing_followees : Vec<String> = Vec::new ();
    for followee in follower_node . follows . or_default () {
      let Some (followee_node) =
        graphnode_from_graph (graph, &followee . member)
      else { continue; };
      if followee_node . contains . iter ()
        . any (|content| key (&content . member) == key (member))
      { containing_followees . push (label (&followee_node . pid)); }}
    if ! containing_followees . is_empty () {
      warnings . push (format! (
        "Saved hide for {}; its display moved to HiddenInFollowPartnerFolder under {}.",
        label (member), containing_followees . join (", ") )); }}
  warnings
}

/// Every other open view sharing at least one PID with the saved view.
/// Over-approximates true collateral (which requires parsing the buffer
/// to know which PIDs actually changed). This is intentional: locking
/// too many buffers briefly is harmless; missing one could lose edits.
/// Sorted, as the relax-lock list is.
fn viewforest_ids_of_views_to_lock (
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                  : &ViewsState,
) -> Vec<ViewforestId> {
  let saved_viewforest_id : &ViewforestId = match viewforest_id_from_request_result {
    Ok (viewforest_id) => viewforest_id,
    Err (_)  => return Vec::new () };
  let pids : Vec<ID> =
    views_state . open_views . viewforest_id_to_pids (saved_viewforest_id);
  let mut collateral_views : HashSet<ViewforestId> = HashSet::new ();
  for pid in &pids {
    for viewforest_id in views_state . open_views . views_containing (pid) {
      if &viewforest_id != saved_viewforest_id
      { collateral_views . insert (viewforest_id); } } }
  let mut lock_viewforest_ids : Vec<ViewforestId> =
    collateral_views . into_iter () . collect ();
  lock_viewforest_ids . sort_by_key (ViewforestId::repr_in_client);
  lock_viewforest_ids }

/// A refused save: 'errors', with the parse-time warnings collected
/// before them, which always accompany a refusal (decided 2026-06-12).
fn refusal_with_parse_warnings (
  errors         : Vec<BufferValidationError>,
  parse_warnings : &[String],
) -> Box<dyn Error> {
  Box::new ( SaveError::BufferValidationErrors {
    errors, warnings : parse_warnings . to_vec (), } ) }
