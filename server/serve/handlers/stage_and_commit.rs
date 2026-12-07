//! The "stage and commit" request ('docs/diff-view.org', "Stage and
//! commit"). With '(processed-only . t)' it commits the processed
//! nodes, less those that must wait for a node that does not go in
//! ('processed_commit_choice'), and asks nothing. A node one of whose
//! files is not what skg writes for it ('files_hold_more_than_their_node'
//! in 'server/diff_view/other_changes.rs') is not processed, and a file
//! Git lists as changed whose node did not change in the graph goes in
//! only when it is what skg writes, which it is not. Without it, it
//! commits every changed node by the same commit, and first asks for
//! confirmation, unless the request carries '(confirmed . t)', when
//! some changed node is not processed.
//!
//! The commit is checked before anything is committed
//! ('check_candidate' in 'server/diff_view/commit.rs', which also
//! holds what goes in, 'commit_nodes'): the graph it would leave must read back,
//! validate, name no node it lacks that neither HEAD nor the worktree
//! lacks too, and differ from the worktree by exactly the changes of
//! the nodes left out. The save's mutation gate is held from the
//! choice of nodes to the last git-commit.
//!
//! Every answer is followed by a rerender stream, as the
//! delete-references command's is: empty unless something was
//! committed, else one view per open buffer of the diff view,
//! rerendered as any rerender is, over the rebuilt graph straddle
//! ('stream_rerender_diffView_views'). Its roots stay, so a buffer whose
//! changes were all committed comes back as plain context.

use crate::diff_view::commit::{
  StageAndCommitAnswer, commit_nodes,
  stems_whose_files_are_not_as_skg_writes_them};
use crate::diff_view::commit_choice::{
  CommitChoice, processed_commit_choice, whole_commit_choice};
use crate::diff_view::processed_store::ProcessedStore;
use crate::diff_view::processed_summary::{
  BufferProcessedSummary, ProcessedSummary, processed_response_sexp,
  processed_response_trailing_entries, processed_summary};
use crate::diff_view::other_changes::FILE_NOT_AS_SKG_WRITES_IT;
use crate::git_ops::changed_skg_paths::{ChangedSkgPath, changed_skg_paths_by_stem};
use crate::graph_straddle::build::current_graph_straddle_in_slot;
use crate::graph_straddle::types::GraphStraddle;
use crate::rerender_pass::DiffViewBufferRerender;
use crate::serve::ViewsState;
use crate::serve::rerender_stream::{
  PreparedRerenders, RerenderRequest, RerenderSelector, prepare_rerender_views,
  stream_empty_rerender, stream_prepared_rerenders};
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{
  format_string_list_sexp, send_response_with_length_prefix,
  sexp_to_client_string, tag_sexp_response, true_entry_sexp,
  value_from_request_sexp};
use crate::sexp_string::quote_sexp_string;
use crate::skgrepo_sets::{SkgrepoRestriction, require_unrestricted};
use crate::types::env::{MutationGate, RuntimeGeneration, SkgEnv};
use crate::types::misc::ID;
use crate::types::sexp::extract_string_list_from_sexp;

use futures::executor::block_on;
use sexp::Sexp;
use std::collections::{BTreeMap, BTreeSet};
use std::iter::once;
use std::net::TcpStream;
use std::sync::{Arc, MutexGuard};

/// Which nodes a request commits.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CommitScope {
  /// '(processed-only . t)': the processed nodes, less those that wait.
  ProcessedOnly,
  /// Every changed node. 'confirmed' is the request's '(confirmed . t)'.
  Everything { confirmed : bool },
}

pub fn handle_stage_and_commit_request (
  stream              : &mut TcpStream,
  request             : &str,
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  let flag = |key : &str| -> bool {
    value_from_request_sexp (key, request) . is_ok_and ( |value| value == "t" ) };
  let scope : CommitScope =
    if flag ("processed-only") { CommitScope::ProcessedOnly }
    else { CommitScope::Everything { confirmed : flag ("confirmed") } };
  let answer : StageAndCommitAnswer =
    match commit_message_from_request (request) {
      Err (e) => StageAndCommitAnswer::Refused (e),
      Ok (message) => stage_and_commit (
        env, views_state, skgrepo_restriction, &message, scope ), };
  send_response_with_length_prefix (
    stream, &tag_sexp_response (
      TcpToClient::StageAndCommit,
      &stage_and_commit_response_sexp (&answer) ));
  match answer {
    StageAndCommitAnswer::Committed (report) if ! report . commits . is_empty () =>
      stream_rerender_diffView_views (
        stream, env, views_state, skgrepo_restriction ),
    _ => stream_empty_rerender (stream), }}

/// The commit message, sent as '(message-lines "LINE" ...)' and
/// joined here with newlines: the server reads one request per line,
/// so a newline cannot be sent inside a string.
fn commit_message_from_request (
  request : &str,
) -> Result<String, String> {
  let parsed : Sexp = sexp::parse (request)
    . map_err ( |e| format! ( "Failed to parse S-expression: {}", e )) ?;
  Ok ( extract_string_list_from_sexp (&parsed, "message-lines") ?
       . join ("\n") ) }

/// After a git-commit, or reply swaths marked
/// ('server/serve/handlers/mark_reply_swaths.rs'): rerender each open
/// buffer of the diff view as any rerender does, over the connection's
/// graph straddle, which a commit rebuilt. Its
/// roots stay ('docs/diff-view.org', "What the refresh keeps"), and
/// what the commit made unchanged loses its decorations. Both require an unrestricted connection, so no text is
/// withheld and no release is asked for.
pub(crate) fn stream_rerender_diffView_views (
  stream              : &mut TcpStream,
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  let prepared : PreparedRerenders = prepare_rerender_views (
    env, env . runtime_snapshot (), views_state,
    RerenderRequest {
      restriction : skgrepo_restriction,
      selector    : RerenderSelector::Where ( Box::new (
        |_, state| state . diffView_buffer . is_some () )),
      diffView_buffer_rerender : DiffViewBufferRerender::RefreshOnly, } );
  stream_prepared_rerenders (stream, views_state, prepared);
}

/// See the module comment. Refused unless the connection is
/// unrestricted, as the diff view is, and for a blank message. The
/// marks are read once, under the processed store's lock, when the
/// nodes are chosen; a save, which carries marks, waits for the
/// mutation gate, held until the last git-commit.
pub fn stage_and_commit (
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
  message             : &str,
  scope               : CommitScope,
) -> StageAndCommitAnswer {
  if let Err (refusal) =
    require_unrestricted ("Stage and commit", skgrepo_restriction) {
    return StageAndCommitAnswer::Refused (refusal); }
  if message . trim () . is_empty () {
    return StageAndCommitAnswer::Refused (
      "A commit message is required." . to_string () ); }
  let mutation_gate : MutationGate = env . mutation_gate ();
  let mutation_guard = block_on ( mutation_gate . lock () );
  let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
  let straddle : Arc<GraphStraddle> = match current_graph_straddle_in_slot (
    &mut views_state . graph_straddle, &runtime . config,
    runtime . graph . clone () ) {
    Ok (straddle) => straddle,
    Err (e) => return StageAndCommitAnswer::Refused ( format! (
      "Cannot stage and commit: {}", e )), };
  let paths_by_stem : BTreeMap<ID, Vec<ChangedSkgPath>> =
    match changed_skg_paths_by_stem (&runtime . config) {
      Ok (paths) => paths,
      Err (e) => return StageAndCommitAnswer::Refused ( format! (
        "Nothing was committed: {}", e )), };
  let files_not_as_skg_writes_them : BTreeSet<ID> = match scope {
    CommitScope::ProcessedOnly => stems_whose_files_are_not_as_skg_writes_them (
      &runtime . config, &straddle, &paths_by_stem ),
    CommitScope::Everything { .. } => BTreeSet::new (), };
  let (choice, summary) : (CommitChoice, ProcessedSummary) = {
    let store : MutexGuard<ProcessedStore> =
      env . runtime . lock_processed_store ();
    ( match scope {
        CommitScope::ProcessedOnly => processed_commit_choice (
          &runtime . config, &straddle, &store, &files_not_as_skg_writes_them ),
        CommitScope::Everything { .. } =>
          whole_commit_choice (&runtime . config, &straddle, &store), },
      processed_summary (&runtime . config, &straddle, &store) ) };
  if let CommitScope::Everything { confirmed : false } = scope {
    if ! summary . is_complete () {
      return StageAndCommitAnswer::NeedsConfirmation { summary }; }}
  let left_out : BTreeSet<ID> = choice . left_out ();
  let answer : StageAndCommitAnswer = commit_nodes (
    &runtime . config, &straddle, &paths_by_stem, &choice . going_in, &left_out,
    &choice . waiting, &choice . unmarkable, &files_not_as_skg_writes_them, message );
  drop (mutation_guard);
  match answer {
    StageAndCommitAnswer::Committed (mut report) => {
      if ! report . commits . is_empty () {
        // A fresh snapshot: a save that took the gate since may have
        // changed the graph and marked its changes, and those marks stay.
        report . errors . extend ( rebuild_straddle_and_drop_committed_marks (
          env, views_state, &env . runtime_snapshot () )); }
      StageAndCommitAnswer::Committed (report) },
    other => other, }}

/// After the git-commits the connection's graph straddle is rebuilt
/// (each committed HEAD moved), and the store keeps exactly the marks
/// whose change-forest leaves still exist in it, so the marks of the
/// changes committed are dropped. Returns the errors met.
fn rebuild_straddle_and_drop_committed_marks (
  env         : &SkgEnv,
  views_state : &mut ViewsState,
  runtime     : &RuntimeGeneration,
) -> Vec<String> {
  match current_graph_straddle_in_slot (
    &mut views_state . graph_straddle, &runtime . config,
    runtime . graph . clone () ) {
    Err (e) => vec! [ format! (
      "The graph straddle could not be rebuilt after the commits: {}", e ) ],
    Ok (rebuilt) => {
      let mut store : MutexGuard<ProcessedStore> =
        env . runtime . lock_processed_store ();
      store . drop_marks_of_vanished_leaves (rebuilt . change_leaves ());
      match store . save ( &runtime . config . processed_marks_path () ) {
        Ok (()) => Vec::new (),
        Err (e) => vec! [ format! (
          "The processed marks were not written to disk: {}", e ) ], }}, }}

/// Format, for each answer:
///   ((errors ("REFUSAL")) (warnings ()))
///   ((needs-confirmation . t) (processed-summary ...) (errors ()) (warnings ()))
///   ((commits (("SKGREPO" "COMMIT-ID") ...)) (committed-nodes N)
///    (left-nodes L) (waiting (("PID" "TITLE" REASON "PID" "TITLE") ...))
///    (unmarkable (("PID" "TITLE" ("CHANGE" ...)) ...))
///    (errors (...)) (warnings ()))
/// Each CHANGE is a change no mark covers, in the user's words: that
/// one of its files is not what skg writes ('FILE_NOT_AS_SKG_WRITES_IT').
/// The processed summary has the save response's form, with a
/// not-editable count of 0. 'commits' lists the skgrepos
/// git-committed. Printed by hand, each string through
/// 'quote_sexp_string': the 'sexp' crate prints an atom bare unless it
/// holds whitespace or a quote, and a bare title holding ';' or '('
/// would not read back as one atom.
pub fn stage_and_commit_response_sexp (
  answer : &StageAndCommitAnswer,
) -> String {
  match answer {
    StageAndCommitAnswer::Refused (error) =>
      sexp_to_client_string ( &processed_response_sexp (
        Vec::new (), None, &[ error . clone () ], &[] )),
    StageAndCommitAnswer::NeedsConfirmation { summary } => {
      let entries : Vec<String> =
        once ( true_entry_sexp ("needs-confirmation") )
        . chain ( processed_response_trailing_entries (
          Some ( &BufferProcessedSummary {
            summary : summary . clone (), changes_not_editable_here : 0 } ),
          &[], &[] ))
        . map ( |entry| sexp_to_client_string (&entry) )
        . collect ();
      format! ( "({})", entries . join (" ") ) },
    StageAndCommitAnswer::Committed (report) => {
      let quoted = |text : &str| -> String { quote_sexp_string (text) };
      let commits : Vec<String> = report . commits . iter ()
        . map ( |(skgrepo, commit_id)| format! (
          "({} {})", quoted (&skgrepo . to_string ()),
          quoted (&commit_id . to_string ()) ))
        . collect ();
      let waiting : Vec<String> = report . waiting . iter ()
        . map ( |(node, title, waits_for_title)| format! (
          "({} {} {} {} {})",
          quoted (&node . pid . 0), quoted (title), node . reason . wire_name (),
          quoted (&node . waits_for . 0), quoted (waits_for_title) ))
        . collect ();
      let unmarkable : Vec<String> = report . unmarkable . iter ()
        . map ( |(pid, title)| format! (
          "({} {} ({}))",
          quoted (&pid . 0), quoted (title),
          quoted (FILE_NOT_AS_SKG_WRITES_IT) ))
        . collect ();
      let trailing : Vec<String> =
        [ format_string_list_sexp ("errors", &report . errors),
          format_string_list_sexp ("warnings", &[]) ]
        . iter () . map (sexp_to_client_string) . collect ();
      format! (
        "((commits ({})) (committed-nodes {}) (left-nodes {}) (waiting ({})) (unmarkable ({})) {})",
        commits . join (" "), report . committed_nodes, report . left_nodes,
        waiting . join (" "), unmarkable . join (" "), trailing . join (" ") ) }, }}
