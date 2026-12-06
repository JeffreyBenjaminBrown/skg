//! One rerender pass: bringing open views up to date with the graph,
//! in memory, against one runtime generation and under one skgrepo
//! restriction, and what the pass shares across the views
//! ('RerenderPassContext'). A save rerenders the saved view and then
//! the collateral ones ('update_views_after_save'); every other
//! request that rerenders open views goes through the rerender
//! pipeline ('server/serve/rerender_stream.rs'). Both rerender each
//! view ('rerender_open_views'), decide the text release over what the
//! views show ('release_candidates'), and register and send the views
//! ('register_and_send_rerendered_views'). Each view is refreshed in
//! the mode its own buffer gives ('RerenderMode', 'refresh_view'): a
//! content view ('server/update_buffer.rs') or a buffer of the diff
//! view ('server/diff_view/buffer_rerender.rs'). After a save that
//! follows, a content view that goes on showing a followed note without
//! its clone draws the note's followed-and-followers folder
//! ('ask_for_follows_folder_where_a_new_followee_stands').

use crate::diff_view::buffer_rerender::refresh_diffView_buffer_over_current_straddle;
use crate::diff_view::processed_summary::{BufferProcessedSummary, buffer_processed_summary_for};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::echoed_text::title_and_body_of_note_under;
use crate::graph_straddle::types::GraphStraddle;
use crate::org_to_text::viewforest_to_string;
use crate::serve::ViewsState;
use crate::serve::handlers::save_buffer::response::SaveResponse;
use crate::telescope::text_release::{TextReleaseDecision, decide};
use crate::serve::protocol::TcpToClient;
use crate::serve::rerender_stream::{
  register_and_send_rerendered_views, write_graph_straddle_back};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::env::{RuntimeGeneration, SkgEnv};
use crate::types::misc::ID;
use crate::types::save::Followspec;
use crate::types::tree::forest::{
  ViewForest, in_content_position, stands_in_containerward_chain};
use crate::types::errors::{HeadlineName, with_org_subheadlines};
use crate::types::viewnode::{
  Editability, ViewRequest, Viewnode, ViewnodeKind, Vognode};
use crate::types::viewnode::folder::{Folder, FolderRelation};
use crate::types::views_state::{
  DiffViewBufferKind, Perspective, ViewState, ViewforestId, ViewnodeIdRecord,
  pids_from_viewforest};
use crate::update_buffer::refresh_content_view;

use ego_tree::{NodeId, NodeRef};
use std::collections::{HashMap, HashSet};
use std::error::Error;
use std::net::TcpStream;
use std::sync::Arc;
use std::time::Instant;

/// See the module comment.
pub struct RerenderPassContext<'a> {
  pub env                       : &'a SkgEnv,
  /// The runtime generation every view of the pass is refreshed
  /// against.
  pub runtime                   : Arc<RuntimeGeneration>,
  pub errors                    : Vec<String>,
  pub warnings                  : Vec<String>,
  pub skgrepo_restriction       : &'a SkgrepoRestriction,
  /// The graph straddle a buffer of the diff view is refreshed
  /// over, brought up to date by 'current_graph_straddle_in_slot' when
  /// the first such buffer is rerendered. The caller sets the
  /// connection's, and keeps what it becomes.
  pub graph_straddle            : Option<Arc<GraphStraddle>>,
  /// What the rerender of a buffer of the diff view does beyond its
  /// refresh.
  pub diffView_buffer_rerender  : DiffViewBufferRerender,
  /// The followers the pass's save made, the pid of each followed note with
  /// its clone's: what 'ask_for_follows_folder_where_a_new_followee_stands'
  /// reads. Empty in a pass that follows no following save.
  pub clone_of_each_new_followee  : HashMap<ID, ID>,
}

impl<'a> RerenderPassContext<'a> {
  pub fn new (
    env                      : &'a SkgEnv,
    runtime                  : Arc<RuntimeGeneration>,
    skgrepo_restriction      : &'a SkgrepoRestriction,
    graph_straddle           : Option<Arc<GraphStraddle>>,
    diffView_buffer_rerender : DiffViewBufferRerender,
  ) -> RerenderPassContext<'a> {
    RerenderPassContext {
      env, runtime, skgrepo_restriction, graph_straddle,
      diffView_buffer_rerender,
      clone_of_each_new_followee : HashMap::new (),
      errors   : Vec::new (),
      warnings : Vec::new (), } }
}

/// What the rerender of a buffer of the diff view does beyond its
/// refresh.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DiffViewBufferRerender {
  /// Nothing: the refresh alone.
  RefreshOnly,
  /// The "extend diff view" request's: the buffer is extended to the
  /// changes it does not show. Before the refresh, occurrences are
  /// made editable and the content origins the buffer lacks appended
  /// ('refresh_diffView_buffer_over_current_straddle').
  Extending,
  /// The "rerender all views" request's: 'Extending' for each buffer
  /// a reload named ('DiffViewBuffer::extend_at_next_rerender_all'), the
  /// refresh alone for the others.
  ExtendingWhereAReloadAsked,
}

impl DiffViewBufferRerender {
  /// Whether the rerender of the buffer of the diff view 'state'
  /// extends it.
  pub fn extends (
    &self,
    state : &ViewState,
  ) -> bool {
    match self {
      DiffViewBufferRerender::RefreshOnly => false,
      DiffViewBufferRerender::Extending => true,
      DiffViewBufferRerender::ExtendingWhereAReloadAsked =>
        state . diffView_buffer
        . is_some_and ( |buffer| buffer . extend_at_next_rerender_all ), } }
}

/// An open view, rerendered in memory: its new text, and the
/// viewforest and vnid record that replace the registered ones once
/// the rerender is released.
pub(crate) struct RerenderedView {
  pub(crate) viewforest_id      : ViewforestId,
  pub(crate) text               : String,
  pub(crate) viewforest         : ViewForest,
  pub(crate) viewnode_id_record : ViewnodeIdRecord,
}

/// PURPOSE:
/// Updates the rendered views and ViewsState
/// for each view affected by the save.
/// Starts with the saved view itself, not the collateral ones,
/// to minimize any freeze the user might experience.
/// Under a skgrepo restriction, a rerender that would release text
/// from overPrivateText telescopes is withheld instead
/// ('withhold_save_rerender'): a save carries no approval of that
/// text, which only the "rerender views" request that follows can.
/// .
/// ASSUMES:
/// the graph was already updated. The reverse order would be bad.
pub fn update_views_after_save (
  stream                      : &mut TcpStream,
  saved_view                  : ViewForest,
  saved_buffer_text           : &str, // the request's text, which 'saved_view' was parsed from: the reference of the save-result's redraw delta
  collateral_viewforest_ids   : Vec<ViewforestId>,
  env                         : &SkgEnv,
  runtime                     : Arc<RuntimeGeneration>,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                 : &mut ViewsState,
  skgrepo_restriction         : &SkgrepoRestriction,
  follow_specs                  : &[Followspec],
  named_diffView_buffer_kind  : Option<DiffViewBufferKind>, // what the request says the saved buffer is, for a view the connection does not hold
  perspective                 : Perspective, // what the request says the saved buffer follows, which the connection keeps for the view
) -> Result<SaveResponse, Box<dyn Error>> {
  let mut context : RerenderPassContext = RerenderPassContext::new (
    env, runtime, skgrepo_restriction,
    views_state . graph_straddle . clone (),
    DiffViewBufferRerender::RefreshOnly );
  context . clone_of_each_new_followee = follow_specs . iter ()
    . map ( |spec| ( spec . original_gnid . clone (),
                     spec . clone . 0 . pid . clone () ))
    . collect ();
  let mut saved : SavedView = SavedView {
    diffView_buffer_kind :
      // A held view is what the connection registered; an unheld one, what the request names.
      match viewforest_id_from_request_result . as_ref () . ok ()
        . and_then ( |viewforest_id| views_state . open_views . views . get (viewforest_id) )
      { Some (held) => held . diffView_buffer_kind (),
        None => named_diffView_buffer_kind, },
    viewnode_id_record :
      // The parsed buffer carries viewnode IDs; the record says which
      // it knows, before the refresh runs.
      views_state . open_views . viewnode_id_record_for_saved_buffer (
        viewforest_id_from_request_result . as_ref () . ok (),
        &saved_view ),
    viewforest : saved_view,
    perspective, };
  saved . viewnode_id_record . drop_unknown_viewnode_ids_in_parsed_viewforest (&mut saved . viewforest);
  replace_saved_view_follow_roots (
    &mut saved . viewforest, follow_specs, &context . runtime . graph, skgrepo_restriction ) ?;
  // The skgsave-commit has happened, so every `(editRequest ...)` in the
  // submitted view is now consumed input, and so is every follow request,
  // which the save fulfilled. Clear all request carriers at this
  // one boundary before the refresh can echo any of them into the response.
  // The other `viewRequests` remain: those are fulfilled by the refresh below.
  saved . viewforest . consume_edit_requests_after_save ();
  saved . viewforest . consume_follow_requests_after_save ();
  // Gate the occurrences already in the forests before rendering, so even a
  // rendering error cannot echo protected title/body text. A second decision
  // below covers nodes introduced by the refresh.
  { let release : TextReleaseDecision = save_rerender_release (
      std::iter::once (&saved . viewforest) . chain (
        collateral_viewforest_ids . iter () . filter_map ( |viewforest_id|
          views_state . open_views . viewforest_id_to_view (viewforest_id) )),
      skgrepo_restriction, &context . runtime . graph );
    if matches! (release, TextReleaseDecision::Challenge { .. }) {
      return Ok ( withhold_save_rerender (
        &release, saved, &collateral_viewforest_ids,
        viewforest_id_from_request_result, views_state,
        &context . runtime . graph, skgrepo_restriction )); }}
  let requesting_containers : Vec<NodeId> =
    occurrences_requesting_containers (&saved . viewforest);
  { let _span : tracing::span::EnteredSpan = tracing::info_span!(
        "refresh_view (saved)" ). entered();
      refresh_view ( // saved view first; collateral ones later
        &mut saved . viewforest,
        &mut saved . viewnode_id_record,
        &mut context,
        RerenderMode::of_buffer (saved . diffView_buffer_kind, false, saved . perspective . clone ()) ) ?; }
  context . warnings . extend ( no_other_containers_warning (
    &saved . viewforest, &requesting_containers ));
  let saved_text : String = viewforest_to_string (&saved . viewforest) ?;
  let processed_summary : Option<BufferProcessedSummary> =
    saved . diffView_buffer_kind . and ( context . graph_straddle . as_ref () )
    . map ( |straddle| buffer_processed_summary_for (
      env, straddle, &saved . viewforest ) );
  let collateral_views : Vec<RerenderedView> =
    rerender_open_views (&collateral_viewforest_ids, views_state, &mut context);
  // Everything textual is now staged in memory. Decide before changing the
  // open-view registry or streaming the first view.
  { let release : TextReleaseDecision = save_rerender_release (
      std::iter::once (&saved . viewforest) . chain (
        collateral_views . iter () . map ( |view| &view . viewforest ) ),
      skgrepo_restriction, &context . runtime . graph );
    match release {
      decision @ TextReleaseDecision::Challenge { .. } => {
        return Ok ( withhold_save_rerender (
          &decision, saved, &collateral_viewforest_ids,
          viewforest_id_from_request_result, views_state,
          &context . runtime . graph, skgrepo_restriction )); }
      TextReleaseDecision::AllowWithWarning { warning } =>
        context . warnings . push (warning),
      TextReleaseDecision::Allow => {}, }}
  write_graph_straddle_back (views_state, context . graph_straddle . take ());
  if let Ok (viewforest_id) = viewforest_id_from_request_result {
    register_saved_view (
      views_state, &context . runtime . graph, viewforest_id,
      saved, skgrepo_restriction );
    register_and_send_rerendered_views (
      stream, views_state, &context . runtime, skgrepo_restriction,
      collateral_views, TcpToClient::CollateralView ); }
  Ok ( SaveResponse::saved (
    saved_buffer_text, saved_text, context . errors, context . warnings,
    processed_summary )) }

/// The saved view, as 'update_views_after_save' carries it to its
/// registration ('register_saved_view'): the viewforest and its vnid
/// record, which the refresh brings up to date; its buffer kind in
/// the diff view, if it is one; and the perspective the request says
/// it follows, which the connection keeps for the view.
struct SavedView {
  viewforest           : ViewForest,
  viewnode_id_record   : ViewnodeIdRecord,
  diffView_buffer_kind : Option<DiffViewBufferKind>,
  perspective          : Perspective,
}

/// The text-release decision of a save's rerender over what
/// 'viewforests' show ('release_candidates').
fn save_rerender_release<'v> (
  viewforests : impl Iterator<Item = &'v ViewForest>,
  restriction : &SkgrepoRestriction,
  graph       : &InRustGraph,
) -> TextReleaseDecision {
  decide ( "save-rerender", restriction, &release_candidates (viewforests),
           graph, &HashSet::new () ) }

/// What a save says of a containers request that drew no folder.
pub const NO_OTHER_CONTAINERS : &str = "No other containers.";

/// The occurrences of 'viewforest' carrying a containers request,
/// which the refresh fulfills and drops.
fn occurrences_requesting_containers (
  viewforest : &ViewForest,
) -> Vec<NodeId> {
  viewforest . nodes ()
    . filter ( |node| matches! (
      &node . value () . kind,
      ViewnodeKind::Vognode (Vognode::Occurrence (occurrence))
        if occurrence . view_requests . contains (
             &ViewRequest::Folder (FolderRelation::Containers) )))
    . map ( |node| node . id () )
    . collect () }

/// The warning 'NO_OTHER_CONTAINERS', naming each of 'requesting'
/// that still stands in the refreshed 'viewforest' as an occurrence
/// holding no containers folder: nothing contains it but the
/// view-ancestors its folder leaves out ('Folder::omits_view_ancestors'),
/// if anything. None when there is no such occurrence.
fn no_other_containers_warning (
  viewforest : &ViewForest,
  requesting : &[NodeId],
) -> Option<String> {
  let unanswered : Vec<HeadlineName> = viewforest . nodes ()
    . filter ( |node| requesting . contains (&node . id ())
                      && node . value () . is_occurrence ()
                      && ! node . children () . any ( |child| matches! (
                           child . value () . kind,
                           ViewnodeKind::Folder (Folder::Container) )) )
    . map ( |node| node . value () . headline_name () )
    . collect ();
  ( ! unanswered . is_empty () )
    . then ( || with_org_subheadlines (NO_OTHER_CONTAINERS, &unanswered) ) }

/// Withhold a save's rerender over the text-release challenge
/// 'decision'. The saved view is registered as this save left it,
/// sending nothing of it, so that the "rerender views" request
/// draws it from the saved buffer (with the IDs the save gave its
/// new nodes), not from what the connection held before the save;
/// the collateral views keep their registrations, from which that
/// request rerenders them too. The challenge names the saved view and
/// then the collateral ones.
fn withhold_save_rerender (
  decision                          : &TextReleaseDecision,
  saved                             : SavedView,
  collateral_viewforest_ids         : &[ViewforestId],
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                       : &mut ViewsState,
  graph                             : &InRustGraph,
  skgrepo_restriction               : &SkgrepoRestriction, // the save's, under which the saved view is registered
) -> SaveResponse {
  let mut withheld_viewforest_ids : Vec<ViewforestId> = Vec::new ();
  if let Ok (viewforest_id) = viewforest_id_from_request_result {
    register_saved_view (
      views_state, graph, viewforest_id, saved, skgrepo_restriction );
    withheld_viewforest_ids . push (viewforest_id . clone ()); }
  withheld_viewforest_ids . extend (
    collateral_viewforest_ids . iter () . cloned () );
  SaveResponse::text_release_challenge (decision, &withheld_viewforest_ids) }

/// Register 'saved' as the view 'viewforest_id', in place of what the
/// connection held, as the buffer of the diff view its kind names if
/// it is one, following its perspective, rendered under the save's
/// 'skgrepo_restriction'.
fn register_saved_view (
  views_state         : &mut ViewsState,
  graph               : &InRustGraph,
  viewforest_id       : &ViewforestId,
  saved               : SavedView,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  views_state . open_views . update_view (
    graph, viewforest_id, saved . viewforest, saved . viewnode_id_record,
    skgrepo_restriction );
  views_state . open_views . set_perspective (
    viewforest_id, saved . perspective );
  if let Some (buffer_kind) = saved . diffView_buffer_kind {
    views_state . open_views . mark_as_diffView_buffer (viewforest_id, buffer_kind); }}

/// A fresh view of a followed node shows the node itself (from the root
/// homes, its own skgrepo decides).  The buffer which *created* a follower is the exception: once
/// the save's skgsave-commit happens, continuing to show its foreign root would make the next
/// edit attempt another follower.  Replace only roots named by this save's exact
/// Followspecs; content occurrences are substituted by the refresh.
fn replace_saved_view_follow_roots (
  viewforest  : &mut ViewForest,
  follow_specs  : &[Followspec],
  graph       : &InRustGraph, // after the save, holding the clones
  restriction : &SkgrepoRestriction,
) -> Result<(), Box<dyn Error>> {
  if follow_specs . is_empty () { return Ok (()); }
  let root_gnids : Vec<NodeId> = viewforest . root_gnids ();
  for root_gnid in root_gnids {
    let original : Option<ID> =
      viewforest . get (root_gnid) . and_then (|root| match
        &root . value () . kind {
          ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
            Some (occurrence . gnid . clone ()),
          _ => None, });
    let Some (original) = original else { continue; };
    let Some (spec) = follow_specs . iter ()
      . find (|spec| spec . original_gnid == original)
    else { continue; };
    let clone = & spec . clone . 0;
    let (title, text_of_body) : (String, Option<String>) = // as the clone reads under the view's restriction
      match graph . get (&clone . pid) {
        Some (node) => title_and_body_of_note_under (graph, node, Some (restriction)),
        None => ( clone . title . clone (), clone . body . clone () ), };
    let mut root = viewforest . get_mut (root_gnid)
      . ok_or ("replace_saved_view_follow_roots: root not found") ?;
    if let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &mut root . value () . kind
    { occurrence . gnid = clone . pid . clone ();
      occurrence . home_skgrepo = clone . home_skgrepo . clone ();
      occurrence . title = title;
      if let Editability::Editable { body, .. } = &mut occurrence . editability
      { *body = text_of_body; }
      // The view is re-rooted at the clone, which stands for nothing:
      // marked '(inPlaceOf F)', it would be read as a perspective's
      // stand-in for F, which the root homes show as itself.
      occurrence . in_place_of = None; }}
  Ok (())
}

/// A save that follows a note leaves its clone out of sight wherever
/// the view goes on showing the note itself, or another of its
/// mirrors than the clone, in its place ('docs/follows.org', "Where
/// the note goes on standing"): an owned note followed on purpose
/// stands as before, and so does a foreign one in a view drawn from
/// its own skgrepo. So each such occurrence in the refreshed content
/// view 'viewforest' that holds no followed-and-followers folder is asked for one
/// ('(folder follows)'), as the user would ask, which the view's next
/// refresh draws, listing the clone. Only where the note stands as a
/// root or as content ('in_content_position'), outside the
/// containerward chain: a member of a folder says what relates to
/// another note, and the chain lists mirrors by its own rule
/// ('server/refresh/chain.rs'). 'clone_of_each_new_followee' is the
/// save's followers ('RerenderPassContext'). Returns whether it asked
/// anywhere.
fn ask_for_follows_folder_where_a_new_followee_stands (
  viewforest               : &mut ViewForest,
  clone_of_each_new_followee : &HashMap<ID, ID>,
  graph                    : &InRustGraph, // after the save
) -> bool {
  if clone_of_each_new_followee . is_empty () { return false; }
  let shows_a_new_followee_without_its_clone = |node : &NodeRef<Viewnode>| -> bool {
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) : &ViewnodeKind =
      &node . value () . kind else { return false; };
    let shown : ID = graph . pid_else_raw_id (&occurrence . gnid);
    let stands_for : ID = occurrence . in_place_of . as_ref ()
      . map ( |original| graph . pid_else_raw_id (original) )
      . unwrap_or_else ( || shown . clone () );
    // Where a followed root was re-rooted at its clone and a switched
    // perspective then shows another mirror in the clone's place, the
    // occurrence stands for the clone, not for the followed note.
    clone_of_each_new_followee . iter () . any ( |(followee, clone)|
      *clone != shown
      && [ &shown, &stands_for ] . iter () . any (
           |id| *id == followee || *id == clone )) };
  let asked : Vec<NodeId> = viewforest . nodes ()
    . filter ( |node|
        shows_a_new_followee_without_its_clone (node)
        && in_content_position (*node)
        && ! stands_in_containerward_chain (*node, false)
        && ! node . children () . any ( |child| matches! (
               child . value () . kind, ViewnodeKind::Folder (Folder::Follows) )) )
    . map ( |node| node . id () )
    . collect ();
  for treeid in &asked {
    if let Some (mut node) = viewforest . get_mut (*treeid) {
      if let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
        &mut node . value () . kind
      { occurrence . view_requests . insert (
          ViewRequest::Folder (FolderRelation::Follows) ); }}}
  ! asked . is_empty () }

/// Rerender each of the open views 'viewforest_ids' in memory
/// ('rerender_open_view'), in order; a view that fails adds its error
/// to the context and is left out.
pub(crate) fn rerender_open_views (
  viewforest_ids : &[ViewforestId],
  views_state    : &ViewsState,
  context        : &mut RerenderPassContext<'_>,
) -> Vec<RerenderedView> {
  let mut rendered_views : Vec<RerenderedView> = Vec::new ();
  for viewforest_id in viewforest_ids {
    let _span : tracing::span::EnteredSpan =
      tracing::info_span! ( "rerender_open_view" ) . entered ();
    match rerender_open_view (viewforest_id, views_state, context)
    { Ok (rendered) => rendered_views . push (rendered),
      Err (e) => context . errors . push (e), }}
  rendered_views }

/// Rerender the open view 'viewforest_id' in memory, in the mode its
/// buffer kind in the diff view, if any, gives, and following the
/// perspective ('RerenderMode'); the registered view is
/// untouched. An error names the view.
pub(crate) fn rerender_open_view (
  viewforest_id : &ViewforestId,
  views_state   : &ViewsState,
  context       : &mut RerenderPassContext<'_>,
) -> Result<RerenderedView, String> {
  let mut viewforest : ViewForest =
    views_state . open_views . viewforest_id_to_view (viewforest_id)
    . cloned ()
    . ok_or_else ( || format! ( "View {}: no viewforest found",
                                viewforest_id . repr_in_client () )) ?;
  let mut viewnode_id_record : ViewnodeIdRecord =
    views_state . open_views . viewnode_id_record_of (viewforest_id);
  let mode : RerenderMode = RerenderMode::of_buffer (
    views_state . open_views . diffView_buffer_kind_of_view (viewforest_id),
    views_state . open_views . views . get (viewforest_id)
      . is_some_and ( |state| context . diffView_buffer_rerender . extends (state) ),
    views_state . open_views . perspective_of_view (viewforest_id) );
  let in_the_view : &dyn Fn (Box<dyn Error>) -> String = &|e : Box<dyn Error>| -> String {
    format! ( "View {}: {}", viewforest_id . repr_in_client (), e ) };
  refresh_view (
    &mut viewforest, &mut viewnode_id_record, context, mode )
    . map_err (in_the_view) ?;
  let text : String = viewforest_to_string (&viewforest)
    . map_err (in_the_view) ?;
  Ok ( RerenderedView {
    viewforest_id : viewforest_id . clone (),
    text,
    viewforest,
    viewnode_id_record, } ) }

/// The gnids whose text the views would release: their occurrences'
/// ('pids_from_viewforest'), what the text-release decision reads.
pub(crate) fn release_candidates<'v> (
  viewforests : impl Iterator<Item = &'v ViewForest>,
) -> Vec<ID> {
  viewforests
    . flat_map ( |viewforest| pids_from_viewforest (viewforest) . into_iter () )
    . collect () }

/// The situation a rerender refreshes a view in, from the view
/// itself: a content view drawn from a perspective, or a buffer
/// of the diff view of this kind, extended to the changes it does not
/// show or not.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum RerenderMode {
  ContentView { perspective : Perspective },
  DiffView { buffer_kind : DiffViewBufferKind,
             extend      : bool },
}

impl RerenderMode {
  /// The mode of a view whose buffer kind in the diff view, if it is
  /// one, is 'diffView_buffer'; such a buffer is extended if 'extend'.
  /// Any other view follows 'perspective'.
  pub fn of_buffer (
    diffView_buffer    : Option<DiffViewBufferKind>,
    extend             : bool,
    perspective        : Perspective,
  ) -> RerenderMode {
    match diffView_buffer {
      None => RerenderMode::ContentView { perspective },
      Some (buffer_kind) => RerenderMode::DiffView { buffer_kind, extend }, } }
}

/// Bring an open view up to date with the graph; it renders nothing,
/// and the caller renders it. It is refreshed ('refresh_viewforest'),
/// from what it holds and the graph as they are now: a content view in
/// content-view mode ('refresh_content_view'); a buffer of the diff
/// view in diff-view mode, over the graph straddle, brought up to date
/// in 'context' ('refresh_diffView_buffer_over_current_straddle',
/// which says what extending the buffer adds). A content view that,
/// refreshed, shows a note the pass's save followed without its clone
/// is refreshed once more, to draw the followed-and-followers folders it then asks for
/// ('ask_for_follows_folder_where_a_new_followee_stands').
pub fn refresh_view (
  viewforest         : &mut ViewForest,
  viewnode_id_record : &mut ViewnodeIdRecord, // the view's, which assigns the viewnode IDs its new viewnodes get
  context            : &mut RerenderPassContext<'_>,
  mode               : RerenderMode,
) -> Result<(), Box<dyn Error>> {
  let t_rerender : Instant = Instant::now ();
  let _span : tracing::span::EnteredSpan = tracing::info_span!(
    "refresh_viewforest" ). entered();
  match mode {
    RerenderMode::ContentView { perspective } => {
      refresh_content_view (
        viewforest, viewnode_id_record, context, perspective . clone () ) ?;
      if ask_for_follows_folder_where_a_new_followee_stands (
           viewforest, &context . clone_of_each_new_followee,
           &context . runtime . graph )
      { refresh_content_view (
          viewforest, viewnode_id_record, context, perspective ) ?; }},
    RerenderMode::DiffView { buffer_kind, extend } => refresh_diffView_buffer_over_current_straddle (
      context, buffer_kind, extend, viewforest, viewnode_id_record ) ?, };
  tracing::debug!("refresh_view: done ({:.3}s)",
            t_rerender . elapsed () . as_secs_f64 ());
  Ok (( )) }
