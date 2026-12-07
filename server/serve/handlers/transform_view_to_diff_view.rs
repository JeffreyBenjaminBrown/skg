//! The "transform view to diff view" request ('docs/diff-view.org',
//! "A view transformed into the diff view"): make an open content view
//! a buffer of the diff view ('DiffViewBufferKind::TransformedView'),
//! and rerender it so. It keeps its roots, and shows the changes of the
//! nodes it draws as any buffer of the diff view does; from then on it
//! is rerendered as one, until it is closed.
//!
//! Request:
//!   ((request . "transform view to diff view") (view-id . "VIEW_ID"))
//! The client sends it only for a buffer with no unsaved changes, since
//! the server works on the viewforest it registered at the last rerender.
//! Answer: the processed summary of the view as rerendered, in the save
//! response's form, or a refusal, then a rerender stream: the one view,
//! or nothing when the request was refused.
//!
//! Refused unless the connection is unrestricted, as the diff view is,
//! for a view the connection does not hold, for a search view, for a
//! view that is already a buffer of the diff view, and when the graph
//! straddle cannot be built.

use crate::diff_view::processed_summary::{
  BufferProcessedSummary, buffer_processed_summary_for, processed_response_sexp};
use crate::graph_straddle::types::GraphStraddle;
use crate::rerender_pass::{DiffViewBufferRerender, RerenderedView};
use crate::serve::ViewsState;
use crate::serve::protocol::TcpToClient;
use crate::serve::rerender_stream::{
  PreparedRerenders, RerenderRequest, RerenderSelector, prepare_rerender_views,
  stream_empty_rerender, stream_prepared_rerenders};
use crate::serve::util::{
  send_response_with_length_prefix, sexp_to_client_string,
  tag_sexp_response, viewforest_id_from_request};
use crate::skgrepo_sets::{SkgrepoRestriction, require_unrestricted};
use crate::types::env::SkgEnv;
use crate::types::views_state::{DiffViewBufferKind, ViewforestId};

use std::net::TcpStream;
use std::sync::Arc;

pub fn handle_transform_view_to_diff_view_request (
  stream              : &mut TcpStream,
  request             : &str,
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  match transform_view_to_diff_view (
    env, views_state, skgrepo_restriction, request ) {
    Err (error) => {
      send_response_with_length_prefix (
        stream, &tag_sexp_response (
          TcpToClient::TransformViewToDiffView,
          &sexp_to_client_string ( &processed_response_sexp (
            Vec::new (), None, &[ error ], &[] )) ));
      stream_empty_rerender (stream); },
    Ok (( prepared, summary )) => {
      send_response_with_length_prefix (
        stream, &tag_sexp_response (
          TcpToClient::TransformViewToDiffView,
          &sexp_to_client_string ( &processed_response_sexp (
            Vec::new (), Some (&summary), &[], &[] )) ));
      stream_prepared_rerenders (stream, views_state, prepared); }, }}

/// Mark the named view a transformed view of the diff view, and
/// prepare its rerender over the connection's graph straddle, with the
/// processed summary of the result. Nothing is sent. If the rerender
/// fails, the view is a content view again.
pub(crate) fn transform_view_to_diff_view (
  env                 : &SkgEnv,
  views_state         : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
  request             : &str,
) -> Result<(PreparedRerenders, BufferProcessedSummary), String> {
  require_unrestricted (
    "Transforming a view to the diff view", skgrepo_restriction ) ?;
  let viewforest_id : ViewforestId = viewforest_id_from_request (request) ?;
  if let ViewforestId::SearchView (_) = viewforest_id {
    return Err ( "A search view cannot be transformed to the diff view."
                 . to_string () ); }
  match views_state . open_views . views . get (&viewforest_id) {
    None => return Err ( format! (
      "View {} is not open here; reopen it, then transform it.",
      viewforest_id . repr_in_client () )),
    Some (state) if state . diffView_buffer . is_some () =>
      return Err ( format! (
        "View {} is already a buffer of the diff view.",
        viewforest_id . repr_in_client () )),
    Some (_) => {}, }
  views_state . open_views . mark_as_diffView_buffer (
    &viewforest_id, DiffViewBufferKind::TransformedView );
  let prepared : PreparedRerenders = prepare_rerender_views (
    env, env . runtime_snapshot (), views_state,
    RerenderRequest {
      restriction : skgrepo_restriction,
      selector    : RerenderSelector::One (viewforest_id . clone ()),
      diffView_buffer_rerender : DiffViewBufferRerender::RefreshOnly, } );
  let (Some (view), Some (straddle)) :
    (Option<&RerenderedView>, Option<&Arc<GraphStraddle>>) =
    (prepared . views . first (), prepared . graph_straddle . as_ref ())
    else {
      views_state . open_views . unmark_as_diffView_buffer (&viewforest_id);
      return Err ( prepared . errors . join ("\n") ); };
  let summary : BufferProcessedSummary =
    buffer_processed_summary_for (env, straddle, &view . viewforest);
  Ok (( prepared, summary )) }
