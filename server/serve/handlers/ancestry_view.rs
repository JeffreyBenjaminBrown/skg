//! The "ancestry view" request: a view of one headline's outline
//! ancestry, drawn by the server from the open view that shows it, so
//! that it is an ordinary view, which the server holds and draws the
//! heralds of ('server/serve/view_heralds.rs'). Emacs's C-c v a
//! ('elisp/skg-view-ancestry.el') sends it.
//!
//!   ((request . "ancestry view") (source-view . "ID") (view-id . "NEW")
//!    (vnids "VNID"...))
//!     -> ((response-type content-view) (content "...") (errors ()) (warnings ()))
//!
//! VNIDS are the viewnode IDs of the headline's ancestors, from its
//! top-level headline down, and of the headline itself last. Each must
//! be a child, in the server's copy of SOURCE-VIEW, of the one before
//! it (the first, a top-level headline). The new view holds a copy of
//! each, and nothing else: each under the one before it, unfolded,
//! the last focused, every occurrence write-protected. The copies keep
//! their viewnode IDs, which are unique within one view. The view is
//! registered as NEW. It shows the ancestry as the server last drew
//! it: an edit not yet saved is not in it.
//!
//! When SOURCE-VIEW is not a view the connection holds, or the chain
//! breaks (an unsaved edit moved a headline, or one has no viewnode
//! ID), the answer is '(content "")' with one error, nothing is
//! registered, and the client draws the ancestry from its own text.
//!
//! What the new view shows is a part of what SOURCE-VIEW showed, and a
//! write-protected occurrence shows no body, so no text-release check
//! ('server/telescope/text_release.rs') is needed: the source view's
//! release covered it.

use crate::serve::ViewsState;
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{
  format_buffer_response_sexp,
  send_response_with_length_prefix,
  tag_sexp_response,
  value_from_request_sexp,
  viewforest_id_from_request};
use crate::org_to_text::viewforest_to_string;
use crate::types::env::SkgEnv;
use crate::types::sexp::extract_string_list_from_sexp;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::{Viewnode, ViewnodeId, ViewnodeKind, Vognode};
use crate::types::views_state::{ViewforestId, pids_from_viewforest};

use ego_tree::{NodeId, NodeRef};
use std::net::TcpStream;

/// See the module comment.
pub fn handle_ancestry_view_request (
  stream      : &mut TcpStream,
  request     : &str,
  env         : &SkgEnv,
  views_state : &mut ViewsState,
) {
  let response : String = match draw_and_register (request, env, views_state) {
    Ok (content) => format_buffer_response_sexp (&content, &[], &[]),
    Err (why)    => format_buffer_response_sexp ("", &[why], &[]), };
  send_response_with_length_prefix (
    stream, & tag_sexp_response (TcpToClient::ContentView, &response) ); }

fn draw_and_register (
  request     : &str,
  env         : &SkgEnv,
  views_state : &mut ViewsState,
) -> Result<String, String> {
  let new_view : ViewforestId = viewforest_id_from_request (request) ?;
  let source_view : ViewforestId = ViewforestId::from_client_string (
    value_from_request_sexp ("source-view", request) ? );
  let vnids : Vec<ViewnodeId> =
    extract_string_list_from_sexp (
      & sexp::parse (request) . map_err ( |e| e . to_string () ) ?,
      "vnids" ) ?
    . into_iter () . map (ViewnodeId) . collect ();
  let source : &ViewForest =
    views_state . open_views . viewforest_id_to_view (&source_view)
    . ok_or ( "the server holds no such view" . to_string () ) ?;
  let ancestry : ViewForest = ancestry_viewforest (source, &vnids) ?;
  let content : String =
    viewforest_to_string (&ancestry) . map_err ( |e| e . to_string () ) ?;
  let pids : Vec<_> = pids_from_viewforest (&ancestry) . into_iter () . collect ();
  let runtime = env . runtime_snapshot ();
  let restriction = views_state . open_views . views . get (&source_view)
    . map ( |state| state . skgrepo_restriction_at_last_render . clone () )
    . ok_or ( "the server holds no such view" . to_string () ) ?;
  views_state . open_views . register_view (
    &runtime . graph, new_view, ancestry, &pids, &restriction );
  Ok (content) }

/// The ancestry of the headline VNIDS names in SOURCE: a copy of each
/// viewnode VNIDS names, each under the one before, unfolded, the last
/// focused, every occurrence write-protected. An error when VNIDS is
/// empty, or one is not a child of the one before (the first, a root).
pub fn ancestry_viewforest (
  source : &ViewForest,
  vnids  : &[ViewnodeId],
) -> Result<ViewForest, String> {
  if vnids . is_empty () {
    return Err ( "no headline was named" . to_string () ); }
  let mut ancestry : ViewForest = ViewForest::new ();
  let mut among : Vec<NodeRef<Viewnode>> = source . roots () . collect ();
  let mut parent : Option<NodeId> = None;
  for (rank, vnid) in vnids . iter () . enumerate () {
    let found : NodeRef<Viewnode> = among . iter ()
      . find ( |node| node . value () . viewnode_id . as_ref () == Some (vnid) )
      . copied ()
      . ok_or_else ( || format! (
        "the view, as the server last drew it, has no headline {} there", vnid . 0 )) ?;
    let mut copy : Viewnode = found . value () . clone ();
    copy . foldAndFocus . folded  = false;
    copy . foldAndFocus . focused = rank + 1 == vnids . len ();
    if let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) = &mut copy . kind {
      occurrence . write_protect (); }
    let id : NodeId = match parent {
      None => ancestry . append_root (copy),
      Some (above) => ancestry . get_mut (above) . unwrap () . append (copy) . id (), };
    parent = Some (id);
    among = found . children () . collect (); }
  Ok (ancestry) }

#[cfg(test)]
#[path = "../../../tests/unit/ancestry_view.rs"]
mod tests;
