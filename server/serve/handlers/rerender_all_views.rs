//! The "rerender all views" request: rerender every open view, or
//! every one the request does not exclude, through the shared
//! rerender pipeline ('server/serve/rerender_stream.rs'). A buffer of
//! the diff view that a reload named ('repo_files_reloaded.rs') is
//! also extended to the changes it does not show, as the "extend diff
//! view" request would ('DiffViewBufferRerender::ExtendingWhereAReloadAsked');
//! the clients exclude every buffer that holds unsaved edits.

use crate::rerender_pass::DiffViewBufferRerender;
use crate::serve::ViewsState;
use crate::telescope::text_release::approved_overPrivateText_pids_from_request;
use crate::serve::rerender_stream::{
  PreparedRerenders, authorize_prepared_rerenders,
  RerenderRequest, RerenderSelector, prepare_rerender_views,
  stream_empty_rerender_with_error, stream_prepared_rerenders};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::env::SkgEnv;
use crate::types::misc::ID;
use crate::types::sexp::extract_string_list_from_sexp;
use crate::types::views_state::ViewforestId;

use sexp::{Atom, Sexp};
use std::net::TcpStream;
use std::collections::HashSet;

pub fn handle_rerender_all_views_request (
  stream     : &mut TcpStream,
  request    : &str,
  env        : &SkgEnv,
  views_state : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  let excluded : HashSet<ViewforestId> =
    match excluded_viewforest_ids_from_request (request) {
      Ok (excluded) => excluded,
      Err (error) => {
        stream_empty_rerender_with_error (stream, error);
        return; } };
  stream_rerender_views_excluding (
    stream, env, views_state, skgrepo_restriction,
    &approved_overPrivateText_pids_from_request (request), &excluded); }

fn excluded_viewforest_ids_from_request (
  request : &str,
) -> Result<HashSet<ViewforestId>, String> {
  let parsed = sexp::parse (request) . map_err (|error| error . to_string ())?;
  let present : bool = match &parsed {
    Sexp::List (items) => items . iter () . any (|item|
      matches! (item, Sexp::List (fields)
        if matches! (fields . first (), Some (Sexp::Atom (
          Atom::S (name))) if name == "exclude-view-ids"))),
    _ => false, };
  if ! present { return Ok (HashSet::new ()); }
  extract_string_list_from_sexp (
    &parsed, "exclude-view-ids")
    .map (|viewforest_ids| viewforest_ids . into_iter ()
      .map (ViewforestId::from_client_string) . collect ())
}

#[cfg(test)]
mod import_exclusion_tests {
  use super::*;

  #[test]
  fn dirty_view_exclusions_are_parsed_and_malformed_lists_fail_closed () {
    let request : &str = "((request . \"rerender all views\") (exclude-view-ids \"dirty-view_id\"))";
    let excluded : HashSet<ViewforestId> =
      excluded_viewforest_ids_from_request (request) . unwrap ();
    assert! (excluded . contains (&ViewforestId::from_client_string (
      "dirty-view_id" . to_string ())));
    assert! (excluded_viewforest_ids_from_request (
      "((request . \"rerender all views\") (exclude-view-ids (bad)))")
      . is_err ());
  }
}

fn stream_rerender_views_excluding (
  stream : &mut TcpStream,
  env : &SkgEnv,
  views_state : &mut ViewsState,
  skgrepo_restriction : &SkgrepoRestriction,
  approved_pids : &HashSet<ID>,
  excluded : &HashSet<ViewforestId>,
) {
  let mut prepared : PreparedRerenders = prepare_rerender_views (
    env, env . runtime_snapshot (), views_state,
    RerenderRequest {
      restriction : skgrepo_restriction,
      selector    : RerenderSelector::All,
      diffView_buffer_rerender : DiffViewBufferRerender::ExtendingWhereAReloadAsked, } );
  prepared . viewforest_ids . retain (|viewforest_id| ! excluded . contains (viewforest_id));
  prepared . views . retain (|view| ! excluded . contains (&view . viewforest_id));
  if ! authorize_prepared_rerenders (
    stream, &mut prepared, skgrepo_restriction,
    "rerender-all-views", approved_pids) {
    return; }
  for view in &prepared . views {
    views_state . open_views . set_extend_at_next_rerender_all (
      &view . viewforest_id, false ); }
  stream_prepared_rerenders (stream, views_state, prepared);
}
