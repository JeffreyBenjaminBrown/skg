//! The single release policy for textual data from overPrivateText telescopes.
//!
//! Folding may select a title or body below the node's home skgrepo. That is
//! safe to hold internally, but a skgrepo restriction must not release it
//! without an explicit approval for the affected PID. An unrestricted
//! connection may release it, with a warning.
//!
//! A note that echoes a field shows the text of the notes its follower
//! chain reads through ('text_of_note_under'), so releasing its text
//! releases theirs: each candidate brings in those pids
//! ('with_the_pids_they_read_through'), and a follow chain through an
//! overPrivateText note is challenged, and excluded from a search, as
//! that note is. A note that echoes nothing brings in no pid.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::echoed_text::pids_a_note_reads_through;
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{
  sexp_to_client_string, string_atom_sexp, string_entry_sexp};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::ID;
use crate::types::nodes::complete::Graphnode;
use crate::types::sexp::{
  extract_string_list_from_sexp, extract_v_from_kv_pair_in_sexp};
use crate::types::views_state::ViewforestId;
use crate::types::viewnode::{
  Viewnode, ViewnodeKind, Vognode};

use ego_tree::{NodeId, NodeMut, Tree};
use sexp::Sexp;
use std::collections::HashSet;
use std::iter::once;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum TextReleaseDecision {
  Allow,
  AllowWithWarning {
    warning : String,
  },
  Challenge {
    operation : String,
    pids      : Vec<ID>,
    prompt    : String,
  },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SearchOverPrivateTextChoice {
  Include,
  Exclude,
}

/// Parse the optional per-request approval list.
///
/// Its wire shape is '(approved-overPrivateText-pids "PID" ...)'. Absence means no
/// approval. A malformed list is also treated as no approval: malformed
/// authority must fail closed, and the resulting challenge is actionable.
pub fn approved_overPrivateText_pids_from_request (
  request : &str,
) -> HashSet<ID> {
  sexp::parse (request) . ok ()
    . and_then ( |parsed|
      extract_string_list_from_sexp (
        &parsed, "approved-overPrivateText-pids" ) . ok () )
    . unwrap_or_default ()
    . into_iter ()
    . map (ID)
    . collect ()
}

pub fn search_choice_from_request (
  parsed : &Sexp,
) -> Result<Option<SearchOverPrivateTextChoice>, String> {
  match extract_v_from_kv_pair_in_sexp (parsed, "overPrivateText-telescopes") {
    Ok (choice) => match choice . as_str () {
      "include" => Ok (Some (SearchOverPrivateTextChoice::Include)),
      "exclude" => Ok (Some (SearchOverPrivateTextChoice::Exclude)),
      other => Err (format! (
        "Unknown overPrivateText-telescopes choice: {} (expected include or exclude)",
        other )), },
    Err (_) => Ok (None), }
}

/// A search challenge intentionally has no PIDs: even the identity of a
/// matching overPrivateText telescope is part of what the search has not been allowed
/// to reveal. The retry must choose inclusion or exclusion before querying.
pub fn search_challenge_response () -> String {
  sexp_to_client_string ( &Sexp::List ( vec! [
    string_entry_sexp (
      "response-type",
      TcpToClient::OverPrivateTextTelescopeConfirmation . repr_in_client () ),
    string_entry_sexp ("operation", "text-search"),
    Sexp::List ( vec! [ string_atom_sexp ("pids"), Sexp::List (Vec::new ()) ] ),
    string_entry_sexp (
      "prompt",
      "Some indexed nodes have title or body text selected below home. Include or exclude those telescopes from this search?" ),
  ] ))
}

/// Decide whether a response involving 'candidate_pids' may cross the
/// release boundary. IDs are canonicalized before checking overPrivateTextness so an
/// extra ID cannot evade the telescope-coarse policy. Each candidate
/// brings in the pids its follow chains read through under
/// 'restriction' ('with_the_pids_they_read_through').
pub fn decide (
  operation      : &str,
  restriction    : &SkgrepoRestriction,
  candidate_pids : &[ID],
  graph          : &InRustGraph,
  approved_pids  : &HashSet<ID>,
) -> TextReleaseDecision {
  let overPrivateText_pids : Vec<ID> =
    canonical_overPrivateText_pids (
      &with_the_pids_they_read_through (candidate_pids, graph, restriction),
      graph );
  decide_for_overPrivateText_pids (
    operation, restriction, overPrivateText_pids, approved_pids )
}

/// Apply the shared policy when a caller has classified overPrivateTextness from a
/// skgrepo other than the live graph, such as deleted-node diff data.
pub fn decide_for_overPrivateText_pids (
  operation     : &str,
  restriction   : &SkgrepoRestriction,
  mut overPrivateText_pids : Vec<ID>,
  approved_pids : &HashSet<ID>,
) -> TextReleaseDecision {
  overPrivateText_pids . sort_by ( |a, b| a . as_str () . cmp (b . as_str ()) );
  overPrivateText_pids . dedup ();
  if overPrivateText_pids . is_empty () {
    return TextReleaseDecision::Allow; }
  let warning : String = warning_for (operation, &overPrivateText_pids);
  if restriction . is_unrestricted ()
     || overPrivateText_pids . iter () . all (
          |pid| approved_pids . contains (pid) ) {
    return TextReleaseDecision::AllowWithWarning { warning }; }
  TextReleaseDecision::Challenge {
    operation : operation . to_string (),
    pids      : overPrivateText_pids . clone (),
    prompt    : format! (
      "{} would reveal title or body text selected below its node's home repo for {}. Include that text?",
      operation_label (operation), pid_phrase (&overPrivateText_pids) ),
  }
}

/// Serialize the deliberately text-free challenge response.
pub fn challenge_response (
  decision : &TextReleaseDecision,
) -> Option<String> {
  challenge_entries (decision)
    . map ( |entries| sexp_to_client_string ( &Sexp::List (entries) ))
}

/// The challenge a save sends when it withholds its rerender: the
/// text-free challenge response, and '(view-ids ("V" ...))', the views
/// whose rerender it withheld, which the "rerender views" request
/// releases once the user approves.
pub fn save_rerender_challenge_response (
  decision               : &TextReleaseDecision,
  withheld_viewforest_ids : &[ViewforestId],
) -> Option<String> {
  challenge_entries (decision) . map ( |mut entries| {
    entries . push ( Sexp::List ( vec! [
      string_atom_sexp ("view-ids"),
      Sexp::List (
        withheld_viewforest_ids . iter ()
        . map ( |viewforest_id| string_atom_sexp (&viewforest_id . repr_in_client ()) )
        . collect () ) ] ));
    sexp_to_client_string ( &Sexp::List (entries) ) } )
}

fn challenge_entries (
  decision : &TextReleaseDecision,
) -> Option<Vec<Sexp>> {
  let TextReleaseDecision::Challenge {
    operation, pids, prompt,
  } = decision else { return None; };
  Some ( vec! [
    string_entry_sexp (
      "response-type",
      TcpToClient::OverPrivateTextTelescopeConfirmation . repr_in_client () ),
    string_entry_sexp ("operation", operation),
    Sexp::List ( vec! [
      string_atom_sexp ("pids"),
      Sexp::List (
        pids . iter ()
        . map ( |pid| string_atom_sexp (pid . as_str ()) )
        . collect () ) ] ),
    string_entry_sexp ("prompt", prompt),
  ] )
}

/// Entombstone the occurrences of overPrivateText nodes, and of notes
/// whose follow chains read through one under 'restriction'
/// ('with_the_pids_they_read_through'). Search exclusion uses this
/// after the refresh draws the enrichment, so the partner folders it
/// draws cannot broaden the choice made before the Tantivy query.
pub fn exclude_overPrivateText_nodes_from_viewforest (
  viewforest  : &mut Tree<Viewnode>,
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
) {
  let treeids : Vec<NodeId> =
    viewforest . root () . descendants ()
    . map ( |node| node . id () )
    . collect ();
  for treeid in treeids {
    let should_convert : bool =
      viewforest . get (treeid)
      . and_then ( |node| match &node . value () . kind {
        ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
          graph . pid_of (&occurrence . gnid),
        _ => None, } )
      . is_some_and ( |pid| ! canonical_overPrivateText_pids (
        &with_the_pids_they_read_through (&[pid], graph, restriction),
        graph ) . is_empty () );
    if should_convert {
      let mut node : NodeMut<Viewnode> =
        viewforest . get_mut (treeid) . unwrap ();
      node . value () . replace_kind ( ViewnodeKind::Tombstone ); }}
}

/// The overPrivateText nodes, by their pids, sorted, among the
/// 'candidates' of an export read from files ('nodes'), and among the
/// pids their follow chains read through under 'restriction'
/// ('with_the_pids_they_read_through'), for the export's release
/// check. The graph that reading needs is built from 'nodes' only when
/// one of them echoes a field.
pub fn overPrivateText_pids_an_export_releases (
  candidates  : &[ID],
  nodes       : &[Graphnode],
  restriction : &SkgrepoRestriction,
) -> Vec<ID> {
  let released : HashSet<ID> =
    if nodes . iter () . any ( |node| ! node . echoed_fields . is_none () ) {
      with_the_pids_they_read_through (
        candidates, &InRustGraph::from_graphnodes (nodes), restriction )
        . into_iter () . collect ()
    } else { candidates . iter () . cloned () . collect () };
  let mut overPrivateText_pids : Vec<ID> = nodes . iter ()
    . filter ( |node| node . overPrivateText_telescope
                      && released . contains (&node . pid) )
    . map ( |node| node . pid . clone () )
    . collect ();
  overPrivateText_pids . sort ();
  overPrivateText_pids }

/// 'candidates', and after each, the pids its follow chains read through
/// under 'restriction' ('pids_a_note_reads_through'): none for a note
/// that echoes no field.
pub fn with_the_pids_they_read_through (
  candidates  : &[ID],
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
) -> Vec<ID> {
  candidates . iter ()
    . flat_map ( |candidate|
      once ( candidate . clone () )
      . chain ( pids_a_note_reads_through (graph, candidate, Some (restriction)) ))
    . collect () }

/// The overPrivateText nodes among 'candidates', by their own flags,
/// each by its pid, once, sorted.
pub fn canonical_overPrivateText_pids (
  candidates : &[ID],
  graph      : &InRustGraph,
) -> Vec<ID> {
  let mut seen : HashSet<ID> = HashSet::new ();
  let mut overPrivateText : Vec<ID> = Vec::new ();
  for candidate in candidates {
    let Some (pid) = graph . pid_of (candidate) else { continue; };
    let is_overPrivateText : bool =
      graph . get (&pid)
      . map ( |node| node . overPrivateText_telescope )
      . unwrap_or (false);
    if is_overPrivateText && seen . insert (pid . clone ()) {
      overPrivateText . push (pid); }}
  overPrivateText . sort_by ( |a, b| a . as_str () . cmp (b . as_str ()) );
  overPrivateText
}

fn warning_for (
  operation : &str,
  pids      : &[ID],
) -> String {
  format! (
    "{} includes title or body text selected below its node's home repo for {}.",
    operation_label (operation), pid_phrase (pids) )
}

fn operation_label (
  operation : &str,
) -> String {
  operation . replace ('-', " ")
}

fn pid_phrase (
  pids : &[ID],
) -> String {
  let rendered : String =
    pids . iter ()
    . map ( |pid| pid . as_str () )
    . collect::<Vec<&str>> ()
    . join (", ");
  if pids . len () == 1 {
    format! ("PID {}", rendered)
  } else {
    format! ("PIDs {}", rendered) }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::types::misc::SkgrepoName;
  use crate::types::nodes::complete::{
    Graphnode, empty_graphnode};

  fn graph_with_overPrivateText_node () -> InRustGraph {
    let mut node : Graphnode = empty_graphnode ();
    node . pid = ID::from ("overPrivateText-pid");
    node . home_skgrepo = SkgrepoName::from ("home");
    node . title = "SECRET title" . to_string ();
    node . extra_ids = vec! [ID::from ("extra-id")];
    node . overPrivateText_telescope = true;
    InRustGraph::from_graphnodes (&[node])
  }

  fn restricted () -> SkgrepoRestriction {
    SkgrepoRestriction::of_privacy_order_for_test (
      &["public", "home", "private"], "home")
  }

  #[test]
  fn restricted_challenge_contains_no_text () {
    let graph : InRustGraph = graph_with_overPrivateText_node ();
    let decision : TextReleaseDecision = decide (
      "single-root-view", &restricted (),
      &[ID::from ("extra-id")], &graph, &HashSet::new () );
    let response : String = challenge_response (&decision) . unwrap ();
    assert! ( response . contains ("overPrivateText-telescope-confirmation") );
    assert! ( response . contains ("overPrivateText-pid") );
    assert! ( ! response . contains ("SECRET") );
  }

  #[test]
  fn exact_canonical_pid_approval_allows_with_warning () {
    let graph : InRustGraph = graph_with_overPrivateText_node ();
    let approved : HashSet<ID> =
      [ID::from ("overPrivateText-pid")] . into_iter () . collect ();
    assert! ( matches! (
      decide (
        "single-root-view", &restricted (),
        &[ID::from ("extra-id")], &graph, &approved ),
      TextReleaseDecision::AllowWithWarning { .. } ));
  }

  #[test]
  fn unrelated_pid_approval_fails_closed () {
    let graph : InRustGraph = graph_with_overPrivateText_node ();
    let approved : HashSet<ID> =
      [ID::from ("someone-else")] . into_iter () . collect ();
    assert! ( matches! (
      decide (
        "single-root-view", &restricted (),
        &[ID::from ("overPrivateText-pid")], &graph, &approved ),
      TextReleaseDecision::Challenge { .. } ));
  }
}
