//! Batch existence and home-repo lookup from the current graph snapshot.
//! It exposes no title or restricted node skgrepo information.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{send_response_with_length_prefix, value_from_request_sexp};
use crate::sexp_string::quote_sexp_string;
use crate::dbs::in_rust_graph::relation_accessors::GnidPresence;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::sexp::extract_string_list_from_sexp;
use sexp::Sexp;
use std::net::TcpStream;

#[derive(Debug, Eq, PartialEq)]
pub enum LinkStatus {
  Resolved { pid : ID, skgrepo_label : String, foreign : bool },
  Restricted,
  Missing,
}

pub fn classify_link_gnids (
  graph  : &InRustGraph,
  config : &SkgConfig,
  restriction : &SkgrepoRestriction,
  gnids : &[ID],
) -> Vec<(ID, LinkStatus)> {
  gnids . iter () . map (|gnid| {
    let status : LinkStatus = match graph . gnid_presence_gated (gnid, restriction) {
      GnidPresence::Absent     => LinkStatus::Missing,
      GnidPresence::Restricted => LinkStatus::Restricted,
      GnidPresence::Present    => {
        let (pid, skgrepo) : (ID, SkgrepoName) = graph . pid_and_skgrepo (gnid)
          . expect ("a present gnid resolves");
        let skgrepo_label : String = config . skgrepos . get (&skgrepo)
          .map (|s| s . herald_label () . to_string ())
          .unwrap_or_else (|| skgrepo . 0 . clone ());
        let foreign : bool = ! config . skgrepo_is_owned (&skgrepo);
        LinkStatus::Resolved { pid, skgrepo_label, foreign } } };
    (gnid . clone (), status) }) . collect () }

pub fn handle_link_statuses_request (
  stream  : &mut TcpStream,
  request : &str,
  graph   : &InRustGraph,
  config  : &SkgConfig,
  restriction : &SkgrepoRestriction,
) {
  let response : String = match link_statuses_response (
    request, graph, config, restriction ) {
    Ok (body) => body,
    Err (message) => format! ("(error {})", quote_sexp_string (&message)), };
  send_response_with_length_prefix (stream, &format! (
    "((response-type {}) {})",
    TcpToClient::LinkStatuses . repr_in_client (), response)); }

fn link_statuses_response (
  request : &str,
  graph   : &InRustGraph,
  config  : &SkgConfig,
  restriction : &SkgrepoRestriction,
) -> Result<String, String> {
  let request_id : String = value_from_request_sexp (
    "request-id", request) ?;
  let parsed : Sexp = sexp::parse (request)
    .map_err (|e| format! ("invalid link-status request: {}", e)) ?;
  let gnids : Vec<ID> = extract_string_list_from_sexp (&parsed, "ids")
    .map_err (|e| e . to_string ()) ?
    . into_iter () . map (ID::from) . collect ();
  let rows : Vec<String> = classify_link_gnids (
    graph, config, restriction, &gnids)
    .into_iter ()
    .map (|(gnid, status)| match status {
      LinkStatus::Missing => format! ("({} missing)", quote_sexp_string (&gnid . 0)),
      LinkStatus::Restricted => format! ("({} restricted)", quote_sexp_string (&gnid . 0)),
      LinkStatus::Resolved { pid, skgrepo_label, foreign } => format! (
        "({} resolved {} {}{})",
        quote_sexp_string (&gnid . 0),
        quote_sexp_string (&pid . 0),
        quote_sexp_string (&skgrepo_label),
        if foreign { " foreign" } else { "" }), })
    .collect ();
  Ok (format! ("(request-id {}) (results ({}))",
    quote_sexp_string (&request_id), rows . join (" "))) }

#[cfg(test)]
mod tests {
  use super::*;
  use crate::types::misc::SkgrepoName;
  use crate::dbs::filesystem::not_nodes::load_config;
  use crate::types::nodes::complete::{Graphnode, empty_graphnode};
  use crate::dbs::in_rust_graph::InRustGraphHandle;
  use arc_swap::ArcSwap;
  use std::sync::Arc;

  #[test]
  fn statuses_use_the_current_graph_and_hide_restricted_skgrepos () {
    let mut config : SkgConfig = load_config (
      "tests/repo_sets/fixtures/skgconfig.toml") . unwrap () . 0;
    config . skgrepos . get_mut (&SkgrepoName::from ("public"))
      .unwrap () . abbreviation = Some ("pub" . to_string ());
    let restriction : SkgrepoRestriction = SkgrepoRestriction::named (
      &config, SkgrepoName::from ("public")) . unwrap ();
    let visible : Graphnode = Graphnode {
      pid : ID::from ("visible"),
      extra_ids : vec![ID::from ("old-visible")],
      home_skgrepo : SkgrepoName::from ("public"),
      title : "A title that must stay out of lookup results" .to_string (),
      .. empty_graphnode () };
    let private : Graphnode = Graphnode {
      pid : ID::from ("private"),
      home_skgrepo : SkgrepoName::from ("private"),
      title : "Private title" .to_string (),
      .. empty_graphnode () };
    let graph : InRustGraph = InRustGraph::from_graphnodes (
      &[visible, private]);
    let gnids : Vec<ID> = ["old-visible", "private", "unknown"]
      .into_iter () . map (ID::from) .collect ();
    assert_eq! (classify_link_gnids (&graph, &config, &restriction, &gnids), vec![
      (ID::from ("old-visible"), LinkStatus::Resolved {
        pid : ID::from ("visible"), skgrepo_label : "pub" .to_string (),
        foreign : false }),
      (ID::from ("private"), LinkStatus::Restricted),
      (ID::from ("unknown"), LinkStatus::Missing) ]);
    let response : String = link_statuses_response (
      "((request . \"link statuses\") (request-id . \"buffer:9\") (ids \"old-visible\" \"private\" \"unknown\"))",
      &graph, &config, &restriction ) . unwrap ();
    assert! (response . contains ("(request-id \"buffer:9\")"));
    assert! (response . contains ("(\"old-visible\" resolved \"visible\" \"pub\")"));
    assert! (response . contains ("(\"private\" restricted)"));
    assert! (response . contains ("(\"unknown\" missing)"));
    assert! (! response . contains ("Private title"));
  }

  #[test]
  fn a_target_in_a_foreign_skgrepo_is_said_to_be_foreign () {
    let mut config : SkgConfig = load_config (
      "tests/repo_sets/fixtures/skgconfig.toml") . unwrap () . 0;
    config . skgrepos . get_mut (&SkgrepoName::from ("private"))
      .unwrap () . owned = false;
    let restriction : SkgrepoRestriction = SkgrepoRestriction::named (
      &config, SkgrepoName::from ("public")) . unwrap ();
    let graph : InRustGraph = InRustGraph::from_graphnodes ( &[
      Graphnode { pid : ID::from ("theirs"),
                  home_skgrepo : SkgrepoName::from ("private"),
                  .. empty_graphnode () },
      Graphnode { pid : ID::from ("mine"),
                  home_skgrepo : SkgrepoName::from ("public"),
                  .. empty_graphnode () } ]);
    let response : String = link_statuses_response (
      "((request . \"link statuses\") (request-id . \"b:1\") (ids \"theirs\" \"mine\"))",
      &graph, &config, &restriction ) . unwrap ();
    assert! (response . contains ("(\"theirs\" resolved \"theirs\" \"private\" foreign)"),
             "{}", response);
    assert! (response . contains ("(\"mine\" resolved \"mine\" \"public\")"),
             "{}", response); }

  #[test]
  fn a_newly_swapped_in_graph_answers_before_any_title_index_update () {
    let config : SkgConfig = load_config (
      "tests/repo_sets/fixtures/skgconfig.toml") . unwrap () . 0;
    let restriction : SkgrepoRestriction = SkgrepoRestriction::named (
      &config, SkgrepoName::from ("public")) . unwrap ();
    let handle : InRustGraphHandle = Arc::new (ArcSwap::from_pointee (
      InRustGraph::new ()));
    let requested : Vec<ID> = vec![ID::from ("old-new")];
    assert_eq! (classify_link_gnids (
      &handle . load_full (), &config, &restriction, &requested),
      vec![(ID::from ("old-new"), LinkStatus::Missing)]);

    let current : InRustGraph = InRustGraph::from_graphnodes (&[
      Graphnode {
        pid : ID::from ("new"),
        extra_ids : requested . clone (),
        home_skgrepo : SkgrepoName::from ("public"),
        .. empty_graphnode () } ]);
    handle . store (Arc::new (current));
    let result = classify_link_gnids (
      &handle . load_full (), &config, &restriction, &requested);
    assert_eq! (result, vec![(ID::from ("old-new"),
      LinkStatus::Resolved {
        pid : ID::from ("new"),
        skgrepo_label : config . skgrepos
          [&SkgrepoName::from ("public")] . herald_label () . to_string (),
        foreign : false,
      })]);
  }
}
