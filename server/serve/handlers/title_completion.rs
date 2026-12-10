//! The "complete title" and "create titled node" requests
//! ('docs/api-and-formats.org', "Title completion"): complete a typed
//! title ('title_completion.rs'), and make a node that has only a
//! title, for text that is no title yet.

use crate::dbs::in_rust_graph::new_handle;
use crate::from_text::default_clone_skgrepo;
use crate::save::update_graph_minus_nodeMerges_with_hoist_approval;
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{
  format_string_list_sexp, send_response_with_length_prefix,
  sexp_to_client_string, string_atom_sexp, string_entry_sexp, tag_sexp_response,
  value_from_request_sexp};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::title_completion::{TitleCompletion, complete_title, title_entries};
use crate::types::env::SkgEnv;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::{Graphnode, empty_graphnode};
use crate::types::save::{NodeInstruction, SaveNode};

use futures::executor::block_on;
use sexp::Sexp;
use std::collections::HashSet;
use std::net::TcpStream;

/// '((request . "complete title") (text . T) (extend . "true"))'.
/// Answers '(completed T2) (exact-ids (ID ...)) (exact-title TITLE)
/// (listed (TITLE ...)) (offered-count N) (listed-nodes ((TITLE ID
/// SKGREPO) ...))', 'listed-nodes' naming the node behind each line a
/// menu shows, a title several nodes have once per node; 'exact-title' (the first
/// exact node's title, as it spells it) only when there is one, T2 being T extended as far as every offered
/// title agrees when 'extend' is "true", else T.
pub fn handle_complete_title_request (
  stream      : &mut TcpStream,
  request     : &str,
  env         : &SkgEnv,
  restriction : &SkgrepoRestriction,
) {
  let payload : String = match value_from_request_sexp ("text", request) {
    Err (e) => refusal_sexp (&e),
    Ok (text) => {
      let extend : bool =
        value_from_request_sexp ("extend", request) . ok () . as_deref () == Some ("true");
      let runtime = env . runtime_snapshot ();
      let completion : TitleCompletion = complete_title (
        &title_entries (&runtime . tantivy_index, restriction), &text, extend );
      let mut entries : Vec<Sexp> = vec! [
        string_entry_sexp ( "completed", &completion . completed ),
        format_string_list_sexp ( "exact-ids", &completion . exact_gnids . iter ()
          . map ( |gnid| gnid . 0 . clone () ) . collect::<Vec<String>> () ) ];
      if let Some (title) = &completion . exact_title {
        entries . push ( string_entry_sexp ( "exact-title", title )); }
      entries . push ( format_string_list_sexp ( "listed", &completion . listed ));
      entries . push ( string_entry_sexp (
        "offered-count", &completion . offered_count . to_string () ));
      entries . push ( Sexp::List ( vec! [
        string_atom_sexp ("listed-nodes"),
        Sexp::List ( completion . listed_nodes . iter ()
          . map ( |node| Sexp::List ( vec! [
              string_atom_sexp (&node . title),
              string_atom_sexp (node . gnid . as_str ()),
              string_atom_sexp (&node . skgrepo . 0) ] ))
          . collect () ) ] ));
      sexp_to_client_string ( &Sexp::List (entries) ) }};
  send_response_with_length_prefix (
    stream, &tag_sexp_response (TcpToClient::CompleteTitle, &payload) ); }

/// '((request . "create titled node") (title . T) (into . SKGREPO))'
/// makes a node titled T, homed in SKGREPO, with nothing else, and
/// answers '(node-id ID)'. Without 'into' it makes nothing and answers
/// '(refusal TEXT) (choose-skgrepo (S ...)) (suggested-skgrepo S)':
/// the owned skgrepos the skgrepo restriction shows, for the client to
/// ask among, and send again.
pub fn handle_create_titled_node_request (
  stream      : &mut TcpStream,
  request     : &str,
  env         : &mut SkgEnv,
  restriction : &SkgrepoRestriction,
) {
  let payload : String = match create_titled_node (request, env, restriction) {
    Ok (gnid) => sexp_to_client_string ( &Sexp::List ( vec! [
      string_entry_sexp ( "node-id", gnid . as_str () ) ])),
    Err (payload) => payload, };
  send_response_with_length_prefix (
    stream, &tag_sexp_response (TcpToClient::CreateTitledNode, &payload) ); }

/// The new node's ID, or the payload of a refusal.
fn create_titled_node (
  request     : &str,
  env         : &mut SkgEnv,
  restriction : &SkgrepoRestriction,
) -> Result<ID, String> {
  let title : String = value_from_request_sexp ("title", request)
    . map_err ( |e| refusal_sexp (&e) ) ?;
  let title : String = title . trim () . to_string ();
  if title . is_empty () || title . contains ('\n') {
    return Err ( refusal_sexp ( "A new node's title is one line, not empty." )); }
  let mutation_gate = env . mutation_gate ();
  let mutation_guard = block_on (mutation_gate . lock ());
  let runtime = env . runtime_snapshot ();
  let config = & runtime . config;
  let choices : Vec<SkgrepoName> = config . privacy_ladder () . into_iter ()
    . filter ( |skgrepo| restriction . contains_skgrepo (skgrepo) )
    . collect ();
  if choices . is_empty () {
    return Err ( refusal_sexp (
      "A new node goes into a skgrepo you own, but you own none the skgrepo restriction shows." )); }
  let into : SkgrepoName = match value_from_request_sexp ("into", request) {
    Err (_) => {
      let suggested : SkgrepoName = default_clone_skgrepo (config, restriction)
        . filter ( |skgrepo| choices . contains (skgrepo) )
        . unwrap_or_else ( || choices [0] . clone () );
      return Err ( sexp_to_client_string ( &Sexp::List ( vec! [
        string_entry_sexp ( "refusal", &format! (
          "Choose the skgrepo of the new node '{}'.", title )),
        format_string_list_sexp ( "choose-skgrepo", &choices . iter ()
          . map ( |s| s . to_string () ) . collect::<Vec<String>> () ),
        string_entry_sexp ( "suggested-skgrepo", suggested . as_str () ) ]))) },
    Ok (into) => SkgrepoName::from (into . as_str ()), };
  if ! choices . contains (&into) {
    return Err ( refusal_sexp ( &format! (
      "'{}' is no skgrepo you own that the skgrepo restriction shows. Choose one of: {}.",
      into, choices . iter () . map ( |s| s . to_string () )
        . collect::<Vec<String>> () . join (", ") ))); }
  let gnid : ID = ID ( uuid::Uuid::new_v4 () . to_string () );
  let node : Graphnode = Graphnode {
    title, pid : gnid . clone (), home_skgrepo : into, .. empty_graphnode () };
  let working_graph = new_handle ( (*runtime . graph) . clone () );
  update_graph_minus_nodeMerges_with_hoist_approval (
    vec! [ NodeInstruction::Save ( SaveNode (node) ) ], &[],
    (**config) . clone (), &runtime . tantivy_index, &working_graph, &HashSet::new () )
    . map_err ( |e| refusal_sexp ( &format! (
      "The new node's write failed, so nothing was written: {}", e ))) ?;
  env . runtime . swap_in (
    runtime . config . clone (), working_graph . load_full (),
    runtime . tantivy_index . clone ());
  drop (mutation_guard);
  Ok (gnid) }

fn refusal_sexp (
  message : &str,
) -> String {
  sexp_to_client_string ( &Sexp::List ( vec! [ string_entry_sexp ("refusal", message) ])) }
