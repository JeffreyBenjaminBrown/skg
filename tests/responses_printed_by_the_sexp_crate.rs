// cargo nextest run --test grouped_saves -E 'test(responses_printed_by_the_sexp_crate::)'
//
// The responses the 'sexp' crate's 'to_string' prints, rather than
// 'sexp_to_client_string' (see the comment above it in
// 'server/serve/util.rs', and 'TODO/problems.org', "The search-results
// response is printed by the 'sexp' crate"), byte for byte, so that a
// change of printer shows:
// - search results ('mk_search_results_sexp'), for a hit whose title
//   holds a quote, a backslash and a letter beyond ASCII, in content
//   that ends in a newline;
// - the strandeds confirmation ('strandeds_confirmation_response'),
//   which a member ID beyond ASCII strands (its atoms are IDs and
//   skgrepo names, which no quote, backslash or newline can enter
//   through a buffer's metadata);
// - the delete-from confirmation ('delete_from_confirmation_response'),
//   whose only atoms are a count and a prompt.
// The fixture: owned skgrepos "public" then "private". q (public)
// contains nöde (private), recorded in q's private section; r
// (public) contains c (public), and so does w (private); z (public)
// is titled with the quote, the backslash and the letter.

use crate::save_handler_helpers::{
  Fixture, fixture_from, new_connection, save_with_other_views_entries};
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::tantivy::write::update_index_with_nodes;
use skg::serve::ViewsState;
use skg::serve::handlers::text_search::handle_text_search_request;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::test_utils::{mk_test_tcp_stream_pair, read_all_lp_messages};
use skg::types::nodes::tantivy::GraphnodeInTantivy;

use std::error::Error;
use std::io::BufReader;
use std::net::TcpStream;

fn fixture (
) -> Result<Fixture, Box<dyn Error>> {
  fixture_from ( "tests/responses_printed_by_the_sexp_crate/fixtures",
                 "sexp-crate-responses", &["public", "private"] ) }

#[test]
fn search_results_print_a_quote_a_backslash_a_newline_and_a_letter_beyond_ascii (
) -> Result<(), Box<dyn Error>> {
  let f : Fixture = fixture () ?;
  { // The fixture's search index starts empty.
    let nodes : Vec<GraphnodeInTantivy> =
      read_all_skg_files_from_skgrepos (&f . config) ?
      . iter () . map (GraphnodeInTantivy::from) . collect ();
    update_index_with_nodes ( &nodes, & f . env . runtime_snapshot () . tantivy_index ) ?; }
  let mut connection : ViewsState = new_connection ();
  let (mut server, client) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  handle_text_search_request (
    &mut server,
    "((request . \"text search\") (terms . \"Zoë\") (regex . \"false\") (body . \"false\") (operators . \"false\"))",
    &f . env, &mut connection, &SkgrepoRestriction::unrestricted (&f . config) );
  drop (server);
  assert_eq! (
    read_all_lp_messages (&mut BufReader::new (client)),
    vec! [ r#"((response-type search-results) (content "* (skg (vnid 0a) node (gnid z) (skgRepos (nodeRepo public)) writeProtected (view repoBoundary)) Zoë says \"hi\" \\ back
") (warnings ()) (notices ()))"# . to_string () ] );
  Ok (()) }

#[test]
fn the_strandeds_confirmation_prints_an_id_beyond_ascii (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut connection : ViewsState = new_connection ();
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  let messages : Vec<String> = save_with_other_views_entries (
    &mut f, &mut connection, "unheld",
    "* (skg node (gnid nöde) (skgRepos (nodeRepo public))) nöde\n", Some (""), "",
    &unrestricted );
  assert_eq! (
    messages . last () . expect ("a terminal message"),
    "((response-type strandeds-confirmation) (strandeds (((relation contains) (recorder q) (member nöde) (relRepo private) (default public)))) (prompt \"This move would leave 1 relationship in its old, more private skgrepo. Nothing was saved. Reset them to their new defaults?\"))" );
  Ok (()) }

#[test]
fn the_delete_from_confirmation_prints_its_count_and_prompt (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut connection : ViewsState = new_connection ();
  let public : SkgrepoRestriction =
    SkgrepoRestriction::named (&f . config, "public" . into ()) ?;
  let messages : Vec<String> = save_with_other_views_entries (
    &mut f, &mut connection, "unheld",
    "* (skg node (gnid r) (skgRepos (nodeRepo public))) r\n** (skg node (gnid c) (skgRepos (nodeRepo public)) (editRequest delete)) c\n",
    Some (""), "", &public );
  assert_eq! (
    messages . last () . expect ("a terminal message"),
    "((response-type delete-from-confirmation) (count 1) (prompt \"1 record in skgrepos the skgrepo restriction keeps out names a graphnode this save deletes. Nothing was saved.\"))" );
  Ok (()) }
