// cargo nextest run --test grouped_views -E 'test(title_completion::)'
//
// Title completion ('docs/COMMANDS.org', "C-c f t"), through its
// requests' handlers: "complete title" completes typed text over the
// titles the index holds, and "create titled node" makes a node that
// has only a title.
//
// Fixture: the user owns 'mine' and 'mine-private'; 'theirs' is
// foreign. Titles: "ax", "axb", "nj ax", "nmax" and "axc" (flagged
// to match no search) in 'mine'; "ax one two three four five" (six
// words) in 'mine-private'; "axd theirs" in 'theirs'.

use std::error::Error;
use std::io::BufReader;
use std::net::TcpStream;

use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::init::wipe_then_init_tantivy_db;
use skg::dbs::in_rust_graph::InRustGraphHandle;
use skg::dbs::tantivy::background_writer::wait_for_tantivy_writes_idle;
use skg::serve::handlers::title_completion::{
  handle_complete_title_request, handle_create_titled_node_request};
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::reset_then_run_subtest;
use skg::test_utils::{
  mk_test_tcp_stream_pair, graph_handle_from_config, read_lp_message,
  run_with_shared_test_stores, skg_env_from_parts};
use skg::types::env::SkgEnv;
use skg::types::config::SkgConfig;
use skg::types::misc::{SkgrepoName, TantivyIndex};

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  let fixtures : &str = "tests/title_completion/fixtures";
  run_with_shared_test_stores (
    "skg-test-title-completion",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (fixtures),
        completion_extends_lists_and_names_the_exact_title (&s . config, &s . tantivy));
      reset_then_run_subtest! (s . reset (fixtures),
        a_titled_node_asks_for_its_skgrepo_then_is_made_and_completed (
          &s . config, &s . tantivy));
      Ok (( )) } )) }

struct Session {
  env         : SkgEnv,
  restriction : SkgrepoRestriction,
}

/// The fixture's notes, indexed afresh beside the shared index.
fn session (
  config   : &SkgConfig,
  _tantivy : &TantivyIndex,
) -> Result<Session, Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let (tantivy, _) : (TantivyIndex, usize) = wipe_then_init_tantivy_db (
    &read_all_skg_files_from_skgrepos (config) ?,
    &config . tantivy_folder . join ("title-completion") ) ?;
  Ok ( Session { env : skg_env_from_parts (config, &tantivy, &graph),
                 restriction : SkgrepoRestriction::default_from_config (config) ? } ) }

/// Send a request of 'kind' with these fields; return the one answer.
fn ask (
  session : &mut Session,
  kind    : &str,
  fields  : &[(&str, &str)],
) -> String {
  let request : String = format! (
    "((request . \"{}\"){})", kind,
    fields . iter ()
      . map ( |(key, value)| format! ( " ({} . \"{}\")", key, value ) )
      . collect::<String> () );
  let (mut server, client) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  std::thread::scope ( |scope| {
    scope . spawn ( || if kind == "complete title" {
      handle_complete_title_request (
        &mut server, &request, &session . env, &session . restriction )
    } else {
      handle_create_titled_node_request (
        &mut server, &request, &mut session . env, &session . restriction ) }); } );
  drop (server);
  let mut reader : BufReader<TcpStream> = BufReader::new (client);
  let answer : String = read_lp_message (&mut reader) . expect ("one answer");
  assert! ( read_lp_message (&mut reader) . is_err (), "one answer only" );
  answer }

/// From "a": "ax", the extension every offered title agrees on; "ax"
/// names its node; listed are "axb" and "axd theirs", which it begins, then "nj ax", never
/// "nmax" (where "ax" starts inside a word), "axc" (which matches no
/// search) or the six-word title. Without extending, "a" names
/// nothing and lists "ax" too.
fn completion_extends_lists_and_names_the_exact_title (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let mut s : Session = session (config, tantivy) ?;
  let extended : String = ask ( &mut s, "complete title", &[ ("text", "a"), ("extend", "true") ]);
  assert_eq! ( extended,
    "((response-type complete-title) (completed ax) (exact-ids (ax)) (exact-title ax) \
     (listed (axb \"axd theirs\" \"nj ax\")) (offered-count \"3\") \
     (listed-nodes ((axb axb mine) (\"axd theirs\" t theirs) (\"nj ax\" njax mine))))" );
  let as_typed : String = ask ( &mut s, "complete title", &[ ("text", "a") ]);
  assert! ( as_typed . contains ("(completed a) (exact-ids ())")
            && as_typed . contains ("(listed (ax axb \"axd theirs\" \"nj ax\"))"), "{}", as_typed );
  let whole : String = ask ( &mut s, "complete title",
                             &[ ("text", "AX one two three four five") ]);
  assert! ( whole . contains ("(exact-ids (long))"), "{}", whole );
  Ok (( )) }

/// Without a skgrepo, "create titled node" makes nothing and lists the
/// owned skgrepos to choose among; one not owned is refused; with
/// 'mine' it makes the node, which completion then finds.
fn a_titled_node_asks_for_its_skgrepo_then_is_made_and_completed (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let mut s : Session = session (config, tantivy) ?;
  let asked : String = ask ( &mut s, "create titled node", &[ ("title", "a brand new note") ]);
  assert! ( asked . contains ("(refusal \"Choose the skgrepo of the new node 'a brand new note'.\")")
            && asked . contains ("(choose-skgrepo (mine mine-private))")
            && asked . contains ("(suggested-skgrepo mine"), "{}", asked );
  let foreign : String = ask ( &mut s, "create titled node",
                               &[ ("title", "a brand new note"), ("into", "theirs") ]);
  assert! ( foreign . contains ("(refusal ") && ! foreign . contains ("node-id"), "{}", foreign );
  let made : String = ask ( &mut s, "create titled node",
                            &[ ("title", "a brand new note"), ("into", "mine") ]);
  let gnid : String = made
    . strip_prefix ("((response-type create-titled-node) (node-id ")
    . and_then ( |rest| rest . strip_suffix ("))") )
    . unwrap_or_else ( || panic! ("{}", made) ) . to_string ();
  let on_disk = read_all_skg_files_from_skgrepos (config) ? . into_iter ()
    . find ( |node| node . pid . 0 == gnid ) . expect ("the new node is on disk");
  assert_eq! ( on_disk . title, "a brand new note" );
  assert_eq! ( on_disk . home_skgrepo, SkgrepoName::from ("mine") );
  wait_for_tantivy_writes_idle ();
  let found : String = ask ( &mut s, "complete title", &[ ("text", "a brand") ]);
  assert! ( found . contains ("(listed (\"a brand new note\"))"), "{}", found );
  Ok (( )) }
