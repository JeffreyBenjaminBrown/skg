// cargo nextest run --test grouped_follows -E 'test(follow_attribution::)'
//
// A follower's attribution ('docs/follows.org', "Attribution"): the follow
// operation records, in the clone's home section, the note it followed
// and that note's home skgrepo; the clone's herald then names both
// skgrepos wherever it is drawn; a follower of a follower records the note it
// actually followed; and 'stripAttribution' removes the record through
// the save. The git facts (remote hash, commit) are in
// 'tests/unit/attribution.rs'.

use std::error::Error;
use std::net::TcpStream;

use indoc::indoc;

use std::collections::HashMap;

use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::in_rust_graph::InRustGraphHandle;
use skg::reset_then_run_subtest;
use skg::test_utils::{save_ignoring_streamed_messages, mk_test_tcp_stream_pair, empty_views_state, graph_handle_from_config, run_with_shared_test_stores, single_root_view_text};
use skg::test_utils::update_from_and_rerender_buffer_with_follow_skgrepos_test;
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, SkgrepoName, TantivyIndex};
use skg::types::nodes::attribution::Attribution;
use skg::types::nodes::complete::Graphnode;

/// The foreign N, made editable under the owned P, retitled: saving
/// follows it into P's skgrepo, 'owned'.
const FOLLOW_BUFFER : &str = indoc! {"
  * (skg node (gnid P) (skgRepos (nodeRepo owned))) P-container
  ** (skg node (gnid N) (skgRepos (nodeRepo foreign))) N-edited
  *** (skg node (gnid N1) (skgRepos (nodeRepo foreign)) writeProtected) N1
  *** (skg node (gnid N2) (skgRepos (nodeRepo foreign)) writeProtected) N2
  "};

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  let fixtures : &str = "tests/follow/fixtures-two-owned";
  run_with_shared_test_stores (
    "skg-test-follow-attribution",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (fixtures),
        a_follow_records_and_shows_its_attribution ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        a_follow_of_a_follow_records_the_note_it_followed ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        a_plain_child_of_an_attributed_follow_says_its_home ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        stripping_an_attribution_removes_it_and_its_herald ( &s . config, &mut s . tantivy ) . await);
      Ok (( )) } )) }


/// The owned note that follows 'original', as on disk.
fn follow_of (
  config   : &SkgConfig,
  original : &str,
) -> Result<Graphnode, Box<dyn Error>> {
  read_all_skg_files_from_skgrepos (config) ?
    . into_iter ()
    . find ( |node| node . follows . or_default () . iter ()
             . any ( |m| m . member == ID::from (original) ) )
    . ok_or_else ( || format! ( "no note follows {}", original ) . into () ) }

/// Save FOLLOW_BUFFER, approving the follower, and return the clone.
async fn follow_n (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
  graph   : &InRustGraphHandle,
) -> Result<Graphnode, Box<dyn Error>> {
  let (mut stream, _read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  let response = update_from_and_rerender_buffer_with_follow_skgrepos_test (
    &mut stream, FOLLOW_BUFFER, config, tantivy, graph,
    &Err ( String::new () ), &mut empty_views_state (),
    /* approved_follows = */ true, &HashMap::new () ) . await ?;
  assert! ( response . errors . is_empty (), "the follower must save: {:?}", response . errors );
  follow_of (config, "N") }

/// The line of 'view' whose metadata names 'gnid'.
fn line_naming<'a> (
  view : &'a str,
  gnid : &ID,
) -> &'a str {
  let needle : String = format! ( "(gnid {})", gnid . 0 );
  view . lines () . find ( |line| line . contains (&needle) )
    . unwrap_or_else ( || panic! ( "no line names {}:\n{}", gnid . 0, view )) }

/// Following the foreign N into 'owned' records N and its skgrepo in the
/// clone's home section; the fixture's skgrepos are no gitrepos, so
/// no remote or commit. Drawn under P, of its own skgrepo, the clone
/// still stands at a skgrepo boundary, naming 'foreign'.
async fn a_follow_records_and_shows_its_attribution (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let clone : Graphnode = follow_n (config, tantivy, &graph) . await ?;
  assert_eq! ( clone . home_skgrepo, SkgrepoName::from ("owned") );
  assert_eq! ( clone . attribution, Some ( Attribution {
    original : ID::from ("N"), skgrepo : SkgrepoName::from ("foreign"),
    remote_hash : None, commit : None, uncommitted : false } ));
  let p_view : String = single_root_view_text (config, Some (tantivy), &ID::from ("P")) ?;
  let clone_line : &str = line_naming (&p_view, &clone . pid);
  assert! ( clone_line . contains ("(attribution foreign) repoBoundary)"),
    "the clone, under a note of its own skgrepo, names the skgrepo it was followed from:\n{}",
    p_view );
  Ok (( )) }

/// Following the clone C (in 'owned') into 'owned2' records C, and C's
/// skgrepo, not N's: the note actually followed.
async fn a_follow_of_a_follow_records_the_note_it_followed (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let clone : Graphnode = follow_n (config, tantivy, &graph) . await ?;
  let explicit_follow : String = format! (
    "* (skg node (gnid {}) (skgRepos (nodeRepo owned)) (viewRequests follow)) {}\n",
    clone . pid . 0, clone . title );
  let (mut stream, _read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  let response = update_from_and_rerender_buffer_with_follow_skgrepos_test (
    &mut stream, &explicit_follow, config, tantivy, &graph,
    &Err ( String::new () ), &mut empty_views_state (), true,
    &HashMap::from ([ ( clone . pid . clone (), SkgrepoName::from ("owned2") ) ]) ) . await ?;
  assert! ( response . errors . is_empty (), "the second follower must save: {:?}", response . errors );
  let second : Graphnode = follow_of (config, &clone . pid . 0) ?;
  assert_eq! ( second . home_skgrepo, SkgrepoName::from ("owned2") );
  let attribution : Attribution = second . attribution . expect ("the second follower is attributed");
  assert_eq! ( ( attribution . original, attribution . skgrepo ),
               ( clone . pid . clone (), SkgrepoName::from ("owned") ) );
  assert_eq! ( follow_of (config, "N") ? . attribution . map ( |a| a . skgrepo ),
               Some ( SkgrepoName::from ("foreign") ),
               "the first follower keeps its own attribution" );
  Ok (( )) }

/// A child typed under the clone, in the clone's skgrepo 'owned' but
/// with no attribution, speaks in another voice than its parent's
/// "⌂:<owned/foreign>": it shows its own "⌂:owned".
async fn a_plain_child_of_an_attributed_follow_says_its_home (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let clone : Graphnode = follow_n (config, tantivy, &graph) . await ?;
  let p_view : String = single_root_view_text (config, Some (tantivy), &ID::from ("P")) ?;
  let clone_line : &str = line_naming (&p_view, &clone . pid);
  let buffer : String = p_view . replacen (
    clone_line, &format! ( "{}\n*** plain child", clone_line ), 1 );
  let response = save_ignoring_streamed_messages (
    &buffer, config, tantivy, &graph,
    &Err ( String::new () ), &mut empty_views_state () ) . await ?;
  assert! ( response . errors . is_empty (), "the child must save: {:?}", response . errors );
  let child_line : &str = response . saved_view . lines ()
    . find ( |line| line . ends_with (" plain child") )
    . unwrap_or_else ( || panic! ( "no child:\n{}", response . saved_view ));
  assert! ( child_line . contains ("(nodeRepo owned)") && child_line . contains ("repoBoundary"),
    "the plain child of the attributed clone stands at a boundary:\n{}", response . saved_view );
  assert! ( ! child_line . contains ("attribution"), "{}", child_line );
  Ok (( )) }

/// A view of the clone, its headline carrying 'stripAttribution', saved:
/// the clone keeps everything but its attribution, and the redrawn view
/// shows none.
async fn stripping_an_attribution_removes_it_and_its_herald (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let clone : Graphnode = follow_n (config, tantivy, &graph) . await ?;
  let p_view : String = single_root_view_text (config, Some (tantivy), &ID::from ("P")) ?;
  let clone_line : &str = line_naming (&p_view, &clone . pid);
  let stripped_line : String = clone_line . replacen (
    "(skgRepos (nodeRepo owned))",
    "(skgRepos (nodeRepo owned)) (editRequest stripAttribution)", 1 );
  assert_ne! ( stripped_line, clone_line, "the request is written:\n{}", clone_line );
  let buffer : String = p_view . replacen (clone_line, &stripped_line, 1);
  let response = save_ignoring_streamed_messages (
    &buffer, config, tantivy, &graph,
    &Err ( String::new () ), &mut empty_views_state () ) . await ?;
  assert! ( response . errors . is_empty (), "the strip must save: {:?}", response . errors );
  let after : Graphnode = follow_of (config, "N") ?;
  assert_eq! ( after . attribution, None );
  assert_eq! ( ( &after . title, &after . contains, &after . follows ),
               ( &clone . title, &clone . contains, &clone . follows ),
               "only the attribution goes" );
  let p_view : String = single_root_view_text (config, Some (tantivy), &ID::from ("P")) ?;
  let clone_line : &str = line_naming (&p_view, &clone . pid);
  assert! ( ! clone_line . contains ("attribution") && ! clone_line . contains ("repoBoundary"),
    "the stripped clone, under a note of its own skgrepo, shows no herald:\n{}", p_view );
  Ok (( )) }
