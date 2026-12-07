// A content view transformed into a buffer of the diff view
// ('docs/diff-view.org', "A view transformed into the diff view"),
// over the "sets" fixture: r lost its member del, which was deleted;
// elsewhere cy2 and mc were retitled and ln gained lo.

use crate::git_fixture::Fixture;
use crate::pruned_change_view::common::{
  edit_in_a_content_view, rerendered_view_content, with_fixture};

use skg::serve::handlers::transform_view_to_diff_view::handle_transform_view_to_diff_view_request;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::test_utils::{mk_test_tcp_stream_pair, multi_root_view, skg_env_from_parts};
use skg::types::env::SkgEnv;
use skg::types::misc::ID;
use skg::types::views_state::{DiffViewBufferKind, ViewforestId};
use skg::types::viewnode::Viewnode;

use ego_tree::Tree;
use std::error::Error;
use std::io::Read;
use std::net::TcpStream;

type TestResult = Result<(), Box<dyn Error>>;

const VIEW_OF_R : &str = "content-view-of-r";

/// Open a content view of r, registered as a client's would be.
fn open_view_of_r (
  f : &mut Fixture,
) -> Result<String, Box<dyn Error>> {
  let (text, pids, tree) : (String, Vec<ID>, Tree<Viewnode>) =
    multi_root_view ( &f . config, Some (&f . tantivy), &[ ID::from ("r") ] ) ?;
  f . views_state . open_views . register_view (
    &f . graph . load_full (), ViewforestId::ContentView (VIEW_OF_R . to_string ()),
    tree, &pids, &SkgrepoRestriction::unrestricted (&f . config) );
  Ok (text) }

/// Send "transform view to diff view" for VIEW_ID; return everything
/// the handler wrote.
fn transform (
  f       : &mut Fixture,
  view_id : &str,
) -> Result<String, Box<dyn Error>> {
  let env : SkgEnv = skg_env_from_parts (&f . config, &f . tantivy, &f . graph);
  let (mut stream, mut read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  handle_transform_view_to_diff_view_request (
    &mut stream,
    &format! ( "((request . \"transform view to diff view\") (view-id . \"{}\"))\n", view_id ),
    &env, &mut f . views_state, &SkgrepoRestriction::unrestricted (&f . config) );
  drop (stream);
  let mut response : String = String::new ();
  read_end . read_to_string (&mut response) ?;
  Ok (response) }

fn roots (
  buffer : &str,
) -> usize {
  buffer . lines () . filter ( |line| line . starts_with ("* ") ) . count () }

/// The view shows r's removed member del, as a ghost, beside keep, and
/// no other root: the changes elsewhere are not drawn into it, then or
/// after a save elsewhere rerenders it. Asked again, it is refused.
#[test]
fn a_transformed_view_shows_its_changes_and_keeps_its_roots () -> TestResult {
  with_fixture ( "sets", &["main"], |f| {
    let plain : String = open_view_of_r (f) ?;
    assert! ( ! plain . contains ("(gnid del)"), "{}", plain );
    let response : String = transform (f, VIEW_OF_R) ?;
    assert! ( response . contains ("(response-type transform-view-to-diff-view)")
              && response . contains ("(processed-summary"), "{}", response );
    let shown : String = rerendered_view_content (&response);
    assert_eq! ( roots (&shown), 1, "{}", shown );
    assert! ( shown . contains ("(gnid del)") && shown . contains ("(gnid keep)"), "{}", shown );
    assert! ( shown . contains ("(diff"), "{}", shown );
    assert! ( ! shown . contains ("cy2") && ! shown . contains ("(gnid mc)"), "{}", shown );
    assert_eq! ( f . views_state . open_views . diffView_buffer_kind_of_view (
                   &ViewforestId::ContentView (VIEW_OF_R . to_string ()) ),
                 Some (DiffViewBufferKind::TransformedView) );
    let rerendered : String = edit_in_a_content_view (
      f, "keep", &shown, |text : &str| text . replacen (" keep\n", " keep, retitled\n", 1) ) ?;
    assert! ( rerendered . contains ("keep, retitled"), "{}", rerendered );
    assert_eq! ( roots (&rerendered), 1, "{}", rerendered );
    assert! ( rerendered . contains ("(gnid del)"), "{}", rerendered );
    let again : String = transform (f, VIEW_OF_R) ?;
    assert! ( again . contains ("is already a buffer of the diff view"), "{}", again );
    Ok (( )) }) }

/// A view the connection does not hold, and a search view, are refused.
#[test]
fn transforming_a_view_not_held_or_a_search_view_is_refused () -> TestResult {
  with_fixture ( "sets", &["main"], |f| {
    assert! ( transform (f, "content-view-of-nothing") ?
              . contains ("is not open here"), "not held" );
    let search : String = transform (f, "search:r") ?;
    assert! ( search . contains ("A search view cannot be transformed"), "{}", search );
    Ok (( )) }) }
