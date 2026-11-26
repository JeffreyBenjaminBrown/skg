// cargo nextest run --test grouped_saves -E 'test(followed_text::)'
//
// Notes that follow their forkee's title or body
// ('docs/api-and-formats.org', "The .skg file format"): how their
// files load, compose and are written back, and the save's refusal of
// the reserved words, the unreachable-text placeholder's.
//
// The fixture 'tests/followed_text/fixtures' holds an original n, a
// fork f of it that follows its title and body, a fork g that follows
// its title and keeps its body, and an ordinary note k containing f.
// 'holds_and_follows' holds h, whose home lists its title under
// 'follows' and holds one too, and a following note f with no forkee.
// 'titleless' holds t, with no title and no 'follows'.

use skg::consts::UNREACHABLE_FOLLOWED_TITLE;
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos_collecting_violations;
use skg::dbs::filesystem::one_node::write_graphnode_telescope;
use skg::dbs::init::wipe_then_init_tantivy_db;
use skg::dbs::tantivy::search::{SearchOptions, search_index};
use skg::git_ops::git_snapshot::{owned_head_identity, read_owned_head_graph_snapshot_maybe_cached};
use skg::git_ops::git_snapshot_types::GraphSnapshot;
use skg::reset_then_run_subtest;
use skg::serve::handlers::text_search::{MatchGroups, group_matches_by_gnid};
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::telescope::invariants::TelescopeViolation;
use skg::telescope::types::CompositionWarning;
use skg::test_utils::{
  IndexFolderForThisProcess, copy_dir_all, run_with_shared_test_stores,
  save_from_a_new_connection, skgrepos_config_in_order};
use skg::types::config::SkgConfig;
use skg::types::errors::{BufferValidationError, SaveError, format_save_error_as_org};
use skg::types::misc::{ID, SkgrepoName, TantivyIndex};
use skg::types::nodes::complete::{FollowedFields, Graphnode, empty_graphnode};

use crate::git_fixture_helpers::{commit_all, configure_git_user};

use git2::Repository;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

type TestResult = Result<(), Box<dyn Error>>;

const FIXTURES : &str = "tests/followed_text/fixtures";

/// A copy of the fixture folder 'fixtures' in a new temporary
/// directory, read as the one owned skgrepo "main", whose reports go to
/// the temporary directory too.
fn copied_fixture (
  fixtures : &str,
) -> Result<(TempDir, SkgConfig), Box<dyn Error>> {
  let root : TempDir = TempDir::new () ?;
  let folder : PathBuf = root . path () . join ("main");
  copy_dir_all ( Path::new (fixtures), &folder ) ?;
  let mut config : SkgConfig =
    skgrepos_config_in_order (&[ ("main", &folder, true) ]);
  config . data_root = root . path () . to_path_buf ();
  Ok (( root, config )) }

/// The text of each '.skg' file in 'folder', by file name.
fn skg_files (
  folder : &Path,
) -> Result<BTreeMap<String, String>, Box<dyn Error>> {
  let mut files : BTreeMap<String, String> = BTreeMap::new ();
  for entry in fs::read_dir (folder) ? {
    let path : PathBuf = entry ? . path ();
    if path . extension () . is_some_and ( |e| e == "skg" ) {
      files . insert (
        path . file_name () . unwrap () . to_string_lossy () . to_string (),
        fs::read_to_string (&path) ? ); }}
  Ok (files) }

fn by_pid (
  nodes : Vec<Graphnode>,
) -> HashMap<String, Graphnode> {
  nodes . into_iter () . map ( |node| (node . pid . 0 . clone (), node) ) . collect () }

/// A following fork and its original load: the fork that follows both
/// fields holds the unreachable-text placeholder and no body, the one
/// that follows its title keeps its body, neither warns. Written back
/// from the graph, every file is what it was, byte for byte.
#[test]
fn following_forks_load_and_write_back_byte_identically () -> TestResult {
  let (root, config) = copied_fixture (FIXTURES) ?;
  let folder : PathBuf = root . path () . join ("main");
  let before : BTreeMap<String, String> = skg_files (&folder) ?;
  let (nodes, violations) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  assert! ( violations . is_empty (), "{:?}", violations );
  let nodes : HashMap<String, Graphnode> = by_pid (nodes);
  let f : &Graphnode = &nodes ["f"];
  assert_eq! ( f . title, UNREACHABLE_FOLLOWED_TITLE );
  assert_eq! ( f . body, None );
  assert_eq! ( f . followed_fields, FollowedFields { title : true, body : true } );
  assert! ( ! f . overPrivateText_telescope );
  let g : &Graphnode = &nodes ["g"];
  assert_eq! ( g . title, UNREACHABLE_FOLLOWED_TITLE );
  assert_eq! ( g . body . as_deref (), Some ("A body g keeps.") );
  assert_eq! ( g . followed_fields, FollowedFields { title : true, body : false } );
  assert! ( nodes ["n"] . followed_fields . is_none () );
  for name in before . keys () { fs::remove_file ( folder . join (name) ) ?; }
  for node in nodes . values () { write_graphnode_telescope (node, &config) ?; }
  assert_eq! ( skg_files (&folder) ?, before );
  Ok (( )) }

/// A home that lists its title under 'follows' and holds one too
/// loads with the held title and the warning 'FollowsAndHolds', at
/// startup and in the HEAD snapshot; a note that follows its title and
/// has no forkee loads too.
#[test]
fn a_home_that_holds_and_follows_keeps_its_title_and_warns () -> TestResult {
  let (root, config) = copied_fixture ("tests/followed_text/holds_and_follows") ?;
  let (nodes, violations) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  let nodes : HashMap<String, Graphnode> = by_pid (nodes);
  assert_eq! ( nodes ["h"] . title, "A held title" );
  assert! ( nodes ["h"] . followed_fields . is_none () );
  assert_eq! ( nodes ["f"] . title, UNREACHABLE_FOLLOWED_TITLE );
  assert_eq! ( violations, vec! [ ( ID::from ("h"), TelescopeViolation::Composition (
    CompositionWarning::FollowsAndHolds {
      skgrepo : SkgrepoName::from ("main"),
      fields  : FollowedFields { title : true, body : false } } )) ] );
  let gitrepo : Repository = Repository::init ( root . path () . join ("main") ) ?;
  configure_git_user (&gitrepo);
  commit_all (&gitrepo, "Initial commit");
  let snapshot : GraphSnapshot = read_owned_head_graph_snapshot_maybe_cached (
    &config, &owned_head_identity (&config) ? ) ?;
  assert_eq! ( snapshot . nodes [&ID::from ("h")] . title, "A held title" );
  assert_eq! ( snapshot . nodes [&ID::from ("f")] . title, UNREACHABLE_FOLLOWED_TITLE );
  assert_eq! ( snapshot . nodes [&ID::from ("f")] . followed_fields,
               FollowedFields { title : true, body : true } );
  Ok (( )) }

/// A note with no title and no 'follows' still fails to load.
#[test]
fn a_note_with_no_title_and_no_follows_still_fails_to_load () -> TestResult {
  let (_root, config) = copied_fixture ("tests/followed_text/titleless") ?;
  let error : String =
    read_all_skg_files_from_skgrepos_collecting_violations (&config)
    . err () . expect ("a titleless note is a load error") . to_string ();
  assert! ( error . contains ("has no title in any section"), "{}", error );
  Ok (( )) }

/// The writer refuses, naming the pid and writing nothing, a followed
/// title holding anything but the unreachable-text placeholder, a
/// followed body holding a body, and a kept title equal to the
/// placeholder.
#[test]
fn the_writer_refuses_followed_text_and_a_kept_placeholder () -> TestResult {
  let root : TempDir = TempDir::new () ?;
  let folder : PathBuf = root . path () . join ("main");
  fs::create_dir_all (&folder) ?;
  let mut config : SkgConfig =
    skgrepos_config_in_order (&[ ("main", &folder, true) ]);
  config . data_root = root . path () . to_path_buf ();
  let node = |pid : &str, title : &str, body : Option<&str>, followed : FollowedFields|
    -> Graphnode {
    let mut node : Graphnode = empty_graphnode ();
    node . pid = ID::from (pid);
    node . title = title . to_string ();
    node . body = body . map (String::from);
    node . followed_fields = followed;
    node };
  for (refused, why) in [
    ( node ("a", "an original's title", None, FollowedFields { title : true, body : false }),
      "follows its title" ),
    ( node ("b", UNREACHABLE_FOLLOWED_TITLE, Some ("an original's body"),
            FollowedFields { title : true, body : true }),
      "follows its body" ),
    ( node ("c", UNREACHABLE_FOLLOWED_TITLE, None, FollowedFields::default ()),
      "kept title is the unreachable-text placeholder" ), ] {
    let error : String = write_graphnode_telescope (&refused, &config)
      . err () . expect ("refused") . to_string ();
    assert! ( error . contains ("Internal error")
              && error . contains ( &format! ("'{}'", refused . pid) )
              && error . contains (why), "{}", error ); }
  assert! ( skg_files (&folder) ? . is_empty () );
  write_graphnode_telescope (
    &node ("d", UNREACHABLE_FOLLOWED_TITLE, None, FollowedFields { title : true, body : true }),
    &config ) ?;
  assert_eq! ( fs::read_to_string ( folder . join ("d.skg") ) ?,
               "follows:\n- title\n- body\npid: d\n" );
  Ok (( )) }

/// The search index holds a following fork's kept text only: a search
/// for its original's words, or for the unreachable-text placeholder's,
/// does not find it; one for the body it keeps does.
#[test]
fn search_finds_a_following_fork_by_its_kept_text_only () -> TestResult {
  let (_root, config) = copied_fixture (FIXTURES) ?;
  let (nodes, _) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-followed-text-search");
  let (index, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (&nodes, &index_folder . path) ?;
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&config);
  let hits = |terms : &str| -> Result<BTreeSet<String>, Box<dyn Error>> {
    let options : SearchOptions = SearchOptions { body : true, .. SearchOptions::default () };
    let (matches, searcher) = search_index (&index, terms, &options) ?;
    let groups : MatchGroups = group_matches_by_gnid (
      matches, searcher, &index, terms, &options, &unrestricted );
    Ok ( groups . keys () . map ( |gnid| gnid . 0 . clone () ) . collect () ) };
  assert_eq! ( hits ("original") ?, BTreeSet::from ([ "n" . to_string () ]) );
  assert_eq! ( hits ("keeps") ?, BTreeSet::from ([ "g" . to_string () ]) );
  assert! ( hits ("cannot be read here") ? . is_empty () );
  drop (index);
  Ok (( )) }

/// A save that would write a note that does not follow its title with
/// the reserved words, as a new note's title or as an existing note's
/// new title, is refused, naming the headline, and writes nothing.
#[test]
fn a_save_refuses_the_reserved_words_as_a_title () -> TestResult {
  run_with_shared_test_stores (
    "skg-test-followed-text-reserved-words",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_reserved_words_are_refused (
          &s . config, &s . tantivy,
          "* (skg node (gnid k) (skgRepos (nodeRepo main))) An ordinary note\n** (skg node (gnid f) (skgRepos (nodeRepo main))) The title this note follows cannot be read here\n** The title this note follows cannot be read here\n" ) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_reserved_words_are_refused (
          &s . config, &s . tantivy,
          "* (skg node (gnid k) (skgRepos (nodeRepo main))) The title this note follows cannot be read here\n** (skg node (gnid f) (skgRepos (nodeRepo main))) The title this note follows cannot be read here\n" ) . await);
      Ok (( )) } )) }

async fn the_reserved_words_are_refused (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
  buffer  : &str,
) -> TestResult {
  let folder : PathBuf = config . skgrepos [&SkgrepoName::from ("main")] . path . clone ();
  let before : BTreeMap<String, String> = skg_files (&folder) ?;
  let error : Box<dyn Error> =
    save_from_a_new_connection (buffer, config, tantivy) . await
    . err () . expect ("the save is refused");
  let Some (SaveError::BufferValidationErrors { errors, .. }) =
    error . downcast_ref::<SaveError> ()
    else { panic! ("not a validation error: {}", error) };
  assert! ( matches! ( errors . as_slice (),
                       [ BufferValidationError::ReservedTitle (_, headline) ]
                       if headline . title == UNREACHABLE_FOLLOWED_TITLE ),
            "{:?}", errors );
  let message : String = format_save_error_as_org (
    error . downcast_ref::<SaveError> () . unwrap () );
  assert! ( message . contains ("A title whose words are reserved")
            && message . contains ( &format! ("*** {}\n", UNREACHABLE_FOLLOWED_TITLE) ),
            "{}", message );
  assert_eq! ( skg_files (&folder) ?, before );
  Ok (( )) }
