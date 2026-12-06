// cargo nextest run --test grouped_saves -E 'test(echoed_text::)'
//
// Notes that echo their followee's title or body
// ('docs/api-and-formats.org', "The .skg file format"): how their
// files load, compose and are written back, and the save's refusal of
// the reserved words, the unreachable-text placeholder's; what such a
// note reads as ('text_of_note_under'), and how a save keeps a field
// followed or makes it kept (the echoed-text step,
// 'server/echoed_text.rs'; 'docs/follows.org', "A follower that has not
// changed its text"). Views draw an echoing note with the text it
// reads as; the save tests send that, and also the unreachable-text
// placeholder with no body, as a baseline drawn where the text was
// unreachable shows it ('with_the_placeholder_drawn'). How views draw
// it: the text it reads as, the view fact '(followed ...)', the text
// release through a follow chain, search, "titles by ids", and the redraw
// after a pull. The exports: org export reads echoed text under its
// skgrepo restriction, and its release check counts follow chains; an
// Obsidian vault holds none of the text a note echoes. (The diff
// view's tests of an echoing follower are with the refresh's, in
// 'tests/refresh/diff_view.rs'.)
//
// The fixture 'tests/echoed_text/fixtures' holds an original n, a
// follow f of it that echoes its title and body, a follower g that follows
// its title and keeps its body, and an ordinary note k containing f.
// 'holds_and_echoes' holds h, whose home lists its title under
// 'echoes' and holds one too, and an echoing note f with no followee.
// 'titleless' holds t, with no title and no 'echoes'.
// 'saves/fixtures' has the owned skgrepos main and, more private,
// private, and the foreign one theirs. In main: an original n; f,
// which echoes n's title and body and has the extra ID f2; k,
// containing f; m, following f; o, an original that theirs' r follows;
// q, which follows p, in private; kq, containing q.

use skg::consts::UNREACHABLE_ECHOED_TITLE;
use skg::dbs::in_rust_graph::InRustGraph;
use skg::echoed_text::{
  FieldAsItReads, NoteAsItReads, settle_echoed_fields, text_of_note_under};
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::from_text::buffer_to_viewnodes::add_missing_info::IdResolution;
use skg::from_text::buffer_to_viewnodes::uninterpreted::org_to_viewforest;
use skg::from_text::local_fieldintent_collection::extract_nonmergeSavePlan_locally_in_graph;
use skg::from_text::mirrored_content_edits::MirroredContentGestures;
use skg::from_text::local_fieldintent_collection::lower::NodeIntent;
use skg::from_text::save_staleness::{WhatTheBaselineShows, what_the_baseline_shows};
use skg::from_text::supplement_from_disk::build_diskSupplemented_nodeInstructions;
use skg::serve::ViewsState;
use skg::types::save::{NodeInstruction, SaveNode};
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos_collecting_violations;
use skg::dbs::filesystem::one_node::write_graphnode_telescope;
use skg::dbs::init::wipe_then_init_tantivy_db;
use skg::dbs::tantivy::search::{SearchOptions, search_index};
use skg::git_ops::git_snapshot::{owned_head_identity, read_owned_head_graph_snapshot_maybe_cached};
use skg::git_ops::git_snapshot_types::GraphSnapshot;
use skg::reset_then_run_subtest;
use skg::repo_watch::reload::RepoChangeNotice;
use skg::repo_watch::watcher::{RepoWatcherHandle, start_repo_watcher};
use skg::serve::handlers::repo_files_reloaded::deliver_repo_change_notices;
use skg::serve::handlers::single_root_view::handle_single_root_view_request;
use skg::serve::handlers::text_search::{
  MatchGroups, group_matches_by_gnid, handle_text_search_request};
use skg::serve::handlers::titles_by_gnids::handle_titles_by_gnids_request_with_skgrepo_set;
use skg::serve::handlers::export_to_org::handle_export_to_org_request;
use skg::obsidian::export::export_skgrepo_to_vault;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::telescope::invariants::TelescopeViolation;
use skg::telescope::types::CompositionWarning;
use skg::test_utils::{
  IndexFolderForThisProcess, copy_dir_all, extract_string_field_from_sexp,
  graph_handle_from_config, mk_test_tcp_stream_pair, read_all_lp_messages,
  run_with_shared_test_stores, save_from_a_new_connection, skg_env_from_parts,
  skgrepos_config_in_order};
use skg::types::env::SkgEnv;
use skg::types::config::SkgConfig;
use skg::types::errors::{BufferValidationError, SaveError, format_save_error_as_org};
use skg::types::misc::{ID, MSV, RelPartner, SkgrepoName, TantivyIndex};
use skg::types::nodes::complete::{EchoedFields, Graphnode, empty_graphnode};

use crate::git_fixture_helpers::{commit_all, configure_git_user};
use crate::save_handler_helpers::{
  Fixture, errors_of, fixture_from, new_connection, open_view, rerender_all_views,
  save, save_with_other_views_entries, saved};

use git2::Repository;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::error::Error;
use std::fs;
use std::io::BufReader;
use std::net::TcpStream;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::thread::sleep;
use std::time::{Duration, Instant};
use tempfile::TempDir;
use tokio::sync::broadcast::Receiver;

type TestResult = Result<(), Box<dyn Error>>;

const FIXTURES : &str = "tests/echoed_text/fixtures";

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

/// An echoing follower and its original load: the follower that echoes both
/// fields holds the unreachable-text placeholder and no body, the one
/// that echoes its title keeps its body, neither warns. Written back
/// from the graph, every file is what it was, byte for byte.
#[test]
fn echoing_follows_load_and_write_back_byte_identically () -> TestResult {
  let (root, config) = copied_fixture (FIXTURES) ?;
  let folder : PathBuf = root . path () . join ("main");
  let before : BTreeMap<String, String> = skg_files (&folder) ?;
  let (nodes, violations) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  assert! ( violations . is_empty (), "{:?}", violations );
  let nodes : HashMap<String, Graphnode> = by_pid (nodes);
  let f : &Graphnode = &nodes ["f"];
  assert_eq! ( f . title, UNREACHABLE_ECHOED_TITLE );
  assert_eq! ( f . body, None );
  assert_eq! ( f . echoed_fields, EchoedFields { title : true, body : true } );
  assert! ( ! f . overPrivateText_telescope );
  let g : &Graphnode = &nodes ["g"];
  assert_eq! ( g . title, UNREACHABLE_ECHOED_TITLE );
  assert_eq! ( g . body . as_deref (), Some ("A body g keeps.") );
  assert_eq! ( g . echoed_fields, EchoedFields { title : true, body : false } );
  assert! ( nodes ["n"] . echoed_fields . is_none () );
  for name in before . keys () { fs::remove_file ( folder . join (name) ) ?; }
  for node in nodes . values () { write_graphnode_telescope (node, &config) ?; }
  assert_eq! ( skg_files (&folder) ?, before );
  Ok (( )) }

/// A home that lists its title under 'echoes' and holds one too
/// loads with the held title and the warning 'EchoesAndHolds', at
/// startup and in the HEAD snapshot; a note that echoes its title and
/// has no followee loads too.
#[test]
fn a_home_that_holds_and_echoes_keeps_its_title_and_warns () -> TestResult {
  let (root, config) = copied_fixture ("tests/echoed_text/holds_and_echoes") ?;
  let (nodes, violations) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  let nodes : HashMap<String, Graphnode> = by_pid (nodes);
  assert_eq! ( nodes ["h"] . title, "A held title" );
  assert! ( nodes ["h"] . echoed_fields . is_none () );
  assert_eq! ( nodes ["f"] . title, UNREACHABLE_ECHOED_TITLE );
  assert_eq! ( violations, vec! [ ( ID::from ("h"), TelescopeViolation::Composition (
    CompositionWarning::EchoesAndHolds {
      skgrepo : SkgrepoName::from ("main"),
      fields  : EchoedFields { title : true, body : false } } )) ] );
  let gitrepo : Repository = Repository::init ( root . path () . join ("main") ) ?;
  configure_git_user (&gitrepo);
  commit_all (&gitrepo, "Initial commit");
  let snapshot : GraphSnapshot = read_owned_head_graph_snapshot_maybe_cached (
    &config, &owned_head_identity (&config) ? ) ?;
  assert_eq! ( snapshot . nodes [&ID::from ("h")] . title, "A held title" );
  assert_eq! ( snapshot . nodes [&ID::from ("f")] . title, UNREACHABLE_ECHOED_TITLE );
  assert_eq! ( snapshot . nodes [&ID::from ("f")] . echoed_fields,
               EchoedFields { title : true, body : true } );
  Ok (( )) }

/// A note with no title and no 'echoes' cannot be composed, so it is
/// left out of the graph with a warning naming its skgrepo; the rest of
/// the graph loads. (It once failed the whole load.)
#[test]
fn a_note_with_no_title_and_no_echoes_is_left_out_with_a_warning () -> TestResult {
  let (_root, config) = copied_fixture ("tests/echoed_text/titleless") ?;
  let (nodes, violations) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  assert! ( nodes . iter () . all ( |node| node . pid != ID::from ("t") ) );
  let left_out : Vec<&(ID, TelescopeViolation)> = violations . iter ()
    . filter ( |(pid, v)| *pid == ID::from ("t")
               && matches! (v, TelescopeViolation::LeftOut { .. }) )
    . collect ();
  assert_eq! ( left_out . len (), 1, "{:?}", violations );
  let report : String = left_out [0] . 1 . to_string ();
  assert! ( report . contains ("has no title in any section")
            && report . contains ("left this note out"), "{}", report );
  Ok (( )) }

/// The writer refuses, naming the pid and writing nothing, a followed
/// title holding anything but the unreachable-text placeholder, a
/// echoed body holding a body, and a kept title equal to the
/// placeholder.
#[test]
fn the_writer_refuses_echoed_text_and_a_kept_placeholder () -> TestResult {
  let root : TempDir = TempDir::new () ?;
  let folder : PathBuf = root . path () . join ("main");
  fs::create_dir_all (&folder) ?;
  let mut config : SkgConfig =
    skgrepos_config_in_order (&[ ("main", &folder, true) ]);
  config . data_root = root . path () . to_path_buf ();
  let node = |pid : &str, title : &str, body : Option<&str>, followed : EchoedFields|
    -> Graphnode {
    let mut node : Graphnode = empty_graphnode ();
    node . pid = ID::from (pid);
    node . title = title . to_string ();
    node . body = body . map (String::from);
    node . echoed_fields = followed;
    node };
  for (refused, why) in [
    ( node ("a", "an original's title", None, EchoedFields { title : true, body : false }),
      "echoes its title" ),
    ( node ("b", UNREACHABLE_ECHOED_TITLE, Some ("an original's body"),
            EchoedFields { title : true, body : true }),
      "echoes its body" ),
    ( node ("c", UNREACHABLE_ECHOED_TITLE, None, EchoedFields::default ()),
      "kept title is the unreachable-text placeholder" ), ] {
    let error : String = write_graphnode_telescope (&refused, &config)
      . err () . expect ("refused") . to_string ();
    assert! ( error . contains ("Internal error")
              && error . contains ( &format! ("'{}'", refused . pid) )
              && error . contains (why), "{}", error ); }
  assert! ( skg_files (&folder) ? . is_empty () );
  write_graphnode_telescope (
    &node ("d", UNREACHABLE_ECHOED_TITLE, None, EchoedFields { title : true, body : true }),
    &config ) ?;
  assert_eq! ( fs::read_to_string ( folder . join ("d.skg") ) ?,
               "echoes:\n- title\n- body\npid: d\n" );
  Ok (( )) }

/// The search index holds an echoing follower's kept text only: a search
/// for its original's words, or for the unreachable-text placeholder's,
/// does not find it; one for the body it keeps does.
#[test]
fn search_finds_a_echoing_follow_by_its_kept_text_only () -> TestResult {
  let (_root, config) = copied_fixture (FIXTURES) ?;
  let (nodes, _) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-echoed-text-search");
  let (index, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (&nodes, &index_folder . path) ?;
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&config);
  let hits = |terms : &str| -> Result<BTreeSet<String>, Box<dyn Error>> {
    let options : SearchOptions = SearchOptions { body : true, .. SearchOptions::default () };
    let (matches, searcher) = search_index (&index, terms, &options) ?;
    let groups : MatchGroups = group_matches_by_gnid (
      matches, &searcher, &index, terms, &options, &unrestricted );
    Ok ( groups . keys () . map ( |gnid| gnid . 0 . clone () ) . collect () ) };
  assert_eq! ( hits ("original") ?, BTreeSet::from ([ "n" . to_string () ]) );
  assert_eq! ( hits ("keeps") ?, BTreeSet::from ([ "g" . to_string () ]) );
  assert! ( hits ("cannot be read here") ? . is_empty () );
  drop (index);
  Ok (( )) }

/// A save that would write a note that does not echo its title with
/// the reserved words, as a new note's title or as an existing note's
/// new title, is refused, naming the headline, and writes nothing. The
/// echoing follower f beside them shows its original's text, which it
/// reads as, so it stays following and is not refused. (Shown with the
/// unreachable-text placeholder and no baseline, as a hand-written
/// buffer is sent, f's title would become kept, holding those words,
/// and be refused too: they are neither what was drawn nor what it
/// reads as.)
#[test]
fn a_save_refuses_the_reserved_words_as_a_title () -> TestResult {
  run_with_shared_test_stores (
    "skg-test-echoed-text-reserved-words",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_reserved_words_are_refused (
          &s . config, &s . tantivy,
          "* (skg node (gnid k) (skgRepos (nodeRepo main))) An ordinary note\n** (skg node (gnid f) (skgRepos (nodeRepo main))) The original title\nThe original body.\n** The title this note echoes cannot be read here\n" ) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_reserved_words_are_refused (
          &s . config, &s . tantivy,
          "* (skg node (gnid k) (skgRepos (nodeRepo main))) The title this note echoes cannot be read here\n** (skg node (gnid f) (skgRepos (nodeRepo main))) The original title\nThe original body.\n" ) . await);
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
                       if headline . title == UNREACHABLE_ECHOED_TITLE ),
            "{:?}", errors );
  let message : String = format_save_error_as_org (
    error . downcast_ref::<SaveError> () . unwrap () );
  assert! ( message . contains ("A title whose words are reserved")
            && message . contains ( &format! ("*** {}\n", UNREACHABLE_ECHOED_TITLE) ),
            "{}", message );
  assert_eq! ( skg_files (&folder) ?, before );
  Ok (( )) }


//
// What a note reads as: 'text_of_note_under'
//

/// A note homed in 'home' whose title is 'title', or which echoes
/// its title where 'title' is None, and which follows 'follows', each
/// (member, the skgrepo its record stands in).
fn note_in (
  home  : &str,
  pid   : &str,
  title : Option<&str>,
  follows : &[(&str, &str)],
) -> Graphnode {
  let mut node : Graphnode = empty_graphnode ();
  node . pid = ID::from (pid);
  node . home_skgrepo = SkgrepoName::from (home);
  node . title = title . unwrap_or (UNREACHABLE_ECHOED_TITLE) . to_string ();
  node . echoed_fields . title = title . is_none ();
  node . follows = MSV::Specified (
    follows . iter ()
    . map ( |(member, relRepo)| RelPartner {
      member  : ID::from (*member),
      relRepo : SkgrepoName::from (*relRepo), } )
    . collect () );
  node }

/// The owned skgrepos public and, more private, private.
fn public_and_private_config (
) -> SkgConfig {
  skgrepos_config_in_order (&[ ("public",  "/nonexistent/public",  true),
                               ("private", "/nonexistent/private", true) ]) }

fn reads_as (
  graph       : &InRustGraph,
  pid         : &str,
  restriction : Option<&SkgrepoRestriction>,
) -> NoteAsItReads {
  text_of_note_under (graph, &ID::from (pid), restriction)
    . expect ("the graph has it") }

fn pids (
  names : &[&str],
) -> Vec<ID> {
  names . iter () . map ( |name| ID::from (*name) ) . collect () }

/// A follow chain D→C→N reads as N, to its end; once C keeps its title,
/// D reads as C. A kept title reads as itself.
#[test]
fn a_follow_chain_reads_as_the_note_at_its_end () {
  let n : Graphnode = note_in ("public", "N", Some ("N's title"), &[]);
  let c : Graphnode = note_in ("public", "C", None, &[ ("N", "public") ]);
  let d : Graphnode = note_in ("public", "D", None, &[ ("C", "public") ]);
  let graph : InRustGraph = InRustGraph::from_graphnodes (
    &[ n . clone (), c . clone (), d . clone () ]);
  let d_reads : NoteAsItReads = reads_as (&graph, "D", None);
  assert_eq! ( d_reads . title . text, "N's title" );
  assert! ( d_reads . title . followed && ! d_reads . title . unreachable );
  assert_eq! ( d_reads . title . follow_chain, pids (&["C", "N"]) );
  assert_eq! ( reads_as (&graph, "N", None) . title,
               FieldAsItReads { text : "N's title" . to_string (), followed : false,
                                unreachable : false, follow_chain : Vec::new () } );
  let c_keeps : Graphnode = note_in ("public", "C", Some ("C's title"), &[ ("N", "public") ]);
  let graph : InRustGraph = InRustGraph::from_graphnodes (&[ n, c_keeps, d ]);
  let d_reads : NoteAsItReads = reads_as (&graph, "D", None);
  assert_eq! ( d_reads . title . text, "C's title" );
  assert_eq! ( d_reads . title . follow_chain, pids (&["C"]) ); }

/// An echoed body reads its followee's body, and its title, kept, reads
/// as itself.
#[test]
fn a_echoed_body_reads_its_followees_body () {
  let mut n : Graphnode = note_in ("public", "N", Some ("N's title"), &[]);
  n . body = Some ("N's body" . to_string ());
  let mut d : Graphnode = note_in ("public", "D", Some ("D's title"), &[ ("N", "public") ]);
  d . echoed_fields . body = true;
  let graph : InRustGraph = InRustGraph::from_graphnodes (&[ n, d ]);
  let d_reads : NoteAsItReads = reads_as (&graph, "D", None);
  assert_eq! ( d_reads . title . text, "D's title" );
  assert_eq! ( d_reads . body . text . as_deref (), Some ("N's body") );
  assert! ( d_reads . body . followed && ! d_reads . title . followed );
  assert_eq! ( d_reads . pids_read_through (), pids (&["N"]) ); }

/// Two notes that follow each other read as the unreachable-text
/// placeholder.
#[test]
fn a_loop_reads_as_the_placeholder () {
  let graph : InRustGraph = InRustGraph::from_graphnodes (&[
    note_in ("public", "A", None, &[ ("B", "public") ]),
    note_in ("public", "B", None, &[ ("A", "public") ]) ]);
  for pid in ["A", "B"] {
    let reads : NoteAsItReads = reads_as (&graph, pid, None);
    assert_eq! ( reads . title . text, UNREACHABLE_ECHOED_TITLE );
    assert! ( reads . title . unreachable ); }}

/// A first followee that names no note makes the text unreachable; the
/// second followee is not read instead. With several followees, the first
/// is read.
#[test]
fn the_first_followee_is_read_and_a_dangling_one_is_not_skipped () {
  let graph : InRustGraph = InRustGraph::from_graphnodes (&[
    note_in ("public", "N", Some ("N's title"), &[]),
    note_in ("public", "M", Some ("M's title"), &[]),
    note_in ("public", "D", None, &[ ("gone", "public"), ("N", "public") ]),
    note_in ("public", "E", None, &[ ("N", "public"), ("M", "public") ]) ]);
  let d_reads : NoteAsItReads = reads_as (&graph, "D", None);
  assert_eq! ( d_reads . title . text, UNREACHABLE_ECHOED_TITLE );
  assert! ( d_reads . title . unreachable && d_reads . title . follow_chain . is_empty () );
  assert_eq! ( reads_as (&graph, "E", None) . title . text, "N's title" ); }

/// Under a skgrepo restriction: a first record the restriction keeps
/// out is skipped for the next visible one; a followee whose node it
/// keeps out makes the text unreachable.
#[test]
fn a_restriction_skips_records_it_keeps_out_and_stops_at_nodes_it_keeps_out () {
  let config : SkgConfig = public_and_private_config ();
  let public : SkgrepoRestriction =
    SkgrepoRestriction::named (&config, SkgrepoName::from ("public")) . unwrap ();
  let graph : InRustGraph = InRustGraph::from_graphnodes (&[
    note_in ("public",  "N", Some ("N's title"), &[]),
    note_in ("public",  "M", Some ("M's title"), &[]),
    note_in ("private", "P", Some ("P's title"), &[]),
    note_in ("public",  "D", None, &[ ("M", "private"), ("N", "public") ]),
    note_in ("public",  "E", None, &[ ("P", "public") ]) ]);
  assert_eq! ( reads_as (&graph, "D", Some (&public)) . title . text, "N's title" );
  assert_eq! ( reads_as (&graph, "D", None) . title . text, "M's title" );
  let e_reads : NoteAsItReads = reads_as (&graph, "E", Some (&public));
  assert_eq! ( e_reads . title . text, UNREACHABLE_ECHOED_TITLE );
  assert! ( e_reads . title . unreachable );
  assert_eq! ( reads_as (&graph, "E", None) . title . text, "P's title" ); }

//
// The echoed-text step, by itself
//

/// The graph of 'tests/echoed_text/fixtures', read as the skgrepo
/// main, and its config.
fn fixture_graph (
) -> Result<(TempDir, SkgConfig, InRustGraph), Box<dyn Error>> {
  let (root, config) = copied_fixture (FIXTURES) ?;
  let (nodes, _) : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (&config) ?;
  Ok (( root, config, InRustGraph::from_graphnodes (&nodes) )) }

fn saved_node (
  instruction : &NodeInstruction,
) -> &Graphnode {
  match instruction {
    NodeInstruction::Save (SaveNode (node)) => node,
    NodeInstruction::Delete (_) => panic! ("a Delete"), }}

/// A Save seeded from the graph ('graph_save_from_graphnode') for the
/// echoing follower f, as visibility resolution seeds one for a note no
/// buffer entry names by its pid: supplementation gives it the graph's
/// echoed fields, the step leaves it alone, and the writer writes it
/// with no title. Had the step settled it as a Save from the buffer,
/// with nothing drawn, its title (the placeholder) would have become
/// kept, which neither the save nor the writer accepts.
#[test]
fn the_step_leaves_a_save_seeded_from_the_graph_echoed () -> TestResult {
  let (root, config, graph) = fixture_graph () ?;
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&config);
  let seed = || -> Result<Vec<NodeInstruction>, Box<dyn Error>> {
    let intent : NodeIntent = NodeIntent::graph_save_from_graphnode (
      Graphnode::from ( graph . get (&ID::from ("f")) . unwrap () ));
    assert! ( ! intent . title_and_body_came_from_the_buffer () );
    Ok ( build_diskSupplemented_nodeInstructions (
           vec! [intent], &graph, &config, &unrestricted ) ? . instructions ) };
  let settled : Vec<NodeInstruction> = settle_echoed_fields (
    seed () ?, &[false], &graph, &unrestricted, &BTreeMap::new () );
  let f : &Graphnode = saved_node (&settled [0]);
  assert_eq! ( f . echoed_fields, EchoedFields { title : true, body : true } );
  assert_eq! ( f . title, UNREACHABLE_ECHOED_TITLE );
  write_graphnode_telescope (f, &config) ?;
  assert_eq! ( fs::read_to_string ( root . path () . join ("main/f.skg") ) ?,
               "echoes:\n- title\n- body\npid: f\nfollows:\n- n\n" );
  let as_if_from_the_buffer : Vec<NodeInstruction> = settle_echoed_fields (
    seed () ?, &[true], &graph, &unrestricted, &BTreeMap::new () );
  assert! ( ! saved_node (&as_if_from_the_buffer [0]) . echoed_fields . title );
  assert! ( write_graphnode_telescope (
              saved_node (&as_if_from_the_buffer [0]), &config ) . is_err () );
  Ok (( )) }

/// Two Saves of one save that follow each other in a loop: the step
/// ends. Shown as drawn, both stay following. Where the buffer gives
/// both the title "New A": the step, settling A, settles its followee B
/// first, and B reads A, not yet settled, as the graph has it
/// (following B: a loop, unreachable), so B keeps "New A"; A then
/// reads B as settled, "New A", and stays following.
#[test]
fn saves_that_follow_each_other_in_a_loop_settle () {
  let config : SkgConfig = public_and_private_config ();
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&config);
  let a : Graphnode = note_in ("public", "A", None, &[ ("B", "public") ]);
  let b : Graphnode = note_in ("public", "B", None, &[ ("A", "public") ]);
  let graph : InRustGraph = InRustGraph::from_graphnodes (&[ a . clone (), b . clone () ]);
  let saves = |a_title : &str, b_title : &str| -> Vec<NodeInstruction> {
    [ (&a, a_title), (&b, b_title) ] . iter ()
      . map ( |(node, title)| NodeInstruction::Save (SaveNode (
        Graphnode { title : title . to_string (), .. (*node) . clone () } )))
      . collect () };
  let as_drawn : Vec<NodeInstruction> = settle_echoed_fields (
    saves (UNREACHABLE_ECHOED_TITLE, UNREACHABLE_ECHOED_TITLE),
    &[true, true], &graph, &unrestricted, &BTreeMap::new () );
  for settled in &as_drawn {
    assert! ( saved_node (settled) . echoed_fields . title ); }
  let retitled : Vec<NodeInstruction> = settle_echoed_fields (
    saves ("New A", "New A"),
    &[true, true], &graph, &unrestricted, &BTreeMap::new () );
  let (a_settled, b_settled) : (&Graphnode, &Graphnode) =
    ( saved_node (&retitled [0]), saved_node (&retitled [1]) );
  assert! ( a_settled . echoed_fields . title );
  assert_eq! ( a_settled . title, UNREACHABLE_ECHOED_TITLE );
  assert! ( ! b_settled . echoed_fields . title );
  assert_eq! ( b_settled . title, "New A" ); }

//
// The echoed-text step, through the save handler
//

const SAVE_FIXTURES : &str = "tests/echoed_text/saves/fixtures";

fn save_fixture (
  name : &str,
) -> Result<Fixture, Box<dyn Error>> {
  fixture_from ( SAVE_FIXTURES, name, &["main", "private", "theirs"] ) }

fn file_text (
  f       : &Fixture,
  skgrepo : &str,
  pid     : &str,
) -> String {
  fs::read_to_string (
    f . dir . path () . join (skgrepo) . join ( format! ("{}.skg", pid) ))
    . unwrap_or_else ( |e| panic! ( "{}/{}.skg: {}", skgrepo, pid, e )) }

/// 'view' with the line of 'pid''s headline, whatever its title, given
/// the title 'title' (where Some), its body lines replaced by 'body'
/// (where it is not empty), and the lines 'children' (each a whole
/// headline line) right after its body.
fn with_headline_of (
  view     : &str,
  pid      : &str,
  title    : Option<&str>,
  body     : &[&str],
  children : &[&str],
) -> String {
  let marker : String = format! ("(gnid {})", pid);
  let mut lines : Vec<String> = Vec::new ();
  let mut in_its_body : bool = false;
  let end_its_body = |lines : &mut Vec<String>| {
    lines . extend ( body . iter () . map ( |b| b . to_string () ));
    lines . extend ( children . iter () . map ( |c| c . to_string () )); };
  for line in view . lines () {
    if line . starts_with ('*') {
      if in_its_body { end_its_body (&mut lines); }
      in_its_body = line . contains (&marker);
      if in_its_body {
        lines . push ( match title {
          Some (title) => {
            let close : usize = metadata_end (line);
            format! ("{} {}", &line [.. close], title) },
          None => line . to_string (), } );
        continue; }
    } else if in_its_body && ! body . is_empty () { continue; }
    lines . push ( line . to_string () ); }
  if in_its_body { end_its_body (&mut lines); }
  lines . join ("\n") + "\n" }

/// The byte offset just past the '(skg ...)' metadata of a headline line.
fn metadata_end (
  line : &str,
) -> usize {
  let start : usize = line . find ("(skg") . expect ("a metadata header");
  let mut depth : i32 = 0;
  for (at, ch) in line [start ..] . char_indices () {
    match ch {
      '(' => depth += 1,
      ')' => { depth -= 1;
               if depth == 0 { return start + at + 1; } },
      _ => {}, }}
  panic! ("unbalanced metadata in {}", line) }

/// 'view' with the headline of 'pid' titled with the unreachable-text
/// placeholder and its body lines left out, as a view drawn where the
/// text 'pid' follows was unreachable shows it.
fn with_the_placeholder_drawn (
  view : &str,
  pid  : &str,
) -> String {
  let marker : String = format! ("(gnid {})", pid);
  let mut lines : Vec<String> = Vec::new ();
  let mut in_its_body : bool = false;
  for line in view . lines () {
    if line . starts_with ('*') {
      in_its_body = line . contains (&marker);
      if in_its_body {
        let close : usize = metadata_end (line);
        lines . push ( format! ("{} {}", &line [.. close], UNREACHABLE_ECHOED_TITLE ));
        continue; }
    } else if in_its_body { continue; }
    lines . push ( line . to_string () ); }
  lines . join ("\n") + "\n" }

/// 'drawn' as the server drew it, and, where 'with_the_placeholder',
/// with 'pid' shown as 'with_the_placeholder_drawn' says.
fn as_drawn_or_with_the_placeholder (
  drawn                : &str,
  pid                  : &str,
  with_the_placeholder : bool,
) -> String {
  if with_the_placeholder { with_the_placeholder_drawn (drawn, pid) }
  else { drawn . to_string () } }

/// Retitle 'pid' from a connection of its own, as a change made after
/// another connection's view was drawn.
fn retitle_elsewhere (
  f     : &mut Fixture,
  pid   : &str,
  title : &str,
) {
  let mut elsewhere : ViewsState = new_connection ();
  let view_id : String = format! ("{}-elsewhere", pid);
  let view : String = open_view (f, &mut elsewhere, pid, &view_id);
  let result : String = save (
    f, &mut elsewhere, &view_id,
    &with_headline_of (&view, pid, Some (title), &[], &[]), Some (&view) );
  assert! ( saved (&result), "{}", result ); }

/// The first headline line in 'view' showing 'pid'.
fn headline_of<'a> (
  view : &'a str,
  pid  : &str,
) -> &'a str {
  view . lines ()
    . find ( |line| line . starts_with ('*') && line . contains (&format! ("(gnid {})", pid)) )
    . unwrap_or_else ( || panic! ( "no headline of {} in:\n{}", pid, view )) }

/// The stars of a child of the headline of 'pid' in 'view'.
fn child_stars (
  view : &str,
  pid  : &str,
) -> String {
  "*" . repeat ( headline_of (view, pid) . chars () . take_while ( |c| *c == '*' ) . count () + 1 ) }

/// A save of a view of k adding a child under the echoing follower f:
/// f's file gains the child and still holds no title or body, whether
/// the view shows f as the server draws it (its original's text) or
/// with the unreachable-text placeholder (a baseline drawn where the
/// text was unreachable).
#[test]
fn adding_a_child_to_a_echoing_follow_keeps_it_echoing () -> TestResult {
  for with_the_placeholder in [false, true] {
    let mut f : Fixture = save_fixture ("echoed-text-child") ?;
    let mut connection : ViewsState = new_connection ();
    let drawn : String = open_view (&mut f, &mut connection, "k", "k");
    assert! ( headline_of (&drawn, "f") . ends_with ("The original title"), "{}", drawn );
    let baseline : String =
      as_drawn_or_with_the_placeholder (&drawn, "f", with_the_placeholder);
    let child : String = format! ("{} A reply", child_stars (&drawn, "f"));
    let buffer : String = with_headline_of (&baseline, "f", None, &[], &[&child]);
    let result : String = save (&mut f, &mut connection, "k", &buffer, Some (&baseline));
    assert! ( saved (&result), "{}", result );
    let f_file : String = file_text (&f, "main", "f");
    assert! ( f_file . starts_with ("echoes:\n- title\n- body\npid: f\n")
              && ! f_file . contains ("title:") && ! f_file . contains ("body:")
              && f_file . contains ("contains:"),
              "{}", f_file ); }
  Ok (( )) }

/// A save editing an echoing follower's title: its file holds the new
/// title and echoes the body alone.
#[test]
fn editing_a_echoed_title_makes_it_kept () -> TestResult {
  let mut f : Fixture = save_fixture ("echoed-text-retitle") ?;
  let mut connection : ViewsState = new_connection ();
  let drawn : String = open_view (&mut f, &mut connection, "k", "k");
  let buffer : String = with_headline_of (&drawn, "f", Some ("My own title"), &[], &[]);
  let result : String = save (&mut f, &mut connection, "k", &buffer, Some (&drawn));
  assert! ( saved (&result), "{}", result );
  assert_eq! ( file_text (&f, "main", "f"),
               "title: My own title\nechoes:\n- body\npid: f\nextra_ids:\n- f2\nfollows:\n- n\n" );
  Ok (( )) }

/// A stale view: n's title changed after the view of k was drawn. A
/// child added under f in that view saves; f stays following and
/// nothing is refused as stale, as the server drew it and as drawn with
/// the placeholder (where n, shown in f's followed-and-followers folder with its old
/// title, is left as the graph has it).
#[test]
fn a_stale_view_of_a_echoing_follow_saves_and_keeps_it_echoing () -> TestResult {
  for with_the_placeholder in [false, true] {
    let mut f : Fixture = save_fixture ("echoed-text-stale") ?;
    let mut connection : ViewsState = new_connection ();
    let drawn : String = open_view (&mut f, &mut connection, "k", "k");
    let baseline : String =
      as_drawn_or_with_the_placeholder (&drawn, "f", with_the_placeholder);
    retitle_elsewhere (&mut f, "n", "A retitled original");
    let child : String = format! ("{} A reply", child_stars (&drawn, "f"));
    let buffer : String = with_headline_of (&baseline, "f", None, &[], &[&child]);
    let result : String = save (&mut f, &mut connection, "k", &buffer, Some (&baseline));
    assert! ( saved (&result), "{}", result );
    let f_file : String = file_text (&f, "main", "f");
    assert! ( f_file . starts_with ("echoes:\n- title\n- body\npid: f\n")
              && ! f_file . contains ("title:") && f_file . contains ("contains:"),
              "{}", f_file );
    assert! ( file_text (&f, "main", "n") . starts_with ("title: A retitled original\n") ); }
  Ok (( )) }

/// The foreign echoing follower r, drawn as a follower as such in o's
/// followed-and-followers folder, whose original o changed after the view was drawn: the
/// save of that view is not refused by the text claims, which accept
/// what was drawn, as the server drew it and as drawn with the
/// placeholder.
#[test]
fn a_foreign_echoing_follows_text_claim_accepts_what_was_drawn () -> TestResult {
  for with_the_placeholder in [false, true] {
    let mut f : Fixture = save_fixture ("echoed-text-claims") ?;
    let mut connection : ViewsState = new_connection ();
    let drawn : String = open_view (&mut f, &mut connection, "o", "o");
    assert! ( headline_of (&drawn, "r") . contains ("noClaim"), "{}", drawn );
    assert! ( headline_of (&drawn, "r") . ends_with ("An owned original"), "{}", drawn );
    let view : String =
      as_drawn_or_with_the_placeholder (&drawn, "r", with_the_placeholder);
    retitle_elsewhere (&mut f, "o", "A retitled original");
    let result : String = save (&mut f, &mut connection, "o", &view, Some (&view));
    assert! ( saved (&result), "{}", result );
    assert! ( ! result . contains ("Cannot edit title/body"), "{}", result ); }
  Ok (( )) }

/// Under a skgrepo restriction keeping out q's original p (homed in
/// private): q, shown with the unreachable-text placeholder in a
/// hand-written buffer (its baseline empty, as no server drew it),
/// stays following, for that is
/// what it reads as there. With no restriction it reads as p, so the
/// same buffer makes its title kept, holding the reserved words, and is
/// refused.
#[test]
fn under_a_restriction_keeping_out_the_original_the_placeholder_stays_echoed () -> TestResult {
  let buffer : String = format! (
    "* (skg node (gnid kq) (skgRepos (nodeRepo main))) A container of q\n** (skg node (gnid q) (skgRepos (nodeRepo main))) {}\n*** A reply to q\n",
    UNREACHABLE_ECHOED_TITLE );
  let mut f : Fixture = save_fixture ("echoed-text-restricted") ?;
  let main_only : SkgrepoRestriction =
    SkgrepoRestriction::named (&f . config, SkgrepoName::from ("main")) ?;
  let mut connection : ViewsState = new_connection ();
  let result : String = save_with_other_views_entries (
    &mut f, &mut connection, "kq", &buffer, Some (""), "", &main_only )
    . pop () . expect ("a terminal message");
  assert! ( saved (&result), "{}", result );
  let q_file : String = file_text (&f, "main", "q");
  assert! ( q_file . starts_with ("echoes:\n- title\n- body\npid: q\n")
            && q_file . contains ("contains:"), "{}", q_file );
  let mut f : Fixture = save_fixture ("echoed-text-unrestricted") ?;
  let mut connection : ViewsState = new_connection ();
  let result : String = save (&mut f, &mut connection, "kq", &buffer, Some (""));
  assert! ( errors_of (&result) . contains ("reserved"), "{}", result );
  Ok (( )) }

/// The echoing follower f pasted into m's followed-and-followers folder by its extra ID
/// f2, with a child placed under it, saved through the save handler:
/// the save succeeds, and f's file gains the child and holds no title,
/// as the server drew it and as drawn with the placeholder. (The
/// handler's parse resolves f2 to f, 'replace_gnid_with_pid', so the
/// buffer's entry is f's own and nothing is seeded from the graph; the
/// next test reaches the seeding through a parse that keeps IDs as
/// written.)
#[test]
fn a_echoing_follow_pasted_by_an_extra_id_saves_echoing () -> TestResult {
  for with_the_placeholder in [false, true] {
    let mut f : Fixture = save_fixture ("echoed-text-extra-id") ?;
    let mut connection : ViewsState = new_connection ();
    let drawn : String = open_view (&mut f, &mut connection, "m", "m");
    let baseline : String =
      as_drawn_or_with_the_placeholder (&drawn, "f", with_the_placeholder);
    let child : String = format! ("{} A reply", child_stars (&drawn, "f"));
    let buffer : String =
      with_headline_of (&baseline, "f", None, &[], &[&child])
      . replacen ("(gnid f)", "(gnid f2)", 1);
    assert! ( buffer . contains ("(gnid f2)") );
    let result : String = save (&mut f, &mut connection, "m", &buffer, Some (&baseline));
    assert! ( saved (&result), "{}", result );
    let f_file : String = file_text (&f, "main", "f");
    assert! ( f_file . starts_with ("echoes:\n- title\n- body\npid: f\n")
              && ! f_file . contains ("title:") && f_file . contains ("contains:"),
              "{}", f_file ); }
  Ok (( )) }

/// As above, parsed with the IDs as written ('IdResolution::AsWritten')
/// and extracted: the buffer's entry is keyed by f2, so visibility
/// resolution, adding the child to f's content, seeds a Save of f from
/// the graph ('graph_save_from_graphnode') beside the buffer's Save of
/// f2, both with the pid f once supplemented. The step settles the
/// buffer's (it stays following, and the noop filter drops it) and
/// leaves the seeded one following, holding the placeholder, which the
/// writer writes as no title. Matched by pid, the seeded Save would
/// have been settled too: its title, the placeholder, is neither what
/// was drawn nor what f reads as, so it would have become kept.
#[test]
fn a_save_seeded_beside_a_buffer_save_of_the_same_pid_stays_echoing () -> TestResult {
  let mut f : Fixture = save_fixture ("echoed-text-seeded") ?;
  let mut connection : ViewsState = new_connection ();
  let drawn : String = open_view (&mut f, &mut connection, "m", "m");
  let baseline : String = drawn . clone ();
  let child : String = format! ("{} A reply", child_stars (&drawn, "f"));
  let buffer : String =
    with_headline_of (&drawn, "f", None, &[], &[&child])
    . replacen ("(gnid f)", "(gnid f2)", 1);
  let nodes : Vec<Graphnode> = read_all_skg_files_from_skgrepos (&f . config) ?;
  let graph : InRustGraph = InRustGraph::from_graphnodes (&nodes);
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  let drawn_there : WhatTheBaselineShows =
    what_the_baseline_shows (&graph, &f . config, &unrestricted, &baseline, false)
    . map_err ( |e| e . to_string () ) ?;
  let (forest, parse_errors, _warnings, _supplied) =
    org_to_viewforest (&buffer, IdResolution::AsWritten) ?;
  assert! ( parse_errors . is_empty (), "{:?}", parse_errors );
  let (plan, _nodeMerges) = extract_nonmergeSavePlan_locally_in_graph (
    &forest, &graph, &f . config, &unrestricted, false, &drawn_there . occurrences,
    &MirroredContentGestures::default () ) ?;
  let saves_of_f : Vec<&Graphnode> = plan . node_instructions . iter ()
    . filter_map (NodeInstruction::saved_graphnode)
    . filter ( |node| node . pid == ID::from ("f") )
    . collect ();
  assert_eq! ( saves_of_f . len (), 1, "{:?}", plan . node_instructions );
  let seeded : &Graphnode = saves_of_f [0];
  assert_eq! ( seeded . echoed_fields, EchoedFields { title : true, body : true } );
  assert_eq! ( seeded . title, UNREACHABLE_ECHOED_TITLE );
  assert_eq! ( seeded . contains . len (), 1 );
  write_graphnode_telescope (seeded, &f . config) ?;
  let f_file : String = file_text (&f, "main", "f");
  assert! ( f_file . starts_with ("echoes:\n- title\n- body\npid: f\n")
            && ! f_file . contains ("title:") && f_file . contains ("contains:"),
            "{}", f_file );
  Ok (( )) }

//
// How views draw an echoing note
//
// The fixture 'tests/echoed_text/views/fixtures' has the owned
// skgrepos main and, more private, private. In main: an original n; f,
// which echoes n's title and body; k, containing f; q, which follows
// p (in private) and echoes it; kq, containing q; d, which follows and
// echoes both, whose
// 'follows' lists p first (a record in its section in private) and then
// n (in its home), and kd, containing d; s, whose title sits in its
// section in private, below its home (overPrivateText); fs, which
// follows s and has the alias "followed alias words"; kfs, containing
// fs; o, an ordinary follower of n that keeps its title and body, and ko,
// containing o.
//

const VIEW_FIXTURES : &str = "tests/echoed_text/views/fixtures";

/// A copy of the views fixture, its search index holding every note,
/// drawing at most 'initial_node_limit' editable occurrences in a new
/// view: past that, a note is drawn write-protected, without the
/// folders an editable occurrence shows (its followed-and-followers folder among them).
fn views_fixture (
  name               : &str,
  initial_node_limit : usize,
) -> Result<Fixture, Box<dyn Error>> {
  let f : Fixture = fixture_from (VIEW_FIXTURES, name, &["main", "private"]) ?;
  let config : SkgConfig = SkgConfig { initial_node_limit, .. f . config };
  let nodes : Vec<Graphnode> = read_all_skg_files_from_skgrepos (&config) ?;
  let (tantivy, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (&nodes, &config . tantivy_folder) ?;
  let env : SkgEnv = skg_env_from_parts (
    &config, &tantivy, &graph_handle_from_config (&config) ?);
  Ok ( Fixture { dir : f . dir, config, env } ) }

/// The skgrepo restriction that shows main only.
fn main_only (
  f : &Fixture,
) -> SkgrepoRestriction {
  SkgrepoRestriction::named (&f . config, SkgrepoName::from ("main"))
    . expect ("main is configured") }

/// The one message answering a content view of 'gnid' as 'view_id',
/// requested under 'restriction', approving the text of 'approved'.
fn view_response_under (
  f           : &Fixture,
  views_state : &mut ViewsState,
  gnid        : &str,
  view_id     : &str,
  restriction : &SkgrepoRestriction,
  approved    : &[&str],
) -> String {
  let approval : String =
    if approved . is_empty () { String::new () }
    else { format! ( " (approved-overPrivateText-pids {})",
                     approved . iter () . map ( |pid| format! ("\"{}\"", pid) )
                     . collect::<Vec<String>> () . join (" ") ) };
  let (mut stream, read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  handle_single_root_view_request (
    &mut stream,
    &format! ( "((request . \"single root content view\") (id . \"{}\") (view-id . \"{}\"){})",
               gnid, view_id, approval ),
    &f . env, views_state, restriction );
  drop (stream);
  read_all_lp_messages (&mut BufReader::new (read_end))
    . pop () . expect ("a response") }

/// The content of a content view's response.
fn content_of_view (
  response : &str,
) -> String {
  extract_string_field_from_sexp (response, "content")
    . unwrap_or_else ( || panic! ( "no content in:\n{}", response )) }

/// The lines of the headline of 'pid' in 'view' and its body, up to
/// the next headline.
fn headline_and_body_of (
  view : &str,
  pid  : &str,
) -> Vec<String> {
  let marker : String = format! ("(gnid {})", pid);
  let mut lines : Vec<String> = Vec::new ();
  let mut in_it : bool = false;
  for line in view . lines () {
    if line . starts_with ('*') {
      if in_it { break; }
      in_it = line . contains (&marker); }
    if in_it { lines . push ( line . to_string () ); }}
  assert! ( ! lines . is_empty (), "no headline of {} in:\n{}", pid, view );
  lines }

/// A view of k shows its echoing follower f with n's title and body, and
/// the view fact '(echoed title body)'; saved unchanged, it writes
/// nothing.
#[test]
fn a_view_draws_a_echoing_follow_with_the_text_it_reads_as () -> TestResult {
  let mut f : Fixture = views_fixture ("echoed-text-view", 100) ?;
  let mut connection : ViewsState = new_connection ();
  let drawn : String = open_view (&mut f, &mut connection, "k", "k");
  let follow : Vec<String> = headline_and_body_of (&drawn, "f");
  assert! ( follow [0] . ends_with (") The original title")
            && follow [0] . contains ("(echoed title body)")
            && ! follow [0] . contains ("unreachable"), "{}", drawn );
  assert_eq! ( follow [1 ..], [ "The original body." . to_string () ], "{}", drawn );
  let files_before : BTreeMap<String, String> = skg_files ( &f . dir . path () . join ("main") ) ?;
  let result : String = save (&mut f, &mut connection, "k", &drawn, Some (&drawn));
  assert! ( saved (&result), "{}", result );
  assert_eq! ( skg_files ( &f . dir . path () . join ("main") ) ?, files_before );
  Ok (( )) }

/// Under a skgrepo restriction keeping out q's original p, homed in
/// private, a view of kq shows q with the unreachable-text
/// placeholder, no body, and 'unreachable'; with no restriction, p's
/// text.
#[test]
fn a_view_under_a_restriction_keeping_out_the_original_shows_the_placeholder () -> TestResult {
  let f : Fixture = views_fixture ("echoed-text-view-restricted", 100) ?;
  let restricted : String = content_of_view ( &view_response_under (
    &f, &mut new_connection (), "kq", "kq", &main_only (&f), &[] ));
  let follow : Vec<String> = headline_and_body_of (&restricted, "q");
  assert! ( follow [0] . ends_with ( &format! (") {}", UNREACHABLE_ECHOED_TITLE ))
            && follow [0] . contains ("(echoed title body unreachable)"), "{}", restricted );
  assert_eq! ( follow . len (), 1, "no body: {}", restricted );
  assert! ( ! restricted . contains ("A private"), "{}", restricted );
  let unrestricted : String = content_of_view ( &view_response_under (
    &f, &mut new_connection (), "kq", "kq",
    &SkgrepoRestriction::unrestricted (&f . config), &[] ));
  let follow : Vec<String> = headline_and_body_of (&unrestricted, "q");
  assert! ( follow [0] . ends_with (") A private original")
            && follow [0] . contains ("(echoed title body)"), "{}", unrestricted );
  assert_eq! ( follow [1 ..], [ "A private body." . to_string () ] );
  Ok (( )) }

/// d's first followee is p, recorded in d's section in private; then n.
/// Under a restriction keeping out that record, a view of kd shows d
/// with the text of the next visible followee, n; with no restriction,
/// p's.
#[test]
fn a_view_reads_through_the_next_visible_followee_where_the_first_record_is_kept_out () -> TestResult {
  let f : Fixture = views_fixture ("echoed-text-view-next-followee", 100) ?;
  let restricted : String = content_of_view ( &view_response_under (
    &f, &mut new_connection (), "kd", "kd", &main_only (&f), &[] ));
  let follow : Vec<String> = headline_and_body_of (&restricted, "d");
  assert! ( follow [0] . ends_with (") The original title")
            && follow [0] . contains ("(echoed title body)"), "{}", restricted );
  assert_eq! ( follow [1 ..], [ "The original body." . to_string () ] );
  let unrestricted : String = content_of_view ( &view_response_under (
    &f, &mut new_connection (), "kd", "kd",
    &SkgrepoRestriction::unrestricted (&f . config), &[] ));
  assert! ( headline_and_body_of (&unrestricted, "d") [0] . ends_with (") A private original"),
            "{}", unrestricted );
  Ok (( )) }

/// fs follows s, whose title sits below its home (overPrivateText).
/// Under a restriction that shows s's home: a view of kfs, which draws
/// fs write-protected (so neither its followed-and-followers folder nor s), is
/// challenged, the challenge naming s, and is drawn, showing s's title
/// on fs, once s is approved; so is a view of fs itself.
#[test]
fn a_view_of_a_follow_reading_overPrivateText_is_challenged () -> TestResult {
  let f : Fixture = views_fixture ("echoed-text-release-view", 1) ?;
  let main : SkgrepoRestriction = main_only (&f);
  for (root, view_id) in [ ("kfs", "kfs"), ("fs", "fs") ] {
    let challenged : String =
      view_response_under (&f, &mut new_connection (), root, view_id, &main, &[]);
    assert! ( challenged . contains ("overPrivateText-telescope-confirmation")
              && challenged . contains ("(pids (s))")
              && ! challenged . contains ("A secret title"), "{}", challenged );
    let approved : String = content_of_view ( &view_response_under (
      &f, &mut new_connection (), root, view_id, &main, &["s"] ));
    assert! ( headline_and_body_of (&approved, "fs") [0] . ends_with (") A secret title"),
              "{}", approved ); }
  Ok (( )) }

/// The one message answering a text search for 'terms' under
/// 'restriction', with the choice 'choice' about overPrivateText
/// telescopes if given.
fn search_response_under (
  f           : &Fixture,
  terms       : &str,
  restriction : &SkgrepoRestriction,
  choice      : Option<&str>,
) -> String {
  let (mut stream, read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  handle_text_search_request (
    &mut stream,
    &format! ( "((request . \"text search\") (terms . \"{}\") (regex . \"false\") (body . \"false\") (operators . \"false\"){})",
               terms,
               choice . map ( |choice| format! (" (overPrivateText-telescopes . \"{}\")", choice) )
               . unwrap_or_default () ),
    &f . env, &mut new_connection (), restriction );
  drop (stream);
  read_all_lp_messages (&mut BufReader::new (read_end))
    . pop () . expect ("a response") }

/// A search finding fs (by its alias) under a restriction that shows
/// s's home: with the exclusion choice, fs, which reads s's title, is
/// entombed as s is, and s's title appears nowhere; with the include
/// choice, fs is drawn, unchallenged, with s's title.
#[test]
fn a_search_excludes_or_includes_a_follow_reading_overPrivateText () -> TestResult {
  let f : Fixture = views_fixture ("echoed-text-release-search", 100) ?;
  let main : SkgrepoRestriction = main_only (&f);
  let unchosen : String = search_response_under (&f, "followed alias", &main, None);
  assert! ( unchosen . contains ("overPrivateText-telescope-confirmation"), "{}", unchosen );
  let excluded : String = search_response_under (&f, "followed alias", &main, Some ("exclude"));
  assert! ( excluded . starts_with ("((response-type search-results)"), "{}", excluded );
  assert! ( ! excluded . contains ("(gnid fs)") && ! excluded . contains ("A secret title"),
            "{}", excluded );
  let included : String = search_response_under (&f, "followed alias", &main, Some ("include"));
  assert! ( included . starts_with ("((response-type search-results)"), "{}", included );
  let content : String = extract_string_field_from_sexp (&included, "content")
    . expect ("a search buffer");
  assert! ( headline_and_body_of (&content, "fs") [0] . ends_with (") A secret title"),
            "{}", content );
  Ok (( )) }

/// The answer to "titles by ids" for 'gnids' under 'restriction',
/// approving the text of 'approved'.
fn titles_response_under (
  f           : &Fixture,
  gnids       : &[&str],
  restriction : &SkgrepoRestriction,
  approved    : &[&str],
) -> String {
  let quoted = |pids : &[&str]| -> String {
    pids . iter () . map ( |pid| format! ("\"{}\"", pid) )
      . collect::<Vec<String>> () . join (" ") };
  let request : String = format! (
    "((request . \"titles by ids\") (ids {}){})",
    quoted (gnids),
    if approved . is_empty () { String::new () }
    else { format! (" (approved-overPrivateText-pids {})", quoted (approved)) } );
  let runtime = f . env . runtime_snapshot ();
  let (mut stream, read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  handle_titles_by_gnids_request_with_skgrepo_set (
    &mut stream, &request, &runtime . tantivy_index, &f . config, restriction,
    &runtime . graph );
  drop (stream);
  read_all_lp_messages (&mut BufReader::new (read_end))
    . pop () . expect ("a response") }

/// "Titles by ids" for fs, under a restriction that shows s's home, is
/// challenged, naming s; approved, it answers with s's title.
#[test]
fn titles_by_ids_for_a_follow_reading_overPrivateText_is_challenged () -> TestResult {
  let f : Fixture = views_fixture ("echoed-text-release-titles", 100) ?;
  let main : SkgrepoRestriction = main_only (&f);
  let challenged : String = titles_response_under (&f, &["fs"], &main, &[]);
  assert! ( challenged . contains ("overPrivateText-telescope-confirmation")
            && challenged . contains ("(pids (s))")
            && ! challenged . contains ("A secret title"), "{}", challenged );
  let approved : String = titles_response_under (&f, &["fs"], &main, &["s"]);
  assert! ( approved . contains ("(\"fs\" . \"A secret title\")"), "{}", approved );
  Ok (( )) }

/// "Titles by ids": an echoing follower's title is what it reads as, its
/// original's; under a restriction keeping out the original, the
/// unreachable-text placeholder. A note that echoes nothing has its
/// own title.
#[test]
fn titles_by_ids_read_a_echoed_title_through_the_follow_chain () -> TestResult {
  let f : Fixture = views_fixture ("echoed-text-titles", 100) ?;
  let unrestricted : String = titles_response_under (
    &f, &["f", "q", "o"], &SkgrepoRestriction::unrestricted (&f . config), &[] );
  for pair in [ "(\"f\" . \"The original title\")",
                "(\"q\" . \"A private original\")",
                "(\"o\" . \"An ordinary follow\")" ] {
    assert! ( unrestricted . contains (pair), "{}: {}", pair, unrestricted ); }
  let restricted : String = titles_response_under (&f, &["q"], &main_only (&f), &[]);
  assert! ( restricted . contains (
              &format! ("(\"q\" . \"{}\")", UNREACHABLE_ECHOED_TITLE )),
            "{}", restricted );
  Ok (( )) }

/// A pull (a file another writer changed, reloaded by the repo
/// watcher) retitles n. The open view rooted at the echoing follower f,
/// and the open view of k, which draws f write-protected and so shows
/// neither its followed-and-followers folder nor n, are named for a rerender, and the
/// rerender shows n's new title on f; the open view of ko, which draws
/// the ordinary follow o likewise, is not.
#[test]
fn a_pull_redraws_the_views_of_echoing_follows_only () -> TestResult {
  let mut f : Fixture = views_fixture ("echoed-text-pull", 1) ?;
  let _watcher : RepoWatcherHandle = start_repo_watcher (f . env . clone ()) ?;
  sleep ( Duration::from_millis (100) ); // the watcher thread starts watching
  let mut connection : ViewsState = new_connection ();
  for (root, view_id) in [ ("f", "f-view"), ("k", "k-view"), ("ko", "ko-view") ] {
    open_view (&mut f, &mut connection, root, view_id); }
  let mut notices : Receiver<Arc<RepoChangeNotice>> =
    f . env . runtime . subscribe_to_repo_change_notices ();
  fs::write ( f . dir . path () . join ("main/n.skg"),
              "title: A retitled original\npid: n\nbody: |2-\n  The original body.\n" ) ?;
  { let started : Instant = Instant::now ();
    while f . env . runtime_snapshot () . graph . get (&ID::from ("n"))
            . is_some_and ( |n| n . title != "A retitled original" ) {
      assert! ( started . elapsed () < Duration::from_secs (15), "n was not reloaded" );
      sleep ( Duration::from_millis (20) ); }}
  let (mut stream, read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  deliver_repo_change_notices (
    &mut stream, &mut notices, &mut connection,
    &SkgrepoRestriction::unrestricted (&f . config) );
  drop (stream);
  let told : Vec<String> = read_all_lp_messages (&mut BufReader::new (read_end));
  assert_eq! ( told . len (), 1, "{:?}", told );
  assert! ( told [0] . contains ("(view-ids (f-view k-view))"), "{}", told [0] );
  let rerendered : Vec<String> = rerender_all_views (&f, &mut connection);
  let k_rerendered : &String = rerendered . iter ()
    . find ( |message| message . contains ("k-view") )
    . expect ("a rerender of k-view");
  assert! ( k_rerendered . contains ("A retitled original"), "{}", k_rerendered );
  Ok (( )) }

/// A search hit that matched only an alias of a note that follows
/// nothing, o, shows as its root title what it shows without
/// 'echoes': its node's title (the refresh titles every hit from the
/// graph, 'point_occurrence_at', as 'tests/search_buffer.rs' pins). A
/// hit on fs, which echoes its title, found by its alias, shows the
/// title it reads as.
#[test]
fn a_search_hit_found_by_an_alias_shows_the_title_it_reads_as () -> TestResult {
  let f : Fixture = views_fixture ("echoed-text-search-titles", 100) ?;
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  let search_buffer = |terms : &str| -> String {
    extract_string_field_from_sexp (
      &search_response_under (&f, terms, &unrestricted, None), "content")
      . expect ("a search buffer") };
  let ordinary : String = search_buffer ("ordinary alias");
  assert! ( headline_and_body_of (&ordinary, "o") [0] . ends_with (") An ordinary follow"),
            "{}", ordinary );
  let following : String = search_buffer ("followed alias");
  assert! ( headline_and_body_of (&following, "fs") [0] . ends_with (") A secret title"),
            "{}", following );
  Ok (( )) }

//
// The exports
//
// The fixture 'tests/echoed_text/exports/fixtures' has the owned
// skgrepos public and, more private, private. The export root r
// (target "exported", its marker mr) contains f, which follows n's
// title and body, n being homed in private, and l, whose body links to
// f. The export root r2 (target "second", its marker mr2) contains fs,
// which follows s, whose title sits in its section in private, below
// its home in public (overPrivateText). Neither n nor s is in any
// export root.
//

const EXPORT_FIXTURES : &str = "tests/echoed_text/exports/fixtures";

fn exports_fixture (
  name : &str,
) -> Result<Fixture, Box<dyn Error>> {
  fixture_from (EXPORT_FIXTURES, name, &["public", "private"]) }

/// The one message answering an "export to org" request for the
/// skgrepo restriction 'repo_set' into 'output_dir', approving the text
/// of 'approved'.
fn export_response (
  f          : &Fixture,
  repo_set   : &str,
  output_dir : &Path,
  approved   : &[&str],
) -> String {
  let approval : String =
    if approved . is_empty () { String::new () }
    else { format! ( " (approved-overPrivateText-pids {})",
                     approved . iter () . map ( |pid| format! ("\"{}\"", pid) )
                     . collect::<Vec<String>> () . join (" ") ) };
  let (mut stream, read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  handle_export_to_org_request (
    &mut stream, &f . config,
    &format! ( "((request . \"export to org\") (repo-set . \"{}\") (output-dir . \"{}\"){})",
               repo_set, output_dir . display (), approval ));
  drop (stream);
  read_all_lp_messages (&mut BufReader::new (read_end))
    . pop () . expect ("a response") }

/// The text of each file under 'folder', by its path below it.
fn files_under (
  folder : &Path,
) -> Result<BTreeMap<String, String>, Box<dyn Error>> {
  let mut files : BTreeMap<String, String> = BTreeMap::new ();
  if ! folder . exists () { return Ok (files); }
  for entry in fs::read_dir (folder) ? {
    let path : PathBuf = entry ? . path ();
    if path . is_dir () {
      for (below, text) in files_under (&path) ? {
        files . insert ( format! ( "{}/{}", path . file_name () . unwrap () . to_string_lossy (), below ),
                         text ); }}
    else {
      files . insert ( path . file_name () . unwrap () . to_string_lossy () . to_string (),
                       fs::read_to_string (&path) ? ); }}
  Ok (files) }

/// Whether any of 'files' holds 'words', in its name or its text.
fn any_file_holds (
  files : &BTreeMap<String, String>,
  words : &str,
) -> bool {
  files . iter () . any ( |(name, text)| name . contains (words) || text . contains (words) ) }

/// Org export under a skgrepo restriction keeping out n's skgrepo: f's
/// headline is the unreachable-text placeholder, no body, and n's text
/// appears nowhere in the output; l's link to f addresses that
/// headline. With no skgrepo restriction: f's headline and body are
/// n's, and l's link to f addresses n's title, which is f's headline.
/// (fs, which reads overPrivateText, is approved, so that the export
/// goes through.)
#[test]
fn org_export_shows_echoed_text_only_where_its_restriction_reads_it () -> TestResult {
  let f : Fixture = exports_fixture ("echoed-text-org-export") ?;
  let restricted_out : PathBuf = f . dir . path () . join ("out-public");
  let response : String = export_response (&f, "public", &restricted_out, &["s"]);
  let restricted : BTreeMap<String, String> = files_under (&restricted_out) ?;
  let exported : &String = restricted . get ("exported.org")
    . unwrap_or_else ( || panic! ( "no exported.org: {}", response ));
  assert! ( exported . contains ( &format! ( "\n** {}\n** A note linking to the follower\n",
                                             UNREACHABLE_ECHOED_TITLE )),
            "{}", exported );
  assert! ( exported . contains ( &format! ( "It links to [[*{}][the follower]].",
                                             UNREACHABLE_ECHOED_TITLE )),
            "{}", exported );
  assert! ( ! any_file_holds (&restricted, "A private"), "{:?}", restricted );
  let unrestricted_out : PathBuf = f . dir . path () . join ("out-private");
  let response : String = export_response (&f, "private", &unrestricted_out, &[]);
  let unrestricted : BTreeMap<String, String> = files_under (&unrestricted_out) ?;
  let exported : &String = unrestricted . get ("exported.org")
    . unwrap_or_else ( || panic! ( "no exported.org: {}", response ));
  assert! ( exported . contains ( "\n** A private original\nA private body.\n** A note linking" ),
            "{}", exported );
  assert! ( exported . contains ( "It links to [[*A private original][the follower]]." ),
            "{}", exported );
  assert! ( ! any_file_holds (&unrestricted, UNREACHABLE_ECHOED_TITLE), "{:?}", unrestricted );
  Ok (( )) }

/// fs, in an export root, follows s, whose title sits below its home
/// (overPrivateText); s is in no export root. An org export under a
/// skgrepo restriction that shows s's home is challenged, the challenge
/// naming s, and writes nothing; approving s, it writes s's title as
/// fs's headline.
#[test]
fn org_export_through_a_follow_chain_reading_overPrivateText_is_challenged () -> TestResult {
  let f : Fixture = exports_fixture ("echoed-text-org-export-release") ?;
  let out : PathBuf = f . dir . path () . join ("out");
  let challenge : String = export_response (&f, "public", &out, &[]);
  assert! ( challenge . contains ("overPrivateText-telescope-confirmation")
            && challenge . contains ("(pids (s))"), "{}", challenge );
  assert! ( files_under (&out) ? . is_empty () );
  let response : String = export_response (&f, "public", &out, &["s"]);
  let second : String = files_under (&out) ? . get ("second.org") . cloned ()
    . unwrap_or_else ( || panic! ( "no second.org: {}", response ));
  assert! ( second . contains ("\n** A secret title\nThe body of a note whose title is private.\n"),
            "{}", second );
  Ok (( )) }

/// The Obsidian vault of public, f's skgrepo, which reads public's
/// files only: f is headed, and its file named, by the unreachable-text
/// placeholder, and neither n's text nor s's title is anywhere in it.
#[test]
fn an_obsidian_vault_of_a_echoing_follows_skgrepo_holds_no_text_it_echoes () -> TestResult {
  let f : Fixture = exports_fixture ("echoed-text-vault") ?;
  let vault_dir : PathBuf = f . dir . path () . join ("vault");
  export_skgrepo_to_vault (&f . config, &SkgrepoName::from ("public"), &vault_dir) ?;
  let vault : BTreeMap<String, String> = files_under (&vault_dir) ?;
  let (name, text) : (&String, &String) = vault . iter ()
    . find ( |(name, _)| name . starts_with (
      &format! ( "public/{} (f", UNREACHABLE_ECHOED_TITLE )))
    . unwrap_or_else ( || panic! ( "no file named after f's placeholder: {:?}", vault . keys () ));
  assert! ( text . contains ( &format! ( "# {}", UNREACHABLE_ECHOED_TITLE )), "{}: {}", name, text );
  assert! ( ! any_file_holds (&vault, "A private"), "{:?}", vault );
  assert! ( ! any_file_holds (&vault, "secret"), "{:?}", vault );
  Ok (( )) }
