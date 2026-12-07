// The commit of the processed nodes ('docs/diff-view.org', "Stage and
// commit"), each case a scratch fixture built here: its skgrepos, each
// a folder of a gitrepo (several may share one), and its '.skg' files
// at HEAD and in the worktree. Every test asserts what HEAD's tree
// holds, what the git index holds, that the worktree is untouched,
// and which marks are left.

use crate::git_fixture::{Fixture, graph_straddle, save_cleanly};
use crate::git_fixture_helpers::configure_git_user;
use crate::pruned_change_view::common::{all_changes_view, open_all_changes_buffer};

use skg::dbs::init::create_empty_tantivy_index;
use skg::diff_view::change_leaves::{ChangeLeaves, LeafKey, NodeAspect};
use skg::diff_view::processed_summary::ProcessedSummary;
use skg::diff_view::commit_choice::WaitReason;
use skg::graph_straddle::types::GraphStraddle;
use skg::git_ops::changed_skg_paths::{ChangedPathBlobs, ChangedSkgPath, changed_skg_paths_by_stem};
use skg::git_ops::stage_and_commit::{PreparedCommits, commit_prepared, prepare_commits};
use skg::serve::handlers::mark_reply_swaths::{
  MarkedReplySwaths, mark_reply_swaths_processed};
use skg::serve::handlers::stage_and_commit::{
  CommitScope, stage_and_commit, stage_and_commit_response_sexp};
use skg::diff_view::commit::{CommitReport, StageAndCommitAnswer, check_candidate, commit_nodes};
use crate::tracing_capture::{record_tracing, targets_of_events_starting};
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::test_utils::{empty_views_state, cleanup_test_tantivy, graph_handle_from_config, skg_env_from_parts};
use skg::types::env::SkgEnv;
use skg::types::config::{SkgConfig, Skgrepo};
use skg::types::misc::{ID, SkgrepoName};

use git2::{Index, IndexAddOption, ObjectType, Oid, Repository, Signature, Status, StatusOptions, Tree, TreeWalkMode, TreeWalkResult};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

type TestResult = Result<(), Box<dyn Error>>;

/// One '.skg' file of a case: its skgrepo, its node's pid, and its
/// contents at HEAD and in the worktree (None where it is absent).
type CaseFile<'a> = (&'a str, &'a str, Option<&'a str>, Option<&'a str>);

/// The skgrepos 'skgrepos', each '(NAME, FOLDER)', in privacy order;
/// FOLDER's first component is its gitrepo. A skgrepo named 'theirs'
/// is foreign; every other is owned. Each gitrepo commits the
/// files' HEAD contents, then the worktree contents replace them.
fn scratch (
  skgrepos : &[(&str, &str)],
  files    : &[CaseFile],
) -> Result<Fixture, Box<dyn Error>> {
  let root : TempDir = TempDir::new () ?;
  let folder_of : HashMap<&str, PathBuf> = skgrepos . iter ()
    . map ( |(name, folder)| ( *name, root . path () . join (folder) )) . collect ();
  for folder in folder_of . values () { fs::create_dir_all (folder) ?; }
  let write_side = |at_head : bool| -> TestResult {
    for file in files {
      let path : PathBuf = folder_of [file . 0] . join ( format! ("{}.skg", file . 1) );
      match if at_head { file . 2 } else { file . 3 } {
        Some (text) => fs::write (&path, text) ?,
        None => if path . exists () { fs::remove_file (&path) ?; }, }}
    Ok (( )) };
  write_side (true) ?;
  let gitrepos : BTreeSet<PathBuf> = skgrepos . iter ()
    . map ( |(_, folder)| root . path () . join (
      Path::new (folder) . components () . next () . unwrap () ))
    . collect ();
  for gitrepo_path in &gitrepos {
    let gitrepo : Repository = Repository::init (gitrepo_path) ?;
    configure_git_user (&gitrepo);
    let mut index : Index = gitrepo . index () ?;
    index . add_all ( ["*"], IndexAddOption::DEFAULT, None ) ?;
    index . write () ?;
    let tree : Tree = gitrepo . find_tree ( index . write_tree () ? ) ?;
    let signature : Signature = gitrepo . signature () ?;
    gitrepo . commit ( Some ("HEAD"), &signature, &signature, "HEAD", &tree, &[] ) ?; }
  write_side (false) ?;
  let skgrepo_map : HashMap<SkgrepoName, Skgrepo> = skgrepos . iter ()
    . map ( |(name, _)| ( SkgrepoName::from (*name), Skgrepo {
      name : SkgrepoName::from (*name), abbreviation : None,
      path : folder_of [name] . clone (), owned : *name != "theirs" } ))
    . collect ();
  let mut config : SkgConfig = SkgConfig::fromSkgreposAndTantivyFolder (
    skgrepo_map, root . path () . join ("tantivy") . to_str () . unwrap () );
  config . skgrepo_order = skgrepos . iter ()
    . map ( |(name, _)| SkgrepoName::from (*name) ) . collect ();
  config . data_root = root . path () . to_path_buf ();
  let tantivy = create_empty_tantivy_index (&config . tantivy_folder) ?;
  let graph = graph_handle_from_config (&config) ?;
  Ok ( Fixture {
    root,
    skgrepos : skgrepos . iter () . filter ( |(name, _)| *name != "theirs" )
      . map ( |(name, _)| name . to_string () ) . collect (),
    config, tantivy, graph,
    views_state : empty_views_state () } ) }

/// Run 'body' on the 'scratch' fixture, then remove its search index.
fn with_scratch (
  skgrepos : &[(&str, &str)],
  files    : &[CaseFile],
  body     : impl FnOnce (&mut Fixture, &SkgEnv) -> TestResult,
) -> TestResult {
  let mut f : Fixture = scratch (skgrepos, files) ?;
  let env : SkgEnv = skg_env_from_parts (&f . config, &f . tantivy, &f . graph);
  let result : TestResult = body (&mut f, &env);
  cleanup_test_tantivy ( Some (&f . config . tantivy_folder) ) ?;
  result }

const MAIN : &[(&str, &str)] = &[ ("main", "main") ];
const TWO_GITREPOS : &[(&str, &str)] = &[ ("public", "public"), ("private", "private") ];
const ONE_GITREPO  : &[(&str, &str)] = &[ ("public", "g/public"), ("private", "g/private") ];

fn yaml (
  pid      : &str,
  title    : &str,
  contains : &[&str],
) -> String {
  let mut text : String = format! ( "title: {}\npid: {}\n", title, pid );
  if ! contains . is_empty () {
    text . push_str ("contains:\n");
    for member in contains { text . push_str ( &format! ("- {}\n", member) ); }}
  text }

/// Mark processed every leaf the nodes 'pids' record, in 'env''s store.
fn mark_nodes (
  f    : &Fixture,
  env  : &SkgEnv,
  pids : &[&str],
) -> TestResult {
  let straddle : GraphStraddle = graph_straddle (f) ?;
  let leaves : &ChangeLeaves = straddle . change_leaves ();
  let mut store = env . runtime . processed_store . lock () . unwrap ();
  for pid in pids {
    let recorded = leaves . leaves_under ( &ID::from (*pid) );
    assert! ( ! recorded . is_empty (), "{} records no leaf", pid );
    for leaf in recorded { store . mark ( leaf . key . clone (), leaf . fingerprint ); }}
  Ok (( )) }

fn marked_keys (
  env : &SkgEnv,
) -> HashSet<LeafKey> {
  env . runtime . processed_store . lock () . unwrap () . marks . keys () . cloned () . collect () }

fn commit (
  f     : &mut Fixture,
  env   : &SkgEnv,
  scope : CommitScope,
) -> StageAndCommitAnswer {
  let all : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  stage_and_commit ( env, &mut f . views_state, &all, "the message", scope ) }

fn commit_processed (
  f   : &mut Fixture,
  env : &SkgEnv,
) -> StageAndCommitAnswer {
  commit (f, env, CommitScope::ProcessedOnly) }

fn report (
  answer : &StageAndCommitAnswer,
) -> &CommitReport {
  match answer {
    StageAndCommitAnswer::Committed (report) => {
      assert! ( report . errors . is_empty (), "{:?}", report . errors );
      report },
    other => panic! ("expected a commit's report, got {:?}", other), }}

fn gitrepo (
  f      : &Fixture,
  folder : &str,
) -> Result<Repository, Box<dyn Error>> {
  Ok ( Repository::open ( f . root . path () . join (folder) ) ? ) }

/// Every file HEAD's tree holds, by path, with its contents.
fn head_files (
  f      : &Fixture,
  folder : &str,
) -> Result<BTreeMap<String, String>, Box<dyn Error>> {
  let gitrepo : Repository = gitrepo (f, folder) ?;
  let tree : Tree = gitrepo . head () ? . peel_to_tree () ?;
  let mut files : BTreeMap<String, String> = BTreeMap::new ();
  tree . walk ( TreeWalkMode::PreOrder, |root, entry| {
    if entry . kind () == Some (ObjectType::Blob) {
      let blob = gitrepo . find_blob ( entry . id () ) . unwrap ();
      files . insert ( format! ( "{}{}", root, entry . name () . unwrap () ),
                       String::from_utf8_lossy ( blob . content () ) . to_string () ); }
    TreeWalkResult::Ok } ) ?;
  Ok (files) }

/// The paths whose git index entry differs from HEAD.
fn staged_paths (
  f      : &Fixture,
  folder : &str,
) -> Result<Vec<String>, Box<dyn Error>> {
  let gitrepo : Repository = gitrepo (f, folder) ?;
  let head_tree : Tree = gitrepo . head () ? . peel_to_tree () ?;
  Ok ( gitrepo . diff_tree_to_index ( Some (&head_tree), None, None ) ? . deltas ()
       . filter_map ( |delta| delta . new_file () . path () . or ( delta . old_file () . path () )
                      . map ( |path| path . display () . to_string () ))
       . collect () ) }

/// The paths 'git status' reports as differing anywhere, with their status.
fn statuses (
  f      : &Fixture,
  folder : &str,
) -> Result<BTreeMap<String, Status>, Box<dyn Error>> {
  let gitrepo : Repository = gitrepo (f, folder) ?;
  let mut options : StatusOptions = StatusOptions::new ();
  options . include_untracked (true) . recurse_untracked_dirs (true);
  Ok ( gitrepo . statuses ( Some (&mut options) ) ? . iter ()
       . filter ( |entry| entry . status () != Status::CURRENT )
       . map ( |entry| ( entry . path () . unwrap () . to_string (), entry . status () ))
       . collect () ) }

/// Every file under the fixture's root but the gitrepos' and the
/// search index's folders, by path, with its contents.
fn worktree_files (
  f : &Fixture,
) -> Result<BTreeMap<String, String>, Box<dyn Error>> {
  let mut files : BTreeMap<String, String> = BTreeMap::new ();
  let mut folders : Vec<PathBuf> = vec! [ f . root . path () . to_path_buf () ];
  while let Some (folder) = folders . pop () {
    for entry in fs::read_dir (&folder) ? {
      let path : PathBuf = entry ? . path ();
      let name : String = path . file_name () . unwrap () . to_string_lossy () . to_string ();
      if path . is_dir () {
        if name != ".git" && name != "tantivy" { folders . push (path); }
      } else if name . ends_with (".skg") || name . ends_with (".txt") {
        files . insert ( path . strip_prefix ( f . root . path () ) ? . display () . to_string (),
                         fs::read_to_string (&path) ? ); }} }
  Ok (files) }

/// HEAD's files in each of 'folders', and the worktree's files.
fn snapshot (
  f       : &Fixture,
  folders : &[&str],
) -> Result<(Vec<BTreeMap<String, String>>, BTreeMap<String, String>), Box<dyn Error>> {
  Ok (( folders . iter () . map ( |folder| head_files (f, folder) )
        . collect::<Result<_, _>> () ?,
        worktree_files (f) ? )) }

fn waiting_of (
  report : &CommitReport,
) -> Vec<(String, WaitReason, String)> {
  report . waiting . iter ()
    . map ( |(node, _, _)| ( node . pid . 0 . clone (), node . reason, node . waits_for . 0 . clone () ))
    . collect () }

/// Two changed nodes, a fully marked and b marked only in part: a
/// alone goes in, b's file stays modified, and b's mark is kept.
#[test]
fn of_two_changed_nodes_only_the_processed_one_goes_in () -> TestResult {
  let (a_new, b_new) = ( yaml ("a", "a2", &[]), yaml ("b", "b2", &["c"]) );
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&a_new)),
    ("main", "b", Some (&yaml ("b", "b", &[])), Some (&b_new)),
    ("main", "c", Some (&yaml ("c", "c", &[])), Some (&yaml ("c", "c", &[]))), ],
    |f, env| {
      mark_nodes (f, env, &["a"]) ?;
      let b_text : LeafKey = LeafKey::Node { pid : ID::from ("b"), aspect : NodeAspect::Text };
      { let straddle : GraphStraddle = graph_straddle (f) ?;
        let fingerprint : u64 = straddle . change_leaves () . leaf_fingerprint (&b_text) . unwrap ();
        env . runtime . processed_store . lock () . unwrap () . mark ( b_text . clone (), fingerprint ); }
      let worktree : BTreeMap<String, String> = worktree_files (f) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      let report : &CommitReport = report (&answer);
      assert_eq! ( ( report . commits . len (), report . committed_nodes, report . left_nodes ),
                   ( 1, 1, 1 ) );
      assert! ( report . waiting . is_empty () );
      let head : BTreeMap<String, String> = head_files (f, "main") ?;
      assert_eq! ( head ["a.skg"], a_new );
      assert_eq! ( head ["b.skg"], yaml ("b", "b", &[]) );
      assert_eq! ( staged_paths (f, "main") ?, Vec::<String>::new () );
      assert_eq! ( statuses (f, "main") ? . keys () . collect::<Vec<_>> (), vec! ["b.skg"] );
      assert_eq! ( worktree_files (f) ?, worktree );
      assert_eq! ( marked_keys (env), HashSet::from ([ b_text ]) );
      Ok (( )) }) }

/// A new node's untracked file goes in, and its git index entry is the
/// commit's: Git reports nothing.
#[test]
fn a_new_processed_node_alone_goes_in () -> TestResult {
  let n : String = yaml ("n", "n", &[]);
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a", &[]))),
    ("main", "n", None, Some (&n)), ],
    |f, env| {
      mark_nodes (f, env, &["n"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( report (&answer) . committed_nodes, 1 );
      assert_eq! ( head_files (f, "main") ? . get ("n.skg"), Some (&n) );
      assert! ( statuses (f, "main") ? . is_empty (), "{:?}", statuses (f, "main") ? );
      assert! ( marked_keys (env) . is_empty () );
      Ok (( )) }) }

#[test]
fn when_nothing_is_processed_nothing_is_committed () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a2", &[]))), ],
    |f, env| {
      let before = snapshot (f, &["main"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( stage_and_commit_response_sexp (&answer),
                   "((commits ()) (committed-nodes 0) (left-nodes 1) (waiting ()) (unmarkable ()) (errors ()) (warnings ()))" );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      Ok (( )) }) }

#[test]
fn when_nothing_has_changed_nothing_is_committed () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a", &[]))), ],
    |f, env| {
      let before = snapshot (f, &["main"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( stage_and_commit_response_sexp (&answer),
                   "((commits ()) (committed-nodes 0) (left-nodes 0) (waiting ()) (unmarkable ()) (errors ()) (warnings ()))" );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      Ok (( )) }) }

/// m's home moves from public to private; u, unprocessed, changes too.
/// Unmarked, neither of m's files goes in; marked, both do, one commit
/// per skgrepo, and in a shared gitrepo the second's parent is the first.
fn a_home_move_goes_in_whole (
  skgrepos : &[(&str, &str)],
  public   : &str,
  private  : &str,
) -> TestResult {
  let m : String = yaml ("m", "m", &[]);
  with_scratch ( skgrepos, &[
    ("public",  "m", Some (&m), None),
    ("private", "m", None, Some (&m)),
    ("public",  "u", Some (&yaml ("u", "u", &[])), Some (&yaml ("u", "u2", &[]))), ],
    |f, env| {
      let gitrepos : Vec<&str> =
        if public == private { vec! [public] } else { vec! [public, private] };
      let before = snapshot (f, &gitrepos) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (0, 2) );
      assert_eq! ( snapshot (f, &gitrepos) ?, before, "neither of m's files goes in" );
      mark_nodes (f, env, &["m"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      let report : &CommitReport = report (&answer);
      assert_eq! ( ( report . committed_nodes, report . left_nodes ), (1, 1) );
      assert_eq! ( report . commits . iter () . map ( |(skgrepo, _)| skgrepo . to_string () )
                   . collect::<Vec<_>> (), vec! ["public", "private"] );
      let in_public  : String = if public == private { "public/m.skg"  . into () } else { "m.skg" . into () };
      let in_private : String = if public == private { "private/m.skg" . into () } else { "m.skg" . into () };
      assert! ( ! head_files (f, public) ? . contains_key (&in_public) );
      assert_eq! ( head_files (f, private) ? . get (&in_private), Some (&m) );
      let u_path : String = if public == private { "public/u.skg" . into () } else { "u.skg" . into () };
      assert_eq! ( head_files (f, public) ? [&u_path], yaml ("u", "u", &[]) );
      if public == private {
        let gitrepo : Repository = gitrepo (f, public) ?;
        let head = gitrepo . head () ? . peel_to_commit () ?;
        assert_eq! ( head . id (), report . commits [1] . 1 );
        assert_eq! ( head . parent (0) ? . id (), report . commits [0] . 1 ); }
      for gitrepo in &gitrepos {
        assert_eq! ( staged_paths (f, gitrepo) ?, Vec::<String>::new () ); }
      assert_eq! ( worktree_files (f) ?, before . 1 );
      Ok (( )) }) }

#[test]
fn a_home_move_between_two_gitrepos_goes_in_whole () -> TestResult {
  a_home_move_goes_in_whole (TWO_GITREPOS, "public", "private") }

#[test]
fn a_home_move_within_one_gitrepo_goes_in_whole () -> TestResult {
  a_home_move_goes_in_whole (ONE_GITREPO, "g", "g") }

/// r, processed, now contains n, which is new and not processed.
#[test]
fn a_node_naming_a_new_node_that_does_not_go_in_waits () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "r", Some (&yaml ("r", "r", &[])), Some (&yaml ("r", "Plans", &["n"]))),
    ("main", "n", None, Some (&yaml ("n", "Seed order", &[]))), ],
    |f, env| {
      mark_nodes (f, env, &["r"]) ?;
      let marks : HashSet<LeafKey> = marked_keys (env);
      let before = snapshot (f, &["main"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( stage_and_commit_response_sexp (&answer),
                   "((commits ()) (committed-nodes 0) (left-nodes 2) (waiting ((\"r\" \"Plans\" names-new \"n\" \"Seed order\"))) (unmarkable ()) (errors ()) (warnings ()))" );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      assert_eq! ( marked_keys (env), marks, "a waiting node keeps its marks" );
      Ok (( )) }) }

/// d, processed, is deleted; r, which contained it at HEAD and does
/// not now, is not processed.
#[test]
fn a_deleted_node_still_named_at_head_waits () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "r", Some (&yaml ("r", "r", &["d"])), Some (&yaml ("r", "r", &[]))),
    ("main", "d", Some (&yaml ("d", "d", &[])), None), ],
    |f, env| {
      mark_nodes (f, env, &["d"]) ?;
      let before = snapshot (f, &["main"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( waiting_of ( report (&answer) ),
                   vec! [ ("d" . into (), WaitReason::StillNamed, "r" . into ()) ] );
      assert_eq! ( report (&answer) . committed_nodes, 0 );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      Ok (( )) }) }

/// r contains the new n1, which contains the new n2. r and n1 are
/// processed, n2 is not: n1 waits for n2, and so r waits for n1. Once
/// n2 is processed, all three go in.
#[test]
fn a_chain_of_two_waits_and_then_all_go_in () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "r",  Some (&yaml ("r", "r", &[])), Some (&yaml ("r", "r", &["n1"]))),
    ("main", "n1", None, Some (&yaml ("n1", "n1", &["n2"]))),
    ("main", "n2", None, Some (&yaml ("n2", "n2", &[]))), ],
    |f, env| {
      mark_nodes (f, env, &["r", "n1"]) ?;
      let before = snapshot (f, &["main"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( waiting_of ( report (&answer) ), vec! [
        ("n1" . into (), WaitReason::NamesNew, "n2" . into ()),
        ("r"  . into (), WaitReason::NamesNew, "n1" . into ()) ] );
      assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (0, 3) );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      mark_nodes (f, env, &["n2"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (3, 0) );
      assert_eq! ( head_files (f, "main") ?, before . 1 . iter ()
                   . map ( |(path, text)| ( path . trim_start_matches ("main/") . to_string (), text . clone () ))
                   . collect () );
      assert! ( statuses (f, "main") ? . is_empty () );
      assert! ( marked_keys (env) . is_empty () );
      Ok (( )) }) }

/// acq acquired acqd: acq gained acqd as an extra ID, acqd is deleted,
/// and c, whose file is unchanged, still lists acqd, which now
/// resolves to acq.
fn merge_files () -> Vec<(String, Option<String>, Option<String>)> {
  vec! [
    ( "acq" . into (), Some ( yaml ("acq", "acq", &[]) ),
      Some ( "title: acq\npid: acq\nextra_ids:\n- acqd\n" . into () )),
    ( "acqd" . into (), Some ( yaml ("acqd", "acqd", &[]) ), None ),
    ( "c" . into (), Some ( yaml ("c", "c", &["acqd"]) ), Some ( yaml ("c", "c", &["acqd"]) )), ] }

fn with_merge (
  body : impl FnOnce (&mut Fixture, &SkgEnv) -> TestResult,
) -> TestResult {
  let files = merge_files ();
  let case : Vec<CaseFile> = files . iter ()
    . map ( |(pid, head, worktree)| ( "main", pid . as_str (), head . as_deref (), worktree . as_deref () ))
    . collect ();
  with_scratch (MAIN, &case, body) }

#[test]
fn a_merge_with_one_part_unprocessed_waits_whole () -> TestResult {
  with_merge ( |f, env| {
    mark_nodes (f, env, &["acq", "c"]) ?;
    let before = snapshot (f, &["main"]) ?;
    let answer : StageAndCommitAnswer = commit_processed (f, env);
    assert_eq! ( waiting_of ( report (&answer) ), vec! [
      ("acq" . into (), WaitReason::Merge, "acqd" . into ()),
      ("c"   . into (), WaitReason::Merge, "acqd" . into ()) ] );
    assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (0, 3) );
    assert_eq! ( snapshot (f, &["main"]) ?, before );
    Ok (( )) }) }

/// The only unprocessed part is c, whose file is unchanged: none of
/// the merge goes in, and 'left-nodes' counts c.
#[test]
fn a_merge_whose_unprocessed_part_is_an_unchanged_container_waits_whole () -> TestResult {
  with_merge ( |f, env| {
    mark_nodes (f, env, &["acq", "acqd"]) ?;
    let before = snapshot (f, &["main"]) ?;
    let answer : StageAndCommitAnswer = commit_processed (f, env);
    assert_eq! ( waiting_of ( report (&answer) ), vec! [
      ("acq"  . into (), WaitReason::Merge, "c" . into ()),
      ("acqd" . into (), WaitReason::Merge, "c" . into ()) ] );
    assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (0, 3) );
    assert_eq! ( snapshot (f, &["main"]) ?, before );
    Ok (( )) }) }

#[test]
fn a_merge_wholly_processed_goes_in () -> TestResult {
  with_merge ( |f, env| {
    mark_nodes (f, env, &["acq", "acqd", "c"]) ?;
    let answer : StageAndCommitAnswer = commit_processed (f, env);
    assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (3, 0) );
    let head : BTreeMap<String, String> = head_files (f, "main") ?;
    assert! ( ! head . contains_key ("acqd.skg") );
    assert! ( head ["acq.skg"] . contains ("acqd") );
    assert! ( statuses (f, "main") ? . is_empty () );
    assert! ( marked_keys (env) . is_empty () );
    Ok (( )) }) }

/// At HEAD r follows n. In the worktree r no longer does, and n
/// contains r. Only n is processed: committing it alone would leave n
/// containing a note that follows it, so validation refuses, and nothing
/// goes in.
#[test]
fn a_commit_leaving_a_note_containing_its_follower_is_refused () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "n", Some (&yaml ("n", "n", &[])), Some (&yaml ("n", "n", &["r"]))),
    ("main", "r", Some ("title: r\npid: r\nfollows:\n- n\n"), Some (&yaml ("r", "r", &[]))), ],
    |f, env| {
      mark_nodes (f, env, &["n"]) ?;
      let marks : HashSet<LeafKey> = marked_keys (env);
      let before = snapshot (f, &["main"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert! ( matches! ( &answer, StageAndCommitAnswer::Refused (e)
                           if e . starts_with ("Nothing was committed: the commit would not validate:")
                              && e . contains ("node n contains node r, which follows it") ),
                "{:?}", answer );
      assert_eq! ( stage_and_commit_response_sexp (&answer) . matches ("(errors (") . count (), 1 );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      assert_eq! ( staged_paths (f, "main") ?, Vec::<String>::new () );
      assert_eq! ( marked_keys (env), marks );
      Ok (( )) }) }

/// A file staged by hand before a commit of the processed is neither
/// committed nor unstaged.
#[test]
fn an_entry_already_staged_is_neither_committed_nor_unstaged () -> TestResult {
  let a_new : String = yaml ("a", "a2", &[]);
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&a_new)), ],
    |f, env| {
      fs::write ( f . root . path () . join ("main/notes.txt"), "staged by hand\n" ) ?;
      { let gitrepo : Repository = gitrepo (f, "main") ?;
        let mut index : Index = gitrepo . index () ?;
        index . add_path ( Path::new ("notes.txt") ) ?;
        index . write () ?; }
      mark_nodes (f, env, &["a"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( report (&answer) . committed_nodes, 1 );
      let head : BTreeMap<String, String> = head_files (f, "main") ?;
      assert_eq! ( head ["a.skg"], a_new );
      assert! ( ! head . contains_key ("notes.txt") );
      assert_eq! ( staged_paths (f, "main") ?, vec! [ "notes.txt" . to_string () ] );
      Ok (( )) }) }

/// The check before committing ('check_candidate'), forced to
/// expect a's changes left when a goes in: nothing is committed.
#[test]
fn a_mismatch_in_the_check_commits_nothing () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a2", &[]))), ],
    |f, env| {
      let before = snapshot (f, &["main"]) ?;
      let straddle : GraphStraddle = graph_straddle (f) ?;
      let a : BTreeSet<ID> = BTreeSet::from ([ ID::from ("a") ]);
      let paths_by_stem = changed_skg_paths_by_stem (&f . config) ?;
      let answer : StageAndCommitAnswer = commit_nodes (
        &f . config, &straddle, &paths_by_stem, &a, &a, &[], &[], &BTreeSet::new (),
        "the message" );
      assert! ( matches! ( &answer, StageAndCommitAnswer::Refused (e)
                           if e . starts_with ("Nothing was committed: the commit would not leave exactly the changes of the nodes left out.") ),
                "{:?}", answer );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      assert_eq! ( staged_paths (f, "main") ?, Vec::<String>::new () );
      let _ = env;
      Ok (( )) }) }

/// x's alias moves from its public section to a private one, and
/// nothing else changes. That is x's other changes, a leaf like any
/// other: unmarked, a commit of the processed leaves x out as it leaves
/// out any node not processed; marked, it takes both of x's files.
#[test]
fn an_alias_moved_between_sections_goes_in_once_marked () -> TestResult {
  let public_x : String = yaml ("x", "x", &[]);
  let private_x : &str = "aliases:\n- al\npid: x\n";
  with_scratch ( TWO_GITREPOS, &[
    ("public",  "x", Some ("title: x\naliases:\n- al\npid: x\n"), Some (&public_x)),
    ("private", "x", None, Some (private_x)),
    ("public",  "k", Some (&yaml ("k", "k", &[])), Some (&yaml ("k", "k", &[]))), ],
    |f, env| {
      let before = snapshot (f, &["public", "private"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( stage_and_commit_response_sexp (&answer),
                   "((commits ()) (committed-nodes 0) (left-nodes 1) (waiting ()) (unmarkable ()) (errors ()) (warnings ()))" );
      assert_eq! ( snapshot (f, &["public", "private"]) ?, before );
      mark_nodes (f, env, &["x"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( report (&answer) . committed_nodes, 1, "{:?}", answer );
      assert_eq! ( head_files (f, "public") ? ["x.skg"], public_x );
      assert_eq! ( head_files (f, "private") ? . get ("x.skg") . map ( String::as_str ), Some (private_x) );
      assert! ( statuses (f, "public") ? . is_empty () && statuses (f, "private") ? . is_empty () );
      Ok (( )) }) }

/// The pids of the nodes a commit left out because one of their files
/// is not what skg writes for them, each with its words.
fn unmarkable_of (
  report : &CommitReport,
) -> Vec<String> {
  report . unmarkable . iter () . map ( |(pid, _)| pid . 0 . clone () ) . collect () }

/// Each node below changed in a way only its other-changes leaf
/// records, and, marked, goes in with a, whose only change is its
/// title: h's text moved from its private section up to its public
/// home (a Hoist); s lost its attribution; r's content was reordered;
/// t's title changed and its attribution did too. k's file changed
/// only in its formatting, which the graph does not see, and u's title
/// changed, which is marked, and its file is formatted otherwise than
/// skg writes it: no mark covers those, so a commit of the processed
/// leaves them out and names them, and a commit of everything takes
/// them.
#[test]
fn marked_other_changes_go_in_and_formatting_waits_for_everything () -> TestResult {
  let attributed = |pid : &str, title : &str| -> String {
    format! ( "title: {}\npid: {}\nattribution:\n  original: o\n  skgrepo: theirs\n", title, pid ) };
  with_scratch ( TWO_GITREPOS, &[
    ("public",  "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a2", &[]))),
    ("public",  "h", Some ("aliases:\n- h\npid: h\n"), Some ("title: h\naliases:\n- h\npid: h\n")),
    ("private", "h", Some ("title: h\npid: h\n"), None),
    ("public",  "s", Some (&attributed ("s", "s")), Some (&yaml ("s", "s", &[]))),
    ("public",  "r", Some (&yaml ("r", "r", &["a", "k"])), Some (&yaml ("r", "r", &["k", "a"]))),
    ("public",  "t", Some (&attributed ("t", "t")), Some (&yaml ("t", "t2", &[]))),
    ("public",  "k", Some (&yaml ("k", "k", &[])), Some ("pid: k\ntitle: k\n")),
    ("public",  "u", Some (&yaml ("u", "u", &[])), Some ("pid: u\ntitle: u2\n")), ],
    |f, env| {
      mark_nodes (f, env, &["a", "h", "s", "r", "t", "u"]) ?;
      let before = snapshot (f, &["private"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      let left : &CommitReport = report (&answer);
      assert_eq! ( ( left . committed_nodes, left . left_nodes ), (5, 2), "{:?}", left );
      assert_eq! ( unmarkable_of (left), vec! [ "k", "u" ] );
      assert! ( stage_and_commit_response_sexp (&answer) . contains (
        "(unmarkable ((\"k\" \"k\" (\"its file changed in a way the diff view does not show (formatting, say)\"))" ),
        "{}", stage_and_commit_response_sexp (&answer) );
      assert_eq! ( statuses (f, "public") ? . keys () . collect::<Vec<_>> (),
                   vec! [ "k.skg", "u.skg" ] );
      assert_ne! ( snapshot (f, &["private"]) ?, before, "h's private section is gone" );
      let answer : StageAndCommitAnswer =
        commit (f, env, CommitScope::Everything { confirmed : true });
      assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (2, 0),
                   "{:?}", answer );
      assert! ( statuses (f, "public") ? . is_empty () && statuses (f, "private") ? . is_empty () );
      Ok (( )) }) }

/// A note that echoes its followee's text is written as skg writes it,
/// so a commit of the processed takes it once marked, rather than
/// leaving it out as one whose file holds more than its node: f, which
/// echoes its title and body, gained a member; e's title became
/// followed.
#[test]
fn a_changed_echoing_follow_goes_in_once_marked () -> TestResult {
  let following : &str = "echoes:\n- title\n- body\npid: f\nfollows:\n- n\n";
  let following_with_a_member : &str =
    "echoes:\n- title\n- body\npid: f\ncontains:\n- k\nfollows:\n- n\n";
  with_scratch ( MAIN, &[
    ("main", "n", Some (&yaml ("n", "n", &[])), Some (&yaml ("n", "n", &[]))),
    ("main", "k", Some (&yaml ("k", "k", &[])), Some (&yaml ("k", "k", &[]))),
    ("main", "f", Some (following), Some (following_with_a_member)),
    ("main", "e", Some ("title: e\npid: e\nfollows:\n- n\n"),
                  Some ("echoes:\n- title\npid: e\nfollows:\n- n\n")), ],
    |f, env| {
      mark_nodes (f, env, &["f", "e"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      let committed : &CommitReport = report (&answer);
      assert_eq! ( ( committed . committed_nodes, committed . left_nodes ), (2, 0),
                   "{:?}", committed );
      assert! ( unmarkable_of (committed) . is_empty (), "{:?}", committed );
      assert_eq! ( head_files (f, "main") ? ["f.skg"], following_with_a_member );
      assert! ( statuses (f, "main") ? . is_empty () );
      Ok (( )) }) }

/// Without '(processed-only . t)': while a changed node is not
/// processed the request asks; confirmed, it commits every changed
/// node, and a file staged by hand is neither committed nor unstaged.
#[test]
fn the_request_without_the_field_asks_then_commits_every_changed_node () -> TestResult {
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a2", &[]))),
    ("main", "b", Some (&yaml ("b", "b", &[])), Some (&yaml ("b", "b2", &[]))),
    ("main", "n", None, Some (&yaml ("n", "n", &[]))), ],
    |f, env| {
      fs::write ( f . root . path () . join ("main/notes.txt"), "staged by hand\n" ) ?;
      { let gitrepo : Repository = gitrepo (f, "main") ?;
        let mut index : Index = gitrepo . index () ?;
        index . add_path ( Path::new ("notes.txt") ) ?;
        index . write () ?; }
      mark_nodes (f, env, &["a"]) ?;
      let before = snapshot (f, &["main"]) ?;
      let answer : StageAndCommitAnswer = commit (f, env, CommitScope::Everything { confirmed : false });
      assert_eq! ( stage_and_commit_response_sexp (&answer),
                   "((needs-confirmation . t) (processed-summary (processed 1) (changed 3) (foreign 0) (order-only 0) (waiting 0) (notEditable 0)) (errors ()) (warnings ()))" );
      assert_eq! ( snapshot (f, &["main"]) ?, before );
      let answer : StageAndCommitAnswer = commit (f, env, CommitScope::Everything { confirmed : true });
      let report : &CommitReport = report (&answer);
      assert_eq! ( ( report . committed_nodes, report . left_nodes, report . waiting . len () ), (3, 0, 0) );
      let head : BTreeMap<String, String> = head_files (f, "main") ?;
      assert_eq! ( head . keys () . collect::<Vec<_>> (), vec! ["a.skg", "b.skg", "n.skg"] );
      assert_eq! ( staged_paths (f, "main") ?, vec! [ "notes.txt" . to_string () ] );
      assert_eq! ( statuses (f, "main") ? . keys () . collect::<Vec<_>> (), vec! ["notes.txt"] );
      assert! ( marked_keys (env) . is_empty () );
      Ok (( )) }) }

/// A save of the diff view counts nodes: t, retitled in its public
/// section and gaining a member in its private one, is one changed
/// node; r, processed, names the new n, which is not, so r waits.
#[test]
fn a_save_of_the_diff_view_counts_nodes () -> TestResult {
  with_scratch ( TWO_GITREPOS, &[
    ("public",  "t", Some (&yaml ("t", "t", &[])), Some (&yaml ("t", "t2", &[]))),
    ("private", "t", None, Some ("pid: t\ncontains:\n- k\n")),
    ("public",  "k", Some (&yaml ("k", "k", &[])), Some (&yaml ("k", "k", &[]))),
    ("public",  "r", Some (&yaml ("r", "r", &[])), Some (&yaml ("r", "r", &["n"]))),
    ("public",  "n", None, Some (&yaml ("n", "n", &[]))), ],
    |f, env| {
      mark_nodes (f, env, &["r"]) ?;
      env . runtime . processed_store . lock () . unwrap ()
        . save ( &f . config . processed_marks_path () ) ?;
      let buffer : String = open_all_changes_buffer (f) ?;
      let summary : ProcessedSummary =
        save_cleanly (f, &all_changes_view (), &buffer) ? . processed_summary
        . expect ("a save of the diff view reports the summary") . summary;
      assert_eq! ( summary, ProcessedSummary {
        processed_nodes : 1, changed_nodes : 3, foreign_changed_nodes : 0,
        order_only_nodes : 0, waiting_nodes : 1 } );
      Ok (( )) }) }

/// With 'core.autocrlf' set, k's worktree file differs from HEAD's
/// blob only in line endings, which Git's filters undo: k has not
/// changed, so only a goes in.
#[test]
fn line_endings_git_normalizes_are_no_change () -> TestResult {
  let a_new : String = yaml ("a", "a2", &[]);
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&a_new)),
    ("main", "k", Some (&yaml ("k", "k", &[])), Some ("title: k\r\npid: k\r\n")), ],
    |f, env| {
      gitrepo (f, "main") ? . config () ? . set_bool ("core.autocrlf", true) ?;
      mark_nodes (f, env, &["a"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (1, 0) );
      let head : BTreeMap<String, String> = head_files (f, "main") ?;
      assert_eq! ( head ["a.skg"], a_new );
      assert_eq! ( head ["k.skg"], yaml ("k", "k", &[]) );
      Ok (( )) }) }

/// The live graph reads a '.skg' file the gitrepo ignores, so its node
/// is a changed node like any other, and goes in when processed.
#[test]
fn a_new_node_whose_file_git_ignores_goes_in () -> TestResult {
  let n : String = yaml ("n", "n", &[]);
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a", &[]))),
    ("main", "n", None, Some (&n)), ],
    |f, env| {
      fs::write ( f . root . path () . join ("main/.gitignore"), "n.skg\n" ) ?;
      mark_nodes (f, env, &["n"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( report (&answer) . committed_nodes, 1 );
      assert_eq! ( head_files (f, "main") ? . get ("n.skg"), Some (&n) );
      Ok (( )) }) }

/// The live graph reads only a skgrepo's own folder, so a '.skg' file
/// in a subfolder (a backup, say) is no node and never goes in.
#[test]
fn a_skg_file_in_a_subfolder_is_left_alone () -> TestResult {
  let a_new : String = yaml ("a", "a2", &[]);
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&a_new)), ],
    |f, env| {
      fs::create_dir_all ( f . root . path () . join ("main/old") ) ?;
      fs::write ( f . root . path () . join ("main/old/a.skg"), yaml ("a", "a backup", &[]) ) ?;
      fs::write ( f . root . path () . join ("main/old/z.skg"), yaml ("z", "z", &[]) ) ?;
      mark_nodes (f, env, &["a"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( report (&answer) . committed_nodes, 1 );
      assert_eq! ( head_files (f, "main") ? . keys () . collect::<Vec<_>> (), vec! ["a.skg"] );
      Ok (( )) }) }

/// When a gitrepo's HEAD moves after the commits were prepared, no
/// commit is made in any gitrepo, not even in one prepared before it.
#[test]
fn a_head_moved_after_preparing_commits_nothing_anywhere () -> TestResult {
  with_scratch ( TWO_GITREPOS, &[
    ("public",  "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a2", &[]))),
    ("private", "b", Some (&yaml ("b", "b", &[])), Some (&yaml ("b", "b2", &[]))), ],
    |f, _env| {
      let paths : Vec<ChangedSkgPath> = changed_skg_paths_by_stem (&f . config) ?
        . into_values () . flatten () . collect ();
      let prepared : PreparedCommits = prepare_commits (&f . config, &paths) ?;
      assert_eq! ( prepared . commits . len (), 2 );
      { let private : Repository = gitrepo (f, "private") ?;
        let head = private . head () ? . peel_to_commit () ?;
        let signature : Signature = private . signature () ?;
        let mut builder = private . treebuilder ( Some ( &head . tree () ? )) ?;
        builder . insert ( "elsewhere.txt", private . blob (b"elsewhere\n") ?, 0o100644 ) ?;
        let tree : Tree = private . find_tree ( builder . write () ? ) ?;
        private . commit ( Some ("HEAD"), &signature, &signature, "elsewhere",
                           &tree, &[ &head ] ) ?; }
      let public_head = gitrepo (f, "public") ? . head () ? . peel_to_commit () ? . id ();
      let (commits, errors) = commit_prepared (&prepared, "the message");
      assert! ( commits . is_empty (), "{:?}", commits );
      assert! ( errors . len () == 1 && errors [0] . starts_with ("Nothing was committed: skgrepo private"),
                "{:?}", errors );
      assert_eq! ( gitrepo (f, "public") ? . head () ? . peel_to_commit () ? . id (), public_head );
      Ok (( )) }) }

/// A merge waits unprocessed, and f, in the foreign skgrepo theirs,
/// lists the acquiree's ID, so f records leaves no commit can take.
/// They hold nothing back: a, processed, goes in, and the check
/// compares only what owned skgrepos record.
#[test]
fn a_foreign_lister_of_a_pending_merge_holds_nothing_back () -> TestResult {
  let a_new : String = yaml ("a", "a2", &[]);
  let f : String = yaml ("f", "f", &["acqd"]);
  with_scratch ( &[ ("main", "main"), ("theirs", "theirs") ], &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&a_new)),
    ("main", "acq", Some (&yaml ("acq", "acq", &[])), Some ("title: acq\npid: acq\nextra_ids:\n- acqd\n")),
    ("main", "acqd", Some (&yaml ("acqd", "acqd", &[])), None),
    ("theirs", "f", Some (&f), Some (&f)), ],
    |f, env| {
      mark_nodes (f, env, &["a"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( ( report (&answer) . committed_nodes, report (&answer) . left_nodes ), (1, 2) );
      assert_eq! ( head_files (f, "main") ? ["a.skg"], a_new );
      Ok (( )) }) }

/// g is foreign, homed in theirs. A new file in main holding a section
/// of g is an illegal edit, which the graph sets apart: it is no
/// change of any owned node, and never goes in, though a, processed,
/// does.
#[test]
fn a_section_of_a_foreign_node_in_an_owned_skgrepo_never_goes_in () -> TestResult {
  let a_new : String = yaml ("a", "a2", &[]);
  let g : String = yaml ("g", "g", &[]);
  with_scratch ( &[ ("main", "main"), ("theirs", "theirs") ], &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&a_new)),
    ("main", "g", None, Some ("pid: g\ncontains:\n- a\n")),
    ("theirs", "g", Some (&g), Some (&g)), ],
    |f, env| {
      mark_nodes (f, env, &["a"]) ?;
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( report (&answer) . committed_nodes, 1, "{:?}", answer );
      assert_eq! ( head_files (f, "main") ? . keys () . collect::<Vec<_>> (), vec! ["a.skg"] );
      Ok (( )) }) }

/// The check before committing ('check_candidate'), given b's new
/// content, c, but not c's new file: it refuses, naming the node b
/// would name that the commit lacks, and logs that under the target
/// it had before it moved to 'server/diff_view/commit.rs'.
#[test]
fn a_candidate_naming_a_node_it_lacks_logs_under_stage_and_commit () -> TestResult {
  record_tracing ();
  with_scratch ( MAIN, &[
    ("main", "b", Some (&yaml ("b", "b", &[])), Some (&yaml ("b", "b", &["c"]))),
    ("main", "c", None, Some (&yaml ("c", "c", &[]))), ],
    |f, _env| {
      let straddle : GraphStraddle = graph_straddle (f) ?;
      let paths : Vec<ChangedSkgPath> = changed_skg_paths_by_stem (&f . config) ?
        . remove (&ID::from ("b")) . expect ("b's file changed");
      let prepared : PreparedCommits = prepare_commits (&f . config, &paths) ?;
      let refusal : String = check_candidate (
        &f . config, &straddle, &prepared,
        &BTreeSet::from ([ ID::from ("c") ]) ) . unwrap_err ();
      assert! ( refusal . starts_with ("Nothing was committed: the commit would leave b naming c, which it lacks."),
                "{}", refusal );
      assert_eq! (
        targets_of_events_starting ("a commit of processed nodes would name nodes it lacks"),
        vec! [ "skg::serve::handlers::stage_and_commit" . to_string () ] );
      Ok (( )) }) }

/// As 'a_mismatch_in_the_check_commits_nothing': the refusal is logged
/// under the target it had before it moved to
/// 'server/diff_view/commit.rs'.
#[test]
fn a_mismatch_in_the_check_logs_under_stage_and_commit () -> TestResult {
  record_tracing ();
  with_scratch ( MAIN, &[
    ("main", "a", Some (&yaml ("a", "a", &[])), Some (&yaml ("a", "a2", &[]))), ],
    |f, _env| {
      let straddle : GraphStraddle = graph_straddle (f) ?;
      let a : BTreeSet<ID> = BTreeSet::from ([ ID::from ("a") ]);
      let paths_by_stem = changed_skg_paths_by_stem (&f . config) ?;
      let answer : StageAndCommitAnswer = commit_nodes (
        &f . config, &straddle, &paths_by_stem, &a, &a, &[], &[], &BTreeSet::new (),
        "the message" );
      assert! ( matches! ( &answer, StageAndCommitAnswer::Refused (_) ), "{:?}", answer );
      assert_eq! (
        targets_of_events_starting ("a commit would not leave exactly the changes of the nodes left out"),
        vec! [ "skg::serve::handlers::stage_and_commit" . to_string () ] );
      Ok (( )) }) }

/// 'ChangedPathBlobs' gives each changed path the blob HEAD holds for
/// it and the blob of its worktree file, None where that side lacks
/// the file, for two skgrepos that are folders of one gitrepo (so that
/// a path's key holds its skgrepo's folder): a changed, n new and d
/// deleted in the public one, p changed in the private one. It reads
/// each gitrepo once, so a second question about a path is answered
/// as the first was; and a blob's text is what HEAD holds.
#[test]
fn the_blobs_of_changed_paths_are_those_of_head_and_the_worktree () -> TestResult {
  let text = |title : &str, pid : &str| -> String { yaml (pid, title, &[]) };
  with_scratch ( ONE_GITREPO, &[
    ("public",  "a", Some (&text ("a", "a")), Some (&text ("a2", "a"))),
    ("public",  "n", None,                    Some (&text ("n", "n"))),
    ("public",  "d", Some (&text ("d", "d")), None),
    ("private", "p", Some (&text ("p", "p")), Some (&text ("p2", "p"))), ],
    |f, _env| {
      let blob_of = |text : &str| -> Oid {
        Oid::hash_object ( ObjectType::Blob, text . as_bytes () ) . unwrap () };
      let paths_by_stem : BTreeMap<ID, Vec<ChangedSkgPath>> =
        changed_skg_paths_by_stem (&f . config) ?;
      let mut blobs : ChangedPathBlobs = ChangedPathBlobs::new (&f . config);
      let mut asked = |pid : &str| -> Result<(Option<Oid>, Option<Oid>), String> {
        let paths : &Vec<ChangedSkgPath> = &paths_by_stem [ &ID::from (pid) ];
        assert_eq! ( paths . len (), 1, "{:?}", paths );
        blobs . at_head_and_in_worktree (&paths [0]) };
      for _ in 0 .. 2 {
        assert_eq! ( asked ("a") ?, ( Some ( blob_of (&text ("a", "a")) ),
                                      Some ( blob_of (&text ("a2", "a")) )));
        assert_eq! ( asked ("n") ?, ( None, Some ( blob_of (&text ("n", "n")) )));
        assert_eq! ( asked ("d") ?, ( Some ( blob_of (&text ("d", "d")) ), None ));
        assert_eq! ( asked ("p") ?, ( Some ( blob_of (&text ("p", "p")) ),
                                      Some ( blob_of (&text ("p2", "p")) ))); }
      assert_eq! ( blobs . text ( &SkgrepoName::from ("public"), blob_of (&text ("a", "a")) ) ?,
                   text ("a", "a") );
      assert! ( blobs . at_head_and_in_worktree ( &ChangedSkgPath {
        skgrepo : SkgrepoName::from ("absent"), path : PathBuf::from ("x.skg"),
        in_worktree : true } ) . is_err () );
      Ok (( )) }) }

/// 'yaml', with a 'follows' list.
fn yaml_following (
  pid      : &str,
  title    : &str,
  contains : &[&str],
  follows  : &[&str],
) -> String {
  let mut text : String = yaml (pid, title, contains);
  text . push_str ("follows:\n");
  for followee in follows { text . push_str ( &format! ("- {}\n", followee) ); }
  text }

fn mark_reply_swaths (
  f        : &mut Fixture,
  env      : &SkgEnv,
  follower : &str,
  followee : &str,
) -> Result<MarkedReplySwaths, String> {
  let all : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  mark_reply_swaths_processed (
    env, &mut f . views_state, &all,
    &SkgrepoName::from (follower), &SkgrepoName::from (followee) ) }

/// Of public's new notes, r follows their t, and contains the new c,
/// which contains the new d and the old o; e, also new, follows
/// nothing; private's new p follows t too. Marking the reply swaths
/// from public to theirs marks r, c and d, whole, and nothing else;
/// the commit of the processed then takes those three alone. Marking
/// again marks nothing new.
#[test]
fn the_reply_swaths_from_one_skgrepo_to_another_are_marked_and_go_in () -> TestResult {
  let skgrepos : &[(&str, &str)] =
    &[ ("public", "public"), ("private", "private"), ("theirs", "theirs") ];
  let t : String = yaml ("t", "their note", &[]);
  let o : String = yaml ("o", "old", &[]);
  with_scratch ( skgrepos, &[
    ("theirs",  "t", Some (&t), Some (&t)),
    ("public",  "o", Some (&o), Some (&o)),
    ("public",  "r", None, Some (&yaml_following ("r", "a reply", &["c"], &["t"]))),
    ("public",  "c", None, Some (&yaml ("c", "in the reply", &["d", "o"]))),
    ("public",  "d", None, Some (&yaml ("d", "deeper", &[]))),
    ("public",  "e", None, Some (&yaml ("e", "no reply", &[]))),
    ("private", "p", None, Some (&yaml_following ("p", "a private reply", &[], &["t"]))), ],
    |f, env| {
      let marked : MarkedReplySwaths =
        mark_reply_swaths (f, env, "public", "theirs") ?;
      assert_eq! ( (marked . replies, marked . nodes), (1, 3) );
      assert! ( marked . warnings . is_empty (), "{:?}", marked . warnings );
      let straddle : GraphStraddle = graph_straddle (f) ?;
      let expected : HashSet<LeafKey> = [ "r", "c", "d" ] . iter ()
        . flat_map ( |pid| straddle . change_leaves () . leaves_under ( &ID::from (*pid) ))
        . map ( |leaf| leaf . key . clone () )
        . collect ();
      assert_eq! ( marked . marked, expected . len () );
      assert_eq! ( marked_keys (env), expected );
      assert_eq! ( marked . summary . processed_nodes, 3 );
      let again : MarkedReplySwaths =
        mark_reply_swaths (f, env, "public", "theirs") ?;
      assert_eq! ( (again . replies, again . nodes, again . marked), (1, 3, 0) );
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      assert_eq! ( report (&answer) . committed_nodes, 3 );
      let head : BTreeMap<String, String> = head_files (f, "public") ?;
      assert_eq! ( head . keys () . collect::<Vec<_>> (),
                   vec! [ "c.skg", "d.skg", "o.skg", "r.skg" ] );
      assert! ( ! head_files (f, "private") ? . contains_key ("p.skg") );
      Ok (( )) }) }

/// No reply: a warning, and nothing marked. An unknown skgrepo, or a
/// foreign one for the replies, is refused.
#[test]
fn marking_reply_swaths_without_replies_warns_and_a_bad_skgrepo_is_refused () -> TestResult {
  let skgrepos : &[(&str, &str)] = &[ ("public", "public"), ("theirs", "theirs") ];
  let t : String = yaml ("t", "their note", &[]);
  with_scratch ( skgrepos, &[
    ("theirs", "t", Some (&t), Some (&t)),
    ("public", "e", None, Some (&yaml ("e", "no reply", &[]))), ],
    |f, env| {
      let marked : MarkedReplySwaths =
        mark_reply_swaths (f, env, "public", "theirs") ?;
      assert_eq! ( (marked . replies, marked . nodes, marked . marked), (0, 0, 0) );
      assert_eq! ( marked . warnings,
                   vec! [ "No new note homed in public follows a note homed in theirs."
                          . to_string () ] );
      assert! ( marked_keys (env) . is_empty () );
      assert_eq! ( mark_reply_swaths (f, env, "public", "nowhere") . unwrap_err (),
                   "No skgrepo is named nowhere." );
      assert_eq! ( mark_reply_swaths (f, env, "theirs", "public") . unwrap_err (),
                   "theirs is not yours, so nothing in it is new." );
      Ok (( )) }) }

/// A swath keeps to the replies' skgrepo: public's new reply r
/// contains the new c, which contains public's new d and private's new
/// q, which contains public's new z. r, c and d are marked; q is not,
/// nor is z, reached only through q. c records its 'contains' of q,
/// marked, so the commit of the processed holds c back until q goes
/// in, and r, which contains c, with it; d goes in.
#[test]
fn a_reply_swath_keeps_to_the_replies_skgrepo () -> TestResult {
  let skgrepos : &[(&str, &str)] =
    &[ ("public", "public"), ("private", "private"), ("theirs", "theirs") ];
  let t : String = yaml ("t", "their note", &[]);
  with_scratch ( skgrepos, &[
    ("theirs",  "t", Some (&t), Some (&t)),
    ("public",  "r", None, Some (&yaml_following ("r", "a reply", &["c"], &["t"]))),
    ("public",  "c", None, Some (&yaml ("c", "in the reply", &["d", "q"]))),
    ("public",  "d", None, Some (&yaml ("d", "public, deeper", &[]))),
    ("private", "q", None, Some (&yaml ("q", "private, deeper", &["z"]))),
    ("public",  "z", None, Some (&yaml ("z", "public, under private", &[]))), ],
    |f, env| {
      let marked : MarkedReplySwaths =
        mark_reply_swaths (f, env, "public", "theirs") ?;
      assert_eq! ( (marked . replies, marked . nodes), (1, 3) );
      let straddle : GraphStraddle = graph_straddle (f) ?;
      let leaves_of = |pids : &[&str]| -> HashSet<LeafKey> {
        pids . iter ()
          . flat_map ( |pid| straddle . change_leaves () . leaves_under ( &ID::from (*pid) ))
          . map ( |leaf| leaf . key . clone () )
          . collect () };
      assert_eq! ( marked_keys (env), leaves_of (&[ "r", "c", "d" ]) );
      assert! ( marked_keys (env) . is_disjoint ( &leaves_of (&[ "q", "z" ]) ));
      let answer : StageAndCommitAnswer = commit_processed (f, env);
      let report : &CommitReport = report (&answer);
      assert_eq! ( report . committed_nodes, 1 );
      assert_eq! ( head_files (f, "public") ? . keys () . collect::<Vec<_>> (),
                   vec! [ "d.skg" ] );
      let waiting : Vec<String> = waiting_of (report) . into_iter ()
        . map ( |(pid, _, _)| pid ) . collect ();
      assert_eq! ( waiting, vec! [ "c", "r" ] );
      Ok (( )) }) }
