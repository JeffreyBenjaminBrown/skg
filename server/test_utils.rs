//! Helpers for the tests in 'tests/' and the unit tests, not called by
//! the server: test stores and their cleanup ('run_with_test_stores',
//! 'run_with_shared_test_stores', and 'TestStoreGuard' in 'guard.rs'), test configs
//! ('load_config_with_overrides'), saving and rendering a buffer as a
//! client would ('save_from_a_new_connection', 'save_and_rerender',
//! 'single_root_view', 'multi_root_view'), comparing viewnode trees,
//! and reading the server's length-prefixed messages ('read_lp_message').

mod guard;
pub use guard::TestStoreGuard;

use crate::dbs::filesystem::multiple_nodes::{
  read_all_skg_files_from_skgrepos,
  read_all_skg_files_from_skgrepos_collecting_violations};
use crate::dbs::filesystem::not_nodes::{
  config_from_file_before_checking_paths,
  read_foreign_manifests_into_config,
  validate_skgrepo_paths_creating_owned_ones_if_needed};

use crate::dbs::filesystem::one_node::graphnode_from_gnid;
use crate::dbs::init::{create_empty_tantivy_index, empty_in_ram_tantivy_index};
use crate::dbs::in_rust_graph::{InRustGraph, InRustGraphHandle, new_handle};
use crate::dbs::tantivy::search::{SearchOptions, search_index};
use crate::types::env::{SkgEnv, new_mutation_gate};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::refresh::{Truth, Walk, refresh_content_viewforest};
use crate::refresh::chain::draw_containerward_chain;
use crate::refresh::mode::RefreshMode;
use crate::update_buffer::{multi_root_view_via_runtime, stub_of_fresh_content_view};
use crate::save::update_graph_minus_nodeMerges;
use crate::from_text::buffer_to_viewnodes::add_missing_info::IdResolution;
use crate::from_text::buffer_to_viewnodes::uninterpreted::{headline_to_triple, HeadlineInfo, org_to_viewforest};
use crate::org_to_text::viewforest_to_string;
use crate::serve::ViewsState;
use crate::serve::handlers::save_buffer::{
  ClientViewSnapshot,
  SaveApprovals,
  update_from_and_rerender_buffer,
  update_from_and_rerender_buffer_with_approvals,
  update_from_and_rerender_buffer_with_approvals_or_preview,
};
use crate::serve::handlers::save_buffer::response::SaveResponse;
use crate::from_text::buffer_to_viewnodes::viewnode_metadata::{MetadataKind, ViewnodeMetadata};
use crate::types::tree::forest::ViewForest;
use crate::types::views_state::{OpenViews, Perspective, ViewforestId, ViewnodeIdRecord};
use crate::types::config::{SkgConfig, Skgrepo};
use crate::types::misc::{
  MSV, ID, TantivyIndex, SkgrepoName, rel_partners_at_relRepo, rel_partners_at_relRepo_msv, RelPartner};
use crate::types::save::{DeleteNode, NodeInstruction, SaveNode};
use crate::types::nodes::complete::{EchoedFields, Graphnode, empty_graphnode};
use crate::types::viewnode::{ Viewnode, ViewnodeKind };
use crate::types::viewnode::{Vognode};

use ego_tree::{NodeId, NodeRef, Tree};
use futures::FutureExt;
use futures::executor::block_on;
use std::any::Any;
use std::collections::{BTreeSet, HashMap};
use std::error::Error;
use std::fs;
use std::io::{BufReader, ErrorKind};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::future::Future;
use std::panic::{AssertUnwindSafe, resume_unwind};
use std::path::{Path, PathBuf};
use std::pin::Pin;
use std::sync::Arc;
use std::thread::sleep;
use std::time::Duration;
use tantivy::{DocAddress, Searcher, TantivyDocument};
use tantivy::schema::document::Value;


/// Run tests with automatic database setup and cleanup.
///
/// This helper function encapsulates the common pattern of:
/// 1. Copying fixtures to a temp directory (so saves don't corrupt originals)
/// 2. Setting up a Tantivy index
/// 3. Running test functions
/// 4. Cleaning up the database, search index, and temp fixtures
///
/// The test_fn closure receives references to SkgConfig and TantivyIndex
/// and can run multiple test functions sequentially. The index lives in
/// 'tantivy_folder' with the process ID appended
/// ('index_folder_for_this_process').
///
/// Example:
/// ```
/// #[test]
/// fn my_test() -> Result<(), Box<dyn Error>> {
///   run_with_test_stores(
///     "skg-test-my-test",
///     "tests/my_test/fixtures",
///     "/tmp/tantivy-test-my-test",
///     |config, tantivy| Box::pin(async move {
///       test_function_1(config, tantivy).await?;
///       test_function_2(config, tantivy).await?;
///       Ok(())
///     } )) }
/// ```
pub fn run_with_test_stores<F>(
  test_name: &str,
  fixtures_folder: &str,
  tantivy_folder: &str,
  test_fn: F,
) -> Result<(), Box<dyn Error>>
where
  F: for<'a>
  FnOnce(&'a SkgConfig, &'a mut TantivyIndex)
         -> Pin<Box<dyn Future<Output = Result
                               <(), Box<dyn Error>>> + 'a>>,
{
  let _groups_lock : std::sync::MutexGuard<()> =
    // Serializes against other store tests in this process (see
    // TEST_STORE_GROUPS_MUTEX): under plain 'cargo test' a binary's
    // tests share one process, and tests can race on shared temporary paths
    // and the Tantivy background writer -- the historical flake family.
    // Uncontended under nextest.
    TEST_STORE_GROUPS_MUTEX . lock ()
    . unwrap_or_else ( |poisoned| poisoned . into_inner () );
  let temp_fixtures : PathBuf =
    // Copy fixtures to temp so saves don't corrupt originals
    temp_fixtures_folder (test_name);
  remove_test_dir (&temp_fixtures) ?;
  copy_dir_all(
    &PathBuf::from (fixtures_folder),
    &temp_fixtures)?;
  let index_folder : PathBuf =
    index_folder_for_this_process (tantivy_folder);
  let result : Result<(), Box<dyn Error>> = block_on(async {
    let (config, mut tantivy) : (SkgConfig, TantivyIndex)
      = setup_test_tantivy(
          test_name,
          temp_fixtures . to_str() . unwrap(),
          index_folder . to_str () . unwrap () )?;
    let mut guard : TestStoreGuard = TestStoreGuard::new (
      test_name, Some ( config . tantivy_folder . clone () ));
    let test_result : Result<Result<(), Box<dyn Error>>,
                             Box<dyn Any + Send>> =
      AssertUnwindSafe ( test_fn (&config, &mut tantivy) )
      . catch_unwind () . await;
    drop (tantivy); // before its folder goes
    let cleanup_result : Result<(), Box<dyn Error>> =
      cleanup_test_tantivy ( Some (&config . tantivy_folder) );
    guard . disarm ();
    test_result_after_cleanup (test_result, cleanup_result, &temp_fixtures) } );
  result
}

/// 'path' with this process's ID appended: the one spelling of a
/// test's temporary folder. The process ID keeps two processes running
/// a test of the same name (nextest beside a plain 'cargo test', say)
/// out of each other's way.
pub fn path_for_this_process (
  path : &str,
) -> PathBuf {
  PathBuf::from ( format! ( "{}-{}", path, std::process::id () )) }

/// Where a test copies its fixtures, so that saves don't corrupt
/// the originals ('path_for_this_process').
fn temp_fixtures_folder (
  test_name : &str,
) -> PathBuf {
  path_for_this_process ( &format! ( "/tmp/{}-fixtures", test_name )) }

/// Where a test keeps its search index: the folder it names
/// ('path_for_this_process'), so that two processes running one test
/// never share an index.
pub fn index_folder_for_this_process (
  tantivy_folder : &str,
) -> PathBuf {
  path_for_this_process (tantivy_folder) }

/// A test's own search-index folder, at
/// 'index_folder_for_this_process', removed when the value drops. A
/// test declares it before the index, so that the index drops first.
pub struct IndexFolderForThisProcess {
  pub path : PathBuf,
}

impl IndexFolderForThisProcess {
  pub fn new (
    tantivy_folder : &str,
  ) -> IndexFolderForThisProcess {
    IndexFolderForThisProcess {
      path : index_folder_for_this_process (tantivy_folder) }}
}

impl Drop for IndexFolderForThisProcess {
  fn drop (&mut self) {
    if let Err (e) = cleanup_test_tantivy ( Some (&self . path) ) {
      tracing::error! (
        "IndexFolderForThisProcess: removing {} failed: {}",
        self . path . display (), e); }}
}

/// Remove a test's temporary directory, if it exists.
/// PITFALL: Tantivy's meta-file watcher thread outlives the index
/// it watches by up to one poll, and a reload it starts then
/// creates a lock file in the index's folder. A removal racing it
/// fails with "Directory not empty"; one retry after a short wait
/// clears it.
pub fn remove_test_dir (
  dir : &Path,
) -> Result<(), Box<dyn Error>> {
  if ! dir . exists () { return Ok (( )); }
  match fs::remove_dir_all (dir) {
    Ok (()) => Ok (( )),
    Err (e) if e . kind () == ErrorKind::DirectoryNotEmpty => {
      sleep ( Duration::from_millis (50) );
      fs::remove_dir_all (dir) ?;
      Ok (( )) },
    Err (e) => Err ( Box::new (e) ), }}

/// A test's result once its stores are cleaned up and its fixture
/// copy 'temp_fixtures' removed: a cleanup error fails a test that
/// passed, and a panic resumes after both, so that a failing test
/// leaves no fixture copy behind.
fn test_result_after_cleanup (
  test_result    : Result<Result<(), Box<dyn Error>>,
                          Box<dyn Any + Send>>,
  cleanup_result : Result<(), Box<dyn Error>>,
  temp_fixtures  : &Path,
) -> Result<(), Box<dyn Error>> {
  let removal_result : Result<(), Box<dyn Error>> =
    remove_test_dir (temp_fixtures);
  match test_result {
    Ok (inner) => { cleanup_result ?; removal_result ?; inner },
    Err (panic_payload) => {
      for e in [cleanup_result . err (), removal_result . err ()]
        . into_iter () . flatten () {
        tracing::error! ("Cleanup error after test panic: {}", e); }
      resume_unwind (panic_payload) }, }}

/// Serializes store-using tests (shared groups and the per-test
/// run_with_test_stores family) within one process. Under nextest every
/// test is its own process, so this is uncontended there; under
/// plain 'cargo test' (threads in one process) it keeps tests from racing on
/// shared temporary paths and the Tantivy background writer.
static TEST_STORE_GROUPS_MUTEX : std::sync::Mutex<()> =
  std::sync::Mutex::new (( ));

/// One fixture workspace, shared by a whole group of
/// sequential sub-tests. 'reset' restores a pristine state between
/// sub-tests by wiping the data in place (~10ms) instead of
/// deleting and recreating the fixture stores (~250ms).
pub struct SharedStoreSession {
  pub test_name    : String,
  temp_fixtures  : PathBuf, // where reset() copies each sub-test's fixtures, so saves don't corrupt originals
  tantivy_folder : PathBuf,
  pub config     : SkgConfig,
  pub tantivy    : TantivyIndex,
}

impl SharedStoreSession {
  /// Restore a pristine state for the next sub-test: wipe all data,
  /// copy `fixtures_folder` to the temp dir, point a config at it,
  /// repopulate, fresh Tantivy index. If the fixtures contain a
  /// 'skgconfig.toml' (multi-repo setups), that config is loaded
  /// from the temp copy; otherwise a single-repo ("main") config
  /// is built around the copy. The shared session object survives;
  /// its graph snapshot and Tantivy index are replaced.
  /// `subtest_name` is printed so a failing group identifies which
  /// sub-test died (libtest replays captured stdout on failure).
  pub fn reset (
    &mut self,
    subtest_name    : &str,
    fixtures_folder : &str,
  ) -> Result<(), Box<dyn Error>> {
    self . reset_with_fixture_prep (
      subtest_name, fixtures_folder, |_| Ok (( )) ) }

  /// Like 'reset', but runs `prep` on the temp fixture copy before
  /// the config is loaded and the graph snapshot populated -- for
  /// sub-tests whose fixtures need mutation that the graph snapshot must
  /// reflect (e.g. git-initializing a skgrepo and leaving a
  /// worktree-vs-HEAD diff).
  pub fn reset_with_fixture_prep<P> (
    &mut self,
    subtest_name    : &str,
    fixtures_folder : &str,
    prep            : P,
  ) -> Result<(), Box<dyn Error>>
  where
    P : FnOnce (&Path) -> Result<(), Box<dyn Error>>,
  {
    println! ("-- sub-test: {}", subtest_name);
    remove_test_dir (&self . temp_fixtures) ?;
    copy_dir_all (
      Path::new (fixtures_folder),
      &self . temp_fixtures ) ?;
    prep ( &self . temp_fixtures ) ?;
    self . config = {
      let copied_config : PathBuf =
        self . temp_fixtures . join ("skgconfig.toml");
      if copied_config . exists () {
        let mut config : SkgConfig = load_config_with_overrides (
          copied_config . to_str () . unwrap (),
          Some ( &self . test_name ), &[] ) ?;
        config . tantivy_folder = self . tantivy_folder . clone ();
        config
      } else {
        main_skgrepo_config (&self . temp_fixtures, &self . tantivy_folder) }};
    self . wipe_then_repopulate () }

  /// Like 'reset', but loads a (possibly multi-repo) config from a
  /// TOML file, reading fixtures in place.
  pub fn reset_from_config (
    &mut self,
    subtest_name : &str,
    config_path  : &str,
  ) -> Result<(), Box<dyn Error>> {
    println! ("-- sub-test: {}", subtest_name);
    self . config = load_config_with_overrides (
      config_path, Some ( &self . test_name ), &[] ) ?;
    self . config . tantivy_folder =
      self . tantivy_folder . clone ();
    self . wipe_then_repopulate () }

  fn wipe_then_repopulate (
    &mut self,
  ) -> Result<(), Box<dyn Error>> {
    crate::dbs::tantivy::background_writer::wait_for_tantivy_writes_idle ();
    self . tantivy = // drops the old index before its folder goes
      empty_in_ram_tantivy_index () ?;
    remove_test_dir (&self . tantivy_folder) ?;
    self . tantivy = create_empty_tantivy_index (
      &self . tantivy_folder ) ?;
    Ok (( )) }
}

/// Run a group of sub-tests against one shared fixture workspace.
/// The test_fn
/// should call 'session.reset' (or 'session.reset_from_config')
/// before each sub-test. Cleanup mirrors 'run_with_test_stores':
/// panic-safe via TestStoreGuard + catch_unwind.
pub fn run_with_shared_test_stores<F> (
  test_name : &str,
  test_fn : F,
) -> Result<(), Box<dyn Error>>
where
  F: for<'a>
  FnOnce(&'a mut SharedStoreSession)
         -> Pin<Box<dyn Future<Output = Result
                               <(), Box<dyn Error>>> + 'a>>,
{
  let _groups_lock : std::sync::MutexGuard<()> =
    TEST_STORE_GROUPS_MUTEX . lock ()
    . unwrap_or_else ( |poisoned| poisoned . into_inner () );
  let temp_fixtures : PathBuf =
    temp_fixtures_folder (test_name);
  let tantivy_folder : PathBuf =
    index_folder_for_this_process (
      &format! ( "/tmp/tantivy-test-{}", test_name ));
  let result : Result<(), Box<dyn Error>> = block_on ( async {
    let mut session : SharedStoreSession = SharedStoreSession {
      test_name        : test_name . to_string (),
      temp_fixtures  : temp_fixtures . clone (),
      tantivy_folder : tantivy_folder . clone (),
      config         : // placeholder; every sub-test runs after a reset, which overwrites it
        SkgConfig::fromSkgreposAndTantivyFolder (
          HashMap::new (),
          tantivy_folder . to_str () . unwrap () ),
      tantivy        : // placeholder, in RAM, so no file watcher races the first reset
        empty_in_ram_tantivy_index () ?, };
    let mut guard : TestStoreGuard = TestStoreGuard::new (
      test_name, Some ( tantivy_folder . clone () ));
    let test_result : Result<Result<(), Box<dyn Error>>,
                             Box<dyn Any + Send>> =
      AssertUnwindSafe ( test_fn (&mut session) )
      . catch_unwind () . await;
    drop (session); // and its index, before its folder goes
    let cleanup_result : Result<(), Box<dyn Error>> =
      cleanup_test_tantivy (Some (&tantivy_folder)) ;
    guard . disarm ();
    test_result_after_cleanup (test_result, cleanup_result, &temp_fixtures) } );
  result }

/// Resets a 'SharedStoreSession' for a sub-test, naming the sub-test
/// after the function it then calls, so the name is written once.
///   reset_then_run_subtest! (s . reset (FIXTURES),
///                            f (&s . config) . await);
/// is exactly
///   s . reset ("f", FIXTURES) ?;
///   f (&s . config) . await ?;
/// The reset may be any 'SharedStoreSession' reset whose first
/// argument is the sub-test's name.
#[macro_export]
macro_rules! reset_then_run_subtest {
  ( $session:ident . $reset:ident ( $($reset_arg:expr),+ $(,)? ),
    $subtest:ident ( $($subtest_arg:tt)* ) $($after_call:tt)* ) => {
    $session . $reset ( stringify! ($subtest), $($reset_arg),+ ) ?;
    $subtest ( $($subtest_arg)* ) $($after_call)* ?; };
}

/// Whether 'text', parsed over 'graph' and refreshed again by
/// 'refresh' and rendered, comes back as it was: the fixpoint of the
/// refresh. Err says how not. The refresh's unit tests
/// ('tests/refresh/mod.rs') and the sweeps over the fixtures
/// ('tests/idempotence.rs') each pass their own refresh.
pub fn refresh_reaches_fixpoint<R> (
  text    : &str,
  graph   : &InRustGraph,
  refresh : R,
) -> Result<(), String>
where
  R : FnOnce (&mut ViewForest, &mut ViewnodeIdRecord)
              -> Result<(), Box<dyn Error>>,
{
  let (mut forest, errors, _warnings, _supplied) =
    org_to_viewforest (text, IdResolution::ThroughGraph (graph))
    . map_err ( |e| format! ("the parse failed: {}", e) ) ?;
  if ! errors . is_empty () {
    return Err ( format! ( "the parse refused it: {:?}\n{}", errors, text )); }
  let mut record : ViewnodeIdRecord = ViewnodeIdRecord::of_viewforest (&forest);
  refresh (&mut forest, &mut record)
    . map_err ( |e| format! ("the second refresh failed: {}", e) ) ?;
  let again : String = viewforest_to_string (&forest)
    . map_err ( |e| format! ("the render failed: {}", e) ) ?;
  if again != text {
    return Err ( format! ( "changed:\n--- first ---\n{}--- second ---\n{}",
                           text, again )); }
  Ok (( )) }

/// Recursively copy a directory and its contents.
pub fn copy_dir_all(src: &Path, dst: &Path) -> Result<(), Box<dyn Error>> {
  fs::create_dir_all (dst)?;
  for entry in fs::read_dir (src)? {
    let entry : fs::DirEntry = entry?;
    let ty : fs::FileType = entry . file_type()?;
    let src_path : PathBuf = entry . path();
    let dst_path : PathBuf = dst . join(entry . file_name());
    if ty . is_dir() {
      copy_dir_all(&src_path, &dst_path)?;
    } else {
      fs::copy(&src_path, &dst_path)?;
    }
  }
  Ok(())
}

/// Build an in-Rust graph handle preloaded from the test config's
/// fixtures on disk.
pub fn graph_handle_from_config (
  config : &SkgConfig,
) -> Result<InRustGraphHandle, Box<dyn Error>> {
  Ok ( new_handle ( graph_from_config (config) ? )) }

/// Build an in-Rust graph from the test config's fixtures on disk.
pub fn graph_from_config (
  config : &SkgConfig,
) -> Result<InRustGraph, Box<dyn Error>> {
  let (nodes, violations) =
    read_all_skg_files_from_skgrepos_collecting_violations (config) ?;
  let mut graph : InRustGraph = InRustGraph::from_graphnodes (&nodes);
  graph . record_illegal_edits (&violations);
  Ok (graph) }

/// A connected pair of TCP streams on the loopback interface, for a
/// test that hands a handler a stream and reads what it sent.
/// Returns (write_end, read_end). The write_end is passed
/// to 'update_from_and_rerender_buffer'; the read_end can
/// be used to read streamed collateral-view messages.
pub fn mk_test_tcp_stream_pair ()
  -> (TcpStream, TcpStream)
{ let listener : TcpListener =
    TcpListener::bind ("127.0.0.1:0") . unwrap ();
  let addr : SocketAddr =
    listener . local_addr () . unwrap ();
  let write_end : TcpStream =
    TcpStream::connect (addr) . unwrap ();
  let (read_end, _) =
    listener . accept () . unwrap ();
  (write_end, read_end) }

/// The views state of a connection that has opened no view and drawn
/// no diff view.
pub fn empty_views_state () -> ViewsState {
  ViewsState {
    open_views     : OpenViews::new (),
    graph_straddle : None,
    heralds        : Default::default (), }}

/// Bundle a test's existing handles into a 'SkgEnv'.
pub fn skg_env_from_parts (
  config        : &SkgConfig,
  tantivy_index : &TantivyIndex,
  graph         : &InRustGraphHandle,
) -> SkgEnv {
  SkgEnv::new_with_graph_handle (
    config . clone (), graph . clone (), tantivy_index . clone () ) }

/// Test shim around 'update_from_and_rerender_buffer' that accepts
/// the four DB handles separately, builds a 'SkgEnv', and calls the
/// underlying function. Lets pre-SkgEnv test code continue to pass
/// '(driver, config, tantivy, graph)' tuples without change.
///
/// PITFALL: a SkgEnv field swap inside the call (e.g. a save's
/// rebuild path replacing 'tantivy_index') will not propagate back
/// out to the test's '&mut TantivyIndex' since the env clones the
/// index. Production paths that swap the index are not exercised
/// by these tests, so this is fine in practice.
pub async fn update_from_and_rerender_buffer_test (
  stream                      : &mut std::net::TcpStream,
  org_buffer_text             : &str,
  config                      : &SkgConfig,
  tantivy_index               : &TantivyIndex,
  graph                       : &InRustGraphHandle,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                 : &mut ViewsState,
) -> Result<SaveResponse, Box<dyn Error>> {
  // Auto-approve follows: a test driving the save directly is exercising
  // the skgsave-commit path. The follow-confirmation (nothing-committed) path has its
  // own shim below.
  update_from_and_rerender_buffer_with_follow_approval_test (
    stream, org_buffer_text, config, tantivy_index, graph,
    viewforest_id_from_request_result, views_state,
    /* approved_follows = */ true ) . await }

/// 'update_from_and_rerender_buffer_test' over a stream pair of its
/// own, whose read end nobody reads: for a test that wants the
/// response, not the messages (collateral views, the lock's
/// release) the save streams before it.
pub async fn save_ignoring_streamed_messages (
  org_buffer_text             : &str,
  config                      : &SkgConfig,
  tantivy_index               : &TantivyIndex,
  graph                       : &InRustGraphHandle,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                 : &mut ViewsState,
) -> Result<SaveResponse, Box<dyn Error>> {
  let (mut stream, _read_end) : (TcpStream, TcpStream) =
    mk_test_tcp_stream_pair ();
  update_from_and_rerender_buffer_test (
    &mut stream, org_buffer_text, config, tantivy_index, graph,
    viewforest_id_from_request_result, views_state ) . await }

/// Save 'org_buffer_text' as a client saves a view the server drew:
/// carrying 'baseline', the text the server last drew for it, with no
/// skgrepo restriction, the followers approved iff 'approved_follows', and
/// as a preview iff 'preview'. The response; the messages the save
/// streams before it (collateral views, the lock's release) are
/// ignored.
pub async fn save_with_baseline_ignoring_streamed_messages (
  org_buffer_text                   : &str,
  baseline                          : &str,
  config                            : &SkgConfig,
  tantivy_index                     : &TantivyIndex,
  graph                             : &InRustGraphHandle,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                       : &mut ViewsState,
  approved_follows                    : bool,
  preview                           : bool,
) -> Result<SaveResponse, Box<dyn Error>> {
  let (mut stream, _read_end) : (TcpStream, TcpStream) =
    mk_test_tcp_stream_pair ();
  let mut env : SkgEnv =
    skg_env_from_parts (config, tantivy_index, graph);
  update_from_and_rerender_buffer_with_approvals_or_preview (
    &mut stream, org_buffer_text, baseline, &mut env,
    viewforest_id_from_request_result, views_state,
    &SkgrepoRestriction::unrestricted (config),
    &SaveApprovals { approved_follows, .. SaveApprovals::default () },
    &[], None, Perspective::RootHomes, preview ) . await }

/// 'update_from_and_rerender_buffer_test' over a stream pair of its
/// own, returning the response and every message the save streamed
/// before it (collateral views, the lock's release), in order.
pub async fn save_and_read_streamed_messages (
  org_buffer_text             : &str,
  config                      : &SkgConfig,
  tantivy_index               : &TantivyIndex,
  graph                       : &InRustGraphHandle,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                 : &mut ViewsState,
) -> Result<(SaveResponse, Vec<String>), Box<dyn Error>> {
  let (mut stream, read_end) : (TcpStream, TcpStream) =
    mk_test_tcp_stream_pair ();
  let response : SaveResponse =
    update_from_and_rerender_buffer_test (
      &mut stream, org_buffer_text, config, tantivy_index, graph,
      viewforest_id_from_request_result, views_state ) . await ?;
  drop (stream); // so that reading the stream ends
  let messages : Vec<String> =
    read_all_lp_messages ( &mut BufReader::new (read_end) );
  Ok (( response, messages )) }

/// 'save_ignoring_streamed_messages' as the first request of a
/// connection that has opened no view, over a graph read from the
/// config's fixtures on disk; the save names no view.
pub async fn save_from_a_new_connection (
  buffer  : &str,
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<SaveResponse, Box<dyn Error>> {
  let graph : InRustGraphHandle =
    graph_handle_from_config (config) ?;
  let mut views_state : ViewsState = empty_views_state ();
  save_ignoring_streamed_messages (
    buffer, config, tantivy, &graph,
    &Err ( String::new () ), &mut views_state ) . await }

/// Save 'buffer' through the full pipeline, as a client's save of a
/// view no other buffer shares, and return the rerendered saved view.
/// The save must succeed without errors.
pub async fn save_and_rerender (
  buffer  : &str,
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<String, Box<dyn Error>> {
  let response : SaveResponse =
    save_from_a_new_connection (buffer, config, tantivy) . await ?;
  assert! ( response . errors . is_empty (),
    "save must not error; got: {:?}", response . errors );
  Ok ( response . saved_view ) }

/// Save, through the save's graph update (which checks the follow
/// rules), the node 'pid' as disk has it but with 'followees' appended
/// to its 'follows' list, each recorded at its home: how a test makes an owned
/// note follow another without drawing a buffer.
pub async fn save_added_follows (
  pid     : &ID,
  followees : &[ID],
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let graph : InRustGraphHandle =
    graph_handle_from_config (config) ?;
  let mut node : Graphnode = graphnode_from_gnid (config, pid) ?;
  let mut members : Vec<RelPartner<ID>> =
    node . follows . or_default () . to_vec ();
  members . extend ( rel_partners_at_relRepo (
    &node . home_skgrepo, followees . to_vec () ));
  node . follows = MSV::Specified (members);
  update_graph_minus_nodeMerges (
    vec! [ NodeInstruction::Save (SaveNode (node)) ], &[],
    config . clone (), tantivy, &graph, &new_mutation_gate () ) . await ?;
  Ok (( )) }

/// Drive the full prepared-save conflict path with explicit buffer snapshots.
pub async fn update_from_and_rerender_buffer_with_snapshots_test (
  stream                      : &mut std::net::TcpStream,
  org_buffer_text             : &str,
  config                      : &SkgConfig,
  tantivy_index               : &TantivyIndex,
  graph                       : &InRustGraphHandle,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                 : &mut ViewsState,
  other_views                 : &[ClientViewSnapshot],
) -> Result<SaveResponse, Box<dyn Error>> {
  let mut env : SkgEnv =
    skg_env_from_parts (config, tantivy_index, graph);
  update_from_and_rerender_buffer_with_approvals (
    stream, org_buffer_text,
    "", // the empty baseline: a hand-written buffer was drawn by no server, and an empty baseline writes nothing
    &mut env,
    viewforest_id_from_request_result, views_state,
    &SkgrepoRestriction::unrestricted (config),
    &SaveApprovals { approved_follows : true, .. SaveApprovals::default () },
    other_views, None, Perspective::RootHomes ) . await
}

/// Send 'org_buffer_text' as a save with '(preview . "true")': the
/// answer says what the save would hide, and nothing is written.
pub async fn save_preview_test (
  stream                      : &mut std::net::TcpStream,
  org_buffer_text             : &str,
  config                      : &SkgConfig,
  tantivy_index               : &TantivyIndex,
  graph                       : &InRustGraphHandle,
  views_state                 : &mut ViewsState,
) -> Result<SaveResponse, Box<dyn Error>> {
  let mut env : SkgEnv =
    skg_env_from_parts (config, tantivy_index, graph);
  update_from_and_rerender_buffer_with_approvals_or_preview (
    stream, org_buffer_text, "", &mut env, &Err ( String::new () ),
    views_state, &SkgrepoRestriction::unrestricted (config),
    &SaveApprovals::default (), &[], None,
    Perspective::RootHomes, true ) . await }

/// As 'update_from_and_rerender_buffer_test', but lets the test choose
/// whether followers are approved -- pass false to exercise the
/// follow-confirmation (nothing-skgsave-committed) path.
pub async fn update_from_and_rerender_buffer_with_follow_approval_test (
  stream                      : &mut std::net::TcpStream,
  org_buffer_text             : &str,
  config                      : &SkgConfig,
  tantivy_index               : &TantivyIndex,
  graph                       : &InRustGraphHandle,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                 : &mut ViewsState,
  approved_follows              : bool,
) -> Result<SaveResponse, Box<dyn Error>> {
  // No user-set clone skgrepos: every follower's skgrepo resolves by
  // inference-else-default.
  update_from_and_rerender_buffer_with_follow_skgrepos_test (
    stream, org_buffer_text, config, tantivy_index, graph,
    viewforest_id_from_request_result, views_state,
    approved_follows, &HashMap::new () ) . await }

/// As 'update_from_and_rerender_buffer_with_follow_approval_test', but also
/// lets the test supply the per-follow clone skgrepos (keyed by N's pid)
/// the user would have chosen in the confirmation buffer -- exercising
/// the 'follow-repos' transport without an Emacs client.
pub async fn update_from_and_rerender_buffer_with_follow_skgrepos_test (
  stream                      : &mut std::net::TcpStream,
  org_buffer_text             : &str,
  config                      : &SkgConfig,
  tantivy_index               : &TantivyIndex,
  graph                       : &InRustGraphHandle,
  viewforest_id_from_request_result : &Result<ViewforestId, String>,
  views_state                 : &mut ViewsState,
  approved_follows              : bool,
  follow_skgrepos               : &HashMap<ID, SkgrepoName>,
) -> Result<SaveResponse, Box<dyn Error>> {
  let mut env : SkgEnv =
    skg_env_from_parts (config, tantivy_index, graph);
  update_from_and_rerender_buffer (
    stream,
    org_buffer_text,
    &mut env,
    viewforest_id_from_request_result,
    views_state,
    &SkgrepoRestriction::unrestricted (config),
    approved_follows,
    follow_skgrepos ) . await }

/// Move NODE to REPO: set its home AND retag every relationship
/// member and alias to that skgrepo. Under the historical
/// relation-partner work, the invariant was relRepo == home, so any
/// test that reassigns a node's skgrepo must go through this, or the
/// telescope write would emit sections at the old skgrepo. The real
/// repo-move rule (which member relRepos follow a home skgrepo move) is
/// the save's ('docs/glossary.org', "stranded relationship, strandeds").
pub fn set_skgrepo_retagging_relRepos (
  node    : &mut Graphnode,
  skgrepo : &SkgrepoName,
) {
  node . home_skgrepo = skgrepo . clone ();
  for m in node . contains . iter_mut () {
    m . relRepo = skgrepo . clone (); }
  let retag_msv = |msv : &mut MSV<RelPartner<ID>>| {
    if let MSV::Specified (v) = msv {
      for m in v . iter_mut () {
        m . relRepo = skgrepo . clone (); }} };
  retag_msv ( &mut node . follows );
  retag_msv ( &mut node . hides );
  if let MSV::Specified (v) = &mut node . aliases {
    for m in v . iter_mut () {
      m . relRepo = skgrepo . clone (); }} }

/// The node that a save instruction among 'instructions' saves under
/// 'gnid'. Panics if none does.
pub fn saved_node_by_gnid<'a> (
  instructions : &'a [NodeInstruction],
  gnid         : &str,
) -> &'a Graphnode {
  opt_saved_node_by_gnid (instructions, gnid)
    . unwrap_or_else ( || panic! ("SaveNode not found: {}", gnid) ) }

/// The node that a save instruction among 'instructions' saves under
/// 'gnid', if any does.
pub fn opt_saved_node_by_gnid<'a> (
  instructions : &'a [NodeInstruction],
  gnid         : &str,
) -> Option<&'a Graphnode> {
  for instruction in instructions {
    if let NodeInstruction::Save (SaveNode (node)) = instruction {
      if node . pid == ID::from (gnid) {
        return Some (node); }}}
  None }

/// The pid of each node that 'instructions' saves, in order; deletes
/// are skipped ('instruction_gnids' includes them).
pub fn save_gnids (
  instructions : &[NodeInstruction],
) -> Vec<ID> {
  instructions . iter () . filter_map ( |instruction| match instruction {
    NodeInstruction::Save (SaveNode (node)) => Some (node . pid . clone ()),
    NodeInstruction::Delete (_) => None,
  }) . collect () }

/// The gnid of each node that 'instructions' saves or deletes, in
/// order.
pub fn instruction_gnids (
  instructions : &[NodeInstruction],
) -> Vec<ID> {
  instructions . iter () . map ( |instruction| match instruction {
    NodeInstruction::Save (SaveNode (node)) => node . pid . clone (),
    NodeInstruction::Delete (DeleteNode { gnid, .. }) => gnid . clone (),
  }) . collect () }

/// Verify the current graph's recorderward relmaps after a mutation.
pub fn audit_inrustgraph_or_panic (
  handle  : &InRustGraphHandle,
) -> Result<(), Box<dyn Error>> {
  let graph_snap : Arc<InRustGraph> = handle . load_full ();
  let errors = crate::dbs::in_rust_graph::internal_index_validation
    ::validate_internal_indexes (&graph_snap);
  if ! errors . is_empty () {
    panic! ("internal graph-index audit failed:\n{:#?}", errors); }
  Ok (( )) }

/// A converted fixture (author-folder layout) keeps its .skg files
/// under owned/; a flat fixture keeps them at the root. The
/// test-config synthesizers point their single "main" skgrepo at
/// whichever the fixture uses.
pub fn prefer_owned_subdir (
  root : &Path,
) -> PathBuf {
  let owned : PathBuf = root . join ("owned");
  if owned . is_dir () { owned }
  else { root . to_path_buf () }}

/// The config a test reads a fixture folder with when it holds no
/// 'skgconfig.toml': the one owned skgrepo "main" at 'fixtures' (at
/// its 'owned/' subfolder, if it has one: 'prefer_owned_subdir'),
/// its search index at 'tantivy_folder'.
pub fn main_skgrepo_config (
  fixtures       : &Path,
  tantivy_folder : &Path,
) -> SkgConfig {
  let skgrepos : HashMap<SkgrepoName, Skgrepo> = HashMap::from ([ (
    SkgrepoName::from ("main"),
    Skgrepo {
      name         : SkgrepoName::from ("main"),
      abbreviation : None,
      path         : prefer_owned_subdir (fixtures),
      owned        : true, } ) ]);
  SkgConfig::fromSkgreposAndTantivyFolder (
    skgrepos, tantivy_folder . to_str () . unwrap () ) }

/// Set up a test config and empty Tantivy index from copied fixtures.
pub fn setup_test_tantivy (
  _test_name: &str,
  fixtures_folder: &str,
  tantivy_folder: &str,
) -> Result<(SkgConfig, TantivyIndex), Box<dyn Error>> {
  let config : SkgConfig = main_skgrepo_config (
    Path::new (fixtures_folder), Path::new (tantivy_folder) );
  let tantivy_index : TantivyIndex =
    create_empty_tantivy_index (&config . tantivy_folder) ?;
  Ok ((config, tantivy_index)) }

/// Drain Tantivy's writer and remove a test search index.
pub fn cleanup_test_tantivy (
  tantivy_folder: Option<&Path>,
) -> Result<(), Box<dyn Error>> {
  crate::dbs::tantivy::background_writer::wait_for_tantivy_writes_idle ();
  match tantivy_folder {
    Some (tantivy_path) => remove_test_dir (tantivy_path),
    None => Ok (( )), }}

/// Compare two org-mode headlines ignoring ID differences.
/// Converts each headline to HeadlineInfo and strips ID from metadata.
pub fn compare_headlines_modulo_gnid(
  headline1: &str,
  headline2: &str
) -> bool {
  let info1: Result<HeadlineInfo, String> =
    headline_to_triple (headline1);
  let info2: Result<HeadlineInfo, String> =
    headline_to_triple (headline2);

  match (info1, info2) {
    (Ok((level1, metadata1, title1)),
     Ok((level2, metadata2, title2))) => {
      let has_id1: bool =
        metadata1 . as_ref() . map_or(false, |m| m . kind . gnid () . is_some());
      let has_id2: bool =
        metadata2 . as_ref() . map_or(false, |m| m . kind . gnid () . is_some());
      if has_id1 != has_id2 {
        // One has an ID and the other doesn't, so they are unequal.
        return false; }
      // Strip IDs from both (no-op if no ID present) and compare
      let stripped_metadata1: Option<ViewnodeMetadata> =
        strip_id_from_metadata_struct (metadata1);
      let stripped_metadata2: Option<ViewnodeMetadata> =
        strip_id_from_metadata_struct (metadata2);
      (level1, stripped_metadata1, title1) ==
        (level2, stripped_metadata2, title2) },
    (Err (e1), Err (e2)) if (e1 == "__NOT_A_HEADLINE__" &&
                           e2 == "__NOT_A_HEADLINE__")
      => { // Both are not headlines, so compare directly
        headline1 == headline2 },
    _ => false,  // One is headline, other is not, or they have different errors
  }}

/// Compare two Viewnode trees by DFS.
/// (PITFALL: Naive comparison of trees just compares NodeIds,
/// which are nearly meaningless.)
pub fn compare_viewnode_trees (
  node1 : NodeRef < Viewnode >,
  node2 : NodeRef < Viewnode >
) -> bool {
  let n1 : & Viewnode =
    node1 . value ();
  let n2 : & Viewnode =
    node2 . value ();
  if n1 != n2 { return false; }
  { // recurse
    let children1 : Vec < NodeRef < '_, Viewnode >> =
      node1 . children () . collect ();
    let children2 : Vec < NodeRef < '_, Viewnode >> =
      node2 . children () . collect ();
    children1 . len () == children2 . len () &&
      children1 . iter () . zip ( children2 . iter () )
      . all ( | ( c1, c2 ) |
              compare_viewnode_trees ( *c1, *c2 )) }}

/// Compares ignoring ID values.
pub fn compare_viewnode_trees_modulo_gnid(
  viewforest1: &Tree<Viewnode>,
  viewforest2: &Tree<Viewnode>
) -> bool {
  let root1 : Vec < NodeRef < '_, Viewnode >> =
    viewforest1 . root() . children() . collect();
  let root2 : Vec < NodeRef < '_, Viewnode >> =
    viewforest2 . root() . children() . collect();
  if root1 . len() != root2 . len() {
    return false; }
  for (tree1, tree2) in root1 . iter() . zip(root2 . iter()) {
    if !compare_two_viewnode_branches_recursively_modulo_gnid(
      *tree1, *tree2 )
    { return false; }}
  true }

/// Compare two Viewnode subtrees, ignoring ID values.
fn compare_two_viewnode_branches_recursively_modulo_gnid (
  node1: NodeRef<Viewnode>,
  node2: NodeRef<Viewnode>
) -> bool {
  let n1 : &Viewnode = node1 . value();
  let n2 : &Viewnode = node2 . value();
  match (&n1 . kind, &n2 . kind) {
    ( ViewnodeKind::Vognode (Vognode::Occurrence (_)),
      ViewnodeKind::Vognode (Vognode::Occurrence (t2)) ) =>
    { // Copy the ID from one to the other, then compare.
      let id2 : ID = t2 . gnid . clone ();
      let mut n1_copy : Viewnode =
        n1 . clone();
      if let ViewnodeKind::Vognode (Vognode::Occurrence (t)) = &mut n1_copy . kind
        { t . gnid = id2; }
      if n1_copy != *n2 { return false; }}
    ( ViewnodeKind::Folder (_)
      | ViewnodeKind::PropertyMember (_)
      | ViewnodeKind::ChangeViewnode (_)
      | ViewnodeKind::BufferRoot,
      ViewnodeKind::Folder (_)
      | ViewnodeKind::PropertyMember (_)
      | ViewnodeKind::ChangeViewnode (_)
      | ViewnodeKind::BufferRoot) =>
    { if n1 != n2 { return false; }}
    ( ViewnodeKind::Tombstone,
      ViewnodeKind::Tombstone) =>
    { if n1 != n2 { return false; }}
    _ => return false, // mismatched kinds
  }
  { // Recurse on children
    let children1 : Vec < NodeRef < '_, Viewnode >> =
      node1 . children() . collect();
    let children2 : Vec < NodeRef < '_, Viewnode >> =
      node2 . children() . collect();
    ( children1 . len() == children2 . len() &&
      children1 . iter() . zip(children2 . iter())
      . all (|(c1, c2)|
             compare_two_viewnode_branches_recursively_modulo_gnid(
               *c1, *c2)) ) }}

/// Remove an occurrence's ID from metadata struct while preserving other metadata
fn strip_id_from_metadata_struct(
  metadata: Option<ViewnodeMetadata>
) -> Option<ViewnodeMetadata> {
  metadata . map(|mut meta| {
    if let MetadataKind::Occurrence (occurrence) = &mut meta . kind {
      occurrence . gnid = None; }
    meta
  } ) }


/// Check if a specific ID exists in Tantivy search results.
/// Searches for the given query and checks if any result has the exact ID.
pub fn tantivy_contains_gnid(
  tantivy_index: &TantivyIndex,
  query: &str,
  expected_gnid: &str,
) -> Result<bool, Box<dyn Error>> {
  let (matches, searcher)
    : (Vec<(f32, DocAddress)>, Searcher)
    = search_index ( tantivy_index, query,
                     & SearchOptions::default () )?;
  for (_score, doc_address) in matches {
    let doc: TantivyDocument = searcher . doc (doc_address)?;
    let id_value: Option<String> =
      doc . get_first(tantivy_index . id_field)
      . and_then(|v| v . as_str() . map (String::from));
    if id_value == Some(expected_gnid . to_string()) {
      return Ok (true); }}
  Ok (false) }

/// Strips comments from an org-buffer string.
///
/// Comments are marked by '#' - everything after the first '#' on each line
/// is removed, along with any trailing whitespace before the '#'.
///
/// # Example
/// ```
/// use skg::test_utils::strip_org_comments;
/// let input = "  * (skg node (gnid 1)) title 1 # here's a comment\n  ** (skg node (gnid 2)) title 2 # here's another";
/// let result = strip_org_comments(input);
/// assert_eq!(result, "  * (skg node (gnid 1)) title 1\n  ** (skg node (gnid 2)) title 2");
/// ```
pub fn strip_org_comments(s: &str) -> String {
  s . lines()
    . map(|line| {
      if let Some (hash_pos) = line . find ('#') {
        // Remove everything from '#' onwards, then trim trailing whitespace
        line[..hash_pos] . trim_end() . to_string()
      } else { line . to_string() }} )
    . collect::<Vec<String>>()
    . join ("\n") }

/// A node with nothing but its pid, a title equal to that pid, and
/// its home skgrepo.
pub fn graphnode_at (
  pid          : &str,
  home_skgrepo : &str,
) -> Graphnode {
  let mut node : Graphnode = empty_graphnode ();
  node . pid = ID::from (pid);
  node . title = pid . to_string ();
  node . home_skgrepo = SkgrepoName::from (home_skgrepo);
  node }

/// A config of owned skgrepos named 'names', most public first, each
/// at the (unread) path 'owned/NAME'.
pub fn owned_skgrepos_config_in_order (
  names : &[&str],
) -> SkgConfig {
  skgrepos_config_in_order (
    & names . iter ()
      . map ( |name| (*name, format! ("owned/{}", name), true) )
      . collect::<Vec<_>> () ) }

/// A config of the skgrepos 'skgrepos', each a (name, path, owned)
/// triple without an abbreviation, most public first.
pub fn skgrepos_config_in_order<P : AsRef<Path>> (
  skgrepos : &[(&str, P, bool)],
) -> SkgConfig {
  let mut config : SkgConfig = SkgConfig::dummyFromSkgrepos (
    skgrepos . iter ()
    . map ( |(name, path, owned)| (
      SkgrepoName::from (*name),
      Skgrepo { name         : SkgrepoName::from (*name),
                abbreviation : None,
                path         : path . as_ref () . to_path_buf (),
                owned        : *owned } ))
    . collect () );
  config . skgrepo_order =
    skgrepos . iter ()
    . map ( |(name, _, _)| SkgrepoName::from (*name) )
    . collect ();
  config }

/// Example Graphnode for use in tests.
pub fn graphnode_example () -> Graphnode {
  let skgrepo : SkgrepoName = SkgrepoName::from ("main");
  Graphnode {
    title: "This text gets indexed." . to_string(),
    echoed_fields: EchoedFields::default (),
    overPrivateText_telescope: false,
    aliases: MSV::Unspecified,
    home_skgrepo: skgrepo . clone (),
    pid: ID::new ("example"),
    extra_ids: vec![],
    body: Some( r#"This one string could span pages.
It better be okay with newlines."# . to_string() ),
    contains: rel_partners_at_relRepo ( &skgrepo,
                    vec![ ID::new ("1"),
                          ID::new ("2"),
                          ID::new ("3")] ),
    follows: rel_partners_at_relRepo_msv ( &skgrepo,
                    MSV::Specified(vec![ID::new ("11"),
                             ID::new ("12"),
                             ID::new ("13")])),
    hides: MSV::Unspecified,
    flags: Vec::new (),
    attribution: None, }}

/// Extract Graphnode from Save variant; panics on Delete.
pub fn extract_graphnode_if_save_else_error(
  instr: &NodeInstruction
) -> &Graphnode {
  match instr {
    NodeInstruction::Save(SaveNode (node)) => node,
    NodeInstruction::Delete (_) => panic!("Expected Save, got Delete") }}

/// Read one length-prefixed message from a TCP stream.
/// Returns the body as a String.
/// Format: "Content-Length: N\r\n\r\n<N bytes>"
pub fn read_lp_message (
  reader : &mut std::io::BufReader<std::net::TcpStream>,
) -> Result<String, Box<dyn std::error::Error>> {
  use std::io::{BufRead, Read};
  let mut header_line : String = String::new ();
  reader . read_line (&mut header_line) ?;
  let mut blank : String = String::new ();
  reader . read_line (&mut blank) ?;
  let content_length : usize =
    header_line . trim ()
    . strip_prefix ("Content-Length: ")
    . ok_or ("missing Content-Length header") ?
    . parse () ?;
  let mut body_bytes : Vec<u8> = vec![0u8; content_length];
  reader . read_exact (&mut body_bytes) ?;
  Ok ( String::from_utf8 (body_bytes) ? ) }

/// Read all LP messages from a stream until EOF.
/// Useful for tests that call pipeline functions directly
/// (without the full handler that sends a terminal message).
pub fn read_all_lp_messages (
  reader : &mut std::io::BufReader<std::net::TcpStream>,
) -> Vec<String> {
  let mut messages : Vec<String> = Vec::new ();
  while let Ok (msg) = read_lp_message (reader) {
    messages . push (msg); }
  messages }

/// Extract a string field from a tagged sexp like
/// ((response-type X) (view-id "VIEW_ID") (content "...")).
/// Returns None if the key is not found.
pub fn extract_string_field_from_sexp (
  sexp_str : &str,
  key      : &str,
) -> Option<String> {
  let parsed : sexp::Sexp = sexp::parse (sexp_str) . ok () ?;
  match &parsed {
    sexp::Sexp::List (items) =>
      items . iter () . find_map ( |item| match item {
        sexp::Sexp::List (pair) if pair . len () == 2 =>
          match (&pair[0], &pair[1]) {
            ( sexp::Sexp::Atom (sexp::Atom::S (k)),
              sexp::Sexp::Atom (sexp::Atom::S (v)) )
              if k == key => Some (v . clone ()),
            _ => None },
        _ => None } ),
    _ => None } }

// ======================================================
// Fresh content views from a fixture's files
// ======================================================

/// A fresh content view of one root ('multi_root_view').
/// Draw the containerward chain under each of 'members', outside a
/// refresh, as a refresh of 'mode' under 'truth' draws it
/// ('draw_containerward_chain'). Anything but an occurrence among
/// 'members' is skipped.
pub fn draw_containerward_chains_under_members (
  tree    : &mut Tree<Viewnode>,
  members : &[NodeId],
  truth   : &Truth,
  mode    : RefreshMode,
) -> Result<(), Box<dyn Error>> {
  let mut walk : Walk = Walk::new (truth, mode, 0, Perspective::RootHomes);
  for member in members {
    draw_containerward_chain (tree, *member, &mut walk) ?; }
  Ok (( )) }

pub fn single_root_view (
  config            : &SkgConfig,
  tantivy_index     : Option<&TantivyIndex>,
  root_gnid        : &ID,
) -> Result < (String, Vec<ID>, Tree<Viewnode>),
              Box<dyn Error> > {
  multi_root_view (
    config,
    tantivy_index,
    & [ root_gnid . clone () ] ) }

/// The text of 'single_root_view', for a caller that wants nothing
/// else from it.
pub fn single_root_view_text (
  config        : &SkgConfig,
  tantivy_index : Option<&TantivyIndex>,
  root_gnid     : &ID,
) -> Result<String, Box<dyn Error>> {
  let (text, _pids, _viewforest) : (String, Vec<ID>, Tree<Viewnode>) =
    single_root_view (config, tantivy_index, root_gnid) ?;
  Ok (text) }

/// A fresh content view of 'root_gnids', as a content-view request
/// draws it ('multi_root_view_via_runtime'), from the fixture's files
/// ('multi_root_view_inner').
pub fn multi_root_view (
  config            : &SkgConfig,
  tantivy_index     : Option<&TantivyIndex>,
  root_gnids       : &[ID],
) -> Result < (String, Vec<ID>, Tree<Viewnode>),
              Box<dyn Error> > {
  multi_root_view_inner (
    config, tantivy_index, root_gnids,
    &SkgrepoRestriction::unrestricted (config) )
}

/// 'multi_root_view' under a skgrepo restriction.
pub fn multi_root_view_with_skgrepo_set (
  config             : &SkgConfig,
  tantivy_index      : Option<&TantivyIndex>,
  root_gnids        : &[ID],
  skgrepo_restriction : &SkgrepoRestriction,
) -> Result < (String, Vec<ID>, Tree<Viewnode>),
              Box<dyn Error> > {
  // multi_root_view_inner applies the skgrepo restriction during rendering (inside
  // multi_root_view_via_env), so this wrapper just forwards it.
  multi_root_view_inner (
    config, tantivy_index, root_gnids,
    skgrepo_restriction ) }

/// A fresh content view of 'root_gnids', from the fixture's files, as
/// 'multi_root_view_with_skgrepo_set' draws it but from 'perspective'
/// (a fresh view in production follows its root homes; a view drawn
/// so is one switched there before any edit).
pub fn multi_root_view_from_perspective (
  config              : &SkgConfig,
  root_gnids          : &[ID],
  skgrepo_restriction : &SkgrepoRestriction,
  perspective         : Perspective,
) -> Result < (String, Tree<Viewnode>), Box<dyn Error> > {
  let graph : InRustGraph = graph_from_config (config) ?;
  let mut viewforest : ViewForest =
    stub_of_fresh_content_view (root_gnids, &graph, skgrepo_restriction);
  refresh_content_viewforest (
    &mut viewforest, &mut ViewnodeIdRecord::default (),
    &Truth { graph : &graph, config, restriction : skgrepo_restriction },
    perspective ) ?;
  let text : String = viewforest_to_string (&viewforest) ?;
  Ok (( text, viewforest . into_internal_tree () )) }

/// The parts-based de-novo entry -- a thin shim that assembles a
/// SkgEnv and routes through the de-novo render (multi_root_view_via_env).
/// The shim builds a fixture-local graph from disk and, when Tantivy is not
/// supplied, uses an empty in-RAM search index.
fn multi_root_view_inner (
  config             : &SkgConfig,
  tantivy_index      : Option<&TantivyIndex>,
  root_gnids        : &[ID],
  skgrepo_restriction : &SkgrepoRestriction,
) -> Result < (String, Vec<ID>, Tree<Viewnode>),
              Box<dyn Error> > {
  let tantivy_owned : TantivyIndex = match tantivy_index {
    Some (t) => t . clone (),
    None     => empty_in_ram_tantivy_index () ?, };
  // Build the in-Rust graph from the skgrepo .skg files so the refresh's
  // content goal can resolve extra_ids (graph_snap.pid_of) -- a node's contains may
  // reference another node by an extra_id. Production's env carries the real
  // graph already; this shim is test-only, so a per-call file read is
  // fine.
  let env : SkgEnv = SkgEnv::new (
    config . clone (),
    Arc::new ( graph_from_config (config) ? ),
    tantivy_owned);
  multi_root_view_via_env (
    &env, root_gnids, skgrepo_restriction ) }

/// The de-novo view (render_initial_view). Takes a SkgEnv (carries
/// the shared runtime: config, graph and Tantivy index) and refreshes a stub forest of the
/// requested roots.
fn multi_root_view_via_env (
  env                : &SkgEnv,
  root_gnids        : &[ID],
  skgrepo_restriction : &SkgrepoRestriction,
) -> Result < (String, Vec<ID>, Tree<Viewnode>),
              Box<dyn Error> > {
  let runtime = env . runtime_snapshot ();
  multi_root_view_via_runtime (
    &runtime, root_gnids, skgrepo_restriction ) }

/// Load config from TOML file with optional overrides for testing.
///
/// - If `test_name` is Some, sets tantivy_folder to /tmp/tantivy-{test_name}
///   with the process ID appended ('index_folder_for_this_process')
/// - `repo_overrides` replaces paths for the specified skgrepo names
///
/// # Examples
/// ```ignore
/// // Override just skgrepo paths:
/// let config = load_config_with_overrides(
///   "tests/my_test/fixtures/skgconfig.toml",
///   None,
///   &[("output", PathBuf::from("/tmp/output"))],
/// ).unwrap();
///
/// // Select a unique test Tantivy folder:
/// let config = load_config_with_overrides(
///   "tests/my_test/fixtures/skgconfig.toml",
///   Some("skg-test-my-test"),
///   &[],
/// ).unwrap();
///
/// // Override both (for tests that copy fixtures to temp):
/// let config = load_config_with_overrides(
///   "tests/my_test/fixtures/skgconfig.toml",
///   Some("skg-test-my-test"),
///   &[("main", PathBuf::from("/tmp/fixtures-copy"))],
/// ).unwrap();
/// ```
pub fn load_config_with_overrides (
  path              : &str,
  test_name         : Option<&str>,
  skgrepo_overrides : &[(&str, PathBuf)],
) -> Result <SkgConfig, Box<dyn Error>> {
  let (mut config, _contents) : (SkgConfig, String) =
    config_from_file_before_checking_paths (path) ?;
  if let Some (name) = test_name {
    config . tantivy_folder = index_folder_for_this_process (
      &format! ("/tmp/tantivy-{}", name)); }
  for (skgrepo_name, new_path) in skgrepo_overrides {
    let key : SkgrepoName = SkgrepoName::from (*skgrepo_name);
    if let Some (skgrepo) = config . skgrepos . get_mut (&key) {
      skgrepo . path = new_path . clone();
    } else {
      return Err(format!(
        "Repo '{}' not found in config", skgrepo_name) . into()); }}
  validate_skgrepo_paths_creating_owned_ones_if_needed(
    &config . skgrepos)?;
  read_foreign_manifests_into_config (&mut config);
  Ok (config) }

pub fn titles_for_skgrepo_set_for_test (
  config : &SkgConfig,
  restriction : &SkgrepoRestriction,
  gnids    : &[ID],
) -> Result<HashMap<ID, String>, Box<dyn Error>> {
  let nodes : Vec<Graphnode> =
    read_all_skg_files_from_skgrepos (config)?;
  let wanted : BTreeSet<ID> =
    gnids . iter () . cloned () . collect ();
  let mut result : HashMap<ID, String> = HashMap::new ();
  for node in nodes {
    if ! SkgrepoRestriction::node_is_restricted (restriction, &node . home_skgrepo)
    && wanted . contains (&node . pid) {
      result . insert (node . pid, node . title); }}
  Ok (result) }

pub fn search_gnids_for_skgrepo_set_for_test (
  _tantivy : &TantivyIndex,
  config   : &SkgConfig,
  restriction : &SkgrepoRestriction,
  terms    : &str,
  limit    : usize,
) -> Result<Vec<ID>, Box<dyn Error>> {
  let mut hits : Vec<ID> =
    read_all_skg_files_from_skgrepos (config)?
    . into_iter ()
    . filter ( |n| ! SkgrepoRestriction::node_is_restricted (restriction, &n . home_skgrepo) )
    . filter ( |n| {
      n . title . contains (terms)
      || n . aliases . or_default () . iter () . any ( |a|
           a . member . contains (terms)) })
    . map ( |n| n . pid )
    . collect ();
  hits . sort ();
  hits . truncate (limit);
  Ok (hits) }

pub fn run_with_skgrepo_set_test_db<F>(
  test_name        : &str,
  config_path    : &str,
  tantivy_folder : &str,
  test_fn        : F,
) -> Result<(), Box<dyn Error>>
where
  F: for<'a>
  FnOnce(&'a SkgConfig, &'a mut TantivyIndex)
         -> Pin<Box<dyn Future<Output = Result
                               <(), Box<dyn Error>>> + 'a>>,
{
  block_on ( async {
    let fixture_config_path : PathBuf =
      prepare_skgrepo_set_fixture_copy (test_name, config_path)?;
    let mut config : SkgConfig =
      load_config_with_overrides (
        fixture_config_path . to_str ()
        . ok_or ("fixture config path is not UTF-8")?,
        Some (test_name),
        &[])?;
    config . tantivy_folder =
      index_folder_for_this_process (tantivy_folder);
    let mut tantivy : TantivyIndex =
      create_empty_tantivy_index (&config . tantivy_folder)?;
    let result : Result<(), Box<dyn Error>> =
      test_fn (&config, &mut tantivy) . await;
    drop (tantivy); // before its folder goes
    cleanup_test_tantivy (
      Some (config . tantivy_folder . as_path ())) ?;
    remove_test_dir (
      fixture_config_path . parent ()
      . ok_or ("repo set fixture config has no parent")?) ?;
    result }) }

/// A copy of the fixture folder that holds 'config_path', for
/// 'test_name', in a folder of this process's own
/// ('path_for_this_process'). Returns the copied config's path.
fn prepare_skgrepo_set_fixture_copy (
  test_name   : &str,
  config_path : &str,
) -> Result<PathBuf, Box<dyn Error>> {
  let skgrepo_config_path : PathBuf =
    PathBuf::from (config_path);
  let skgrepo_root : &Path =
    skgrepo_config_path . parent ()
    . ok_or ("repo set fixture config has no parent")?;
  let target_root : PathBuf = path_for_this_process (
    &format! ( "/tmp/skg-repo-set-fixtures-{}", test_name ));
  if target_root . exists () {
    fs::remove_dir_all (&target_root)?; }
  copy_dir_all (skgrepo_root, &target_root)?;
  Ok (target_root . join (
    skgrepo_config_path . file_name ()
    . ok_or ("repo set fixture config has no filename")?)) }
