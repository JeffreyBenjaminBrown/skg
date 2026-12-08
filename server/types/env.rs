//! 'SkgEnv' bundles the coherent runtime generation and mutation gate. It is
//! constructed once at startup (after 'initialize_dbs') and threaded
//! through subsystems that need access to multiple databases.
//!

use crate::dbs::in_rust_graph::{InRustGraph, InRustGraphHandle};
use crate::diff_view::processed_store::ProcessedStore;
use crate::herald_schemes::HeraldSchemes;
use crate::repo_watch::reload::RepoChangeNotice;
use crate::types::config::SkgConfig;
use crate::types::misc::TantivyIndex;

use std::sync::{Arc, OnceLock};
use std::time::{SystemTime, UNIX_EPOCH};
use std::sync::Mutex as SyncMutex;
use std::sync::MutexGuard as SyncMutexGuard;
use arc_swap::ArcSwap;
use tokio::sync::Mutex;
use tokio::sync::broadcast;

/// Serializes authoritative mutations for one running Skg environment.
///
/// Readers continue to use immutable graph snapshots without this lock.  A
/// writer holds it across validation against its captured graph, authoritative
/// filesystem writes, graph swap-in, and the Tantivy enqueue. The Arc means every cloned
/// `SkgEnv` for different connections shares the same gate.
pub type MutationGate = Arc<Mutex<()>>;

pub fn new_mutation_gate () -> MutationGate {
  Arc::new ( Mutex::new (()) ) }

/// How many notices of repo changes a connection may fall behind by
/// before it misses some; one that does rerenders every open view
/// ('server/serve/handlers/repo_files_reloaded.rs').
const REPO_CHANGE_NOTICE_CAPACITY : usize = 64;

#[derive(Clone)]
pub struct RuntimeGeneration {
  pub config : Arc<SkgConfig>,
  pub graph : Arc<InRustGraph>,
  pub tantivy_index : TantivyIndex,
  pub generation : u64,
}

pub struct SharedRuntime {
  current : ArcSwap<RuntimeGeneration>,
  pub mutation_gate : MutationGate,
  // Shared atomic swap-in state for coherent runtime generations.
  legacy_graph : InRustGraphHandle,
  /// The processed marks, read from '<data_root>' at startup
  /// and written back after every change.
  pub processed_store : SyncMutex<ProcessedStore>,
  /// What the server warned about as it started (unknown config
  /// keys, foreign manifests whose order the config contradicts),
  /// recorded once by 'main' and served by the "server warnings"
  /// request.
  startup_warnings : OnceLock<Vec<String>>,
  /// What each batch of files changed on disk did
  /// ('server/repo_watch/'), for every connection to tell its client.
  repo_change_notices : broadcast::Sender<Arc<RepoChangeNotice>>,
  /// The herald script, for the config the server started with: a
  /// changed config's 'herald_schemes' takes effect at a restart.
  pub herald_schemes : HeraldSchemes,
}

impl SharedRuntime {
  pub fn new (
    config : SkgConfig,
    graph : Arc<InRustGraph>,
    tantivy_index : TantivyIndex,
  ) -> Self {
    let legacy_graph = Arc::new (ArcSwap::from (graph));
    Self::new_with_graph_handle (config, legacy_graph, tantivy_index)
  }

  fn new_with_graph_handle (
    config : SkgConfig,
    legacy_graph : InRustGraphHandle,
    tantivy_index : TantivyIndex,
  ) -> Self {
    let graph : Arc<InRustGraph> = legacy_graph . load_full ();
    let processed_store : ProcessedStore =
      ProcessedStore::load_or_take_over_old_file (
        &config . processed_marks_path (),
        config . old_readiness_marks_path () );
    let herald_schemes : HeraldSchemes = HeraldSchemes::for_config (&config);
    SharedRuntime {
      herald_schemes,
      current : ArcSwap::from_pointee (RuntimeGeneration {
        config : Arc::new (config), graph, tantivy_index,
        generation : startup_generation (),
      }),
      mutation_gate : new_mutation_gate (),
      legacy_graph,
      processed_store : SyncMutex::new (processed_store),
      startup_warnings : OnceLock::new (),
      repo_change_notices : broadcast::channel (REPO_CHANGE_NOTICE_CAPACITY) . 0,
    }
  }

  /// Tell every connection what a batch of files changed on disk
  /// did. A notice with nothing in it is not sent.
  pub fn publish_repo_change_notice (
    &self,
    notice : RepoChangeNotice,
  ) {
    if notice . is_empty () { return; }
    // No connection listening is no error.
    let _receivers : Result<usize, _> =
      self . repo_change_notices . send ( Arc::new (notice) ); }

  /// The notices published from now on, for one connection.
  pub fn subscribe_to_repo_change_notices (
    &self,
  ) -> broadcast::Receiver<Arc<RepoChangeNotice>> {
    self . repo_change_notices . subscribe () }

  /// Record the startup warnings. Only the first call has an effect.
  pub fn record_startup_warnings (
    &self,
    warnings : Vec<String>,
  ) {
    let _already_recorded : Result<(), Vec<String>> =
      self . startup_warnings . set (warnings); }

  /// The startup warnings; none if none were recorded.
  pub fn startup_warnings (
    &self,
  ) -> &[String] {
    self . startup_warnings . get ()
      . map ( |warnings| warnings . as_slice () )
      . unwrap_or (&[] ) }

  pub fn graph_snapshot (&self) -> Arc<RuntimeGeneration> {
    self . current . load_full ()
  }

  /// The processed store, locked. A panic while another holder had it
  /// leaves the marks as they were, so a poisoned lock is taken
  /// anyway.
  pub fn lock_processed_store (
    &self,
  ) -> SyncMutexGuard<'_, ProcessedStore> {
    self . processed_store . lock ()
      . unwrap_or_else ( |poisoned| poisoned . into_inner () ) }

  /// Swap in the next generation.
  pub fn swap_in (
    &self,
    config : Arc<SkgConfig>,
    graph : Arc<InRustGraph>,
    tantivy_index : TantivyIndex,
  ) -> Arc<RuntimeGeneration> {
    let generation : u64 = self . graph_snapshot () . generation + 1;
    let swapped_in = Arc::new (RuntimeGeneration {
      config, graph : graph . clone (), tantivy_index, generation,
    });
    self . legacy_graph . store (graph);
    self . current . store (swapped_in . clone ());
    tracing::info! (
      generation,
      node_count = swapped_in . graph . nodes . len (),
      "swapped in coherent runtime generation");
    swapped_in
  }

  pub fn legacy_graph_handle (&self) -> InRustGraphHandle {
    self . legacy_graph . clone ()
  }
}

/// The runtime generation a server starts at: the microseconds since
/// the Unix epoch, so that this startup generation, in the server's
/// log, places itself in time. Each swap-in adds one, so a later
/// runtime generation is the startup one plus its count of swap-ins.
/// Nothing reads the number for staleness.
fn startup_generation (
) -> u64 {
  SystemTime::now () . duration_since (UNIX_EPOCH)
    . map ( |since_epoch| since_epoch . as_micros () as u64 )
    . unwrap_or (0) }

#[derive(Clone)]
pub struct SkgEnv {
  pub runtime : Arc<SharedRuntime>,
}

impl SkgEnv {
  pub fn new (
    config : SkgConfig,
    graph : Arc<InRustGraph>,
    tantivy_index : TantivyIndex,
  ) -> Self {
    SkgEnv {
      runtime : Arc::new (SharedRuntime::new (config, graph, tantivy_index)),
    }
  }

  pub fn new_with_graph_handle (
    config : SkgConfig,
    graph : InRustGraphHandle,
    tantivy_index : TantivyIndex,
  ) -> Self {
    SkgEnv {
      runtime : Arc::new (SharedRuntime::new_with_graph_handle (
        config, graph, tantivy_index)),
    }
  }

  pub fn runtime_snapshot (&self) -> Arc<RuntimeGeneration> {
    let runtime = self . runtime . graph_snapshot ();
    tracing::trace! (
      generation = runtime . generation,
      "captured runtime generation");
    runtime
  }

  pub fn mutation_gate (&self) -> MutationGate {
    self . runtime . mutation_gate . clone ()
  }
}
