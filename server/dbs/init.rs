//! Building the session-lifetime stores at startup: 'initialize_dbs'
//! reads every '.skg' file once, validates and builds the in-Rust
//! graph, builds the Tantivy index from the same nodes, reports
//! telescope violations ('record_load_violations_then_list_all', which
//! the rebuild request shares) and writes the dependencies manifests, and
//! returns the 'SkgEnv' that holds both stores. The index alone is
//! remade by 'rebuild_tantivy_from_nodes' (after a nodeMerge) and
//! 'rebuild_tantivy_as_generation' (for the rebuild request,
//! 'serve/handlers/rebuild_session_lifetime_stores.rs').

use crate::prominence::{MapToContent, MapToContainers};
use crate::prominence::{content_maps_from_nodes, had_id_set_from_nodes};
use crate::prominence::mentioned_gnids_from_nodes;
use crate::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos_collecting_violations;
use crate::dbs::tantivy::{mk_tantivy_schema, tantivy_index_from_index};
use crate::dbs::tantivy::write::update_index_with_nodes;
use crate::types::env::SkgEnv;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, TantivyIndex};
use crate::types::nodes::tantivy::GraphnodeInTantivy;
use crate::types::nodes::complete::Graphnode;
use crate::telescope::dependencies_manifest::write_dependencies_manifests;
use crate::telescope::invariants::{TelescopeViolation, report_telescope_violations};
use crate::dbs::in_rust_graph::{
  InRustGraph,
  complete_validation::validated_graph,
};

use std::collections::HashSet;
use std::error::Error;
use std::fs;
use std::path::Path;
use std::sync::Arc;
use tantivy::Index;

/// One-shot init handoff. Holds derived data needed exactly once
/// after startup: it is fed to 'compute_and_store_prominence_sources' and
/// then dropped. Keeping these out of 'SkgEnv' makes it impossible
/// to keep the init-derived sets around past their freshness
/// window.
pub struct InitContextHandoff {
  pub had_id_set        : HashSet<ID>,
  pub all_node_gnids   : HashSet<ID>,
  pub mentioned_gnids  : HashSet<ID>,
  pub map_to_content    : MapToContent,
  pub map_to_containers : MapToContainers,
}

/// Read the authoritative files once, validate and build the graph, and build
/// Tantivy from that exact node vector. There is intentionally no marker or
/// incremental branch: both session-lifetime stores are reconstructed at startup, so
/// files deleted while the server was stopped cannot leave orphaned records.
/// Also returns the follow-rule warnings ('validated_graph'), for the
/// startup warnings.
pub fn initialize_dbs (
  config : &SkgConfig,
) -> (SkgEnv, InitContextHandoff, Vec<Graphnode>, Vec<String>) {
  retire_stale_tantivy_generation_directories (&config . tantivy_folder);
  tracing::info! ("Reading authoritative .skg files from all repos...");
  let (nodes, load_violations)
    : (Vec<Graphnode>, Vec<(ID, TelescopeViolation)>) =
    read_all_skg_files_from_skgrepos_collecting_violations (config)
    . unwrap_or_else (|e| {
      tracing::error! ("Failed to read .skg files: {}", e);
      std::process::exit (1); });
  let (mut graph, graph_warnings, follow_rule_warnings) = validated_graph (config, &nodes)
    . unwrap_or_else (|e| {
      tracing::error! ("Complete graph validation failed:\n{}", e);
      std::process::exit (1); });
  let telescope_violations : Vec<(ID, TelescopeViolation)> =
    record_load_violations_then_list_all (
      &mut graph, graph_warnings, load_violations );
  if let Err (e) = report_telescope_violations (
    &telescope_violations, &config . data_root ) {
    tracing::warn! (error = %e, "could not write the telescope report"); }
  tracing::info! (
    files = nodes . len (), skgrepos = config . skgrepos . len (),
    ".skg files read and graph validated");
  let tantivy_index = wipe_then_init_tantivy_db_with_logs_and_errors (
    config, &nodes);
  let (env, handoff) = env_and_handoff_from_nodes (
    config, &nodes, graph, tantivy_index);
  if let Err (e) = write_dependencies_manifests (config) {
    tracing::warn! (
      error = %e, "could not write OTHER_SKGREPO_DEPENDENCIES.toml manifests" ); }
  (env, handoff, nodes, follow_rule_warnings)
}

/// Record the telescope violations of the files read
/// ('load_violations') in 'graph', as its illegal edits, and return
/// them with the graph's own telescope warnings ('validated_graph'),
/// sorted by pid, then by text: what the telescope report lists.
/// Startup and the rebuild request load alike.
pub fn record_load_violations_then_list_all (
  graph           : &mut InRustGraph,
  graph_warnings  : Vec<(ID, TelescopeViolation)>,
  load_violations : Vec<(ID, TelescopeViolation)>,
) -> Vec<(ID, TelescopeViolation)> {
  let mut graph_warnings : Vec<(ID, TelescopeViolation)> = graph_warnings;
  graph . record_illegal_edits (&load_violations);
  graph_warnings . extend (load_violations);
  graph_warnings . sort_by (|(pid_a, a), (pid_b, b)|
    pid_a . cmp (pid_b)
      . then_with (|| a . to_string () . cmp (&b . to_string ())));
  graph_warnings }

fn env_and_handoff_from_nodes (
  config        : &SkgConfig,
  nodes         : &[Graphnode],
  graph         : InRustGraph,
  tantivy_index : TantivyIndex,
) -> (SkgEnv, InitContextHandoff) {
  let had_id_set : HashSet<ID> =
    had_id_set_from_nodes (&nodes);
  let all_node_gnids : HashSet<ID> =
    nodes . iter ()
    . map ( |n| n . pid . clone () )
    . collect ();
  let mentioned_gnids : HashSet<ID> =
    mentioned_gnids_from_nodes (&nodes);
  let ( map_to_content, map_to_containers )
    : ( MapToContent, MapToContainers )
    = content_maps_from_nodes (&nodes);
  ( SkgEnv::new (
      config . clone (), Arc::new (graph), tantivy_index ),
    InitContextHandoff {
      had_id_set,
      all_node_gnids,
      mentioned_gnids,
      map_to_content,
      map_to_containers } ) }

fn wipe_then_init_tantivy_db_with_logs_and_errors (
  config : & SkgConfig,
  nodes  : & [Graphnode],
) -> TantivyIndex {
  tracing::info! ("Initializing Tantivy index...");
  let (tantivy_index, indexed_count)
    : ( TantivyIndex, usize ) =
    wipe_then_init_tantivy_db (
      nodes,
      Path::new ( & config . tantivy_folder )
    ) . unwrap_or_else ( |e| {
      tracing::error! ("Failed to create Tantivy index: {}", e);
      std::process::exit (1); } );
  tracing::info! (indexed_count,
    "Tantivy index initialized successfully.");
  tantivy_index }

/// Destroys and rebuilds the Tantivy index from the given nodes.
/// Returns a fresh TantivyIndex.
/// Callers are responsible for reading the .skg files
/// (and, if desired, checking for ids claimed by two nodes) beforehand.
pub fn rebuild_tantivy_from_nodes (
  config : &SkgConfig,
  nodes  : &[Graphnode],
) -> Result<TantivyIndex, Box<dyn Error>> {
  let (tantivy_index, _indexed_count)
    : ( TantivyIndex, usize ) =
    wipe_then_init_tantivy_db (
      nodes,
      Path::new ( & config . tantivy_folder )) ?;
  Ok (tantivy_index) }

/// Build a live-reload candidate in a sibling directory, leaving the search index in
/// the current generation untouched.  The returned config points
/// at the candidate directory and is swapped in atomically with the search index.
pub fn rebuild_tantivy_as_generation (
  config : &SkgConfig,
  nodes : &[Graphnode],
  generation : u64,
) -> Result<(SkgConfig, TantivyIndex), Box<dyn Error>> {
  let mut generation_config = config . clone ();
  let base = &config . tantivy_folder;
  let parent = base . parent () . unwrap_or_else (|| Path::new ("."));
  let base_name = base . file_name ()
    .and_then (|name| name . to_str ())
    .unwrap_or ("tantivy");
  generation_config . tantivy_folder = parent . join (format! (
    "{}.skg-generation-{}-{}", base_name, std::process::id (), generation));
  let index = rebuild_tantivy_from_nodes (&generation_config, nodes)?;
  Ok ((generation_config, index))
}

/// Prior-process generation directories are never live after restart.  Retire
/// only siblings with our exact generated prefix; the configured base search index
/// and unrelated directories are never candidates.
fn retire_stale_tantivy_generation_directories (base : &Path) {
  let parent = base . parent () . unwrap_or_else (|| Path::new ("."));
  let Some (base_name) = base . file_name () . and_then (|name| name . to_str ())
    else { return; };
  let prefix = format! ("{}.skg-generation-", base_name);
  let Ok (entries) = fs::read_dir (parent) else { return; };
  for entry in entries . flatten () {
    let name = entry . file_name ();
    let Some (name) = name . to_str () else { continue; };
    if ! name . starts_with (&prefix) { continue; }
    let path = entry . path ();
    if path . is_dir () {
      if let Err (error) = fs::remove_dir_all (&path) {
        tracing::warn! (
          path = %path . display (), error = %error,
          "could not retire stale Tantivy generation directory"); } } }
}

/// Create an empty TantivyIndex, cleaning up any existing search index first.
pub fn create_empty_tantivy_index (
  index_path : &Path,
) -> Result<TantivyIndex, Box<dyn Error>> {
  if index_path . exists() {
    std::fs::remove_dir_all (index_path) ?; }
  std::fs::create_dir_all (index_path)?;
  tantivy_index_from_index (
    Index::create_in_dir ( index_path, mk_tantivy_schema () ) ? ) }

/// An empty in-RAM Tantivy index (no folder IO, nothing wiped). Used to build a
/// SkgEnv for a de-novo render driven through the refresh in paths/tests
/// that have no real tantivy on hand: find_repo falls back past an empty search index
/// to the in-Rust graph / disk, so the search index's contents don't matter there.
pub fn empty_in_ram_tantivy_index (
) -> Result<TantivyIndex, Box<dyn Error>> {
  tantivy_index_from_index (
    Index::create_in_ram ( mk_tantivy_schema () ) ) }

/// Removes any existing search index at given path,
/// creates a new one there,
/// and populates it.
///
/// PITFALL: The search index is not the data it indexes.
/// This only deletes the former.
pub fn wipe_then_init_tantivy_db (
  nodes      : &[Graphnode],
  index_path : &Path,
) -> Result<(TantivyIndex, usize), Box<dyn Error>> {
  let tantivy_index : TantivyIndex =
    create_empty_tantivy_index (index_path)?;
  let tantivy_nodes : Vec<GraphnodeInTantivy> =
    nodes . iter () . map (GraphnodeInTantivy::from) . collect ();
  let indexed_count =
    update_index_with_nodes (&tantivy_nodes, &tantivy_index)?;
  Ok ((tantivy_index, indexed_count))
}
