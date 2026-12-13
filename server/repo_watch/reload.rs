//! A batch of '.skg' paths that changed on disk becomes one runtime
//! generation, as a save's does: each changed node's telescope is read
//! again from every skgrepo, and the nodes that differ from the graph
//! are written to it (or deleted from it) as nodeInstructions, through
//! the save's incremental validation ('prepare_graph_update'). A
//! buffer that showed a node so reloaded is then stale: its baseline's
//! copy no longer matches the graph. Its save is refused only if it
//! edited that node, and otherwise leaves the node as the graph has it
//! ('server/from_text/save_staleness.rs').
//!
//! Nothing is written to disk: the files are already what the graph
//! should say. A file that cannot be read leaves its node as the graph
//! has it, with a problem in the notice; a batch that fails
//! validation leaves the whole graph as it was, and its paths come
//! back to be tried with the next batch.

use crate::dbs::filesystem::one_node::sections_of_pid_on_disk;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::prepared_update::{
  PreparedGraphUpdate, prepare_graph_update};
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::echoed_text::notes_reading_through_any_of;
use crate::git_ops::git_snapshot::forget_cached_git_snapshots;
use crate::repo_watch::own_writes::{canonical_directory, is_own_write_then_forget};
use crate::save::{emit_telescope_warnings, enqueue_tantivy_delta};
use crate::telescope::compose::compose_telescope_collecting_warnings;
use crate::telescope::invariants::{TelescopeViolation, affected_telescope_warnings};
use crate::telescope::types::{
  CompositionWarning, IllegalEdit, IllegalSections, Telescope, separate_illegal_sections};
use crate::types::env::{MutationGate, RuntimeGeneration, SkgEnv};
use crate::types::config::SkgConfig;
use crate::types::links::node_link;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;
use crate::types::nodes::fs::GraphnodeOnDisk;
use crate::types::save::{DeleteNode, NodeInstruction, SaveNode};

use futures::executor::block_on;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::PathBuf;
use std::sync::Arc;
use tokio::sync::MutexGuard;

/// What one batch did, for every connection to report
/// ('server/serve/handlers/repo_files_reloaded.rs').
#[derive(Clone, Debug, Default)]
pub struct RepoChangeNotice {
  /// The generation the batch was swapped in as; None when nothing
  /// was reloaded.
  pub generation : Option<u64>,
  /// The nodes the batch wrote to or deleted from the graph, or whose
  /// illegal edits it changed.
  pub changed_pids : HashSet<ID>,
  /// The notes that echo a field and whose follow chain, under no
  /// restriction, passes through a pid of 'changed_pids', in the graph
  /// before the batch or after it ('notes_reading_through_any_of'):
  /// what they show may have changed though their files did not. Empty
  /// where no note echoes a field.
  pub notes_reading_through_changed_pids : HashSet<ID>,
  /// For each skgrepo, in declaration order, how many of its files the
  /// batch reloaded.
  pub files_reloaded : Vec<(SkgrepoName, usize)>,
  /// What could not be reloaded.
  pub problems : Vec<RepoChangeProblem>,
  /// Whether a foreign skgrepo's file was reloaded. The diff view
  /// reads foreign skgrepos from their worktree, so its graph
  /// straddle is then stale.
  pub foreign_files_reloaded : bool,
}

/// One thing a batch could not reload, and the skgrepos it
/// concerns, so that a connection whose skgrepo restriction hides one
/// of them is not told of it.
#[derive(Clone, Debug)]
pub struct RepoChangeProblem {
  pub skgrepos : Vec<SkgrepoName>,
  pub message  : String,
}

impl RepoChangeNotice {
  /// Whether there is anything to tell a connection.
  pub fn is_empty (
    &self,
  ) -> bool {
    self . files_reloaded . is_empty () && self . problems . is_empty () }
}

/// A changed '.skg' file of a configured skgrepo.
#[derive(Clone, Debug)]
struct ChangedSkgFile {
  path    : PathBuf,
  skgrepo : SkgrepoName,
  pid     : ID,
}

/// What reading a changed node's telescope again says to do.
enum ReadChange {
  /// The node on disk differs from the graph's.
  Write (Graphnode),
  /// No section of the node is left, and the graph has it.
  Delete (DeleteNode),
  /// Disk and graph agree.
  Nothing,
}

/// Reload the changed 'paths' (any paths; those that are not a
/// '.skg' file directly inside a configured skgrepo are ignored, and
/// so are those whose file is as the server itself last wrote it).
/// Holds the mutation gate throughout, so a batch never interleaves
/// with a save. Returns the notice and the paths to try again with
/// the next batch: those of a batch that failed validation.
pub fn reload_changed_skg_files (
  env   : &SkgEnv,
  paths : &BTreeSet<PathBuf>,
) -> (RepoChangeNotice, BTreeSet<PathBuf>) {
  let mutation_gate : MutationGate = env . mutation_gate ();
  let _mutation_guard : MutexGuard<()> = block_on ( mutation_gate . lock () );
  let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
  let config : &SkgConfig = &runtime . config;
  let base : Arc<InRustGraph> = env . runtime . legacy_graph_handle () . load_full ();
  let changed_files : Vec<ChangedSkgFile> =
    changed_skg_files_of_configured_skgrepos (config, paths)
    . into_iter ()
    . filter ( |file| ! is_own_write_then_forget (&file . path) )
    . collect ();
  let mut notice : RepoChangeNotice = RepoChangeNotice::default ();
  if changed_files . is_empty () {
    return (notice, BTreeSet::new ()); }
  let files_by_pid : BTreeMap<ID, Vec<ChangedSkgFile>> = {
    let mut by_pid : BTreeMap<ID, Vec<ChangedSkgFile>> = BTreeMap::new ();
    for file in changed_files {
      by_pid . entry (file . pid . clone ()) . or_default () . push (file); }
    by_pid };
  let ReadChanges { nodeInstructions, illegal_edits, reloaded_pids } =
    read_changes_of_pids (config, &base, &files_by_pid, &mut notice . problems);
  if reloaded_pids . is_empty () {
    return (notice, BTreeSet::new ()); }
  let prepared : PreparedGraphUpdate =
    match prepare_graph_update (config, base . clone (), nodeInstructions) {
      Ok (prepared) => prepared,
      Err (error) => {
        let retry : BTreeSet<PathBuf> =
          files_of_pids (&reloaded_pids, &files_by_pid)
          . map ( |file| file . path . clone () )
          . collect ();
        notice . problems . push ( RepoChangeProblem {
          skgrepos : skgrepos_of ( files_of_pids (&reloaded_pids, &files_by_pid) ),
          message  : format! (
            "Files that changed on disk could not be reloaded, so the server keeps serving its previous graph; they are tried again with the next change on disk:\n{}",
            error ), } );
        return (notice, retry); }, };
  let telescope_warnings : Vec<(ID, TelescopeViolation)> =
    affected_telescope_warnings (
      config, &base, prepared . candidate (),
      prepared . saved_pids (), prepared . affected_gnids ());
  let candidate : InRustGraph = {
    let mut candidate : InRustGraph = (**prepared . candidate ()) . clone ();
    for (pid, edits) in illegal_edits {
      if edits . is_empty () { candidate . illegal_edits . remove (&pid); }
      else { candidate . illegal_edits . insert (pid, edits); }}
    candidate };
  let swapped_in : Arc<RuntimeGeneration> = env . runtime . swap_in (
    runtime . config . clone (), Arc::new (candidate),
    runtime . tantivy_index . clone () );
  enqueue_tantivy_delta (
    &swapped_in . graph, &runtime . tantivy_index,
    prepared . nodeInstructions () . to_vec () );
  emit_telescope_warnings (&telescope_warnings);
  let reloaded_files : Vec<&ChangedSkgFile> =
    files_of_pids (&reloaded_pids, &files_by_pid) . collect ();
  notice . foreign_files_reloaded = reloaded_files . iter ()
    . any ( |file| ! config . skgrepo_is_owned (&file . skgrepo) );
  if notice . foreign_files_reloaded {
    if let Err (e) = forget_cached_git_snapshots () {
      tracing::warn! ( error = %e, "could not forget the cached git snapshots" ); }}
  notice . files_reloaded = config . ordered_skgrepos () . into_iter ()
    . filter_map ( |skgrepo| {
      let count : usize = reloaded_files . iter ()
        . filter ( |file| file . skgrepo == skgrepo ) . count ();
      (count > 0) . then_some ((skgrepo, count)) } )
    . collect ();
  notice . changed_pids = reloaded_pids . into_iter () . collect ();
  notice . notes_reading_through_changed_pids =
    notes_reading_through_any_of (&base, &notice . changed_pids) . into_iter ()
    . chain ( notes_reading_through_any_of (&swapped_in . graph, &notice . changed_pids) )
    . collect ();
  notice . generation = Some (swapped_in . generation);
  tracing::info! (
    generation = swapped_in . generation,
    nodes = notice . changed_pids . len (),
    "reloaded .skg files that changed on disk" );
  (notice, BTreeSet::new ()) }

/// What a batch's changed nodes, read again, say to do.
struct ReadChanges {
  /// What to write to or delete from the graph.
  nodeInstructions : Vec<NodeInstruction>,
  /// The illegal edits of each node in 'reloaded_pids', as now read.
  illegal_edits    : HashMap<ID, Vec<IllegalEdit>>,
  /// The nodes that differ from the graph, or whose illegal edits do.
  reloaded_pids    : BTreeSet<ID>,
}

/// Read each node of 'files_by_pid' again. A node that cannot be read
/// is left as 'base' has it, and adds to 'problems'.
fn read_changes_of_pids (
  config       : &SkgConfig,
  base         : &InRustGraph,
  files_by_pid : &BTreeMap<ID, Vec<ChangedSkgFile>>,
  problems     : &mut Vec<RepoChangeProblem>,
) -> ReadChanges {
  let mut nodeInstructions : Vec<NodeInstruction> = Vec::new ();
  let mut illegal_edits : HashMap<ID, Vec<IllegalEdit>> = HashMap::new ();
  let mut reloaded_pids : BTreeSet<ID> = BTreeSet::new ();
  for (pid, files) in files_by_pid {
    match read_change_of_pid (config, base, pid) {
      Err (message) =>
        problems . push ( RepoChangeProblem {
          skgrepos : skgrepos_of (files),
          message  : format! (
            "Node {} changed on disk but could not be read, so the server keeps serving its previous version: {}",
            node_link (pid, &pid . 0), message ), } ),
      Ok ((change, illegal)) => {
        let illegal_edits_changed : bool =
          base . illegal_edits . get (pid) . cloned () . unwrap_or_default ()
          != illegal;
        let wrote : bool = match change {
          ReadChange::Write (node) => {
            nodeInstructions . push ( NodeInstruction::Save (SaveNode (node)) );
            true },
          ReadChange::Delete (delete) => {
            nodeInstructions . push ( NodeInstruction::Delete (delete) );
            true },
          ReadChange::Nothing => false, };
        if wrote || illegal_edits_changed {
          illegal_edits . insert ( pid . clone (), illegal );
          reloaded_pids . insert ( pid . clone () ); }}, }}
  ReadChanges { nodeInstructions, illegal_edits, reloaded_pids } }

/// The changed files of the nodes 'pids', each a key of 'files_by_pid'.
fn files_of_pids<'a> (
  pids         : &'a BTreeSet<ID>,
  files_by_pid : &'a BTreeMap<ID, Vec<ChangedSkgFile>>,
) -> impl Iterator<Item = &'a ChangedSkgFile> {
  pids . iter () . flat_map ( |pid| files_by_pid [pid] . iter () ) }

/// The '.skg' files among 'paths' that sit directly in a configured
/// skgrepo's directory, each with its skgrepo and the pid its name
/// gives.
fn changed_skg_files_of_configured_skgrepos (
  config : &SkgConfig,
  paths  : &BTreeSet<PathBuf>,
) -> Vec<ChangedSkgFile> {
  let skgrepo_of_directory : HashMap<PathBuf, SkgrepoName> =
    config . skgrepos . iter ()
    . map ( |(name, skgrepo)| ( canonical_directory (&skgrepo . path),
                                name . clone () ))
    . collect ();
  paths . iter ()
    . filter ( |path| path . extension () . is_some_and ( |ext| ext == "skg" ))
    . filter_map ( |path| {
      let skgrepo : &SkgrepoName =
        skgrepo_of_directory . get ( &canonical_directory ( path . parent () ? )) ?;
      let pid : ID = ID ( path . file_stem () ? . to_str () ? . to_string () );
      Some ( ChangedSkgFile {
        path : path . clone (), skgrepo : skgrepo . clone (), pid } ) } )
    . collect () }

/// What the node 'pid' on disk says to do to the graph, and its
/// illegal edits (the owned sections a foreign node's telescope
/// carries, which the graph records apart, as a load does).
fn read_change_of_pid (
  config : &SkgConfig,
  base   : &InRustGraph,
  pid    : &ID,
) -> Result<(ReadChange, Vec<IllegalEdit>), String> {
  let sections : Vec<(SkgrepoName, GraphnodeOnDisk)> =
    sections_of_pid_on_disk (config, pid)
    . map_err ( |e| e . to_string () ) ?;
  let in_graph : Option<Graphnode> = graphnode_from_graph (base, pid)
    . filter ( |node| &node . pid == pid )
    . map ( |mut node| { node . normalize_gnids (); node } );
  if sections . is_empty () {
    return Ok (( match in_graph {
      Some (node) => ReadChange::Delete ( DeleteNode {
        gnid : pid . clone (), home_skgrepo : node . home_skgrepo, } ),
      None => ReadChange::Nothing, },
      Vec::new () )); }
  let (sections, illegal) : (Vec<(SkgrepoName, GraphnodeOnDisk)>, Option<IllegalSections>) =
    separate_illegal_sections (sections, config);
  let illegal_edits : Vec<IllegalEdit> =
    illegal . map ( |illegal| illegal . owned ) . unwrap_or_default ();
  let telescope : Telescope = Telescope::try_new (pid . clone (), sections, config)
    . map_err ( |e| e . to_string () ) ?;
  let resolve = |gnid : &ID| -> ID {
    base . pid_of (gnid) . unwrap_or_else ( || gnid . clone () ) };
  let (mut node, composition_warnings) : (Graphnode, Vec<CompositionWarning>) =
    compose_telescope_collecting_warnings (telescope, &resolve)
    . map_err ( |e| e . to_string () ) ?;
  for warning in &composition_warnings {
    tracing::warn! ( pid = %pid, warning = %warning,
                     "telescope composition warning in a file changed on disk" ); }
  node . normalize_gnids ();
  let change : ReadChange =
    if in_graph . as_ref () == Some (&node) { ReadChange::Nothing }
    else { ReadChange::Write (node) };
  Ok ((change, illegal_edits)) }

/// The distinct skgrepos of 'files', in the order first met.
fn skgrepos_of<'a> (
  files : impl IntoIterator<Item = &'a ChangedSkgFile>,
) -> Vec<SkgrepoName> {
  let mut skgrepos : Vec<SkgrepoName> = Vec::new ();
  for file in files {
    if ! skgrepos . contains (&file . skgrepo) {
      skgrepos . push ( file . skgrepo . clone () ); }}
  skgrepos }
