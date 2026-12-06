//! This module implements 'local fieldIntent collection', which is
//! how the save path extracts instructions from a buffer. The name
//! refers to its central property: extraction is one pure traversal
//! in which each buffer position reads only itself and its direct
//! children, plus a context that flows down from its ancestors. The
//! glossary's "local fieldIntent collection" defines it.
//! .
//! Beyond listing the submodules, this mod file defines the composed
//! pipeline, 'extract_nonmergeSavePlan_locally'. That function runs
//! the traversal ('traverse'), and then the downstream stages in
//! order: text-claim validation ('validate_text_claims'), lowering
//! ('lower'), visibility resolution ('resolve_visibility'), disk
//! supplementation (from 'super::supplement_from_disk'), the
//! echoed-text step ('crate::echoed_text::settle_echoed_fields'),
//! and finally the noop filter (defined below). The pipeline's types, and the
//! instructionMerge that accumulates emissions, are 'types'; which
//! buffer positions count as members of their parent's folder,
//! 'predicates'.

pub mod predicates;
pub mod types;
pub mod traverse;
pub mod lower;
pub mod resolve_visibility;
pub mod validate_text_claims;

use crate::dbs::node_lookup::graphnode_from_graph;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::echoed_text::settle_echoed_fields;
use crate::from_text::mirrored_content_edits::MirroredContentGestures;
use crate::from_text::save_staleness::OccurrenceInTheBaseline;
use crate::from_text::supplement_from_disk::{
  build_diskSupplemented_nodeInstructions,
  NodeInstructions_with_Repomoves,
  refuse_nodeMerge_with_restricted_sections };
use crate::from_text::validate::{buffernode_differs_from_disknode, suppress_writes_to_restricted_nodes};
use crate::refresh::ancestry::parent_reads_claims;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::ID;
use crate::types::save::{
  NodeInstruction, PostSkgsaveCommitNoticeCandidate, SaveNode, SkgrepoMove };
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::{
  NodeEditRequest, Viewnode, ViewnodeKind, Vognode};
use crate::types::viewnode::folder::Folder;
use lower::{lower_collected_fieldIntents, nodeMerge_pairs, LoweringOutput};
use predicates::children_are_its_whole_content;
use resolve_visibility::resolve_visibility;
use traverse::collect_instructions_locally;
use types::CollectedFieldIntents;
use validate_text_claims::validate_text_claims;

use ego_tree::NodeRef;
use std::error::Error;
use std::collections::{BTreeMap, HashSet};

pub struct NonmergeSavePlan {
  pub node_instructions : Vec<NodeInstruction>,
  pub skgrepo_moves : Vec<SkgrepoMove>,
  pub flag_targets : HashSet<ID>,
  pub warnings     : Vec<String>, // nonfatal, destined for SaveResponse.warnings (e.g. restricted-node rewrite suppression)
  pub post_skgsave_commit_notice_candidates : Vec<PostSkgsaveCommitNoticeCandidate>,
}

/// This is the whole non-nodeMerge half of save extraction, done via
/// local fieldIntent collection. It returns the plan, plus the
/// (acquirer, acquiree) pairs that the nodeMerge half consumes.
/// 'is_diff_view' says whether 'viewforest' is a buffer of the diff
/// view ('resolve_visibility'). 'baseline_occurrences' are the
/// occurrences of the saved buffer's baseline, by pid
/// ('WhatTheBaselineShows::occurrences'): what the server drew, which
/// the text claims and the echoed-text step compare the buffer with.
/// The baseline's own extraction passes its own.
/// 'mirrored_content_gestures' are what the check of the
/// mirrored-content folders read from the buffer against its baseline
/// ('mirrored_content_edits'), which visibility resolution writes; the
/// baseline's own extraction passes none, since they exist only as a
/// difference between the two.
#[allow(non_snake_case)]
pub fn extract_nonmergeSavePlan_locally_in_graph (
  viewforest             : &ViewForest,
  graph                  : &InRustGraph,
  config                 : &SkgConfig,
  skgrepo_restriction    : &SkgrepoRestriction,
  is_diff_view           : bool,
  baseline_occurrences   : &BTreeMap<ID, Vec<OccurrenceInTheBaseline>>,
  mirrored_content_gestures : &MirroredContentGestures,
) -> Result<(NonmergeSavePlan, Vec<(ID, ID)>), Box<dyn Error>> {
  let _span : tracing::span::EnteredSpan = tracing::info_span!(
    "extract_nonmergeSavePlan_locally" ). entered();
  let collected : CollectedFieldIntents =
    collect_instructions_locally (
      viewforest, & |skgrepo| config . skgrepo_is_owned (skgrepo) )
    . map_err ( |e| -> Box<dyn Error> { e . into() } ) ?;
  validate_text_claims (
    &collected, graph, skgrepo_restriction, baseline_occurrences ) ?;
  let flag_targets : HashSet<ID> = collected . by_pid . iter ()
    . filter_map ( |(pid, entry)|
      entry . flag . map ( |_| pid . clone () ) )
    . collect ();
  let nodeMerge_acquisitions : Vec<(ID, ID)> =
    nodeMerge_pairs (&collected);
  let (resolved, post_skgsave_commit_notice_candidates)
    : (lower::LoweredNodeIntents, Vec<PostSkgsaveCommitNoticeCandidate>) = {
    let LoweringOutput { intents, member_as_such_visibility,
                         hidden_outside, follows_folder_members } =
      lower_collected_fieldIntents (collected)
      . map_err ( |e| -> Box<dyn Error> { e . into() } ) ?;
    resolve_visibility (
      intents, &member_as_such_visibility,
      &hidden_outside, &follows_folder_members, mirrored_content_gestures,
      graph, config, skgrepo_restriction, is_diff_view ) ? };
  let (with_disk, title_and_body_from_the_buffer)
    : (NodeInstructions_with_Repomoves, Vec<bool>) = {
    let intents : Vec<lower::NodeIntent> = resolved . into_ordered_intents ();
    let from_the_buffer : Vec<bool> = // in step with the supplemented instructions, one per nodeIntent
      intents . iter ()
      . map ( lower::NodeIntent::title_and_body_came_from_the_buffer )
      . collect ();
    ( build_diskSupplemented_nodeInstructions (
        intents, graph, config, skgrepo_restriction ) ?,
      from_the_buffer ) };
  let settled : Vec<NodeInstruction> =
    // Before the noop filter, and every later comparison that judges
    // an edit, so that each sees the settled node.
    settle_echoed_fields (
      with_disk . instructions, &title_and_body_from_the_buffer,
      graph, skgrepo_restriction, baseline_occurrences );
  let sans_noops : Vec<NodeInstruction> =
    filter_wouldbe_noop_nodeInstructions (graph, settled);
  let (node_instructions, skgrepo_moves, suppressed_writes)
    : (Vec<NodeInstruction>, Vec<SkgrepoMove>, bool)
    = suppress_writes_to_restricted_nodes (
        sans_noops, with_disk . skgrepo_moves,
        graph, skgrepo_restriction );
  let (nodeMerge_acquisitions, suppressed_merges)
    : (Vec<(ID, ID)>, bool)
    = suppress_nodeMerges_of_restricted_nodes (
        nodeMerge_acquisitions, graph, config, skgrepo_restriction ) ?;
  let mut warnings : Vec<String> =
    if suppressed_writes || suppressed_merges {
      vec! [ "Restricted nodes present in saved buffer remain unchanged in graph."
             . to_string () ] }
    else { Vec::new () };
  warnings . extend ( orphan_warnings (viewforest, graph) );
  Ok (( NonmergeSavePlan {
          node_instructions,
          skgrepo_moves,
          flag_targets,
          warnings,
          post_skgsave_commit_notice_candidates },
        nodeMerge_acquisitions )) }

/// The (acquirer, acquiree) pairs the save keeps, and whether it
/// dropped any. Unrestricted, it keeps them all. A nodeMerge writes
/// both nodes' files; under a restricted set it is suppressed unless
/// the graph has both nodes and neither is restricted, and refused
/// when either has a restricted section (the API doc's
/// "Restricted-skgrepo nodes").
fn suppress_nodeMerges_of_restricted_nodes (
  nodeMerge_acquisitions : Vec<(ID, ID)>,
  graph                  : &InRustGraph,
  config                 : &SkgConfig,
  skgrepo_restriction    : &SkgrepoRestriction,
) -> Result<(Vec<(ID, ID)>, bool), Box<dyn Error>> {
  if skgrepo_restriction . is_unrestricted () {
    return Ok ((nodeMerge_acquisitions, false)); }
  let restriction : &SkgrepoRestriction = skgrepo_restriction;
  let shown : &dyn Fn (&ID) -> bool = &|gnid : &ID| -> bool {
    graph . node_is_shown (gnid, restriction) };
  let before : usize = nodeMerge_acquisitions . len ();
  let kept : Vec<(ID, ID)> =
    nodeMerge_acquisitions . into_iter ()
    . filter ( |(acquirer, acquiree)|
        shown (acquirer) && shown (acquiree) )
    . collect ();
  for (acquirer, acquiree) in &kept {
    refuse_nodeMerge_with_restricted_sections (
      config, restriction,
      &graph . pid_else_raw_id (acquirer),
      &graph . pid_else_raw_id (acquiree) )
      . map_err ( |e| -> Box<dyn Error> { e . into () } ) ?; }
  let suppressed : bool = kept . len () < before;
  Ok ((kept, suppressed)) }

/// One warning per orphan graphnode the save creates: a node from a
/// headline typed under a parent that reads no claims
/// ('parent_reads_claims': a write-protected occurrence, a ghost, a
/// gnid-only vognode, a tombstone, a write-protected folder), or
/// under an editable member as such moved out of its followed-and-followers folder,
/// whose children the save reads as no list
/// ('children_are_its_whole_content'). The node
/// is saved, and no list contains it. Under a tombstone, the headline
/// takes its skgrepo from the nearest occurrence above
/// ('complete_occurrence_skgrepo'), as under a ghost. A root is not
/// one: the user typed it where no list is. The warning names the
/// headline by its title and new gnid; the headline has no viewnode ID
/// until the rerender gives it one.
fn orphan_warnings (
  viewforest : &ViewForest,
  graph      : &InRustGraph,
) -> Vec<String> {
  viewforest . nodes ()
    . filter ( |node| is_created_as_an_orphan (viewforest, *node, graph) )
    . map ( |node| format! (
      "{}\n{}",
      "Created an orphan graphnode, a node that no list contains, from a headline whose parent reads no claims:",
      node . value () . headline_name ()
        . org_subheadline_of_a_node_this_save_created () ))
    . collect () }

/// Whether the save creates a node from 'node', an editable occurrence
/// without a delete request whose gnid the graph lacks, and its parent
/// reads no claims. (A claiming child of a followed-and-followers folder is a
/// followee as such, which the save does not create. A child typed under
/// an editable member as such has a parent that reads claims: it
/// joins the member's content, or the save is refused, as a node moved
/// there does.)
fn is_created_as_an_orphan (
  viewforest : &ViewForest,
  node       : NodeRef<Viewnode>,
  graph      : &InRustGraph,
) -> bool {
  let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) = &node . value () . kind
    else { return false; };
  let Some (parent) : Option<NodeRef<Viewnode>> = node . parent () else { return false; };
  let created : bool =
    ! occurrence . is_writeProtected ()
    && ! matches! ( occurrence . edit_request (), Some (NodeEditRequest::Delete) )
    && graph . pid_of (&occurrence . gnid) . is_none ();
  created
  && match &parent . value () . kind {
    ViewnodeKind::BufferRoot => false,
    ViewnodeKind::Folder (Folder::Follows) if occurrence . claimsMembership => false,
    ViewnodeKind::Vognode (Vognode::Occurrence (parent_occurrence))
      if ! parent_occurrence . is_writeProtected ()
         && ! children_are_its_whole_content (parent_occurrence) =>
      ! parent . parent () . is_some_and ( |grandparent| matches! (
          grandparent . value () . kind, ViewnodeKind::Folder (Folder::Follows) )),
    _ => ! parent_reads_claims (viewforest, parent . id ()), } }

/// Transitional compatibility for direct extraction tests.
pub fn extract_nonmergeSavePlan_locally (
  viewforest             : &ViewForest,
  config                 : &SkgConfig,
  skgrepo_restriction    : &SkgrepoRestriction,
) -> Result<(NonmergeSavePlan, Vec<(ID, ID)>), Box<dyn Error>> {
  let nodes = crate::dbs::filesystem::multiple_nodes
    ::read_all_skg_files_from_skgrepos (config)?;
  let graph = InRustGraph::from_graphnodes (&nodes);
  extract_nonmergeSavePlan_locally_in_graph (
    viewforest, &graph, config, skgrepo_restriction, false,
    &BTreeMap::new (), &MirroredContentGestures::default () ) }

/// Filters out Save instructions that would be no-ops,
/// because they match the pre-save in-Rust graph entry
/// (nothing changed). Delete instructions and new nodes (not yet
/// in the in-Rust graph) are kept. This runs after disk
/// supplementation so unspecified fields have already been restored
/// to their disk values before comparison.
fn filter_wouldbe_noop_nodeInstructions (
  graph        : &InRustGraph,
  instructions : Vec<NodeInstruction>,
) -> Vec<NodeInstruction> {
  let initial_count : usize = instructions . len();
  let filtered      : Vec<NodeInstruction> = instructions
    . into_iter()
    . filter(|instr| match instr {
      NodeInstruction::Save(SaveNode (node)) => {
        match graphnode_from_graph (graph, &node . pid) {
          Some (pre_save) =>
            buffernode_differs_from_disknode (node, &pre_save),
          None => true, }}
      NodeInstruction::Delete (_) => true, })
    . collect();
  let removed_count : usize = initial_count - filtered . len();
  tracing::debug!("filter_wouldbe_noop_nodeInstructions: \
             kept {} of {} instructions ({} unchanged filtered out)",
            filtered . len(), initial_count, removed_count);
  filtered }

#[cfg(test)]
mod flag_noop_filter_tests {
  use super::*;
  use crate::types::misc::SkgrepoName;
  use crate::types::nodes::complete::{
    Flag, Graphnode, empty_graphnode};

  fn node (
    pid   : &str,
    flags : Vec<Flag>,
  ) -> Graphnode {
    Graphnode {
      pid          : ID::from (pid),
      home_skgrepo : SkgrepoName::from ("main"),
      title        : pid . to_string (),
      flags,
      .. empty_graphnode () }}

  #[test]
  fn flag_only_changes_survive_the_noop_filter () {
    let disk_nodes : Vec<Graphnode> = ["root", "left", "right"]
      . into_iter ()
      . map (|pid| node (pid, Vec::new ()))
      . collect ();
    let graph = InRustGraph::from_graphnodes (&disk_nodes);
    let requested : Vec<NodeInstruction> = disk_nodes . iter ()
      . cloned ()
      . map (|mut candidate| {
        candidate . flags . push (Flag::NoSearchMatching);
        NodeInstruction::Save (SaveNode (candidate)) })
      . collect ();
    let kept = filter_wouldbe_noop_nodeInstructions (&graph, requested);
    assert_eq! (kept . len (), 3,
      "flag-only saves must not be discarded as unchanged");

    let unchanged : Vec<NodeInstruction> = disk_nodes . into_iter ()
      . map (|candidate| NodeInstruction::Save (SaveNode (candidate)))
      . collect ();
    assert! (filter_wouldbe_noop_nodeInstructions (&graph, unchanged) . is_empty ());
  }

  #[test]
  fn clearing_the_only_flag_survives_the_noop_filter () {
    let disk = node (
      "root", vec![Flag::NoSearchMatching]);
    let graph = InRustGraph::from_graphnodes (&[disk . clone ()]);
    let cleared = node ("root", Vec::new ());
    assert_eq! (filter_wouldbe_noop_nodeInstructions (
      &graph, vec![NodeInstruction::Save (SaveNode (cleared))]) . len (), 1);
  }
}
