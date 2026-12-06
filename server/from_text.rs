//! A save's first half: from the text of a buffer the user saves to a
//! validated plan ('SavePlan'), with nothing written.
//! 'buffer_to_validated_saveplan_with_follow_skgrepos_in_graph' parses the buffer into a viewforest, validates it, extracts one
//! instruction per node, supplements it from disk, applies the foreign
//! write policy (which turns an edit of a foreign node into a follower),
//! and checks the plan as a whole; its doc lists the stages. Carrying
//! the plan out is 'server/save.rs'; the request is
//! 'serve/handlers/save_buffer.rs'.
//! - 'buffer_to_viewnodes': parsing the text into a viewforest, with
//!   what headlines leave out supplied, and the tree's validation.
//! - 'local_fieldintent_collection': extracting each node's
//!   instructions from the viewforest.
//! - 'supplement_from_disk': filling the fields a buffer leaves
//!   unspecified from disk.
//! - 'validate': the foreign write policy and the cross-plan checks.
//! - 'follow': turning an edit of a foreign node into a follower.
//! - 'write_protected_edits': edits on write-protected occurrences.
//! - 'mirrored_content_edits': the changes a save reads in the
//!   mirrored-content folders, and the refusal of every other.
//! - 'save_staleness': what the saved buffer's baseline shows, and the
//!   graphnodes the graph changed under the buffer.
//! - 'strandeds': what moving a node between skgrepos strands.
//! - 'weave': keeping list members a restricted view could not show.
//! - 'hide_report': what a save hides, in words.
//! - 'file_what_is_written_in': a reply typed in the unread list.

pub mod buffer_to_viewnodes;
pub mod file_what_is_written_in;
pub mod follow;
pub mod hide_report;
pub mod mirrored_content_edits;
pub mod write_protected_edits;
pub mod local_fieldintent_collection;
pub mod save_staleness;
pub mod strandeds;
pub mod supplement_from_disk;
pub mod weave;
pub mod validate;

use crate::skgrepo_sets::SkgrepoRestriction;
use crate::consts::UNREACHABLE_ECHOED_TITLE;
use crate::types::errors::{BufferValidationError, HeadlineName, SaveError};
use crate::types::config::SkgConfig;
use crate::types::misc::ID;
use crate::types::save::{NodeInstruction, SavePlan, SkgrepoMove, UneditedStaleGraphnode};
use mirrored_content_edits::MirroredContentGestures;
use save_staleness::{WhatTheBaselineShows, without_unedited_stale_saves};
use crate::types::tree::forest::ViewForest;
use crate::types::views_state::Perspective;

use buffer_to_viewnodes::uninterpreted::org_to_viewforest;
use buffer_to_viewnodes::add_missing_info::IdResolution;
use buffer_to_viewnodes::add_missing_info::WhatTheParseSupplied;
use follow::{
  CloneSkgrepoInputs,
  explicit_new_child_skgrepos_for_foreign_vognodes,
  follow_spec_from_buffer_node,
  new_foreign_nodes_adopting_clone_skgrepos,
  owned_ancestor_skgrepos_for_foreign_vognodes,
  validate_follow_specs_in_graph};
use local_fieldintent_collection::NonmergeSavePlan;
use validate::{
  refuse_records_landing_restricted,
  validate_and_filter_foreign_instructions,
  validate_no_simultaneous_delete_and_nodeMerge,
  validate_no_simultaneous_move_and_nodeMerge};

use crate::dbs::node_lookup::graphnode_by_gnid;
use crate::types::nodes::complete::Graphnode;
use crate::types::viewnode::{ViewnodeKind, Vognode, ViewRequest};
use ego_tree::iter::Edge;
use std::collections::{HashMap, HashSet};
use crate::types::misc::SkgrepoName;
use crate::types::save::Followspec;

/// Save preparation deliberately validates at several
/// data-maturity stages:
/// - raw org parse: errors only visible before tree construction;
/// - the parsed viewforest, its missing gnids and skgrepos supplied:
///   global/local buffer structure, then saved-view role policy;
/// - disk-supplemented NodeInstructions: unedited stale graphnodes
///   left out ('without_unedited_stale_saves'), then foreign write
///   policy;
/// - non-nodeMerge plan plus the merge pairs: cross-plan
///   repo-move/nodeMerge and delete/nodeMerge policy.
///
/// The plan carries the merge pairs, not the NodeMerge triples: those
/// are built in 'prepare_save_under_mutation_gate', from the graph as
/// the save's ordinary nodeInstructions leave it.
///
/// Returns the saved view, the plan derived from it, and nonfatal
/// parse warnings (e.g. discarded folder headline text, destined for
/// 'SaveResponse.warnings'). View and plan are
/// kept apart: the graph-mutation
/// step consumes only the SavePlan; the rerender step consumes the ViewForest
/// (plus the plan's PIDs, for collateral selection). One parse produces both.
pub fn buffer_to_validated_saveplan_in_graph (
  buffer_text        : &str,
  graph              : &crate::dbs::in_rust_graph::InRustGraph,
  config             : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Result<(ViewForest, SavePlan, Vec<String>), SaveError> {
  // No user-set clone skgrepos: every follower's skgrepo resolves by
  // inference-else-default. The follow-confirmation re-save uses the
  // '_with_follow_skgrepos_in_graph' entry below. No baseline: nothing is stale.
  buffer_to_validated_saveplan_with_follow_skgrepos_in_graph (
    buffer_text, graph, config, skgrepo_restriction, &HashMap::new (),
    &WhatTheBaselineShows::default (), Perspective::RootHomes, false )
    }

/// As 'buffer_to_validated_saveplan_in_graph', but with the per-follow clone
/// skgrepos the user chose in the confirmation buffer ('follow_skgrepos',
/// keyed by each followed node N's pid). These take priority over the
/// inferred/default skgrepo when each clone's skgrepo is resolved.
/// 'baseline' is what the saved buffer's baseline shows
/// ('what_the_baseline_shows' in
/// 'server/from_text/save_staleness.rs'): of its writes, the
/// copies of the graphnodes the graph changed after the buffer was
/// rendered, the plan leaves out the ones the buffer did not edit; and
/// the write-protected check excuses an occurrence that shows a title
/// or home skgrepo as one of the baseline's occurrences does.
/// 'perspective' is the perspective the buffer was drawn
/// from, against which its '(inPlaceOf N)' parts are checked.
/// 'is_diff_view' says whether the buffer is one of the diff view's
/// ('resolve_visibility').
pub fn buffer_to_validated_saveplan_with_follow_skgrepos_in_graph (
  buffer_text        : &str,
  graph              : &crate::dbs::in_rust_graph::InRustGraph,
  config             : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  follow_skgrepos      : &HashMap<ID, SkgrepoName>,
  baseline           : &WhatTheBaselineShows,
  perspective        : Perspective,
  is_diff_view       : bool,
) -> Result<(ViewForest, SavePlan, Vec<String>), SaveError> {
  let ( mut viewforest, parsing_warnings, supplied, mirrored_content_gestures )
    : ( ViewForest, Vec<String>, WhatTheParseSupplied, MirroredContentGestures )
    = parse_and_validate_buffer (
        buffer_text, graph, config, skgrepo_restriction, baseline,
        &perspective ) ?;
  let refusal = |errors : Vec<BufferValidationError>| -> SaveError {
    // Warnings always accompany errors (decided 2026-06-12): the
    // parse-time warnings collected so far ride out with the abort.
    SaveError::BufferValidationErrors {
      errors, warnings : parsing_warnings . clone () } };
  let refuse_unless_empty = |errors : Vec<BufferValidationError>|
  -> Result<(), SaveError> {
    if errors . is_empty () { Ok (()) } else { Err (refusal (errors)) } };
  let ( nonmerge_plan, nodeMerge_acquisitions )
    : ( NonmergeSavePlan, Vec<(ID, ID)> )
    = crate::from_text::local_fieldintent_collection
      ::extract_nonmergeSavePlan_locally_in_graph (
        &viewforest, graph, config, skgrepo_restriction, is_diff_view,
        &baseline . occurrences, &mirrored_content_gestures )
 . map_err (SaveError::DatabaseError) ?;
  let ( nonmerge_plan, unedited_stale_graphnodes )
    : ( NonmergeSavePlan, Vec<UneditedStaleGraphnode> ) =
  { // Before any validator judges them: an unedited stale graphnode
    // is neither followed nor moved back, and never refuses the save.
    let (node_instructions, skgrepo_moves, unedited)
      : (Vec<NodeInstruction>, Vec<SkgrepoMove>, Vec<UneditedStaleGraphnode>) =
      without_unedited_stale_saves (
        graph, skgrepo_restriction, &baseline . writes,
        nonmerge_plan . node_instructions, nonmerge_plan . skgrepo_moves );
    ( NonmergeSavePlan { node_instructions, skgrepo_moves, .. nonmerge_plan },
      unedited ) };
  refuse_unless_empty (
    // A flag preference is never an implicit-follow gesture.
    // Validate while its side-channel identity is still available; the
    // ordinary foreign-write filter below sees only supplemented SaveNodes.
    errors_for_flag_edits (&nonmerge_plan . flag_targets, graph, config) ) ?;
  refuse_unless_empty (
    // Before the foreign-write policy, so that a follower's clone, which
    // takes the title of the foreign node's Save, is judged too.
    errors_for_reserved_titles (
      &viewforest, graph, &nonmerge_plan . node_instructions )) ?;
  let nodeMerge_pairs : Vec<(ID, ID)> =
    // A merge request only plans mutations; it does not mutate the saved
    // viewforest. After a successful skgsave-commit, the common edit-request
    // consumption boundary in update_views_after_save clears this request
    // together with every other `(editRequest ...)` carrier.
    // The acquiree is resolved from the ID as written (possibly an
    // extra ID) to its pid, so every later comparison is by pid.
    nodeMerge_acquisitions . into_iter ()
    . map ( |(acquirer, acquiree)| (
      graph . pid_else_raw_id (&acquirer),
      graph . pid_else_raw_id (&acquiree) ))
    . collect ();
  let ( clone_skgrepo_inputs, adopt_clone_skgrepo )
    : ( CloneSkgrepoInputs, HashMap<ID, ID> ) =
    clone_skgrepo_inputs_from_viewforest (
      &viewforest, &supplied, config, skgrepo_restriction, follow_skgrepos );
  let ( mut node_instructions, follow_specs )
    : ( Vec<NodeInstruction>, Vec<Followspec> ) =
    { let _span : tracing::span::EnteredSpan = tracing::info_span!(
        "validate_and_filter_foreign_instructions" ). entered();
      validate_and_filter_foreign_instructions (
        nonmerge_plan . node_instructions,
        &nodeMerge_pairs,
        graph,
        &clone_skgrepo_inputs,
        &adopt_clone_skgrepo,
        config,
        skgrepo_restriction )
 } . map_err (refusal) ?;
  // A reply typed in the unread list files the message it answers in
  // the follower, now that the followers are known; before the checks
  // below, which judge that write too. The saved view moves the
  // message there too, so the rerender draws it where it now lives.
  file_what_is_written_in::file_followee_members_written_in (
    &mut viewforest, graph, config, skgrepo_restriction, &follow_specs,
    & unedited_stale_graphnodes . iter ()
      . map ( |node| node . pid . clone () ) . collect (),
    &mut node_instructions )
    . map_err ( |error| refusal (
      vec! [ BufferValidationError::Other (error) ] )) ?;
  refuse_unless_empty (
    // A record that would land where the skgrepo restriction keeps
    // it out of sight is refused, before anything is written.
    refuse_records_landing_restricted (
      &node_instructions, graph, skgrepo_restriction )) ?;
  validate_no_simultaneous_move_and_nodeMerge (
    &nonmerge_plan . skgrepo_moves, &nodeMerge_pairs )
    . map_err (refusal) ?;
  validate_no_simultaneous_delete_and_nodeMerge (
    &node_instructions, &nodeMerge_pairs, graph, skgrepo_restriction )
    . map_err (refusal) ?;
  let follow_specs : Vec<Followspec> = {
    // Explicit 'skg-follow-node' gesture: a node carrying ViewRequest::Follow
    // is an owned node the user asked to follow. Unlike the implicit
    // foreign follower (where N's own save is dropped), N keeps its own save
    // (it is owned); we only add the clone C, which follows N. C copies N's
    // saved state on disk: edits of N that this save carries go to N,
    // not to C. These specs join the implicit ones
    // for the shared confirmation / skgsave-commit pipeline below.
    let mut specs : Vec<Followspec> = follow_specs;
    specs . extend (
      explicit_follow_specs_from_viewforest (
        &viewforest, graph, config, &clone_skgrepo_inputs,
        skgrepo_restriction )
      . map_err (refusal) ? );
    specs };
  refuse_unless_empty (
    // Reject follows the follow operation's guard or the skgrepo restriction
    // forbids (before any skgsave-commit). The guard reads the live
    // graph; the other check reads the skgrepo restriction.
    validate_follow_specs_in_graph (
      &follow_specs, graph, config, skgrepo_restriction) ) ?;
  let warnings : Vec<String> = {
    let mut warnings : Vec<String> = parsing_warnings;
    warnings . extend ( nonmerge_plan . warnings );
    warnings . extend (
      dead_link_warnings ( graph, &node_instructions, &follow_specs ) );
    warnings };
  let hide_report : Vec<String> =
    hide_report::hide_report_lines (
      graph, config, skgrepo_restriction, &node_instructions, &follow_specs,
      &mirrored_content_gestures );
  Ok (( viewforest,
        SavePlan {
          node_instructions,
          nodeMerge_pairs,
          skgrepo_moves : nonmerge_plan . skgrepo_moves,
          follow_specs,
          post_skgsave_commit_notice_candidates :
            nonmerge_plan . post_skgsave_commit_notice_candidates,
          unedited_stale_graphnodes,
          hide_report },
        warnings )) }

/// The first stages of save preparation: parse the raw buffer, then
/// refuse it if its structure, an edit of a write-protected
/// occurrence, or a change in a mirrored-content folder that the save
/// does not read makes saving impossible. Returns the parsed viewforest,
/// the parse's nonfatal warnings, what the parse supplied, and the
/// changes in the mirrored-content folders that the save reads, which
/// extraction carries out ('mirrored_content_edits').
fn parse_and_validate_buffer (
  buffer_text         : &str,
  graph               : &crate::dbs::in_rust_graph::InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  baseline            : &WhatTheBaselineShows,
  perspective         : &Perspective,
) -> Result<(ViewForest, Vec<String>, WhatTheParseSupplied, MirroredContentGestures), SaveError> {
  let ( viewforest, parsing_errors, parsing_warnings, supplied )
    : ( ViewForest, Vec<BufferValidationError>, Vec<String>,
        WhatTheParseSupplied )
    = { let _span : tracing::span::EnteredSpan = tracing::info_span!(
          "org_to_viewforest" ). entered();
        // Parse the raw buffer, supplying missing gnids and skgrepos,
        // which the validators need: they compare nodes by pid,
        // and expect skgrepos to be inherited/resolved.
        org_to_viewforest (buffer_text, IdResolution::ThroughGraph (graph)) }
          . map_err (SaveError::ParseError) ?;
  { // If saving is impossible, don't.
    let mut validation_errors : Vec<BufferValidationError> =
      { let _span : tracing::span::EnteredSpan = tracing::info_span!(
          "find_buffer_errors_for_saving" ). entered();
        crate::from_text::buffer_to_viewnodes::validate_tree
          ::find_buffer_errors_for_saving_in_graph (
          & viewforest, graph, config, perspective . clone () )
 } . map_err (SaveError::DatabaseError) ?;
    validation_errors . extend (parsing_errors);
    if ! validation_errors . is_empty () {
      // Warnings always accompany errors (decided 2026-06-12): the
      // parse-time warnings collected so far ride out with the abort.
      return Err ( SaveError::BufferValidationErrors {
        errors   : validation_errors,
        warnings : parsing_warnings, } ); }}
  { let errors : Vec<BufferValidationError> =
      write_protected_edits::errors_for_writeProtected_occurrences (
        &viewforest, graph, skgrepo_restriction, &baseline . occurrences );
    if ! errors . is_empty () {
      return Err ( SaveError::BufferValidationErrors {
        errors,
        warnings : parsing_warnings, } ); }}
  // Judged against the baseline: an occurrence it drew write-protected
  // may not be made editable by its line; and the mirrored-content
  // folders are read only for the gestures their check names, every
  // other change there refused.
  let made_editable : Option<BufferValidationError> =
    write_protected_edits::error_for_occurrences_made_editable_by_their_lines (
      &viewforest, graph, skgrepo_restriction, &baseline . occurrences );
  let named : Vec<&HeadlineName> =
    made_editable . iter () . flat_map ( BufferValidationError::named_headlines ) . collect ();
  let (gestures, mirrored_content_errors)
    : (MirroredContentGestures, Vec<BufferValidationError>) =
    match mirrored_content_edits::mirrored_content_edits (
      &viewforest, graph, config, skgrepo_restriction, &baseline . mirrored_content,
      &named ) {
      Ok (gestures) => (gestures, Vec::new ()),
      Err (errors) => (MirroredContentGestures::default (), errors), };
  let errors : Vec<BufferValidationError> =
    made_editable . iter () . cloned () . chain (mirrored_content_errors) . collect ();
  if ! errors . is_empty () {
    return Err ( SaveError::BufferValidationErrors {
      errors,
      warnings : parsing_warnings, } ); }
  Ok (( viewforest, parsing_warnings, supplied, gestures )) }

/// One error per flag edit on a node the graph lacks or the user does
/// not own.
fn errors_for_flag_edits (
  flag_targets : &HashSet<ID>,
  graph        : &crate::dbs::in_rust_graph::InRustGraph,
  config       : &SkgConfig,
) -> Vec<BufferValidationError> {
  let mut errors : Vec<BufferValidationError> = Vec::new ();
  for target in flag_targets {
    match graph . pid_and_skgrepo (target) {
      None => errors . push (
        BufferValidationError::FlagEditOnUnknownNode (
          target . clone () )),
      Some ((_pid, skgrepo)) if ! config . skgrepo_is_owned (&skgrepo) =>
        errors . push (
          BufferValidationError::FlagEditOnForeignNode (
            target . clone (), skgrepo )),
      Some (_) => {}, }}
  errors }

/// A 'ReservedTitle' error for each Save that would write a note that
/// does not echo its title with the title 'UNREACHABLE_ECHOED_TITLE',
/// whose words are reserved: the writer would refuse it
/// ('prepare_graphnode_telescope'), and this names the headline
/// instead. The Saves are those the noop filter left, so a note
/// already holding those words, saved unchanged, is not refused.
fn errors_for_reserved_titles (
  viewforest        : &ViewForest,
  graph             : &crate::dbs::in_rust_graph::InRustGraph,
  node_instructions : &[NodeInstruction],
) -> Vec<BufferValidationError> {
  node_instructions . iter ()
    . filter_map ( |instruction| match instruction {
      NodeInstruction::Save (save) => Some (&save . 0),
      NodeInstruction::Delete (_)  => None, } )
    . filter ( |node| ! node . echoed_fields . title
                      && node . title == UNREACHABLE_ECHOED_TITLE )
    . map ( |node| BufferValidationError::ReservedTitle (
      node . pid . clone (),
      headline_of_pid (viewforest, graph, node) ))
    . collect () }

/// The name of the buffer's occurrence of 'node', an editable one if
/// any; else a name made from the node itself.
fn headline_of_pid (
  viewforest : &ViewForest,
  graph      : &crate::dbs::in_rust_graph::InRustGraph,
  node       : &Graphnode,
) -> HeadlineName {
  let mut first : Option<HeadlineName> = None;
  for edge in viewforest . root () . traverse () {
    let Edge::Open (node_ref) = edge else { continue; };
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &node_ref . value () . kind else { continue; };
    if graph . pid_else_raw_id (&occurrence . gnid) != node . pid { continue; }
    if ! occurrence . is_writeProtected () {
      return node_ref . value () . headline_name (); }
    if first . is_none () {
      first = Some ( node_ref . value () . headline_name () ); }}
  first . unwrap_or_else ( || HeadlineName::of (
    None, Some (&node . pid), &node . title )) }

/// What decides each follow clone's skgrepo, and which bare new
/// headlines ride a foreign node's follower, adopting its clone's skgrepo
/// (each new node's pid, to the pid of the foreign node it rides).
fn clone_skgrepo_inputs_from_viewforest (
  viewforest          : &ViewForest,
  supplied            : &WhatTheParseSupplied,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  follow_skgrepos       : &HashMap<ID, SkgrepoName>,
) -> (CloneSkgrepoInputs, HashMap<ID, ID>) {
  // C's repo is inferred from N's nearest owned vognode ancestor in
  // the view. The flat NodeInstructions have lost that ancestry, so resolve
  // it here, where the placed viewforest is live, keyed by foreign pid.
  let owned_ancestor_skgrepo : HashMap<ID, SkgrepoName> =
    owned_ancestor_skgrepos_for_foreign_vognodes (
      viewforest,
      & supplied . writeProtected_skgrepos_after_save,
      config );
  let adopt_clone_skgrepo : HashMap<ID, ID> = {
    // Bare new headlines under a foreign node are not foreign-creation
    // errors; they ride that node's follower, adopting its clone's skgrepo.
    // Ancestry is likewise only visible here, while the viewforest is
    // live; only the parse knew which nodes were new and repoless.
    let new_with_inherited_skgrepo : HashSet<ID> =
      supplied . new_nodes
      . intersection (& supplied . inherited_skgrepo_nodes)
      . cloned () . collect ();
    new_foreign_nodes_adopting_clone_skgrepos (
      viewforest, & new_with_inherited_skgrepo, config ) };
  let explicit_child_skgrepo : HashMap<ID, SkgrepoName> = {
    // A clone skgrepo the user already specified, via explicit owned
    // skgrepos on the followed node's new children:
    // the confirmation flow shows it as settled instead of asking.
    let new_with_explicit_skgrepo : HashSet<ID> =
      supplied . new_nodes
      . difference (& supplied . inherited_skgrepo_nodes)
      . cloned () . collect ();
    explicit_new_child_skgrepos_for_foreign_vognodes (
      viewforest, & new_with_explicit_skgrepo, config ) };
  ( CloneSkgrepoInputs {
      user_set          : follow_skgrepos . clone (),
      explicit_child    : explicit_child_skgrepo,
      inferred_ancestor : owned_ancestor_skgrepo,
      default           : default_clone_skgrepo (
                            config, skgrepo_restriction ), },
    adopt_clone_skgrepo ) }

/// The active-aware default for a follower whose skgrepo can be neither
/// user-set nor inferred: prefer the first-declared owned skgrepo that
/// is unrestricted under the restricted set, so the follower reaches the
/// confirmation buffer (where the user can rotate it) instead of
/// dead-ending on FollowskgrepoRestricted when a restricted owned skgrepo
/// happens to sort first. Falls back to the first-declared owned skgrepo
/// -- then FollowskgrepoRestricted fires only when the user owns no unrestricted
/// skgrepo at all (the genuine "activate one first" case), and
/// FollowskgrepoUnresolved only when the user owns no skgrepo at all.
/// The empty follower ('server/follow_empty.rs') suggests it too.
pub fn default_clone_skgrepo (
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Option<SkgrepoName> {
  let owned_in_order : Vec<SkgrepoName> =
    config . privacy_ladder ();
  let unrestricted_owned : Option<SkgrepoName> =
    owned_in_order . iter ()
    . find ( |name| skgrepo_restriction . contains_skgrepo (name) )
    . cloned ();
  unrestricted_owned . or_else ( || owned_in_order . into_iter () . next () ) }

/// For tests: 'buffer_to_validated_saveplan_in_graph' on a graph read
/// from the config's skgrepos on disk.
pub fn buffer_to_validated_saveplan (
  buffer_text        : &str,
  config             : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Result<(ViewForest, SavePlan, Vec<String>), SaveError> {
  let nodes = crate::dbs::filesystem::multiple_nodes
    ::read_all_skg_files_from_skgrepos (config)
    . map_err (|e| SaveError::DatabaseError (Box::new (e)))?;
  let graph = crate::dbs::in_rust_graph::InRustGraph::from_graphnodes (&nodes);
  buffer_to_validated_saveplan_in_graph (
    buffer_text, &graph, config, skgrepo_restriction ) }

/// For tests: 'buffer_to_validated_saveplan_with_follow_skgrepos_in_graph'
/// on a graph read from the config's skgrepos on disk, with no baseline.
pub fn buffer_to_validated_saveplan_with_follow_skgrepos (
  buffer_text        : &str,
  config             : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  follow_skgrepos      : &HashMap<ID, SkgrepoName>,
) -> Result<(ViewForest, SavePlan, Vec<String>), SaveError> {
  let nodes = crate::dbs::filesystem::multiple_nodes
    ::read_all_skg_files_from_skgrepos (config)
    . map_err (|e| SaveError::DatabaseError (Box::new (e)))?;
  let graph = crate::dbs::in_rust_graph::InRustGraph::from_graphnodes (&nodes);
  buffer_to_validated_saveplan_with_follow_skgrepos_in_graph (
    buffer_text, &graph, config, skgrepo_restriction, follow_skgrepos,
    &WhatTheBaselineShows::default (), Perspective::RootHomes, false ) }

/// One nonfatal warning per dangling link this save writes: a
/// '[[id:X][label]]' in a saved title or body where X is neither in
/// the graph nor created by this same save. Only nodes the save actually
/// writes are scanned -- the noop filter has already dropped
/// unchanged ones -- so an old dangling link warns again only when its
/// carrier is edited. The explicit save-planning graph makes this check use
/// the same graph snapshot as every other validation stage.
fn dead_link_warnings (
  graph             : &crate::dbs::in_rust_graph::InRustGraph,
  node_instructions : &[NodeInstruction],
  follow_specs        : &[Followspec],
) -> Vec<String> {
  use crate::types::links::links_from_node;
  let saved_nodes : Vec<&Graphnode> =
    node_instructions . iter ()
    . filter_map (NodeInstruction::saved_graphnode)
    . chain ( follow_specs . iter () . map ( |spec| & spec . clone . 0 ) )
    . collect ();
  let created_this_save : HashSet<&ID> = {
    let mut gnids : HashSet<&ID> = HashSet::new ();
    for node in &saved_nodes {
      gnids . insert (& node . pid);
      gnids . extend ( node . extra_ids . iter () ); }
    gnids };
  let mut warnings : Vec<String> = Vec::new ();
  for node in &saved_nodes {
    for link in links_from_node (node) {
      if created_this_save . contains (& link . gnid) { continue; }
      if graph . pid_of (& link . gnid) . is_some () { continue; }
      warnings . push ( format! (
        "Dangling link: node {} links to absent id {} (label {:?}).",
        node . pid . 0, link . gnid . 0, link . label )); }}
  warnings }

/// Build a Followspec for each node carrying 'ViewRequest::Follow' (the
/// explicit 'skg-follow-node' gesture, for an owned node). The clone C is
/// built from N's current disk/graph snapshot (not the buffer): the
/// clients' follow command only writes the request, so the save may carry
/// edits of N too, which N's own owned save takes, separately; C has
/// none of them. The clone skgrepo resolves
/// user-set-else-first-declared-owned: the shared 'CloneSkgrepoInputs'
/// carries the explicit-child and inferred-ancestor maps too, but both
/// are keyed by foreign pids, so an owned follow target never hits them.
/// 'validate_follow_view_requests' has already rejected an unsaved
/// or already-followed target, and a second request for one, so this
/// only builds.
fn explicit_follow_specs_from_viewforest (
  viewforest           : &ViewForest,
  graph                : &crate::dbs::in_rust_graph::InRustGraph,
  config               : &SkgConfig,
  clone_skgrepo_inputs : &CloneSkgrepoInputs,
  skgrepo_restriction  : &SkgrepoRestriction,
) -> Result<Vec<Followspec>, Vec<BufferValidationError>> {
  let mut specs  : Vec<Followspec> = Vec::new ();
  let mut errors : Vec<BufferValidationError> = Vec::new ();
  for node in viewforest . nodes () {
    let ViewnodeKind::Vognode (Vognode::Occurrence (t)) = & node . value () . kind
      else { continue; };
    if ! t . view_requests . contains (& ViewRequest::Follow) { continue; }
    let pid : &ID = & t . gnid;
    let graph_snapshot : Graphnode =
      match graphnode_by_gnid (graph, pid) {
        Ok (nc) => nc,
        Err (e) => {
          errors . push ( BufferValidationError::Other ( format! (
            "Cannot follow node {}: {}", pid . 0, e )));
          continue; }};
    match follow_spec_from_buffer_node (
      // The graph snapshot serves as both the clone template and the disk
      // state, so the disk-contains diff is empty: an explicit follower
      // deletes nothing, hence hides nothing.
      & graph_snapshot, & graph_snapshot . title,
      & graph_snapshot . contains,
      clone_skgrepo_inputs, config, skgrepo_restriction )
    { Ok (spec) => specs . push (spec),
      Err (e)   => errors . push (e), }}
  if ! errors . is_empty () { return Err (errors); }
  Ok (specs) }
