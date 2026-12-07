//! The union walk: questions about the union of the graph straddle.
//!
//! Each graph identifies a relationship member by its own resolution
//! of the stored ID ('InRustGraph::pid_of'; an unresolvable ID stays
//! raw), the same identity its recorderward relmaps use, so outbound
//! and inbound answers agree within each graph. A queried ID is taken
//! as a primary ID, unresolved: once a nodeMerge makes B an extra ID
//! of A, the after-graph has no node B, and B's relationships there
//! are A's.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::{
  NodeRelation, RelationRole};
use crate::diff_view::change_leaves::ChangeLeaves;
use crate::echoed_text::title_of_note_under;
use crate::graph_straddle::types::{
  ChangedPids, GraphStraddle, NodeChanges, Partner,
  existence_across_straddle};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::list::{Diff_Item, interleaved_diff_without_reorders};
use crate::types::misc::{ID, SkgrepoChange, SkgrepoName};
use crate::types::nodes::complete::Flag;
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::viewnode::diff::{DiffChange, Existence, NodeChange};
use crate::util::setlike_vector_subtraction;

use std::collections::{BTreeSet, HashMap, HashSet};

/// The roles that the members of a node's own relationship lists
/// play: a change among them is recorded in the node's files.
/// (Mentions are not in a list; they change with the text.)
pub(crate) const ROLES_OF_LISTED_MEMBERS : [RelationRole; 3] = [
  RelationRole::CONTENT,
  RelationRole::FOLLOWEE,
  RelationRole::HIDDEN, ];

impl GraphStraddle {
  /// The node's existence change as the diff view shows it: added
  /// when only the after-graph has it, removed when only the
  /// before-graph does, else none.
  pub fn node_existence (
    &self,
    pid : &ID,
  ) -> Option<Existence> {
    existence_across_straddle (
      self . before . nodes . contains_key (pid),
      self . after  . nodes . contains_key (pid) ) }

  /// Whether both graphs hold a node with this primary ID.
  pub fn node_in_both_graphs (
    &self,
    pid : &ID,
  ) -> bool {
    self . before . nodes . contains_key (pid)
    && self . after . nodes . contains_key (pid) }

  /// Whether either graph holds a node with this primary ID.
  pub fn node_in_either_graph (
    &self,
    pid : &ID,
  ) -> bool {
    self . before . nodes . contains_key (pid)
    || self . after . nodes . contains_key (pid) }

  /// Whether the node's other properties changed, as the diff view
  /// shows it ('(properties changed)', herald M): both graphs have it
  /// and it records at least one change-forest leaf
  /// ('ChangeLeaves::leaves_under'). Every site that tags an
  /// occurrence in content position, a folder member or a
  /// root asks this and 'node_existence'.
  pub fn node_properties_changed (
    &self,
    pid : &ID,
  ) -> bool {
    self . node_in_both_graphs (pid)
    && ! self . change_leaves () . leaves_under (pid) . is_empty () }

  /// The change a vognode standing for the node shows, from
  /// 'node_existence' and 'node_properties_changed', its relationship
  /// to its viewparent having changed by 'rel'.
  pub fn node_change (
    &self,
    pid : &ID,
    rel : Option<Existence>,
  ) -> DiffChange {
    DiffChange { node : self . node_existence (pid) . map (NodeChange::Existence)
                        . or_else ( || self . node_properties_changed (pid)
                                       . then_some (NodeChange::PropertiesChanged) ),
                 rel } }

  /// Empty unless the node is in both graphs: a created or deleted
  /// node's change is its existence ('node_existence').
  pub fn node_changes (
    &self,
    pid : &ID,
  ) -> NodeChanges {
    match ( self . before . get (pid), self . after . get (pid) ) {
      (Some (before), Some (after)) =>
        node_changes_between (before, after),
      _ => NodeChanges::default (), } }

  /// The partners that play 'role' toward the node, in either graph.
  /// 'role' names the role the partner plays, as in role trees
  /// ('RelationRole::CONTAINER' and its siblings): CONTAINER gives the
  /// node's containers,
  /// '(Contains, Second)' its content. Partners the node records come
  /// in the order of the interleaved diff of the before-graph's list
  /// and the after-graph's ('interleaved_diff_without_reorders'): a
  /// kept or added one where the after-graph's list has it, one only
  /// in the before-graph where the LCS puts it, as every rendering of
  /// the union places a removed entry. Recorders of the node come
  /// sorted by ID.
  pub fn partners (
    &self,
    pid  : &ID,
    role : RelationRole,
  ) -> Vec<Partner> {
    let before : Vec<(ID, SkgrepoName)> =
      partners_in_graph (&self . before, pid, role);
    let after : Vec<(ID, SkgrepoName)> =
      partners_in_graph (&self . after, pid, role);
    let before_relRepos : HashMap<&ID, &SkgrepoName> =
      before . iter () . map ( |(id, relRepo)| (id, relRepo) ) . collect ();
    let after_relRepos : HashMap<&ID, &SkgrepoName> =
      after . iter () . map ( |(id, relRepo)| (id, relRepo) ) . collect ();
    let union : Vec<ID> = union_of_partner_lists (&before, &after, role);
    union . into_iter ()
      . map ( |id| {
        let relRepo_before : Option<SkgrepoName> =
          before_relRepos . get (&id) . map ( |r| (*r) . clone () );
        let relRepo_after : Option<SkgrepoName> =
          after_relRepos . get (&id) . map ( |r| (*r) . clone () );
        Partner {
          existence : existence_across_straddle (
            relRepo_before . is_some (), relRepo_after . is_some () ),
          id,
          relRepo_before,
          relRepo_after, }} )
      . collect () }

  /// The node that acquired 'pid' by a nodeMerge since HEAD: the
  /// after-graph node that lists 'pid' as an extra ID, when 'pid' is
  /// a node of the before-graph only.
  pub fn acquirer_of (
    &self,
    pid : &ID,
  ) -> Option<ID> {
    if self . node_existence (pid) != Some (Existence::Removed) {
      return None; }
    self . after . pid_of (pid) }

  /// The nodes 'pid' acquired by nodeMerges since HEAD: those of its
  /// after-graph extra IDs that name a node of the before-graph only.
  pub fn acquirees_of (
    &self,
    pid : &ID,
  ) -> Vec<ID> {
    self . after . get (pid)
      . map ( |node| node . extra_ids . iter ()
              . filter ( |extra_id| self . node_existence (extra_id)
                                    == Some (Existence::Removed) )
              . cloned ()
              . collect () )
      . unwrap_or_default () }

  /// C, split into its out-changed and in-changed halves, read off the
  /// change leaves: the out-half is their recorders; the in-half is
  /// the members of the relationship leaves whose relationship exists
  /// in one graph only, each when it is a node of either graph. A node
  /// whose set of mentioners changed is not in C for that: it records
  /// no leaf of it, and the mentioner that changed is in C itself.
  /// Computed once per straddle.
  pub fn changed_pids (
    &self,
  ) -> &ChangedPids {
    self . changed_pids . get_or_init (
      || self . compute_changed_pids () ) }

  fn compute_changed_pids (
    &self,
  ) -> ChangedPids {
    let leaves : &ChangeLeaves = self . change_leaves ();
    let out_changed : BTreeSet<ID> =
      leaves . recorders () . cloned () . collect ();
    let in_changed : BTreeSet<ID> =
      leaves . members_of_relationships_in_one_graph ()
      . filter ( |member| self . node_in_either_graph (member) )
      . cloned ()
      . collect ();
    ChangedPids { out_changed, in_changed } }
}

/// The IDs among the extra IDs 'pid' has in one graph only that the
/// two graphs resolve to different nodes.
pub(crate) fn reresolved_extra_ids_of (
  straddle : &GraphStraddle,
  pid      : &ID,
) -> Vec<ID> {
  let extra_ids_in = |graph : &InRustGraph| -> BTreeSet<ID> {
    graph . get (pid)
      . map ( |node| node . extra_ids . iter () . cloned () . collect () )
      . unwrap_or_default () };
  let member_key_in = |graph : &InRustGraph, gnid : &ID| -> ID {
    graph . relationship_member_key (gnid) . into_id () };
  extra_ids_in (&straddle . before)
    . symmetric_difference ( &extra_ids_in (&straddle . after) )
    . filter ( |gnid| member_key_in (&straddle . before, gnid)
                      != member_key_in (&straddle . after, gnid) )
    . cloned ()
    . collect () }

/// The title the node reads as under 'restriction'
/// ('title_of_note_under'), in the after-graph, else the before-graph;
/// its pid when neither holds it.
pub fn title_in_straddle (
  straddle    : &GraphStraddle,
  pid         : &ID,
  restriction : Option<&SkgrepoRestriction>,
) -> String {
  [ &straddle . after, &straddle . before ] . into_iter ()
    . find ( |graph| graph . get (pid) . is_some () )
    . and_then ( |graph| title_of_note_under (graph, pid, restriction) )
    . unwrap_or_else ( || pid . 0 . clone () ) }

pub(crate) fn node_changes_between (
  before : &GraphnodeInRust,
  after  : &GraphnodeInRust,
) -> NodeChanges {
  // Gained entries in the after-list's order, lost ones in the
  // before-list's.
  let (aliases_before, aliases_after) : (Vec<String>, Vec<String>) =
    ( before . alias_texts (), after . alias_texts () );
  let aliases_gained : Vec<String> =
    setlike_vector_subtraction (aliases_after . clone (), &aliases_before);
  let aliases_lost : Vec<String> =
    setlike_vector_subtraction (aliases_before, &aliases_after);
  let extra_ids_gained : Vec<ID> =
    setlike_vector_subtraction (after . extra_ids . clone (), &before . extra_ids);
  let extra_ids_lost : Vec<ID> =
    setlike_vector_subtraction (before . extra_ids . clone (), &after . extra_ids);
  let flags_gained : Vec<Flag> =
    setlike_vector_subtraction (after . flags . clone (), &before . flags);
  let flags_lost : Vec<Flag> =
    setlike_vector_subtraction (before . flags . clone (), &after . flags);
  NodeChanges {
    title_changed : before . title != after . title,
    body_changed  : before . body  != after . body,
    aliases_gained, aliases_lost,
    extra_ids_gained, extra_ids_lost,
    flags_gained, flags_lost,
    home : ( before . home_skgrepo != after . home_skgrepo )
      . then ( || SkgrepoChange { old : before . home_skgrepo . clone (),
                                  new : after  . home_skgrepo . clone () } ), } }

/// The partners playing 'role' toward 'pid' in one graph, each with
/// its relationship's relRepo, without duplicates.
fn partners_in_graph (
  graph : &InRustGraph,
  pid   : &ID,
  role  : RelationRole,
) -> Vec<(ID, SkgrepoName)> {
  let mut seen : HashSet<ID> = HashSet::new ();
  let partners : Vec<(ID, SkgrepoName)> =
    if role . is_first_role () { // the partner records the relationship
      graph . inbound_pids_for_relation (pid, role . relation)
        . into_iter ()
        . filter_map ( |recorder| {
          let relRepo : SkgrepoName =
            relRepo_of_recorded_relationship (
              graph, &recorder, role . relation, pid ) ?;
          Some ((recorder, relRepo)) } )
        . collect ()
    } else { // the node records the relationship
      graph . outbound_member_keys_for_relation (pid, role . relation)
        . into_iter ()
        . map ( |rel_partner| ( rel_partner . member . into_id (),
                                rel_partner . relRepo ))
        . collect () };
  partners . into_iter ()
    . filter ( |(id, _)| seen . insert (id . clone ()) )
    . collect () }

/// The IDs of the union of a node's partners in the two graphs, in
/// the order 'GraphStraddle::partners' gives.
fn union_of_partner_lists (
  before : &[(ID, SkgrepoName)],
  after  : &[(ID, SkgrepoName)],
  role   : RelationRole,
) -> Vec<ID> {
  let ids = |partners : &[(ID, SkgrepoName)]| -> Vec<ID> {
    partners . iter () . map ( |(id, _)| id . clone () ) . collect () };
  if role . is_first_role () { // recorders, which no list orders
    let mut union : Vec<ID> =
      ids (after) . into_iter () . chain ( ids (before) ) . collect ();
    union . sort ();
    union . dedup ();
    union
  } else {
    interleaved_diff_without_reorders ( &ids (before), &ids (after) )
      . into_iter () . map (Diff_Item::into_item) . collect () }}

/// The relRepo of the relationship by which 'recorder' names 'member'
/// (a member ID as this graph resolves it).
fn relRepo_of_recorded_relationship (
  graph    : &InRustGraph,
  recorder : &ID,
  relation : NodeRelation,
  member   : &ID,
) -> Option<SkgrepoName> {
  graph . outbound_member_keys_for_relation (recorder, relation)
    . into_iter ()
    . find ( |rel_partner| rel_partner . member . id () == member )
    . map ( |rel_partner| rel_partner . relRepo ) }
