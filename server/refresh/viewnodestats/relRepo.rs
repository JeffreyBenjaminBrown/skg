//! The relRepo of an occurrence ('request_relRepo'): the skgrepo of the
//! relationship it stands for as a member of its viewparent
//! ('relationship_member_stands_for'), drawn where that differs from
//! the relationship's default.

use super::{
  FollowsFolderMemberRoles, ParentKind, parent_kind_of,
  set_viewStats_of_occurrence};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::{
  NodeRelation, RelRepoLookup, RelationRole };
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::viewnode::{Viewnode, ViewnodeKind, Vognode};
use ego_tree::{Tree, NodeId};

/// Sets relRepo on the occurrence at treeid (see
/// 'ViewnodeStats::relRepo' for the full contract): compares the
/// actual skgrepo ('InRustGraph::relRepo') of the binding relationship
/// this position represents ('relationship_member_stands_for') against
/// its applicable relationship default. None on any of: the viewnode
/// does not stand as a member here ('stands_as_member'); no such
/// relationship; no recorded relationship; a relationship recorded in
/// a foreign skgrepo; unresolvable homes; or the skgrepo equalling the
/// default.
pub(super) fn request_relRepo (
  tree   : &mut Tree<Viewnode>,
  treeid : NodeId,
  stands_as_member_here : bool, // see 'stands_as_member'
  follow_roles : Option<&FollowsFolderMemberRoles>, // in a followed-and-followers folder: a followee's relRepo is its viewparent's record, a follower-only member's its own
  graph  : &InRustGraph,
  relRepos : &mut RelRepoLookup,
  config : &SkgConfig,
) {
  let relRepo : Option<SkgrepoName> = 'compute : {
    if ! stands_as_member_here {
      // Not a genuine member at this position (a self-writer standing
      // claiming nothing under a folder, or a node of the containerward
      // chain): there
      // is no binding relationship here to have a skgrepo at all.
      break 'compute None; }
    let Some ((recorder_pid, relation, target_pid)) : Option<(ID, NodeRelation, ID)> =
      relationship_member_stands_for (tree, treeid, follow_roles)
    else { break 'compute None; };
    let skgrepo : SkgrepoName =
      match relRepos . relRepo_memoized (&recorder_pid, relation, &target_pid) {
        Some (l) => l, None => break 'compute None, };
    if ! config . skgrepo_is_owned (&skgrepo) {
      // A foreign skgrepo has no rung on the privacy ladder, so a
      // relationship recorded there is more private than nothing; and
      // only a foreign node's own file records it, so no user of this
      // server privatized it.
      break 'compute None; }
    let default : SkgrepoName = {
      let recorder_home : Option<SkgrepoName> =
        graph . pid_and_skgrepo (&recorder_pid) . map ( |(_, s)| s );
      let target_home : Option<SkgrepoName> =
        graph . pid_and_skgrepo (&target_pid) . map ( |(_, s)| s );
      match (recorder_home, target_home) {
        (Some (a), Some (b)) =>
          config . default_relRepo (&a, &b),
        _ => break 'compute None, }};
    if skgrepo == default { None } else { Some (skgrepo) } };
  set_viewStats_of_occurrence (
    tree, treeid, |stats| stats . relRepo = relRepo ); }

/// The binding relationship the occurrence at 'treeid' represents as
/// a member of its viewparent, as (recorder, relation, target): for an
/// ordinary content child, its viewparent's containing it; for a
/// simple partner folder's member, the folder's relation, oriented by
/// which side owns the outbound relationship
/// ('RelationRole::is_first_role'), the role in a followed-and-followers folder being
/// the one it stands in ('follow_roles'). None for any other viewnode,
/// and for a member of a compound partner folder (IntegratedElsewhere,
/// HiddenInFollowPartner, HiddenByFollower, HiddenOutsideOfFollowPartners:
/// no single 'relation_member_role').
fn relationship_member_stands_for (
  tree       : &Tree<Viewnode>,
  treeid     : NodeId,
  follow_roles : Option<&FollowsFolderMemberRoles>,
) -> Option<(ID, NodeRelation, ID)> {
  let node_pid : ID = {
    let ViewnodeKind::Vognode (Vognode::Occurrence (t)) =
      & tree . get (treeid) . unwrap () . value () . kind
    else { return None; };
    t . collected_gnid () };
  match parent_kind_of (tree, treeid) {
    ParentKind::Vognode (parent_pid) =>
      Some ((parent_pid, NodeRelation::Contains, node_pid)),
    ParentKind::Folder (folder, folder_treeid) => {
      let role : RelationRole = match follow_roles {
        Some (roles) if roles . as_followee => Some (RelationRole::FOLLOWEE),
        Some (_) => Some (RelationRole::FOLLOWER),
        None => folder . relation_member_role (), } ?; // None: a compound partner folder
      let described_pid : ID =
        tree . get (folder_treeid) . unwrap () . parent ()
        . and_then ( |p| p . value () . occurrence_gnid () . cloned () ) ?;
      Some ( if role . is_first_role () {
        // This position's own node owns the outbound relationship (e.g.
        // a follower-only member of a followed-and-followers folder, which itself follows
        // the node the folder describes).
        (node_pid, role . relation, described_pid)
      } else {
        // The node the folder describes owns the outbound relationship
        // (e.g. a claiming followed-and-followers folder member, which it follows).
        (described_pid, role . relation, node_pid)
      }) },
    ParentKind::Other => None, } }

#[cfg(test)]
mod relationship_default_tests {
  use super::*;
  use std::collections::HashMap;
  use crate::types::config::Skgrepo;
  use crate::types::misc::RelPartner;
  use crate::types::nodes::complete::{empty_graphnode, Graphnode};
  use crate::types::viewnode::{
    mk_editable_viewnode, viewforest_root_viewnode};
  use std::path::PathBuf;

  #[test]
  fn owned_to_foreign_recorder_home_relationship_has_no_override_herald () {
    let mut config : SkgConfig = {
      let mut skgrepos : HashMap<SkgrepoName, Skgrepo> =
        HashMap::new ();
      for (name, owned) in
          [("public", true), ("foreign", false), ("private", true)] {
        skgrepos . insert (
          SkgrepoName::from (name),
          Skgrepo {
            name         : SkgrepoName::from (name),
            abbreviation : None,
            path         : PathBuf::from (name),
            owned        : owned, } ); }
      SkgConfig::dummyFromSkgrepos (skgrepos) };
    config . skgrepo_order = ["public", "foreign", "private"]
      . into_iter () . map (SkgrepoName::from) . collect ();

    let mut recorder : Graphnode = empty_graphnode ();
    recorder . pid = ID::new ("recorder");
    recorder . title = "recorder" . to_string ();
    recorder . home_skgrepo = SkgrepoName::from ("public");
    recorder . contains = vec! [ RelPartner::at_relRepo (
      SkgrepoName::from ("public"), ID::new ("member") ) ];
    let mut member : Graphnode = empty_graphnode ();
    member . pid = ID::new ("member");
    member . title = "member" . to_string ();
    member . home_skgrepo = SkgrepoName::from ("foreign");
    let graph : InRustGraph =
      InRustGraph::from_graphnodes (&[recorder, member]);

    let mut tree : Tree<Viewnode> =
      Tree::new (viewforest_root_viewnode ());
    let recorder_treeid : NodeId = tree . root_mut () . append (
      mk_editable_viewnode (
        ID::new ("recorder"), SkgrepoName::from ("public"),
        "recorder" . to_string (), None ) ) . id ();
    let member_treeid : NodeId = tree . get_mut (recorder_treeid)
      . unwrap () . append ( mk_editable_viewnode (
        ID::new ("member"), SkgrepoName::from ("foreign"),
        "member" . to_string (), None ) ) . id ();

    request_relRepo (
      &mut tree, member_treeid, true, None, &graph,
      &mut RelRepoLookup::over (&graph), &config );
    let ViewnodeKind::Vognode (Vognode::Occurrence (rendered_member)) =
      & tree . get (member_treeid) . unwrap () . value () . kind
    else { panic! ("member should be unrestricted"); };
    assert_eq! ( rendered_member . viewStats . relRepo, None,
      "the recorder-home default must not render a fake relRepo override" );
  }

  /// A foreign node contains an owned one: the relationship is recorded
  /// in the foreign node's skgrepo, which has no privacy rank, so no
  /// relRepo is marked, though the default (the owned member's home)
  /// differs from it. The same for a foreign node containing a node of
  /// another foreign skgrepo.
  #[test]
  fn a_relationship_recorded_in_a_foreign_skgrepo_has_no_override_herald () {
    let config : SkgConfig = {
      let mut skgrepos : HashMap<SkgrepoName, Skgrepo> =
        HashMap::new ();
      for (name, owned) in [ ("public", true), ("ed", false),
                             ("private", true), ("other", false) ] {
        skgrepos . insert (
          SkgrepoName::from (name),
          Skgrepo {
            name         : SkgrepoName::from (name),
            abbreviation : None,
            path         : PathBuf::from (name),
            owned        : owned, } ); }
      let mut config : SkgConfig = SkgConfig::dummyFromSkgrepos (skgrepos);
      config . skgrepo_order = ["public", "private", "ed", "other"]
        . into_iter () . map (SkgrepoName::from) . collect ();
      config };
    let node = |pid : &str, home : &str, contains : &[&str]| -> Graphnode {
      let mut node : Graphnode = empty_graphnode ();
      node . pid = ID::new (pid);
      node . title = pid . to_string ();
      node . home_skgrepo = SkgrepoName::from (home);
      node . contains = contains . iter ()
        . map ( |member| RelPartner::at_relRepo (
          SkgrepoName::from (home), ID::new (*member) ))
        . collect ();
      node };
    let graph : InRustGraph = InRustGraph::from_graphnodes (&[
      node ("inboxes", "ed", &["to-ed", "elsewhere"]),
      node ("to-ed", "private", &[]),
      node ("elsewhere", "other", &[]) ]);
    let mut tree : Tree<Viewnode> =
      Tree::new (viewforest_root_viewnode ());
    let recorder_treeid : NodeId = tree . root_mut () . append (
      mk_editable_viewnode (
        ID::new ("inboxes"), SkgrepoName::from ("ed"),
        "inboxes" . to_string (), None ) ) . id ();
    for (member, home) in [ ("to-ed", "private"), ("elsewhere", "other") ] {
      let member_treeid : NodeId = tree . get_mut (recorder_treeid)
        . unwrap () . append ( mk_editable_viewnode (
          ID::new (member), SkgrepoName::from (home),
          member . to_string (), None ) ) . id ();
      assert_ne! ( config . default_relRepo (
                     &SkgrepoName::from ("ed"), &SkgrepoName::from (home) ),
                   SkgrepoName::from ("ed"),
                   "the default differs from the relRepo, so only the foreign rule suppresses the herald" );
      request_relRepo (
        &mut tree, member_treeid, true, None, &graph,
        &mut RelRepoLookup::over (&graph), &config );
      let ViewnodeKind::Vognode (Vognode::Occurrence (rendered_member)) =
        & tree . get (member_treeid) . unwrap () . value () . kind
      else { panic! ("member should be an occurrence"); };
      assert_eq! ( rendered_member . viewStats . relRepo, None,
        "a relationship recorded in the foreign skgrepo ed must not be marked ~ed ({})",
        member ); }
  }
}
