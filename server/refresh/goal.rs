//! The goal of a parent: what the truth says its children should
//! contain. For an occurrence's content, its 'contains' list in file
//! order (for a member as such of a followed-and-followers folder, what it shows:
//! 'what_the_member_shows'); for a node of the
//! containerward chain under a folder's
//! member, its containers; for a folder, its partners in the folder's
//! relation (for the containers folder, those the view does not
//! already show above the node; for the followed-and-followers folder, every mirror
//! of it: the notes it follows, then those following it that it neither
//! follows nor hides, then its other mirrors that it does not hide), or
//! the compound folders' derived lists (among them the member's
//! content the user keeps elsewhere, 'integrated_elsewhere', and the
//! note's mirrored content, 'goal/mirrored_content.rs'); for a property
//! folder, the node's aliases, IDs or true flags. In the diff view the
//! goal also holds what HEAD alone warrants ('diff_view.rs'). Each
//! item names a gnid or a property value. A parent whose position
//! implies no relationship (the buffer root, a tombstone, an unknown,
//! a restricted viewnode) has no goal.
//!
//! Under a skgrepo restriction (the API doc's "Restricted-skgrepo
//! nodes") a goal omits each member whose record the skgrepo restriction
//! keeps out: the gated accessors leave it out of every list read
//! here. It keeps each member whose record is visible: a node the
//! skgrepo restriction keeps out, which the ID rule makes a Restricted
//! vognode, and a gnid nothing answers to, an unknown, as under no
//! skgrepo restriction.
//!
//! 'partnerFolder_members_in_graph' serves the search's enrichment
//! too. What the graph says the user keeps in their graph, and who
//! stands in a followed-and-followers folder and the compound folders beside it, are
//! 'goal/users_graph.rs' and 'goal/follows_folder.rs'; the viewnode
//! stats and the save's visibility inference read them too.

pub(crate) mod follows_folder;
pub(crate) mod mirrored_content;
pub(crate) mod users_graph;

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::mirrors::Mirror;
use crate::dbs::in_rust_graph::relation_accessors::{GnidPresence, NodeRelation, RelationRole};
use crate::graph_straddle::types::Partner;
use crate::refresh::Walk;
use crate::refresh::ancestry::{
  CompoundFolderParties, compound_folder_parties, described_node,
  view_ancestor_gnids};
use crate::refresh::diff_view;
use crate::refresh::extent::is_chain_parent;
use crate::refresh::goal::follows_folder::{
  follower_only_members, follows_folder_members_shown, hidden_in_follow_partner,
  hidden_outside_of_follow_partners, indirect_members,
  note_followed_by_follower_as_such, note_of_member_as_such};
use crate::refresh::goal::mirrored_content::{
  hidden_mirrored_content_goal, integrated_mirrored_content_goal, mirrored_content_goal};
use crate::refresh::goal::users_graph::{
  integrated_elsewhere, what_the_member_shows};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::telescope::types::IllegalEdit;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, RelPartner, RelationshipMemberKey, SkgrepoName};
use crate::types::nodes::complete::Flag;
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::tree::forest::in_content_position;
use crate::types::viewnode::{
  PropertyMember, Viewnode, ViewnodeKind, Vognode, Warrant};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::Existence;

use ego_tree::{NodeId, NodeRef, Tree};
use std::collections::{HashMap, HashSet};

/// What one goal item names.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) enum GoalMember {
  /// A node, by the gnid its parent's list resolves to: its pid, or
  /// the raw ID when nothing answers to it.
  Gnid (ID),
  Alias (String),
  Id (ID),
  Flag (Flag),
}

/// One item of a goal.
#[derive(Clone, Debug)]
pub(crate) struct GoalItem {
  pub member  : GoalMember,
  /// 'ByGraph' when the truth's part of the goal names it, 'ByHead'
  /// when only HEAD's part does.
  pub warrant : Warrant,
  /// For a gnid nothing answers to, or a restricted one: its
  /// relationship's relRepo, when that differs from the recorder's
  /// home (the unknown's herald, the restricted viewnode's).
  pub relRepo : Option<SkgrepoName>,
  /// In the diff view, the item's existence change in its list.
  pub rel     : Option<Existence>,
  /// In the diff view, the partner the item is, over the straddle.
  pub partner : Option<Partner>,
  /// Whether a child standing for it may claim membership: false for
  /// a member of a followed-and-followers folder that the folder's viewparent does not
  /// follow (a follower-only member, whose relationship the member
  /// records, or an indirect member, joined to the viewparent only
  /// through other mirrors). A child claiming
  /// such an item is unwarranted ('warrant_of_child'), and one drawn
  /// for it claims nothing ('draw_item').
  pub claimable : bool,
}

/// A parent's goal: its items, and whether the children it warrants
/// take their order.
pub(crate) struct Goal {
  pub items      : Vec<GoalItem>,
  pub ordered    : bool,
  index          : HashMap<GoalMember, usize>,
  /// Where an ordered goal's order ends: the children standing for
  /// items from here on all follow those standing for earlier ones,
  /// and keep, among themselves, the order the view has. The length of
  /// the items, but for the diff view's followed-and-followers folder goal, whose
  /// follower-only members no list orders ('Goal::ordered_then_unordered').
  unordered_from : usize,
}

impl GoalItem {
  pub fn by_graph (
    member : GoalMember,
  ) -> GoalItem {
    GoalItem { member, warrant : Warrant::ByGraph,
               relRepo : None, rel : None, partner : None,
               claimable : true } }
}

impl Goal {
  /// A goal whose warranted children take its order.
  pub fn ordered (
    items : Vec<GoalItem>,
  ) -> Goal {
    Goal::with_order (items, true) }

  /// A goal whose warranted children keep the buffer's order.
  pub fn unordered (
    items : Vec<GoalItem>,
  ) -> Goal {
    Goal::with_order (items, false) }

  /// For a goal whose order is computed, as a folder kind's is.
  pub fn with_order (
    items   : Vec<GoalItem>,
    ordered : bool,
  ) -> Goal {
    let mut unique : Vec<GoalItem> = Vec::with_capacity (items . len ());
    let mut index : HashMap<GoalMember, usize> = HashMap::new ();
    for item in items {
      if index . contains_key (&item . member) { continue; }
      index . insert ( item . member . clone (), unique . len () );
      unique . push (item); }
    let unordered_from : usize = unique . len ();
    Goal { items : unique, ordered, index, unordered_from } }

  /// A goal whose 'ordered' items lead, in their order, and whose
  /// 'unordered' items follow them all, in the order the view has
  /// them (a drawn one after those present). An item of 'unordered'
  /// that 'ordered' names already is dropped.
  pub fn ordered_then_unordered (
    ordered   : Vec<GoalItem>,
    unordered : Vec<GoalItem>,
  ) -> Goal {
    let mut goal : Goal = Goal::ordered (ordered);
    goal . unordered_from = goal . items . len ();
    for item in unordered {
      if goal . index . contains_key (&item . member) { continue; }
      goal . index . insert ( item . member . clone (), goal . items . len () );
      goal . items . push (item); }
    goal }

  pub fn item_for (
    &self,
    member : &GoalMember,
  ) -> Option<&GoalItem> {
    self . index . get (member) . map ( |i| &self . items [*i] ) }

  /// Whether the children standing for 'member' keep the order the
  /// view has: every item of an unordered goal, and those of an ordered
  /// one from 'unordered_from' on.
  pub fn keeps_the_views_order (
    &self,
    member : &GoalMember,
  ) -> bool {
    ! self . ordered
    || self . index . get (member)
       . is_some_and ( |position| *position >= self . unordered_from ) }

  /// The position of 'member' in the goal's order: one shared by
  /// every item from 'unordered_from' on.
  pub fn position_of (
    &self,
    member : &GoalMember,
  ) -> Option<usize> {
    self . index . get (member)
      . map ( |position| (*position) . min (self . unordered_from) ) }

  pub fn names_gnid (
    &self,
    gnid : &ID,
  ) -> bool {
    self . index . contains_key ( &GoalMember::Gnid ( gnid . clone () )) }

  /// The goal less each item naming one of 'gnids', in the same order.
  pub fn without_gnids (
    self,
    gnids : &HashSet<ID>,
  ) -> Goal {
    let ordered : bool = self . ordered;
    let unordered_from : usize = self . unordered_from;
    let keeps : &dyn Fn (&GoalItem) -> bool = &|item : &GoalItem| -> bool {
      ! matches! ( &item . member,
                   GoalMember::Gnid (gnid) if gnids . contains (gnid) ) };
    let mut leading   : Vec<GoalItem> = Vec::new ();
    let mut following : Vec<GoalItem> = Vec::new ();
    for (position, item) in self . items . into_iter () . enumerate () {
      if ! keeps (&item) { continue; }
      if position < unordered_from { leading . push (item); }
      else { following . push (item); }}
    if ordered { Goal::ordered_then_unordered (leading, following) }
    else { Goal::unordered ( leading . into_iter () . chain (following) . collect () ) } }
}

/// What a child stands for in its parent's goal, if anything: an
/// occurrence stands for the gnid its parent's list would hold (the
/// original of a shown mirror), a ghost or a gnid-only vognode for
/// its gnid, a property member for its value. An occurrence's gnid is
/// its pid in 'graph', as the goal names it: the original of a shown
/// mirror is the ID its '(inPlaceOf N)' says, which may be an extra
/// ID (after a nodeMerge).
pub(crate) fn member_of_child (
  viewnode : &Viewnode,
  graph    : &InRustGraph,
) -> Option<GoalMember> {
  match &viewnode . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
      Some ( GoalMember::Gnid (
        graph . pid_else_raw_id ( &occurrence . collected_gnid () ))),
    ViewnodeKind::Vognode (Vognode::Ghost (ghost)) =>
      Some ( GoalMember::Gnid ( ghost . gnid . clone () )),
    ViewnodeKind::Vognode (Vognode::GnidOnly (gnid_only)) =>
      Some ( GoalMember::Gnid ( gnid_only . gnid . clone () )),
    ViewnodeKind::PropertyMember (PropertyMember::Alias { text, .. }) =>
      Some ( GoalMember::Alias ( text . clone () )),
    ViewnodeKind::PropertyMember (PropertyMember::ID { gnid, .. }) =>
      Some ( GoalMember::Id ( gnid . clone () )),
    ViewnodeKind::PropertyMember (PropertyMember::Flag { flag, .. }) =>
      Some ( GoalMember::Flag (*flag) ),
    ViewnodeKind::Folder (_) | ViewnodeKind::ChangeViewnode (_)
      | ViewnodeKind::BufferRoot | ViewnodeKind::Tombstone => None, } }

/// The goal of the parent at 'parent', whose kind is settled. None
/// when its position implies no relationship.
pub(crate) fn goal_of_parent (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  walk   : &Walk,
) -> Option<Goal> {
  let node : NodeRef<Viewnode> = tree . get (parent) ?;
  match &node . value () . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) => {
      let pid : &ID = &occurrence . gnid;
      Some ( if is_chain_parent (tree, parent, walk . is_diff_view ()) {
               chain_goal (pid, walk)
             } else { content_goal (tree, parent, pid, walk) } ) },
    ViewnodeKind::Vognode (Vognode::Ghost (ghost))
      if walk . is_diff_view () && in_content_position (node) =>
      diff_view::ghost_content_goal (&ghost . gnid, walk),
    ViewnodeKind::Folder (folder) =>
      folder_goal (tree, parent, folder, walk),
    ViewnodeKind::Vognode (_) | ViewnodeKind::PropertyMember (_)
      | ViewnodeKind::ChangeViewnode (_)
      | ViewnodeKind::BufferRoot | ViewnodeKind::Tombstone => None, } }

/// Under a node of the containerward chain: its containers, in no
/// order of the graph's.
pub(crate) fn chain_goal (
  pid  : &ID,
  walk : &Walk,
) -> Goal {
  if let Some (goal) = diff_view::chain_goal (pid, walk) {
    return goal; }
  let containers : Vec<ID> =
    walk . truth . graph . inbound_pids_for_relation_gated (
      pid, NodeRelation::Contains, walk . truth . restriction );
  Goal::unordered ( gnid_items (containers, &HashMap::new ())) }

/// An occurrence's content ('what_the_member_shows'), with the relRepo
/// of each unknown or restricted member.
fn content_goal (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  pid    : &ID,
  walk   : &Walk,
) -> Goal {
  let graph : &InRustGraph = walk . truth . graph;
  let config : &SkgConfig = walk . truth . config;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let note : Option<ID> = note_of_member_as_such (tree, parent);
  let unintegrated : &dyn Fn (Vec<ID>) -> Vec<ID> = &|contents : Vec<ID>| -> Vec<ID> {
    // The diff view draws no folder of what the user keeps
    // elsewhere, so there a member keeps it among its content.
    what_the_member_shows (
      graph, config, restriction, pid, note . as_ref (), &contents,
      ! walk . is_diff_view () ) };
  if let Some (goal) = diff_view::content_goal (pid, unintegrated, walk) {
    return goal; }
  let members : Vec<RelPartner<RelationshipMemberKey>> =
    graph . outbound_member_keys_for_relation_gated (
      pid, NodeRelation::Contains, restriction );
  let relRepos : HashMap<ID, SkgrepoName> =
    unknown_or_restricted_members_relRepos (graph, restriction, pid, &members);
  Goal::ordered ( gnid_items (
    unintegrated ( members . iter ()
                   . map ( |member| member . member . id () . clone () )
                   . collect () ),
    &relRepos )) }

/// A folder's goal, by kind.
fn folder_goal (
  tree   : &Tree<Viewnode>,
  folder : NodeId,
  kind   : &Folder,
  walk   : &Walk,
) -> Option<Goal> {
  let graph : &InRustGraph = walk . truth . graph;
  let occurrence_pid_of : &dyn Fn (NodeId) -> Option<ID> =
    &|treeid : NodeId| -> Option<ID> {
      tree . get (treeid) ? . value () . occurrence_gnid () . cloned () };
  let described_pid : &dyn Fn () -> Option<ID> =
    &|| -> Option<ID> {
      occurrence_pid_of ( described_node (tree, folder) ? ) };
  match kind {
    Folder::Alias | Folder::ID | Folder::Flags { .. } =>
      property_goal (kind, &described_pid () ?, walk),
    Folder::AcquiredBy | Folder::Acquired =>
      Some ( diff_view::acquisition_goal (tree, folder, kind, walk)
             . unwrap_or_else ( || Goal::unordered (Vec::new ()) )),
    Folder::IllegalEdit { .. } =>
      Some ( Goal::ordered ( gnid_items (
        visible_illegal_edits (&described_pid () ?, walk) . iter ()
          . flat_map ( |edit| edit . contains . iter () )
          . map ( |gnid| graph . pid_else_raw_id (gnid) )
          . collect (),
        &HashMap::new () ))),
    Folder::IntegratedElsewhere => {
      let member : NodeId = described_node (tree, folder) ?;
      Some ( Goal::ordered ( gnid_items (
        integrated_elsewhere (
          &occurrence_pid_of (member) ?,
          &note_of_member_as_such (tree, member) ?, walk ),
        &HashMap::new ()))) },
    Folder::HiddenInFollowPartner | Folder::HiddenByFollower => {
      // Each folder's own parties ('compound_folder_parties'): the
      // hidden-by folder's are the hidden-in folder's, swapped.
      let parties : CompoundFolderParties = compound_folder_parties (tree, folder) ?;
      Some ( Goal::unordered ( gnid_items (
        if matches! ( kind, Folder::HiddenByFollower )
          && note_followed_by_follower_as_such (tree, parties . hider, walk) . is_none ()
        { // The hidden-by folder holds something under a follower as
          // such that follows the note only: under a followee as such (a
          // follower the user made a followee) or an indirect member it
          // holds nothing, and goes.
          Vec::new () }
        else { hidden_in_follow_partner (
                 &occurrence_pid_of (parties . container ?) ?,
                 &occurrence_pid_of (parties . hider) ?, walk ) },
        &HashMap::new ()))) },
    Folder::HiddenOutsideOfFollowPartners => {
      let parties : CompoundFolderParties = compound_folder_parties (tree, folder) ?;
      Some ( Goal::ordered ( gnid_items (
        hidden_outside_of_follow_partners (
          &occurrence_pid_of (parties . hider) ?, walk ),
        &HashMap::new ()))) },
    Folder::Follows =>
      Some ( follows_folder_goal (&described_pid () ?, walk) ),
    Folder::MirroredContent =>
      mirrored_content_goal (tree, folder, walk),
    Folder::HiddenMirroredContent =>
      hidden_mirrored_content_goal (tree, folder, walk),
    Folder::IntegratedMirroredContent =>
      integrated_mirrored_content_goal (tree, folder, walk),
    Folder::Hider | Folder::Hidden
      | Folder::Container | Folder::Mentioner => {
      let goal : Goal = partnerFolder_goal (kind, &described_pid () ?, walk) ?;
      Some ( if kind . omits_view_ancestors () {
               goal . without_gnids ( &view_ancestor_gnids (
                 tree, described_node (tree, folder) ?, walk . truth . graph ))
             } else { goal } ) }, } }

/// The goal of a partner folder of this kind describing 'described':
/// its partners over the straddle in the diff view, else in the graph.
fn partnerFolder_goal (
  kind      : &Folder,
  described : &ID,
  walk      : &Walk,
) -> Option<Goal> {
  let graph : &InRustGraph = walk . truth . graph;
  let member_role : RelationRole = kind . relation_member_role () ?;
  if let Some (goal) =
    diff_view::folder_goal (kind, described, member_role, walk)
  { return Some (goal); }
  let members : Vec<ID> = partnerFolder_members_in_graph (
    graph, described, kind, walk . truth . restriction ) ?;
  let relRepos : HashMap<ID, SkgrepoName> =
    if member_role . opposite_role () . is_first_role () {
      // The folder shows a list in the described node's own file.
      unknown_or_restricted_members_relRepos (
        graph, walk . truth . restriction, described,
        &graph . outbound_member_keys_for_relation_gated (
          described, member_role . relation, walk . truth . restriction ))
    } else { HashMap::new () };
  Some ( Goal::with_order ( gnid_items (members, &relRepos ),
                            kind . goal_is_ordered () )) }

/// The goal of the followed-and-followers folder describing 'described', over the
/// straddle in the diff view, else in the graph: every mirror of it,
/// each once ('docs/follows.org', "Every mirror, flat"). First the notes
/// it follows, in its list's order, each claimable, with the relRepo of
/// each unknown or restricted one; then its follower-only members
/// ('follower_only_members'), by the declaration order of their home
/// skgrepos, then pid; then its indirect members ('indirect_members'),
/// nearest first, then by the declaration order of their homes, then
/// pid. None but the followees is claimable. The whole is ordered: the
/// tails' order is the graph's and the config's, not the user's.
fn follows_folder_goal (
  described : &ID,
  walk      : &Walk,
) -> Goal {
  if let Some (goal) = diff_view::follows_folder_goal (described, walk) {
    return goal; }
  let graph : &InRustGraph = walk . truth . graph;
  let config : &SkgConfig = walk . truth . config;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let followee_keys : Vec<RelPartner<RelationshipMemberKey>> =
    graph . outbound_member_keys_for_relation_gated (
      described, NodeRelation::Follows, restriction );
  let relRepos : HashMap<ID, SkgrepoName> =
    unknown_or_restricted_members_relRepos (graph, restriction, described, &followee_keys);
  let followees : Vec<ID> = followee_keys . into_iter ()
    . map ( |member| member . member . into_id () )
    . collect ();
  let declaration_rank_of : &dyn Fn (&ID) -> usize = &|pid : &ID| -> usize {
    graph . nodes . get (pid)
      . map_or ( usize::MAX, |node| config . declaration_rank (&node . home_skgrepo) ) };
  let mut follower_only : Vec<ID> =
    follower_only_members (graph, restriction, described, &followees);
  follower_only . sort_by ( |a, b|
    ( declaration_rank_of (a), a ) . cmp (&( declaration_rank_of (b), b )) );
  let mut indirect : Vec<Mirror> =
    indirect_members (graph, restriction, described, &followees);
  indirect . sort_by ( |a, b|
    ( a . distance, config . declaration_rank (&a . home), &a . pid )
    . cmp (&( b . distance, config . declaration_rank (&b . home), &b . pid )) );
  let claiming_nothing : &dyn Fn (ID) -> GoalItem = &|gnid : ID| -> GoalItem {
    GoalItem { claimable : false,
               .. GoalItem::by_graph ( GoalMember::Gnid (gnid) ) } };
  Goal::ordered (
    gnid_items (followees, &relRepos) . into_iter ()
      . chain ( follower_only . into_iter () . map (claiming_nothing) )
      . chain ( indirect . into_iter ()
                . map ( |mirror| claiming_nothing (mirror . pid) ))
      . collect () ) }

/// The members a folder of this kind under the viewparent should hold,
/// from 'graph': its partners in the folder's relation whose records
/// the skgrepo restriction shows, each extra ID resolved to its node's
/// pid (an unresolved ID kept as it is). In graph order; for the followed-and-followers
/// folder, every member its goal holds ('follows_folder_goal'): its
/// followees, its follower-only members, then its indirect members, the
/// tails not in the goal's order. None if the kind has no relation
/// member role. The goal of such a folder in a content view
/// ('folder_goal').
pub(crate) fn partnerFolder_members_in_graph (
  graph               : &InRustGraph,
  viewparent_pid      : &ID,
  kind                : &Folder,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Option<Vec<ID>> {
  if matches! ( kind, Folder::Follows ) {
    let followees : Vec<ID> =
      graph . outbound_member_keys_for_relation_gated (
        viewparent_pid, NodeRelation::Follows, skgrepo_restriction )
      . into_iter ()
      . map ( |member| member . member . into_id () )
      . collect ();
    return Some ( follows_folder_members_shown (
      graph, skgrepo_restriction, viewparent_pid, &followees )); }
  let member_role : RelationRole = kind . relation_member_role () ?;
  let recorder_role : RelationRole =
    member_role . opposite_role ();
  let members : Vec<ID> =
    if recorder_role . is_first_role () { // the folder shows a list in the recorder's file
      // Preserve an unresolved ID through this outbound surface. The
      // canonical-pid accessor below is right for the inverse folders,
      // but would erase an unknown from the writable followsFolder.
      graph . outbound_member_keys_for_relation_gated (
        viewparent_pid, member_role . relation, skgrepo_restriction )
        . into_iter ()
        . map ( |member| member . member . into_id () )
        . collect ()
    } else { graph . other_member_pids_gated (
      viewparent_pid, recorder_role, skgrepo_restriction ) };
  Some (members) }

/// A property folder's goal: the node's aliases whose records the
/// skgrepo restriction shows (in order, each with its relRepo when
/// that differs from the node's home), its IDs (pid first) or its true
/// flags.
fn property_goal (
  kind : &Folder,
  pid  : &ID,
  walk : &Walk,
) -> Option<Goal> {
  if let Some (goal) = diff_view::property_goal (kind, pid, walk) {
    return Some (goal); }
  let node : &GraphnodeInRust = walk . truth . graph . get (pid) ?;
  Some ( match kind {
    Folder::Alias => Goal::ordered (
      node . aliases_with_relRepo_unless_home (walk . truth . restriction) . into_iter ()
        . map ( |(text, relRepo)| GoalItem {
          relRepo, .. GoalItem::by_graph ( GoalMember::Alias (text) ) } )
        . collect () ),
    Folder::ID => Goal::unordered (
      node . ids () . into_iter ()
        . map ( |id| GoalItem::by_graph (GoalMember::Id (id)) )
        . collect () ),
    _ => Goal::unordered (
      Flag::ALL . into_iter ()
        . filter ( |flag| node . flags . contains (flag) )
        . map ( |flag| GoalItem::by_graph (GoalMember::Flag (flag)) )
        . collect () ), } ) }

/// The illegal edits to the node 'pid' ('InRustGraph::illegal_edits')
/// in skgrepos the skgrepo restriction shows.
pub(crate) fn visible_illegal_edits (
  pid  : &ID,
  walk : &Walk,
) -> Vec<IllegalEdit> {
  walk . truth . graph . illegal_edits . get (pid) . into_iter () . flatten ()
    . filter ( |edit| SkgrepoRestriction::record_is_visible (
      walk . truth . restriction, &edit . skgrepo ))
    . cloned ()
    . collect () }

/// Goal items of gnids, each warranted by the truth, with its relRepo
/// from 'relRepos' where that holds one.
fn gnid_items (
  gnids    : Vec<ID>,
  relRepos : &HashMap<ID, SkgrepoName>,
) -> Vec<GoalItem> {
  gnids . into_iter ()
    . map ( |gnid| GoalItem {
      relRepo : relRepos . get (&gnid) . cloned (),
      .. GoalItem::by_graph ( GoalMember::Gnid (gnid) ) } )
    . collect () }

/// The relRepos of the members of 'recorder''s list that no
/// occurrence stands for, where they differ from the recorder's home:
/// those that resolve to no node, and those the skgrepo restriction
/// keeps out.
fn unknown_or_restricted_members_relRepos (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  recorder    : &ID,
  members     : &[RelPartner<RelationshipMemberKey>],
) -> HashMap<ID, SkgrepoName> {
  let home : Option<SkgrepoName> =
    graph . get (recorder) . map ( |node| node . home_skgrepo . clone () );
  let drawn_without_a_node : &dyn Fn (&RelationshipMemberKey) -> bool =
    &|member : &RelationshipMemberKey| -> bool {
      member . is_unresolved ()
      || graph . gnid_presence_gated (member . id (), restriction)
         == GnidPresence::Restricted };
  members . iter ()
    . filter ( |member| drawn_without_a_node (&member . member)
                        && Some (&member . relRepo) != home . as_ref () )
    . map ( |member| ( member . member . id () . clone (),
                       member . relRepo . clone () ))
    . collect () }

/// Each ID as the graph resolves it ('InRustGraph::pid_else_raw_id'),
/// the one key by which the goal compares members.
fn resolve_all (
  gnids : &[ID],
  graph : &InRustGraph,
) -> Vec<ID> {
  gnids . iter () . map ( |gnid| graph . pid_else_raw_id (gnid) ) . collect () }
