//! What changed about a node, read from the change leaves that
//! mention it ('ChangedAspects'), and the change viewnodes that say it
//! ahead of its content ('model_of_front_change_viewnodes'): its old
//! text, its home skgrepo move, its "it acquired" folder, its alias,
//! ID and flags folders that changed, its changeset markers and its
//! other changes; and
//! which of its partner folders changed ('changed_partner_folder_kinds').
//! The refresh's diff-view mode ('server/refresh/diff_view.rs') draws
//! them ('docs/diff-view.org', "What each kind of change looks like").

use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::graph_straddle::types::GraphStraddle;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::diff_view::change_leaves::{
  ChangeLeaves, LeafKey, NodeAspect, RelationshipAspect};
use crate::diff_view::change_viewnodes::{
  mk_acquired_folder_viewnode, mk_changeset_marker_viewnode,
  mk_homeSkgrepoMove_viewnode, mk_old_text_viewnode,
  mk_other_changes_viewnode};
use crate::types::list::{Diff_Item, interleaved_diff_without_reorders};
use crate::types::misc::ID;
use crate::types::viewnode::{Viewnode, ViewnodeKind, viewnode_of};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::{ChangesetMarkerKind, Existence};

use std::collections::{HashMap, HashSet};
use std::hash::Hash;

/// The folders of a node's partners, in the order the diff view draws
/// them: those of its recorders (its in-set changed when one was added
/// or removed); the followed-and-followers folder, of both sides; then those of the
/// relationships it records (changed when one was added, removed or
/// moved to another skgrepo).
const PARTNER_FOLDERS : [Folder; 5] = [
  Folder::Container, Folder::Mentioner,
  Folder::Follows, Folder::Hider,
  Folder::Hidden ];

/// What the change leaves that mention a node say changed about it,
/// grouped by aspect: what the diff view draws ahead of its content
/// and as its changed partner folders. A new aspect of a leaf
/// is added here once, and C, the extension and whether it is processed follow.
#[derive(Debug, Default)]
pub(crate) struct ChangedAspects {
  text         : bool,
  home_skgrepo : bool,
  aliases      : bool,
  extra_ids    : bool,
  flags        : bool,
  /// Its files changed in a way no other leaf records ('OtherChange').
  other_changes : bool,
  /// The relations of the relationships the node records that were
  /// added or removed (existence) or moved (relRepo).
  recorded     : HashSet<(NodeRelation, RelationshipAspect)>,
  /// The recorders that gained or lost the node, by relation.
  recorders    : HashMap<NodeRelation, HashSet<ID>>,
  /// Mentions are no leaves; see 'ChangeLeaves::mentioner_sets_changed'.
  mentioners   : bool,
}

impl ChangedAspects {
  pub(crate) fn of_node (
    leaves : &ChangeLeaves,
    pid    : &ID,
  ) -> ChangedAspects {
    let mut aspects : ChangedAspects = ChangedAspects {
      mentioners : leaves . mentioner_sets_changed () . contains (pid),
      .. ChangedAspects::default () };
    for leaf in leaves . leaves_under (pid) {
      match &leaf . key {
        LeafKey::Node { aspect, .. } => match aspect {
          NodeAspect::Existence    => {},
          NodeAspect::Text         => aspects . text         = true,
          NodeAspect::HomeSkgrepo  => aspects . home_skgrepo = true,
          NodeAspect::Alias (_)    => aspects . aliases      = true,
          NodeAspect::ExtraId (_)  => aspects . extra_ids    = true,
          NodeAspect::Flag (_)     => aspects . flags        = true,
          NodeAspect::OtherChanges => aspects . other_changes = true, },
        LeafKey::Relationship { relationship, aspect } => {
          aspects . recorded . insert (( relationship . relation, *aspect )); }, }}
    for leaf in leaves . leaves_naming_member (pid) {
      if let LeafKey::Relationship {
        relationship, aspect : RelationshipAspect::Existence } = &leaf . key {
        aspects . recorders . entry ( relationship . relation ) . or_default ()
          . insert ( relationship . recorder . clone () ); }}
    aspects }

  /// Whether a recorded relationship of this relation changed in this
  /// aspect.
  fn recorded_changed (
    &self,
    relation : NodeRelation,
    aspect   : RelationshipAspect,
  ) -> bool {
    self . recorded . contains (&( relation, aspect )) }
}

/// What an editable node whose changes the buffer shows (a node in
/// C, or a root of the order-only buffer) holds ahead of its content,
/// in order, partner folders aside: its old text, its home skgrepo
/// move, its "it acquired" folder, its alias, ID and flags folders
/// that changed, its content and relRepo changeset markers, and its
/// other changes, each as 'aspects' says. Each is one viewnode; the
/// refresh draws what lies under it at its own visit. Text is as it
/// reads under 'restriction'.
pub(crate) fn model_of_front_change_viewnodes (
  straddle   : &GraphStraddle,
  pid        : &ID,
  aspects    : &ChangedAspects,
  shows_its_changes : bool,
  restriction       : &SkgrepoRestriction,
) -> Vec<Viewnode> {
  let mut model : Vec<Viewnode> = Vec::new ();
  if shows_its_changes {
    if aspects . text {
      model . extend ( mk_old_text_viewnode (straddle, pid, Some (restriction)) ); }
    if aspects . home_skgrepo {
      model . extend ( mk_homeSkgrepoMove_viewnode (straddle, pid) ); }
    model . extend ( mk_acquired_folder_viewnode (straddle, pid) );
    model . extend ( changed_property_folders (aspects) );
    if aspects . recorded_changed (
      NodeRelation::Contains, RelationshipAspect::Existence ) {
      model . push (
        mk_changeset_marker_viewnode (ChangesetMarkerKind::Content) ); }
    if aspects . recorded_changed (
      NodeRelation::Contains, RelationshipAspect::RelRepo ) {
      model . push (
        mk_changeset_marker_viewnode (ChangesetMarkerKind::RelRepo) ); }
    if aspects . other_changes {
      model . extend ( mk_other_changes_viewnode (straddle, pid, Some (restriction)) ); }}
  model }

/// The kinds of the node's partner folders whose membership changed,
/// in the order the diff view draws them ('PARTNER_FOLDERS'): a folder
/// of its recorders changed when one was added or removed; one of the
/// relationships it records, when one was added, removed or moved to
/// another skgrepo; the followed-and-followers folder, which holds both sides of
/// 'follows', when either did. A folder that omits view-ancestors
/// ('Folder::omits_view_ancestors') changed only if a recorder not
/// among 'view_ancestors' did, since only such a one stands in it.
pub(crate) fn changed_partner_folder_kinds (
  aspects        : &ChangedAspects,
  view_ancestors : &HashSet<ID>,
) -> Vec<Folder> {
  let records_changed : &dyn Fn (NodeRelation) -> bool =
    &|relation : NodeRelation| -> bool {
    aspects . recorded_changed (relation, RelationshipAspect::Existence)
    || aspects . recorded_changed (relation, RelationshipAspect::RelRepo) };
  let recorders_changed : &dyn Fn (&Folder, NodeRelation) -> bool =
    &|kind : &Folder, relation : NodeRelation| -> bool {
    aspects . recorders . get (&relation)
    . is_some_and ( |recorders| recorders . iter () . any (
      |recorder| ! ( kind . omits_view_ancestors ()
                     && view_ancestors . contains (recorder) ))) };
  PARTNER_FOLDERS . into_iter ()
    . filter ( |kind| match kind . relation_member_role () {
      None => // the followed-and-followers folder, of both sides
        records_changed (NodeRelation::Follows)
        || recorders_changed (kind, NodeRelation::Follows),
      Some (role) if role . opposite_role () . is_first_role () =>
        records_changed (role . relation),
      Some (role) if role . relation == NodeRelation::LinksTo =>
        aspects . mentioners,
      Some (role) => recorders_changed (kind, role . relation), } )
    . collect () }

/// Whether every change of a 'follows' relationship between 'pid' and
/// another node is one with 'partner': a member as such of the followed-and-followers
/// folder of 'partner' shows that change on its own headline, so it
/// draws no followed-and-followers folder of its own for it.
pub(crate) fn follows_changed_only_with (
  leaves  : &ChangeLeaves,
  pid     : &ID,
  partner : &ID,
) -> bool {
  let is_follows : &dyn Fn (&LeafKey) -> Option<(ID, ID)> =
    &|key : &LeafKey| -> Option<(ID, ID)> { match key {
      LeafKey::Relationship { relationship, .. }
        if relationship . relation == NodeRelation::Follows =>
        Some (( relationship . recorder . clone (), relationship . member . clone () )),
      _ => None, } };
  leaves . leaves_under (pid) . iter ()
    . filter_map ( |leaf| is_follows (&leaf . key) . map ( |(_, member)| member ) )
    . chain ( leaves . leaves_naming_member (pid)
              . filter_map ( |leaf| is_follows (&leaf . key) . map ( |(recorder, _)| recorder ) ))
    . all ( |other| other == *partner ) }

/// 'kinds', in the order 'PARTNER_FOLDERS' gives, with the followed-and-followers
/// folder among them when 'with_follows' says: a node a follow step of
/// the root walk reaches shows its followed-and-followers folder, changed or not, since
/// the walk passes through it ('PrunedChangeViewSets::follow_steps').
pub(crate) fn with_the_follows_folder_if (
  kinds      : Vec<Folder>,
  with_follows : bool,
) -> Vec<Folder> {
  if ! with_follows || kinds . contains (&Folder::Follows) { return kinds; }
  PARTNER_FOLDERS . into_iter ()
    . filter ( |kind| *kind == Folder::Follows || kinds . contains (kind) )
    . collect () }

/// The node's alias, ID and flags folders whose list changed, drawn
/// empty: the refresh fills each from its goal, the union of the two
/// graphs' lists.
fn changed_property_folders (
  aspects : &ChangedAspects,
) -> Vec<Viewnode> {
  [ ( aspects . aliases,   Folder::Alias ),
    ( aspects . extra_ids, Folder::ID ),
    ( aspects . flags,     Folder::flags () ) ] . into_iter ()
    . filter ( |(changed, _)| *changed )
    . map ( |(_, kind)| viewnode_of ( ViewnodeKind::Folder (kind) ))
    . collect () }

/// The entries of the union of two lists, in the order of their
/// interleaved diff, each added if only the new list holds it and
/// removed if only the old one does.
pub(crate) fn union_with_existence<T : Clone + Eq + Hash + Ord> (
  old : &[T],
  new : &[T],
) -> Vec<(T, Option<Existence>)> {
  let old_set : HashSet<&T> = old . iter () . collect ();
  interleaved_diff_without_reorders (old, new) . into_iter ()
    . map ( |item| match item {
      Diff_Item::Removed (x) => (x, Some (Existence::Removed)),
      Diff_Item::Unchanged (x) | Diff_Item::New (x) => {
        let existence : Option<Existence> =
          ( ! old_set . contains (&x) ) . then_some (Existence::Added);
        (x, existence) }, } )
    . collect () }
