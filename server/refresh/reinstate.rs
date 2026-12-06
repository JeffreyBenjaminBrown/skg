//! Reinstate, the fifth of the refresh's rungs ('visit.rs'): each goal
//! item no child stands for is drawn ('reinstate', 'draw_item'), and
//! what a drawn child is gets booked ('after_drawing'): its
//! editability, its containerward chain, or, for a member of a
//! content view's followed-and-followers folder or of a folder of what the user keeps
//! elsewhere, a containers folder ('add_containers_folder_under_member'), which a
//! member that stood in the buffer before gets at its visit, before
//! the rungs ('add_containers_folder_to_a_standing_member'). Mirror
//! substitution ('substitution.rs') draws through 'draw_item' and
//! 'after_drawing' too.

use crate::refresh::Walk;
use crate::refresh::ancestry::{parent_reads_claims, view_ancestor_gnids};
use crate::refresh::chain::draw_containerward_chain;
use crate::refresh::claims::vanish;
use crate::refresh::editability::{
  DrawnEditability, EditabilityAndClaim, carries_editableView_request,
  drawn_occurrence_editability};
use crate::refresh::goal::{
  Goal, GoalItem, GoalMember, member_of_child, partnerFolder_members_in_graph};
use crate::refresh::id_rule::{
  IdRuleAnswer, WhereTheHeadlineStands, id_rule, vognode_for_answer};
use crate::refresh::folders::child_folder;
use crate::types::misc::ID;
use crate::types::tree::moves::{move_after, move_to_first_child};
use crate::types::viewnode::{
  PropertyMember, Viewnode, ViewnodeKind, Warrant, viewnode_of};
use crate::types::viewnode::folder::Folder;

use ego_tree::{NodeId, NodeRef, Tree};
use std::collections::HashSet;
use std::error::Error;

/// Draw every goal item that no child stands for. Where the goal
/// orders it, it is appended, and the reorder places it; where the
/// goal keeps the view's order for it ('Goal::keeps_the_views_order'),
/// it follows the last child the goal names (or, when none does,
/// leads), so that what the user placed after the members stays after
/// them. A drawn occurrence stands as
/// 'drawn_occurrence_editability' says; a member of a folder whose
/// members carry the containerward chain gets its chain.
pub(super) fn reinstate (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  goal   : &Goal,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  let mut present : HashSet<GoalMember> =
    tree . get (parent) . unwrap () . children ()
    . filter_map ( |child| member_of_child (child . value (), walk . truth . graph) )
    . collect ();
  let mut last_named : Option<NodeId> = // the child a drawn one follows, where the goal has no order
    tree . get (parent) . unwrap () . children ()
    . filter ( |child| member_of_child (child . value (), walk . truth . graph)
                       . is_some_and ( |member| goal . item_for (&member) . is_some () ))
    . map ( |child| child . id () )
    . last ();
  for item in &goal . items {
    if present . contains (&item . member) { continue; }
    let Some (drawn) : Option<Viewnode> = draw_item (tree, parent, item, goal, walk) ?
      else { continue; };
    if let Some (member) = member_of_child (&drawn, walk . truth . graph) {
      // In the diff view two items can name one node: a list entry
      // the worktree cannot resolve, which HEAD resolves to a node
      // HEAD's list also names. Its ghost stands for both.
      if ! present . insert (member) { continue; }}
    let treeid : NodeId =
      tree . get_mut (parent) . unwrap () . append (drawn) . id ();
    if goal . keeps_the_views_order (&item . member) {
      match last_named {
        Some (named) => move_after (tree, named, treeid) ?,
        None => move_to_first_child (tree, parent, treeid) ?, }
      last_named = Some (treeid); }
    after_drawing (tree, parent, treeid, walk) ?; }
  Ok (( )) }

/// Book what a drawn child is: an editable occurrence holds its
/// node's editability ('Walk::hold_editability'); a write-protected
/// folder member carries its chain, but for a member of a followed-and-followers folder in a content
/// view, or of a folder of what a member as such, or the mirrored
/// content of a note, holds that the user keeps elsewhere, which
/// carries it in a containers folder
/// ('add_containers_folder_under_member'); under a folder
/// the refresh added to be drawn folded, it is drawn folded, and so it
/// is under one of those kinds that already stood drawn folded
/// ('stands_drawn_folded').
pub(super) fn after_drawing (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  treeid : NodeId,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  if let Some (gnid) = tree . get (treeid) . unwrap () . value () . editable_gnid () . cloned () {
    walk . hold_editability (&gnid, treeid); }
  let write_protected : bool = // an editable member holds its content, never its chain
    tree . get (treeid) . unwrap () . value () . editable_gnid () . is_none ();
  let (carries_chain, carries_containers_folder) : (bool, bool) =
    if ! tree . get (treeid) . unwrap () . value () . is_occurrence () { (false, false) }
    else { match &tree . get (parent) . unwrap () . value () . kind {
      ViewnodeKind::Folder (folder) =>
        ( write_protected
          && folder . members_carry_containerward_chain (walk . is_diff_view ()),
          ( matches! ( folder, Folder::Follows ) && ! walk . is_diff_view () )
          || keeps_its_members_containers (folder) ),
      _ => (false, false), }};
  if carries_chain {
    draw_containerward_chain (tree, treeid, walk) ?; }
  if carries_containers_folder {
    add_containers_folder_under_member (tree, treeid, walk); }
  if walk . folders_whose_drawn_members_are_folded . contains (&parent)
     || stands_drawn_folded (tree, parent, treeid) {
    // A folder's collapse lives on its members.
    tree . get_mut (treeid) . unwrap () . value () . foldAndFocus . folded = true; }
  Ok (( )) }

/// Whether the folder at 'parent', into which 'drawn' was just drawn,
/// is of a kind the refresh draws folded (a compound folder, or a
/// containers folder) and stands drawn folded: it holds another
/// member, and every member but 'drawn' is folded. A member drawn
/// into it then joins its siblings, folded, so that the folder stays
/// collapsed, as the refresh would draw it afresh.
fn stands_drawn_folded (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  drawn  : NodeId,
) -> bool {
  let folder : NodeRef<Viewnode> = tree . get (parent) . unwrap ();
  if ! matches! ( folder . value () . kind,
                  ViewnodeKind::Folder ( Folder::IntegratedElsewhere
                                         | Folder::IntegratedMirroredContent
                                         | Folder::HiddenInFollowPartner
                                         | Folder::HiddenByFollower
                                         | Folder::HiddenOutsideOfFollowPartners
                                         | Folder::HiddenMirroredContent
                                         | Folder::Container )) { return false; }
  let others : Vec<NodeRef<Viewnode>> =
    folder . children () . filter ( |child| child . id () != drawn ) . collect ();
  ! others . is_empty ()
  && others . iter () . all ( |child| child . value () . foldAndFocus . folded ) }

/// Under the occurrence at 'member', just drawn into a followed-and-followers folder of
/// a content view (or into a folder of what the user keeps elsewhere,
/// where it shows where the user keeps it), a containers folder, drawn folded
/// ('Walk::folders_whose_drawn_members_are_folded'), whose members
/// carry their chains: the member's containers but its view-ancestors
/// ('Folder::omits_view_ancestors'). Where it would hold nothing its
/// own visit entombstones it. None under a repeat
/// ('Walk::is_a_repeat'), which shows nothing. The member was just
/// drawn, so the folder is its only child: the folders an editable
/// member's visit adds stand around it (the integrated-elsewhere
/// folder, the hidden-in folder and the hidden-by folder before it, a
/// followed-and-followers folder asked for after it), and its content follows.
pub(crate) fn add_containers_folder_under_member (
  tree   : &mut Tree<Viewnode>,
  member : NodeId,
  walk   : &mut Walk,
) {
  let Some (gnid) : Option<ID> =
    tree . get (member) . unwrap () . value () . occurrence_gnid () . cloned ()
    else { return; };
  if walk . is_a_repeat (&gnid, member)
     || child_folder (tree, member, &Folder::Container) . is_some ()
  { return; }
  let folder : NodeId = tree . get_mut (member) . unwrap ()
    . prepend ( viewnode_of ( ViewnodeKind::Folder (Folder::Container) )) . id ();
  walk . folders_whose_drawn_members_are_folded . insert (folder); }

/// A member that stood in the buffer before gets, at its visit, the
/// containers folder a freshly drawn member gets
/// ('add_containers_folder_under_member'), so that the view is the
/// one a fresh view draws:
/// - a member of a content view's followed-and-followers folder that an
///   editable-view request extends (one standing write-protected and
///   bare, extended by C-c s e on its note);
/// - a member of a folder of what the user keeps elsewhere (of what a
///   member as such contains, or of a note's mirrored content),
///   whenever its containers folder would name
///   a keeper ('names_a_container_outside_its_view_ancestors'): one
///   whose only keeper was a view-ancestor stood there with none, and
///   a save can give it another. Such a member that has become a
///   repeat ('Walk::is_a_repeat': the note, say, contains it now)
///   loses the containers folder it had, as a fresh view draws none
///   there.
/// Before the default folders, which place themselves around it.
pub(super) fn add_containers_folder_to_a_standing_member (
  tree   : &mut Tree<Viewnode>,
  member : NodeId,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  if walk . is_diff_view () { return Ok (( )); }
  let folder : Option<Folder> =
    tree . get (member) . unwrap () . parent ()
    . and_then ( |parent| match &parent . value () . kind {
        ViewnodeKind::Folder (folder) => Some (folder . clone ()),
        _ => None, } );
  match folder {
    Some (Folder::Follows) => {
      if carries_editableView_request (tree, member) {
        add_containers_folder_under_member (tree, member, walk); }},
    Some (folder) if keeps_its_members_containers (&folder) => {
      let is_a_repeat : bool =
        tree . get (member) . unwrap () . value () . occurrence_gnid ()
        . is_some_and ( |gnid| walk . is_a_repeat (gnid, member) );
      match child_folder (tree, member, &Folder::Container) {
        Some (containers_folder) if is_a_repeat =>
          vanish (tree, containers_folder, walk) ?,
        None if names_a_container_outside_its_view_ancestors (tree, member, walk) =>
          add_containers_folder_under_member (tree, member, walk),
        _ => {}, }},
    _ => {}, }
  Ok (( )) }

/// Whether 'folder' lists what the user keeps elsewhere, each member
/// with a containers folder naming where: the folder of what a member
/// as such contains that the user keeps elsewhere, and the folder of
/// mirrored content the user keeps elsewhere.
fn keeps_its_members_containers (
  folder : &Folder,
) -> bool {
  matches! ( folder, Folder::IntegratedElsewhere | Folder::IntegratedMirroredContent ) }

/// Whether a containers folder under the occurrence at 'member'
/// would hold anything: a container of its node, by a record the
/// skgrepo restriction shows, that is no view-ancestor of it
/// ('Folder::omits_view_ancestors').
fn names_a_container_outside_its_view_ancestors (
  tree   : &Tree<Viewnode>,
  member : NodeId,
  walk   : &Walk,
) -> bool {
  let Some (gnid) : Option<&ID> =
    tree . get (member) . unwrap () . value () . occurrence_gnid ()
    else { return false; };
  let view_ancestors : HashSet<ID> = view_ancestor_gnids (tree, member, walk . truth . graph);
  partnerFolder_members_in_graph (
    walk . truth . graph, gnid, &Folder::Container, walk . truth . restriction )
    . is_some_and ( |containers| containers . iter ()
                    . any ( |container| ! view_ancestors . contains (container) )) }

/// The viewnode that stands for 'item' under 'parent': for a gnid,
/// what the ID rule says (None if a tombstone, which there is no
/// point in drawing); for a property value, its member. It claims
/// membership only where the save reads claims, and not when only
/// HEAD warrants it, nor for an item no child may claim (a follower-only
/// or an indirect member of a followed-and-followers folder: were it to claim, the next
/// save would make the folder's viewparent follow it).
pub(super) fn draw_item (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  item   : &GoalItem,
  goal   : &Goal,
  walk   : &Walk,
) -> Result<Option<Viewnode>, Box<dyn Error>> {
  let claims : bool =
    item . warrant == Warrant::ByGraph && item . claimable
    && parent_reads_claims (tree, parent);
  Ok ( match &item . member {
    GoalMember::Gnid (gnid) => {
      let answer : IdRuleAnswer =
        id_rule (gnid, WhereTheHeadlineStands::Under (goal), walk);
      let editability : DrawnEditability = match &answer {
        IdRuleAnswer::Occurrence (pid) =>
          drawn_occurrence_editability (tree, parent, pid, walk),
        _ => DrawnEditability::WriteProtected, };
      vognode_for_answer (
        answer, gnid, item, EditabilityAndClaim { editability, claims }, walk ) ? },
    GoalMember::Alias (text) =>
      Some ( viewnode_of ( ViewnodeKind::PropertyMember ( PropertyMember::Alias {
        text                    : text . clone (),
        relRepo                 : item . relRepo . clone (),
        relationshipEditRequest : None,
        claimsMembership        : claims,
        warrant                 : item . warrant, } ))),
    GoalMember::Id (id) =>
      Some ( viewnode_of ( ViewnodeKind::PropertyMember ( PropertyMember::ID {
        gnid             : id . clone (),
        claimsMembership : claims,
        warrant          : item . warrant, } ))),
    GoalMember::Flag (flag) =>
      Some ( viewnode_of ( ViewnodeKind::PropertyMember ( PropertyMember::Flag {
        flag    : *flag,
        title   : String::new (),
        body    : None,
        warrant : item . warrant, } ))), } ) }
