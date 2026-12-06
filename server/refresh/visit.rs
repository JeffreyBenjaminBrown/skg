//! The visit of a parent: the refresh's rungs, applied at each
//! parent P to its children, in order ('visit_parent'). Each rung,
//! and what the visit does before and after them, is stated in
//! 'docs/data-model_technical.org', "The walk and the refresh's
//! rungs". The claims, the fourth rung, are 'claims.rs'; reinstate,
//! the fifth, is 'reinstate.rs'; mirror substitution, the seventh, is
//! 'substitution.rs'; the requests, the eighth, are 'requests.rs'. The
//! folders the visit's steps add are 'folders.rs'.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::refresh::editability::{
  carries_editableView_request,
  consume_editableView_request,
  drop_editableView_request, extend_requested_content,
  merge_editability};
use crate::refresh::extent::{Extent, extent_of_parent};
use crate::refresh::goal::{
  Goal, GoalMember, goal_of_parent, member_of_child, visible_illegal_edits};
use crate::refresh::goal::follows_folder::{
  has_a_follow_partner, hidden_in_follow_partner, note_followed_by_follower_as_such,
  note_of_member_as_such};
use crate::refresh::goal::users_graph::integrated_elsewhere;
use crate::telescope::types::IllegalEdit;
use crate::refresh::id_rule::{entombstone, rekind_vognode};
use crate::refresh::Walk;
use crate::refresh::ancestry::{
  described_node, is_unsayable, parent_reads_claims};
use crate::refresh::mode::RefreshMode;
use crate::types::nodes::rust::GraphnodeInRust;
use crate::refresh::diff_view;
use crate::refresh::claims::{
  claim_follows_folder_members_as_the_graph_does, mark_claims};
use crate::refresh::reinstate::{
  add_containers_folder_to_a_standing_member, reinstate};
use crate::refresh::substitution::substitute_mirrors;
use crate::refresh::folders::{
  add_folders, add_hidden_outside_folder, add_mirrored_content_subfolders,
  child_folder};
use crate::refresh::requests::fulfill_view_requests;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::ID;
use crate::types::tree::moves::{move_after, move_to_first_child, move_to_last_child};
use crate::types::viewnode::{
  FoldAndFocus, PropertyMember, Viewnode,
  ViewnodeKind, Vognode, Warrant, viewnode_of};
use crate::types::viewnode::folder::Folder;

use ego_tree::{NodeId, NodeMut, NodeRef, Tree};
use std::collections::HashMap;
use std::error::Error;

/// Run the refresh's rungs at 'parent', whose own kind is settled.
pub(crate) fn visit_parent (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  consume_editableView_request (tree, parent, walk);
  extend_requested_content (tree, parent, walk);
  add_containers_folder_to_a_standing_member (tree, parent, walk) ?;
  add_default_folders (tree, parent, walk);
  add_illegal_edit_folder (tree, parent, walk);
  add_hidden_outside_folder_to_follows_folder (tree, parent, walk);
  add_mirrored_content_subfolders (tree, parent, walk);
  let goal : Option<Goal> = goal_of_parent (tree, parent, walk);
  rekind_children (tree, parent, goal . as_ref (), walk) ?;
  viewnode_merge (tree, parent, walk) ?;
  claim_follows_folder_members_as_the_graph_does (tree, parent, goal . as_ref (), walk);
  set_warrants (tree, parent, goal . as_ref (), walk);
  mark_claims (tree, parent, goal . as_ref (), walk) ?;
  if let Some (goal) = &goal {
    if extent_of_parent (tree, parent, walk) == Extent::All {
      reinstate (tree, parent, goal, walk) ?; }}
  diff_view::draw_change_viewnodes (tree, parent, walk) ?;
  diff_view::tag_children (tree, parent, goal . as_ref (), walk) ?;
  if let Some (goal) = &goal {
    if goal . ordered {
      reorder (tree, parent, goal, walk . truth . graph) ?; }}
  keep_subfolders_in_place (tree, parent) ?;
  substitute_mirrors (tree, parent, goal . as_ref (), walk) ?;
  fulfill_view_requests (tree, parent, walk) ?;
  entombstone_if_an_empty_folder (tree, parent);
  drop_editableView_request (tree, parent);
  Ok (( )) }

/// The folders a content view shows without being asked, as
/// 'docs/data-model_technical.org' says ("The walk and the refresh's
/// rungs", its paragraph on 'add_default_folders'). Not in the diff
/// view.
fn add_default_folders (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) {
  if walk . is_diff_view () { return; }
  let Some (pid) : Option<ID> =
    tree . get (parent) . unwrap () . value () . editable_gnid () . cloned ()
    else { return; };
  if carries_editableView_request (tree, parent)
     && note_of_member_as_such (tree, parent) . is_none ()
     && has_a_follow_partner (walk . truth . graph, walk . truth . restriction, &pid)
  { let had_one : bool = child_folder (tree, parent, &Folder::Follows) . is_some ();
    add_folders (tree, parent, &[ Folder::Follows ], walk);
    // A new one goes after any folder the occurrence was asked for.
    if let Some (follows_folder) = child_folder (tree, parent, &Folder::Follows)
                                 . filter ( |_| ! had_one ) {
      let last_leading_folder : Option<NodeId> =
        tree . get (parent) . unwrap () . children ()
        . take_while ( |child| matches! ( child . value () . kind, ViewnodeKind::Folder (_) ))
        . filter ( |child| child . id () != follows_folder )
        . map ( |child| child . id () )
        . last ();
      if let Some (folder) = last_leading_folder {
        move_after (tree, folder, follows_folder)
          . expect ("add_default_folders: both are children"); }}}
  if let Some (note) = note_of_member_as_such (tree, parent) {
    // The folder of what the user keeps elsewhere goes first; the
    // folder of what the note hides in the member right after it;
    // the folder of what a follower as such hides of the note's content
    // right after them. Each new one follows the last of those
    // before it that stands.
    let mut last_placed : Option<NodeId> = None;
    for (kind, holds_something) in [
      ( Folder::IntegratedElsewhere,
        ! integrated_elsewhere (&pid, &note, walk) . is_empty () ),
      ( Folder::HiddenInFollowPartner,
        ! hidden_in_follow_partner (&pid, &note, walk) . is_empty () ),
      ( Folder::HiddenByFollower,
        note_followed_by_follower_as_such (tree, parent, walk) . is_some ()
        && ! hidden_in_follow_partner (&note, &pid, walk) . is_empty () ), ]
    { last_placed = match child_folder (tree, parent, &kind) {
        Some (present) => Some (present),
        None if holds_something => {
          let folder : NodeId = tree . get_mut (parent) . unwrap ()
            . append ( viewnode_of ( ViewnodeKind::Folder (kind) )) . id ();
          match last_placed {
            Some (before) => move_after (tree, before, folder),
            None => move_to_first_child (tree, parent, folder), }
            . expect ("add_default_folders: the folder was just added");
          walk . folders_whose_drawn_members_are_folded . insert (folder);
          Some (folder) },
        None => last_placed, }; }}}

/// In a followed-and-followers folder of a content view, the folder of what its
/// viewparent hides outside its follow partners ('add_hidden_outside_folder'):
/// so a follower that a save hid, which leaves the followed-and-followers folder, stands
/// there, where removing it unhides it.
fn add_hidden_outside_folder_to_follows_folder (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) {
  if walk . is_diff_view ()
     || ! matches! ( tree . get (parent) . unwrap () . value () . kind,
                     ViewnodeKind::Folder (Folder::Follows) )
  { return; }
  let Some (note) : Option<ID> =
    tree . get (parent) . unwrap () . parent ()
    . and_then ( |note| note . value () . occurrence_gnid () . cloned () )
    else { return; };
  add_hidden_outside_folder (tree, parent, &note, walk); }

/// Under an occurrence of a foreign node that the user illegally
/// edited ('InRustGraph::illegal_edits'), in a skgrepo the skgrepo
/// restriction shows, the illegal-edit folder, first, its title and
/// body those of the illegal sections, redrawn at every refresh. Not
/// in the diff view.
fn add_illegal_edit_folder (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) {
  if walk . is_diff_view () { return; }
  let Some (pid) : Option<ID> =
    tree . get (parent) . unwrap () . value () . occurrence_gnid () . cloned ()
    else { return; };
  let edits : Vec<IllegalEdit> = visible_illegal_edits (&pid, walk);
  if edits . is_empty () { return; }
  let drawn : Folder = Folder::IllegalEdit {
    title : edits . iter ()
      . filter_map ( |edit| edit . title . clone () )
      . collect::<Vec<String>> () . join (" / "),
    body : { let bodies : Vec<String> = edits . iter ()
               . filter_map ( |edit| edit . body . clone () ) . collect ();
             if bodies . is_empty () { None } else { Some ( bodies . join ("\n") ) }}, };
  match child_folder (tree, parent, &drawn) {
    Some (present) => {
      tree . get_mut (present) . unwrap () . value () . kind =
        ViewnodeKind::Folder (drawn); },
    None => {
      let new : NodeId = tree . get_mut (parent) . unwrap ()
        . append ( viewnode_of ( ViewnodeKind::Folder (drawn) )) . id ();
      move_to_first_child (tree, parent, new)
        . expect ("add_illegal_edit_folder: the folder was just added"); }, }}

/// Whether the illegal-edit folder at 'child', under 'parent', no
/// longer stands for an illegal edit: its viewparent is no occurrence
/// of a node the user illegally edited, as the skgrepo restriction
/// lets it be seen, or this is the diff view.
fn illegal_edit_is_gone (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  child  : NodeId,
  walk   : &Walk,
) -> bool {
  if ! matches! ( tree . get (child) . unwrap () . value () . kind,
                  ViewnodeKind::Folder (Folder::IllegalEdit { .. }) ) {
    return false; }
  walk . is_diff_view ()
  || tree . get (parent) . unwrap () . value () . occurrence_gnid () . cloned ()
     . is_none_or ( |pid| visible_illegal_edits (&pid, walk) . is_empty () ) }

/// Whether the headline at 'child' is a mirrored-content folder, or
/// one of its two subfolders, in the diff view, which draws none of
/// them.
fn is_mirrored_content_in_the_diff_view (
  tree  : &Tree<Viewnode>,
  child : NodeId,
  walk  : &Walk,
) -> bool {
  walk . is_diff_view ()
  && matches! ( tree . get (child) . unwrap () . value () . kind,
                ViewnodeKind::Folder ( Folder::MirroredContent
                                       | Folder::HiddenMirroredContent
                                       | Folder::IntegratedMirroredContent )) }

//
// 1. re-kind
//

fn rekind_children (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  goal   : Option<&Goal>,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  for child in children_of (tree, parent) {
    match &tree . get (child) . unwrap () . value () . kind {
      ViewnodeKind::Vognode (_) =>
        rekind_vognode (tree, parent, child, goal, walk) ?,
      ViewnodeKind::Folder (_)
        | ViewnodeKind::PropertyMember (_)
        | ViewnodeKind::ChangeViewnode (_) =>
        if is_unsayable (tree, child)
           || alias_whose_record_is_restricted (tree, child, walk)
           || diff_view::change_is_gone (tree, child, walk)
           || illegal_edit_is_gone (tree, parent, child, walk)
           || is_mirrored_content_in_the_diff_view (tree, child, walk) {
          entombstone (tree, child); },
      ViewnodeKind::Tombstone | ViewnodeKind::BufferRoot => {}, }}
  Ok (( )) }

/// Whether the headline at 'treeid' is an alias whose record the
/// skgrepo restriction keeps out: the node its folder describes has
/// the alias (in the diff view, in the worktree or at HEAD) and no
/// record of it the skgrepo restriction shows. The property goal
/// omits such an alias, as a content goal omits a member whose record
/// is restricted; this takes it from a view drawn before the
/// skgrepo restriction narrowed.
fn alias_whose_record_is_restricted (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
  walk   : &Walk,
) -> bool {
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  if restriction . is_unrestricted () { return false; }
  let ViewnodeKind::PropertyMember (PropertyMember::Alias { text, .. }) =
    &tree . get (treeid) . unwrap () . value () . kind else { return false; };
  let Some (pid) : Option<ID> =
    described_node (tree, tree . get (treeid) . unwrap () . parent () . unwrap () . id ())
    . and_then ( |described| tree . get (described) ? . value () . occurrence_gnid () . cloned () )
    else { return false; };
  let head : Option<&GraphnodeInRust> = match walk . mode {
    RefreshMode::DiffView { straddle, .. } => straddle . before . get (&pid),
    RefreshMode::ContentView => None, };
  let nodes : Vec<&GraphnodeInRust> =
    walk . truth . graph . get (&pid) . into_iter () . chain (head) . collect ();
  let has_it : bool = nodes . iter () . any (
    |node| node . alias_texts () . contains (text) );
  let shows_it : bool = nodes . iter () . any (
    |node| node . aliases_with_relRepo_unless_home (restriction) . iter ()
           . any ( |(visible, _)| visible == text ));
  has_it && ! shows_it }

//
// 2. viewnode merge
//

/// Merge each set of duplicate viewnode siblings (siblings standing
/// for one gnid) into one viewnode, the result, which stands where
/// the first of them stood ('merge_into' says how the result is
/// made). The result's vnid is cleared, so that the tail mints a
/// fresh one. Only siblings, standing for one gnid under one parent, are ever merged:
/// two occurrences of a node elsewhere in the buffer stay apart.
fn viewnode_merge (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  for (_gnid, duplicates) in duplicate_viewnode_siblings (tree, parent, walk . truth . graph) {
    let result : NodeId = duplicates [0];
    for merged_sibling in &duplicates [1..] {
      merge_into (tree, result, *merged_sibling, walk) ?; }
    tree . get_mut (result) . unwrap () . value () . viewnode_id = None; }
  Ok (( )) }

/// The children of 'parent' grouped by the gnid they stand for, each
/// group in sibling order and with its gnid, the groups in order of
/// their first member; only the groups of more than one.
fn duplicate_viewnode_siblings (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  graph  : &InRustGraph,
) -> Vec<(ID, Vec<NodeId>)> {
  let mut groups : Vec<(ID, Vec<NodeId>)> = Vec::new ();
  let mut group_of_gnid : HashMap<ID, usize> = HashMap::new ();
  for child in children_of (tree, parent) {
    let Some (GoalMember::Gnid (gnid)) : Option<GoalMember> =
      vognode_member (tree . get (child) . unwrap () . value (), graph)
      else { continue; };
    match group_of_gnid . get (&gnid) {
      Some (group) => groups [*group] . 1 . push (child),
      None => { group_of_gnid . insert (gnid . clone (), groups . len ());
                groups . push ( (gnid, vec! [child]) ); }, }}
  groups . into_iter ()
    . filter ( |(_, group)| group . len () > 1 )
    . collect () }

fn vognode_member (
  viewnode : &Viewnode,
  graph    : &InRustGraph,
) -> Option<GoalMember> {
  match &viewnode . kind {
    ViewnodeKind::Vognode (_) => member_of_child (viewnode, graph),
    _ => None, } }

/// Merge 'merged_sibling' into 'result', a duplicate earlier among
/// its siblings, and remove it. The result is folded only if both
/// were, and so is its body; it is focused if either was, claims
/// membership if either did, carries the requests of both
/// ('merge_requests') and its own processed request, else the merged
/// sibling's, and is editable if either was ('merge_editability'). It
/// takes the merged sibling's children after its own; the claims rung
/// of its own visit judges them, as it judges its own children.
fn merge_into (
  tree           : &mut Tree<Viewnode>,
  result         : NodeId,
  merged_sibling : NodeId,
  walk           : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  let sibling_viewnode : Viewnode =
    tree . get (merged_sibling) . unwrap () . value () . clone ();
  { let mut result_mut : NodeMut<Viewnode> = tree . get_mut (result) . unwrap ();
    let result_viewnode : &mut Viewnode = result_mut . value ();
    merge_fold_and_focus ( &mut result_viewnode . foldAndFocus,
                           &sibling_viewnode . foldAndFocus );
    if result_viewnode . processed_request . is_none () {
      result_viewnode . processed_request =
        sibling_viewnode . processed_request . clone (); }
    merge_requests ( &mut result_viewnode . kind,
                     &sibling_viewnode . kind ); }
  if sibling_viewnode . claims () == Some (true) {
    // Validation lets at most one claiming child of a parent stand
    // for a gnid ('claiming_children_have_distinct_gnids'), so no
    // claim is lost.
    tree . get_mut (result) . unwrap () . value () . set_claim (true); }
  merge_editability (tree, result, merged_sibling, &sibling_viewnode, walk);
  for grandchild in children_of (tree, merged_sibling) {
    move_to_last_child (tree, result, grandchild) ?; }
  tree . get_mut (merged_sibling) . unwrap () . detach ();
  Ok (( )) }

fn merge_fold_and_focus (
  result         : &mut FoldAndFocus,
  merged_sibling : &FoldAndFocus,
) {
  result . folded     = result . folded     && merged_sibling . folded;
  result . bodyFolded = result . bodyFolded && merged_sibling . bodyFolded;
  result . focused    = result . focused    || merged_sibling . focused; }

/// The result carries the union of the view requests, and the
/// relationship request of whichever carried one (a gnid-only
/// vognode's too); on a ghost, the restoreNode request, if
/// either carried it. The node edit request rides with the
/// editability ('merge_editability').
fn merge_requests (
  result         : &mut ViewnodeKind,
  merged_sibling : &ViewnodeKind,
) {
  match ( result, merged_sibling ) {
    ( ViewnodeKind::Vognode (Vognode::Occurrence (result)),
      ViewnodeKind::Vognode (Vognode::Occurrence (merged)) ) => {
      result . view_requests . extend ( merged . view_requests . iter () . copied () );
      if result . relationshipEditRequest . is_none () {
        result . relationshipEditRequest = merged . relationshipEditRequest . clone (); }},
    ( ViewnodeKind::Vognode (Vognode::Ghost (result)),
      ViewnodeKind::Vognode (Vognode::Ghost (merged)) ) => {
      result . restoreNode_request |= merged . restoreNode_request; },
    ( ViewnodeKind::Vognode (Vognode::GnidOnly (result)),
      ViewnodeKind::Vognode (Vognode::GnidOnly (merged)) ) => {
      if result . relationshipEditRequest . is_none () {
        result . relationshipEditRequest = merged . relationshipEditRequest . clone (); }},
    _ => {}, }}

//
// 3. the goal and the warrant
//

/// Each child's warrant: 'ByGraph' when the truth's part of the goal
/// names it, 'ByHead' when only HEAD's does, 'No' otherwise; under a
/// parent with no goal, whose position implies no relationship,
/// 'ByGraph'. A child claiming an item no child may claim (a followed-and-followers
/// folder's follower-only or indirect member: 'GoalItem::claimable') is warranted
/// 'No': its viewparent records no such relationship. None for a child
/// that carries no warrant.
pub(crate) fn warrant_of_child (
  goal     : Option<&Goal>,
  viewnode : &Viewnode,
  graph    : &InRustGraph,
) -> Option<Warrant> {
  let member : GoalMember = member_of_child (viewnode, graph) ?;
  let claims : bool = viewnode . claims () == Some (true);
  Some ( match goal {
    None => Warrant::ByGraph,
    Some (goal) => goal . item_for (&member)
      . map ( |item| if claims && ! item . claimable { Warrant::No }
                     else { item . warrant } )
      . unwrap_or (Warrant::No), } ) }

/// Set each child's warrant ('warrant_of_child'); a root's is
/// 'ByGraph', carrying no warrant fact. Under a tombstone, which has
/// no goal, an occurrence of an orphan graphnode (one no list the
/// skgrepo restriction shows contains) is unwarranted, as it is under
/// a write-protected occurrence ('orphan_under_a_tombstone'). Under a
/// parent that reads no claims ('parent_reads_claims'), each child
/// first claims nothing, as 'mark_claims' leaves it: the printer
/// writes no 'noClaim' there, so a child read back from the text
/// claims, and a follower-only or indirect member of a followed-and-followers folder
/// under a write-protected occurrence would be unwarranted.
fn set_warrants (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  goal   : Option<&Goal>,
  walk   : &Walk,
) {
  let is_root : bool = matches! ( tree . get (parent) . unwrap () . value () . kind,
                                  ViewnodeKind::BufferRoot );
  let claims_are_read : bool = is_root || parent_reads_claims (tree, parent);
  for child in children_of (tree, parent) {
    if ! claims_are_read
       && tree . get (child) . unwrap () . value () . claims () == Some (true) {
      tree . get_mut (child) . unwrap () . value () . set_claim (false); }
    let warrant : Warrant =
      if is_root { Warrant::ByGraph } // a root carries no warrant fact
      else if orphan_under_a_tombstone (tree, parent, child, walk) { Warrant::No }
      else { match warrant_of_child (
               goal, tree . get (child) . unwrap () . value (), walk . truth . graph ) {
        Some (warrant) => warrant,
        None => continue, }};
    tree . get_mut (child) . unwrap () . value () . set_warrant (warrant); }}

/// Whether 'child', under 'parent', is an occurrence of an orphan
/// graphnode under a tombstone: a node that no list the skgrepo
/// restriction shows contains, as a headline the user typed there
/// and saved is.
fn orphan_under_a_tombstone (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  child  : NodeId,
  walk   : &Walk,
) -> bool {
  matches! ( tree . get (parent) . unwrap () . value () . kind, ViewnodeKind::Tombstone )
  && tree . get (child) . unwrap () . value () . occurrence_gnid ()
     . is_some_and ( |pid| walk . truth . graph . inbound_pids_for_relation_gated (
       pid, NodeRelation::Contains, walk . truth . restriction ) . is_empty () ) }

//
// 4. claims: 'claims.rs'
//

//
// 5. reinstate: 'reinstate.rs'
//

//
// 6. reorder
//

/// The children the goal names take its order; every other child
/// rides right after the sibling it followed (those before the first
/// such child stay first).
fn reorder (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  goal   : &Goal,
  graph  : &InRustGraph,
) -> Result<(), Box<dyn Error>> {
  let children : Vec<NodeId> = children_of (tree, parent);
  let mut front : Vec<NodeId> = Vec::new ();
  let mut groups : Vec<(usize, Vec<NodeId>)> = Vec::new ();
  for child in &children {
    let position : Option<usize> =
      member_of_child (tree . get (*child) . unwrap () . value (), graph)
      . and_then ( |member| goal . position_of (&member) );
    match (position, groups . last_mut ()) {
      (Some (position), _) => groups . push (( position, vec! [*child] )),
      (None, Some ((_, group))) => group . push (*child),
      (None, None) => front . push (*child), }}
  groups . sort_by_key ( |(position, _)| *position );
  let order : Vec<NodeId> =
    front . into_iter ()
    . chain ( groups . into_iter () . flat_map ( |(_, group)| group ))
    . collect ();
  if order != children {
    for child in order {
      move_to_last_child (tree, parent, child) ?; }}
  Ok (( )) }

/// Folders whose place among their siblings no goal names, kept
/// there: 'reorder' lets a child the goal does not name ride after the
/// sibling it followed, so none would stay put by itself.
/// - In a followed-and-followers folder, its hidden-outside folder stands last.
/// - In a mirrored-content folder, the folder of mirrored content its
///   note hides stands first, and the folder of mirrored content the
///   user keeps elsewhere right after it (first where the other does
///   not stand), before the novel members.
/// - Under an occurrence, its mirrored-content folder stands last
///   among the folders that lead its children, so that the folder's
///   last line, its most urgent member ('in_reverse_priority_order'),
///   meets the note's first content line.
fn keep_subfolders_in_place (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
) -> Result<(), Box<dyn Error>> {
  match &tree . get (parent) . unwrap () . value () . kind {
    ViewnodeKind::Folder (Folder::Follows) => {
      if let Some (hidden) = child_folder (tree, parent, &Folder::HiddenOutsideOfFollowPartners) {
        move_to_last_child (tree, parent, hidden) ?; }},
    ViewnodeKind::Folder (Folder::MirroredContent) => {
      if let Some (kept) = child_folder (tree, parent, &Folder::IntegratedMirroredContent) {
        move_to_first_child (tree, parent, kept) ?; }
      if let Some (hidden) = child_folder (tree, parent, &Folder::HiddenMirroredContent) {
        move_to_first_child (tree, parent, hidden) ?; }},
    ViewnodeKind::Folder (_) => {},
    _ => {
      if let Some (mirrored_content) = child_folder (tree, parent, &Folder::MirroredContent) {
        let last_other_leading_folder : Option<NodeId> =
          tree . get (parent) . unwrap () . children ()
          . filter ( |child| child . id () != mirrored_content )
          . take_while ( |child| matches! ( child . value () . kind, ViewnodeKind::Folder (_) ))
          . map ( |child| child . id () )
          . last ();
        match last_other_leading_folder {
          Some (folder) => move_after (tree, folder, mirrored_content) ?,
          None => move_to_first_child (tree, parent, mirrored_content) ?, }}}, }
  Ok (( )) }

//
// 7. substitution: 'substitution.rs'
//

//
// 8. requests: 'requests.rs'
//

//
// after the rungs
//

/// A folder left childless is entombstoned, so that the tail prunes
/// it, unless it is one that stays when empty
/// ('folder_goes_when_empty').
fn entombstone_if_an_empty_folder (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
) {
  let empty_folder : bool = {
    let node : NodeRef<Viewnode> = tree . get (parent) . unwrap ();
    node . children () . next () . is_none ()
    && folder_goes_when_empty ( node . value () ) };
  if empty_folder {
    tree . get_mut (parent) . unwrap () . value ()
      . replace_kind (ViewnodeKind::Tombstone); }}

/// Whether the viewnode is a folder that goes when it holds nothing:
/// any but one whose membership the save reads, where the user could
/// add something, a flags folder, which shows that the node has no
/// true flag, or an illegal-edit folder, whose text says something.
/// The folder of what a note hides outside its follow partners is read
/// by the save, but goes too: it is drawn only when it holds
/// something ('add_hidden_outside_folder'), so a view whose save
/// emptied it is drawn as a fresh one is. So does the folder of
/// mirrored content a note hides ('add_mirrored_content_subfolders').
pub(crate) fn folder_goes_when_empty (
  viewnode : &Viewnode,
) -> bool {
  matches! ( &viewnode . kind,
             ViewnodeKind::Folder (folder)
               if ( ! folder . is_editable ()
                    || matches! ( folder, Folder::HiddenOutsideOfFollowPartners
                                          | Folder::HiddenMirroredContent ))
                  && ! folder . is_flags ()
                  && ! matches! ( folder, Folder::IllegalEdit { .. } )) }

pub(crate) fn children_of (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
) -> Vec<NodeId> {
  tree . get (parent) . unwrap () . children () . map ( |child| child . id () ) . collect () }
