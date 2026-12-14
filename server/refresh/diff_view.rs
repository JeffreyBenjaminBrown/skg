//! The refresh's diff-view mode ('docs/diff-view.org', "The refresh
//! over the straddle" and "Change viewnodes and tags"). Outside the
//! diff view every function here answers None or does nothing.
//!
//! The goal's HEAD part: over the graph straddle a parent's goal is
//! the union of its lists in the two graphs
//! ('GraphStraddle::partners', in the order of their interleaved
//! diff), and an item only HEAD's list holds is warranted 'ByHead': a
//! ghost for a node HEAD has and the worktree lacks, or a ghost
//! warrant on a node whose relationship HEAD had and the worktree
//! lacks.
//!
//! The change viewnodes of each occurrence are recomputed in place
//! from the straddle: kept while the change exists, drawn when
//! missing, entombstoned when gone. An editable occurrence in C holds,
//! ahead of its content, what 'model_of_front_change_viewnodes' says
//! (its old text, home skgrepo move, acquired folder, changed property
//! folders and changeset markers), and its partner folders whose
//! membership changed; a write-protected occurrence holds none. A
//! member whose relationship moved to another skgrepo holds its
//! relRepo move. The children are tagged with the three kinds of
//! change; the tail reads the '(processed ...)' change facts from the store.

use crate::diff_view::change_viewnodes::{
  mk_body_diff_viewnode, mk_relRepo_move_viewnode, new_text_in_straddle,
  old_text_in_straddle};
use crate::diff_view::changes::{
  ChangedAspects, changed_partner_folder_kinds,
  follows_changed_only_with, model_of_front_change_viewnodes, union_with_existence,
  with_the_flock_folder_if};
use crate::diff_view::pruned_change_view::{
  PrunedChangeViewSets, prunedChangeView_sets_of_buffer};
use crate::graph_straddle::types::{GraphStraddle, Partner};
use crate::dbs::in_rust_graph::relation_accessors::RelationRole;
use crate::refresh::Walk;
use crate::refresh::ancestry::{described_node, plain_container_gnids};
use crate::refresh::extent::is_chain_parent;
use crate::refresh::goal::{
  Goal, GoalItem, GoalMember, member_of_child};
use crate::refresh::goal::flock_folder::note_of_member_as_such;
use crate::refresh::id_rule::entombstone;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::refresh::visit::children_of;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Flag;
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::tree::forest::in_content_position;
use crate::types::tree::moves::{move_to_first_child, place_created_children_after_their_model_predecessors};
use crate::types::views_state::DiffViewBufferKind;
use crate::types::viewnode::{
  Viewnode, ViewnodeKind, Vognode, Warrant, viewnode_of};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::{
  ChangeViewnode, ChangesetMarkerKind, DiffChange, Existence, NodeChange};
use crate::refresh::mode::RefreshMode;

use ego_tree::{NodeId, NodeMut, NodeRef, Tree};
use std::collections::{HashMap, HashSet};
use std::error::Error;
use std::mem::{Discriminant, discriminant};
use std::sync::Arc;

//
// The goal's HEAD part
//

/// An occurrence's content over the straddle. Of what the worktree
/// holds, a followee as such keeps what 'unintegrated' keeps. A
/// removed member that neither graph has is left out: its change is
/// under the content changeset marker.
pub(crate) fn content_goal (
  pid          : &ID,
  unintegrated : &dyn Fn (Vec<ID>) -> Vec<ID>,
  walk         : &Walk,
) -> Option<Goal> {
  let (straddle, _) : (&GraphStraddle, DiffViewBufferKind) = diff_view_of (walk) ?;
  let partners : Vec<Partner> = straddle . partners (pid, RelationRole::CONTENT);
  let kept : HashSet<ID> = unintegrated (
    partners . iter ()
    . filter ( |partner| partner . existence != Some (Existence::Removed) )
    . map ( |partner| partner . id . clone () )
    . collect () ) . into_iter () . collect ();
  Some ( Goal::ordered ( partner_items (
    partners . iter ()
    . filter ( |partner| match partner . existence {
      Some (Existence::Removed) => straddle . node_in_either_graph (&partner . id),
      _ => kept . contains (&partner . id), } ),
    walk ))) }

/// The containers of a node of the containerward chain, over the
/// straddle.
pub(crate) fn chain_goal (
  pid  : &ID,
  walk : &Walk,
) -> Option<Goal> {
  let (straddle, _) : (&GraphStraddle, DiffViewBufferKind) = diff_view_of (walk) ?;
  Some ( Goal::unordered ( partner_items (
    straddle . partners (pid, RelationRole::CONTAINER) . iter ()
    . filter ( |partner| partner . existence != Some (Existence::Removed)
                         || straddle . node_in_either_graph (&partner . id) ),
    walk ))) }

/// A ghost's old content, where content stands: its content at HEAD.
pub(crate) fn ghost_content_goal (
  pid  : &ID,
  walk : &Walk,
) -> Option<Goal> {
  let (straddle, _) : (&GraphStraddle, DiffViewBufferKind) = diff_view_of (walk) ?;
  Some ( Goal::ordered ( partner_items (
    straddle . partners (pid, RelationRole::CONTENT) . iter (),
    walk ))) }

/// A partner folder's members over the straddle. In a folder whose
/// membership the save reads, a removed member that neither graph has
/// is left out.
pub(crate) fn folder_goal (
  kind        : &Folder,
  described   : &ID,
  member_role : RelationRole,
  walk        : &Walk,
) -> Option<Goal> {
  let (straddle, _) : (&GraphStraddle, DiffViewBufferKind) = diff_view_of (walk) ?;
  Some ( Goal::with_order (
    partner_items (
      straddle . partners (described, member_role) . iter ()
      . filter ( |partner| partner . existence != Some (Existence::Removed)
                           || ! kind . is_editable ()
                           || straddle . node_in_either_graph (&partner . id) ),
      walk ),
    kind . goal_is_ordered () )) }

/// The flock folder's members over the straddle: the partners the
/// described node follows, in its list's order, then those following it
/// that it follows in neither graph, after them in the order the view
/// has them; a removed member that neither graph has is left out. A
/// mutual is one item: claimable if the worktree has the node follow it,
/// warranted by the truth if the worktree holds either side, its
/// relationship change the followee side's, else the follow side's, so
/// that a change of either side shows on it.
pub(crate) fn flock_folder_goal (
  described : &ID,
  walk      : &Walk,
) -> Option<Goal> {
  let (straddle, _) : (&GraphStraddle, DiffViewBufferKind) = diff_view_of (walk) ?;
  let side_items : &dyn Fn (RelationRole) -> Vec<GoalItem> =
    &|member_role : RelationRole| -> Vec<GoalItem> {
    partner_items (
      straddle . partners (described, member_role) . iter ()
      . filter ( |partner| partner . existence != Some (Existence::Removed)
                           || straddle . node_in_either_graph (&partner . id) ),
      walk ) };
  let follower_items : Vec<GoalItem> = side_items (RelationRole::FOLLOWER);
  let follower_item_of : HashMap<GoalMember, GoalItem> =
    follower_items . iter ()
    . map ( |item| ( item . member . clone (), item . clone () ))
    . collect ();
  let followee_items : Vec<GoalItem> = side_items (RelationRole::FOLLOWEE);
  let followees : HashSet<GoalMember> =
    followee_items . iter () . map ( |item| item . member . clone () ) . collect ();
  let leading : Vec<GoalItem> = followee_items . into_iter ()
    . map ( |followee| match follower_item_of . get (&followee . member) {
      Some (follower) => GoalItem {
        claimable : followee . warrant == Warrant::ByGraph,
        warrant   : if followee . warrant == Warrant::ByGraph
                       || follower . warrant == Warrant::ByGraph
                    { Warrant::ByGraph } else { Warrant::ByHead },
        rel       : followee . rel . or (follower . rel),
        .. followee },
      None => followee, } )
    . collect ();
  let following : Vec<GoalItem> = follower_items . into_iter ()
    . filter ( |follower| ! followees . contains (&follower . member) )
    . map ( |follower| GoalItem { claimable : false, .. follower } )
    . collect ();
  Some ( Goal::ordered_then_unordered (leading, following) ) }

/// A property folder's members over the straddle: the union of the
/// node's aliases (those whose records the skgrepo restriction shows),
/// IDs or true flags in the two graphs, each lost one warranted by
/// HEAD.
pub(crate) fn property_goal (
  kind : &Folder,
  pid  : &ID,
  walk : &Walk,
) -> Option<Goal> {
  let (straddle, _) : (&GraphStraddle, DiffViewBufferKind) = diff_view_of (walk) ?;
  let before : Option<&GraphnodeInRust> = straddle . before . get (pid);
  let after  : Option<&GraphnodeInRust> = straddle . after . get (pid);
  let item : &dyn Fn (GoalMember, Option<Existence>) -> GoalItem =
    &|member : GoalMember, existence : Option<Existence>| -> GoalItem {
    GoalItem {
      warrant : if existence == Some (Existence::Removed) {
                  Warrant::ByHead } else { Warrant::ByGraph },
      rel     : existence,
      .. GoalItem::by_graph (member) } };
  Some ( match kind {
    Folder::Alias => {
      let restriction : &SkgrepoRestriction = walk . truth . restriction;
      let texts : &dyn Fn (Option<&GraphnodeInRust>) -> Vec<String> =
        &|node : Option<&GraphnodeInRust>| -> Vec<String> {
        node . map ( |node| node . aliases_with_relRepo_unless_home (restriction)
                            . into_iter () . map ( |(text, _)| text ) . collect () )
        . unwrap_or_default () };
      let relRepos_after : HashMap<String, Option<SkgrepoName>> =
        after . map ( |node| node . aliases_with_relRepo_unless_home (restriction)
                             . into_iter () . collect () )
        . unwrap_or_default ();
      let relRepo_after : &dyn Fn (&String) -> Option<SkgrepoName> =
        &|text : &String| -> Option<SkgrepoName> {
        relRepos_after . get (text) . cloned () . flatten () };
      Goal::ordered (
        union_with_existence ( &texts (before), &texts (after) ) . into_iter ()
        . map ( |(text, existence)| GoalItem {
          relRepo : relRepo_after (&text),
          .. item ( GoalMember::Alias (text), existence ) } )
        . collect () ) },
    Folder::ID => {
      let ids : &dyn Fn (Option<&GraphnodeInRust>) -> Vec<ID> =
        &|node : Option<&GraphnodeInRust>| -> Vec<ID> {
        node . map (GraphnodeInRust::ids) . unwrap_or_default () };
      Goal::unordered (
        union_with_existence ( &ids (before), &ids (after) ) . into_iter ()
        . map ( |(id, existence)| item ( GoalMember::Id (id), existence ) )
        . collect () ) },
    _ => {
      let has : &dyn Fn (Option<&GraphnodeInRust>, &Flag) -> bool =
        &|node : Option<&GraphnodeInRust>, flag : &Flag| -> bool {
        node . is_some_and ( |node| node . flags . contains (flag) ) };
      Goal::unordered (
        Flag::ALL . into_iter ()
        . filter_map ( |flag| {
          let existence : Option<Existence> =
            match ( has (before, &flag), has (after, &flag) ) {
              (false, true)  => Some (Existence::Added),
              (true,  false) => Some (Existence::Removed),
              (true,  true)  => None,
              (false, false) => return None, };
          Some ( item ( GoalMember::Flag (flag), existence )) } )
        . collect () ) }, } ) }

/// The two acquisition folders' goals: under an acquirer, the ghosts
/// of the nodes it acquired since HEAD; under a ghost, the node that
/// acquired it.
pub(crate) fn acquisition_goal (
  tree   : &Tree<Viewnode>,
  folder : NodeId,
  kind   : &Folder,
  walk   : &Walk,
) -> Option<Goal> {
  let (straddle, _) : (&GraphStraddle, DiffViewBufferKind) = diff_view_of (walk) ?;
  let described : NodeRef<Viewnode> = tree . get ( described_node (tree, folder) ? ) ?;
  let described_gnid : ID = match &described . value () . kind {
    ViewnodeKind::Vognode (vognode) => vognode . gnid () . clone (),
    _ => return None, };
  Some ( match kind {
    Folder::Acquired => Goal::unordered (
      straddle . acquirees_of (&described_gnid) . into_iter ()
      . map ( |acquiree| GoalItem {
        warrant : Warrant::ByHead,
        .. GoalItem::by_graph ( GoalMember::Gnid (acquiree) ) } )
      . collect () ),
    _ => Goal::unordered (
      straddle . acquirer_of (&described_gnid) . into_iter ()
      . map ( |acquirer| GoalItem::by_graph ( GoalMember::Gnid (acquirer) ))
      . collect () ), } ) }

/// The goal items of 'partners' over the straddle, as the
/// skgrepo restriction lets them be seen. The diff view opens only
/// to an unrestricted connection, but a switch rerenders its open
/// buffers, so its goal leaves out what a content view's gated reads
/// leave out: a partner whose record the skgrepo restriction keeps
/// out (the worktree's record, or HEAD's when the worktree has none)
/// is left out, asked here of the partner's relRepo; one whose node
/// it keeps out (the worktree's node, or HEAD's when the worktree has
/// none) stays, and the ID rule makes it a restricted viewnode.
fn partner_items<'a> (
  partners : impl Iterator<Item = &'a Partner>,
  walk     : &Walk,
) -> Vec<GoalItem> {
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let record_is_visible : &dyn Fn (&Partner) -> bool = &|partner : &Partner| -> bool {
    partner . relRepo_after . as_ref ()
      . or ( partner . relRepo_before . as_ref () )
      . is_none_or ( |relRepo| SkgrepoRestriction::record_is_visible (
        restriction, relRepo )) };
  partners
    . filter ( |partner| record_is_visible (partner) )
    . map (partner_item)
    . collect () }

/// The goal item of a partner over the straddle: warranted by the
/// truth when the worktree's list holds it, else by HEAD. It names no
/// relRepo, where a content view's goal names one for an unknown or
/// restricted member ('gnid_items' in 'goal.rs').
fn partner_item (
  partner : &Partner,
) -> GoalItem {
  GoalItem {
    member  : GoalMember::Gnid ( partner . id . clone () ),
    warrant : if partner . existence == Some (Existence::Removed) {
                Warrant::ByHead } else { Warrant::ByGraph },
    relRepo : None,
    rel     : partner . existence,
    partner : Some ( partner . clone () ),
    claimable : true, } }

//
// The change viewnodes
//

/// What identifies a change viewnode (or a derived folder) among its
/// viewparent's: its kind, a changeset marker by what it stands for.
#[derive(Clone, Debug, PartialEq, Eq)]
enum ChangeKey {
  OldText,
  BodyDiff,
  HomeSkgrepoMove,
  RelRepoMove,
  ChangesetMarker (ChangesetMarkerKind),
  OtherChanges,
  Folder (Discriminant<Folder>),
}

/// Whether the change viewnode, or acquisition folder, at 'child' no
/// longer stands for a change: always outside the diff view; in it,
/// when its viewparent's expected change viewnodes lack its kind. A
/// relRepo move is decided where its member is tagged
/// ('tag_children'), and other folders never are.
pub(crate) fn change_is_gone (
  tree  : &Tree<Viewnode>,
  child : NodeId,
  walk  : &Walk,
) -> bool {
  let node : NodeRef<Viewnode> = tree . get (child) . unwrap ();
  let is_derived : bool = match &node . value () . kind {
    ViewnodeKind::ChangeViewnode (ChangeViewnode::RelRepoMove { .. }) =>
      return ! walk . is_diff_view (),
    ViewnodeKind::ChangeViewnode (_) => true,
    ViewnodeKind::Folder (Folder::Acquired | Folder::AcquiredBy) => true,
    _ => false, };
  if ! is_derived { return false; }
  if ! walk . is_diff_view () { return true; }
  let Some (parent) : Option<NodeRef<Viewnode>> = node . parent ()
    else { return true; };
  let key : Option<ChangeKey> = change_key (node . value ());
  ! expected_change_viewnodes (tree, parent . id (), walk) . iter ()
    . any ( |expected| change_key (expected) == key ) }

/// The change viewnodes (and derived and changed folders) the parent
/// at 'parent' should hold, in order, as freshly drawn: for an
/// editable occurrence of a node in C, or of a root of the order-only
/// buffer, its front change viewnodes, then its changed partner
/// folders (and, for a node a follow step of the root walk reaches, in
/// C or not, its flock folder, where that walk passes; but no flock
/// folder for a member as such of a flock folder whose only follower
/// change is with that folder's note, which its headline shows), then its
/// changeset markers and its other changes, the
/// last before its content; for an old text, its body diff
/// when the body changed; for a ghost where content stands, its
/// acquired-by folder. Empty for anything else.
fn expected_change_viewnodes (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
  walk   : &Walk,
) -> Vec<Viewnode> {
  let Some ((straddle, buffer_kind)) : Option<(&GraphStraddle, DiffViewBufferKind)> =
    diff_view_of (walk) else {
    return Vec::new (); };
  let node : NodeRef<Viewnode> = tree . get (parent) . unwrap ();
  match &node . value () . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence))
      if ! occurrence . is_writeProtected () => {
      let pid : &ID = &occurrence . gnid;
      let in_c : bool = shows_changes_of (walk) . is_some_and ( |sets| sets . c . contains (pid) );
      let shows_its_changes : bool = in_c
        || ( buffer_kind . of_all_changes () == DiffViewBufferKind::OrderOnlyChanges
             && straddle . order_only_pids () . contains (pid) );
      let aspects : ChangedAspects =
        if shows_its_changes {
          ChangedAspects::of_node (straddle . change_leaves (), pid) }
        else { ChangedAspects::default () };
      let fronts : Vec<Viewnode> = model_of_front_change_viewnodes (
        straddle, pid, &aspects, shows_its_changes, walk . truth . restriction );
      let is_marker : &dyn Fn (&Viewnode) -> bool = // or its other changes
        &|viewnode : &Viewnode| -> bool {
        matches! ( change_key (viewnode),
                   Some ( ChangeKey::ChangesetMarker (_) | ChangeKey::OtherChanges )) };
      let note_of_member : Option<ID> = note_of_member_as_such (tree, parent);
      let changed_partner_folders : Vec<Folder> =
        if in_c { changed_partner_folder_kinds (
                    &aspects, &plain_container_gnids (tree, parent, walk . truth . graph) )
                  . into_iter ()
                  . filter ( |kind| *kind != Folder::Follows
                                    || ! note_of_member . as_ref () . is_some_and (
                                         |note| follows_changed_only_with (
                                           straddle . change_leaves (), pid, note )) )
                  . collect () }
        else { Vec::new () };
      let partner_folders : Vec<Viewnode> =
        with_the_flock_folder_if (
          changed_partner_folders,
          sets (walk) . is_some_and ( |sets| sets . is_reached_by_a_follow_step (pid) ))
        . into_iter ()
        . map ( |kind| viewnode_of (ViewnodeKind::Folder (kind)) )
        . collect ();
      fronts . iter () . filter ( |viewnode| ! is_marker (viewnode) ) . cloned ()
        . chain (partner_folders)
        . chain ( fronts . iter () . filter ( |viewnode| is_marker (viewnode) ) . cloned () )
        . collect () },
    ViewnodeKind::ChangeViewnode (ChangeViewnode::OldText { .. }) => {
      let Some (pid) : Option<ID> = node . parent () . and_then ( |owner| match &owner . value () . kind {
        ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
          Some ( occurrence . gnid . clone () ),
        _ => None, } ) else { return Vec::new (); };
      match ( straddle . before . get (&pid), straddle . after . get (&pid) ) {
        (Some (before), Some (after)) if before . body != after . body => {
          // From the old text to the new, each as it reads under the
          // view's restriction, as the old text and the occurrence show
          // them.
          let restriction : Option<&SkgrepoRestriction> = Some (walk . truth . restriction);
          let (_, old_body) : (String, Option<String>) =
            old_text_in_straddle (straddle, before, restriction);
          let (_, new_body) : (String, Option<String>) =
            new_text_in_straddle (straddle, after, restriction);
          vec! [ mk_body_diff_viewnode ( old_body . as_deref (), new_body . as_deref () ) ] },
        _ => Vec::new (), } },
    ViewnodeKind::Vognode (Vognode::Ghost (ghost)) if in_content_position (node) =>
      straddle . acquirer_of (&ghost . gnid) . into_iter ()
      . map ( |_| viewnode_of (ViewnodeKind::Folder (Folder::AcquiredBy)) )
      . collect (),
    _ => Vec::new (), } }

/// Draw the expected change viewnodes the parent lacks, each after
/// the expected one before it (or first), and bring those it keeps up
/// to date with the straddle. Folders are drawn empty: their own
/// visits fill them from their goals. A change viewnode describes the
/// straddle and is recomputed at every refresh.
pub(crate) fn draw_change_viewnodes (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &Walk,
) -> Result<(), Box<dyn Error>> {
  let expected : Vec<Viewnode> = expected_change_viewnodes (tree, parent, walk);
  if expected . is_empty () { return Ok (( )); }
  let mut order : Vec<NodeId> = Vec::new ();
  let mut created : HashSet<NodeId> = HashSet::new ();
  for model in expected {
    let key : Option<ChangeKey> = change_key (&model);
    let kept : Option<NodeId> =
      tree . get (parent) . unwrap () . children ()
      . find ( |child| change_key (child . value ()) == key )
      . map ( |child| child . id () );
    match kept {
      Some (kept) => {
        if let ViewnodeKind::ChangeViewnode (_) = &model . kind {
          tree . get_mut (kept) . unwrap () . value () . kind = model . kind; }
        order . push (kept); },
      None => {
        let drawn : NodeId =
          tree . get_mut (parent) . unwrap () . append (model) . id ();
        created . insert (drawn);
        order . push (drawn); }, }}
  place_created_children_after_their_model_predecessors (
    tree, parent, &order, &created ) ?;
  Ok (( )) }

/// The key of a change viewnode, or of a folder, among its siblings.
fn change_key (
  viewnode : &Viewnode,
) -> Option<ChangeKey> {
  match &viewnode . kind {
    ViewnodeKind::ChangeViewnode (change) => Some ( match change {
      ChangeViewnode::OldText { .. }         => ChangeKey::OldText,
      ChangeViewnode::BodyDiff { .. }        => ChangeKey::BodyDiff,
      ChangeViewnode::HomeSkgrepoMove { .. } => ChangeKey::HomeSkgrepoMove,
      ChangeViewnode::RelRepoMove { .. }     => ChangeKey::RelRepoMove,
      ChangeViewnode::ChangesetMarker { kind } => ChangeKey::ChangesetMarker (*kind),
      ChangeViewnode::OtherChanges { .. }    => ChangeKey::OtherChanges, } ),
    ViewnodeKind::Folder (folder) => Some ( ChangeKey::Folder (discriminant (folder)) ),
    _ => None, } }

//
// Tagging
//

/// Tag each child of 'parent' with its change: an occurrence with its
/// node's existence, its relationship's (from the goal item it is) and
/// whether its node's other properties changed; a ghost with its
/// node's removal and its relationship's; an unknown or a property
/// member with its relationship's. A root, and an occurrence the goal
/// does not name, are tagged as a node only; a node of the
/// containerward chain only with its node's existence and the
/// containment it stands for, its relationship's. And under each
/// member whose relationship moved to another skgrepo, its relRepo
/// move.
pub(crate) fn tag_children (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  goal   : Option<&Goal>,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  let Some ((straddle, _)) : Option<(&GraphStraddle, DiffViewBufferKind)> =
    diff_view_of (walk) else { return Ok (( )); };
  let is_root : bool = matches! ( tree . get (parent) . unwrap () . value () . kind,
                                  ViewnodeKind::BufferRoot );
  let chain : bool = is_chain_parent (tree, parent, true);
  for child in children_of (tree, parent) {
    let item : Option<GoalItem> =
      member_of_child (tree . get (child) . unwrap () . value (), walk . truth . graph)
      . and_then ( |member| goal ? . item_for (&member) . cloned () );
    let rel : Option<Existence> = item . as_ref () . and_then ( |item| item . rel );
    { let mut child_mut : NodeMut<Viewnode> = tree . get_mut (child) . unwrap ();
      let viewnode : &mut Viewnode = child_mut . value ();
      let change : Option<DiffChange> = match &viewnode . kind {
        ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
          if chain { Some ( DiffChange {
            node : straddle . node_existence (&occurrence . gnid)
                   . map (NodeChange::Existence),
            rel } ) }
          else { Some ( straddle . node_change (&occurrence . gnid, rel) ) },
        ViewnodeKind::Vognode (Vognode::Ghost (_)) =>
          Some ( DiffChange { node : Some (NodeChange::Existence (Existence::Removed)),
                              rel  : if is_root { None } else { rel } } ),
        ViewnodeKind::Vognode (Vognode::GnidOnly (_))
          | ViewnodeKind::PropertyMember (_) =>
          Some ( DiffChange { rel, .. DiffChange::default () } ),
        _ => None, };
      if let Some (change) = change {
        viewnode . change_facts . change = change; }}
    if tree . get (child) . unwrap () . value () . is_occurrence () && ! chain && ! is_root {
      let moved : Option<Viewnode> =
        item . as_ref () . and_then ( |item| item . partner . as_ref () )
        . and_then (mk_relRepo_move_viewnode);
      keep_one_relRepo_move (tree, child, moved); }}
  Ok (( )) }

/// Under the member at 'member', exactly the relRepo move 'moved'
/// (kept, or drawn first), or none: any other is entombstoned.
fn keep_one_relRepo_move (
  tree   : &mut Tree<Viewnode>,
  member : NodeId,
  moved  : Option<Viewnode>,
) {
  let present : Vec<NodeId> =
    tree . get (member) . unwrap () . children ()
    . filter ( |child| change_key (child . value ()) == Some (ChangeKey::RelRepoMove) )
    . map ( |child| child . id () )
    . collect ();
  let mut extra : Vec<NodeId> = present . clone ();
  if let Some (moved) = moved {
    match present . first () {
      Some (kept) => {
        tree . get_mut (*kept) . unwrap () . value () . kind = moved . kind;
        extra . remove (0); },
      None => {
        let drawn : NodeId = tree . get_mut (member) . unwrap () . append (moved) . id ();
        move_to_first_child (tree, member, drawn)
          . expect ("keep_one_relRepo_move: the move was just drawn"); }, }}
  for stale in extra {
    entombstone (tree, stale); }}

/// A drawn editable occurrence's body starts folded unless its node
/// is in C: it is context.
pub(crate) fn fold_body_of_drawn_occurrence (
  viewnode : &mut Viewnode,
  pid      : &ID,
  walk     : &Walk,
) {
  if let Some (sets) = sets (walk) {
    viewnode . foldAndFocus . bodyFolded = ! sets . c . contains (pid); }}

//
// The mode
//

/// The pruned change view's sets of the buffer, in the diff view.
/// The sets whose C says which nodes show their changes: the buffer's
/// own, but for an unprocessed buffer, its buffer of all changes'. An
/// unprocessed buffer spans only the unprocessed changes, but a change
/// marked in it stays drawn, marked, so that it can be unmarked there
/// ('docs/diff-view.org', "The unprocessed buffers").
fn shows_changes_of (
  walk : &Walk<'_>,
) -> Option<Arc<PrunedChangeViewSets>> {
  match walk . mode {
    RefreshMode::DiffView { straddle, buffer_kind, processed_store } =>
      Some ( prunedChangeView_sets_of_buffer (
        straddle, buffer_kind . of_all_changes (), processed_store) ),
    _ => None, } }

fn sets (
  walk : &Walk<'_>,
) -> Option<Arc<PrunedChangeViewSets>> {
  match walk . mode {
    RefreshMode::DiffView { straddle, buffer_kind, processed_store } =>
      Some ( prunedChangeView_sets_of_buffer (straddle, buffer_kind, processed_store) ),
    _ => None, } }

/// The straddle and the buffer, in the diff view.
fn diff_view_of<'a> (
  walk : &Walk<'a>,
) -> Option<(&'a GraphStraddle, DiffViewBufferKind)> {
  match walk . mode {
    RefreshMode::DiffView { straddle, buffer_kind, .. } => Some ((straddle, buffer_kind)),
    RefreshMode::ContentView => None, } }
