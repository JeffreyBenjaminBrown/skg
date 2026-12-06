//! The folders the refresh adds to an occurrence: those a request
//! names ('folders_of_relation', 'add_folders'), a followed-and-followers folder drawn
//! afresh beside a mirrored-content folder a request adds
//! ('redraw_follows_folder_for_mirrored_content'), the followed-and-followers folder's
//! hidden-outside folder ('add_hidden_outside_folder'), the
//! mirrored-content folder's two subfolders, of the mirrored content
//! its note hides and of what the user keeps elsewhere
//! ('add_mirrored_content_subfolders'), and the lookup of a child
//! folder of one kind ('child_folder'). The visit's
//! own steps ('visit.rs'), its requests ('requests.rs'), substitution,
//! reinstate and the containerward chain call them.

use crate::dbs::in_rust_graph::mirrors::mirrors_of;
use crate::refresh::ancestry::described_node;
use crate::refresh::claims::vanish;
use crate::refresh::goal::follows_folder::hidden_outside_of_follow_partners;
use crate::refresh::goal::mirrored_content::{
  hidden_mirrored_content, integrated_mirrored_content};
use crate::refresh::Walk;
use crate::types::misc::ID;
use crate::types::tree::moves::{move_after, move_to_first_child};
use crate::types::viewnode::{Viewnode, ViewnodeKind, viewnode_of};
use crate::types::viewnode::folder::{Folder, FolderRelation};

use ego_tree::{NodeId, Tree};
use std::error::Error;
use std::mem::discriminant;

/// The folders a '(folder RELNAME)' request adds: both of the
/// relation's, or the one whose other side the node shows without a
/// folder (its content, its links); for '(folder mirroredContent)',
/// the followed-and-followers folder and the mirrored-content folder.
pub(super) fn folders_of_relation (
  relation : FolderRelation,
) -> Vec<Folder> {
  match relation {
    FolderRelation::Aliases       => vec! [ Folder::Alias ],
    FolderRelation::Hides => vec! [ Folder::Hider, Folder::Hidden ],
    FolderRelation::Follows         => vec! [ Folder::Follows ],
    FolderRelation::MirroredContent =>
      vec! [ Folder::Follows, Folder::MirroredContent ],
    FolderRelation::Containers    => vec! [ Folder::Container ],
    FolderRelation::Mentioners    => vec! [ Folder::Mentioner ], } }

/// Add each of 'folders' the occurrence at 'treeid' lacks, ahead of
/// its other children, in the order given, and to a followed-and-followers folder its
/// hidden-outside folder ('add_hidden_outside_folder'). A followed-and-followers folder
/// lists the mirrors of the occurrence's node
/// ('Walk::pids_whose_mirrors_are_listed'). A mirrored-content folder
/// it adds stands right after the followed-and-followers folder.
pub(crate) fn add_folders (
  tree    : &mut Tree<Viewnode>,
  treeid  : NodeId,
  folders : &[Folder],
  walk    : &mut Walk,
) {
  let mut added : Vec<NodeId> = Vec::new ();
  for folder in folders {
    let folder_treeid : NodeId = match child_folder (tree, treeid, folder) {
      Some (present) => present,
      None => {
        let new : NodeId = tree . get_mut (treeid) . unwrap ()
          . append ( viewnode_of ( ViewnodeKind::Folder (folder . clone ()) )) . id ();
        added . push (new);
        new }, };
    if matches! ( folder, Folder::Follows ) {
      let follower : Option<ID> =
        tree . get (treeid) . unwrap () . value () . occurrence_gnid () . cloned ();
      if let Some (follower) = follower {
        walk . pids_whose_mirrors_are_listed . extend ( mirrors_of (
          walk . truth . graph, walk . truth . restriction, &follower, None ) . pids () );
        add_hidden_outside_folder (tree, folder_treeid, &follower, walk); }}}
  let added_mirrored_content : Option<NodeId> = added . iter () . copied ()
    . find ( |added| matches! ( tree . get (*added) . unwrap () . value () . kind,
                                ViewnodeKind::Folder (Folder::MirroredContent) ));
  for folder_treeid in added . into_iter () . rev () {
    move_to_first_child (tree, treeid, folder_treeid)
      . expect ("add_folders: the folder was just added"); }
  if let ( Some (mirrored_content), Some (follows_folder) ) =
    ( added_mirrored_content, child_folder (tree, treeid, &Folder::Follows) )
  { move_after (tree, follows_folder, mirrored_content)
      . expect ("add_folders: both are children"); }}

/// Before a '(folder mirroredContent)' request adds the
/// mirrored-content folder under the occurrence at 'treeid', the
/// followed-and-followers folder it holds is drawn afresh: it vanishes, and an empty
/// one stands in its place ('insert_empty_folder_before'), whose
/// members, drawn at its own visit beside the new folder, are
/// write-protected and bare, so that what they showed stands in the
/// new folder instead. The save that carried the request has already
/// saved what the old one showed. Where the occurrence holds a
/// mirrored-content folder already, its followed-and-followers folder stays as it is: a
/// member drawn editable there was made so by the user (C-c s e).
pub(super) fn redraw_follows_folder_for_mirrored_content (
  tree   : &mut Tree<Viewnode>,
  treeid : NodeId,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  if child_folder (tree, treeid, &Folder::MirroredContent) . is_some () { return Ok (( )); }
  let Some (follows_folder) : Option<NodeId> = child_folder (tree, treeid, &Folder::Follows)
    else { return Ok (( )); };
  let Some (pid) : Option<ID> =
    tree . get (treeid) . unwrap () . value () . occurrence_gnid () . cloned ()
    else { return Ok (( )); };
  insert_empty_folder_before (tree, follows_folder, &Folder::Follows, &pid, walk);
  vanish (tree, follows_folder, walk) }

/// Insert, right before the folder at 'old', an empty folder of the
/// kind of 'kind', for its own visit to fill, hidden in its parent if
/// the old one was; to a followed-and-followers folder, under an occurrence of 'pid',
/// its hidden-outside folder ('add_hidden_outside_folder').
pub(super) fn insert_empty_folder_before (
  tree : &mut Tree<Viewnode>,
  old  : NodeId,
  kind : &Folder,
  pid  : &ID,
  walk : &mut Walk,
) -> NodeId {
  let mut empty : Viewnode = viewnode_of ( ViewnodeKind::Folder (kind . clone ()) );
  empty . foldAndFocus . folded = tree . get (old) . unwrap () . value () . foldAndFocus . folded;
  let new : NodeId = tree . get_mut (old) . unwrap () . insert_before (empty) . id ();
  if matches! ( kind, Folder::Follows ) {
    add_hidden_outside_folder (tree, new, pid, walk); }
  new }

/// In the followed-and-followers folder at 'follows_folder', of 'hider', the
/// compound folder of what it hides outside its follow partners, when it
/// hides something there and the folder lacks one; new, its members
/// are drawn folded ('Walk::folders_whose_drawn_members_are_folded').
pub(super) fn add_hidden_outside_folder (
  tree              : &mut Tree<Viewnode>,
  follows_folder      : NodeId,
  hider             : &ID,
  walk              : &mut Walk,
) {
  if child_folder (tree, follows_folder, &Folder::HiddenOutsideOfFollowPartners) . is_none ()
     && ! hidden_outside_of_follow_partners (hider, walk) . is_empty ()
  { let hidden_outside : NodeId = tree . get_mut (follows_folder) . unwrap ()
      . append ( viewnode_of (
        ViewnodeKind::Folder (Folder::HiddenOutsideOfFollowPartners) )) . id ();
    walk . folders_whose_drawn_members_are_folded . insert (hidden_outside); }}

/// At the visit of a mirrored-content folder of a content view, at
/// 'parent', each of its two subfolders that the folder lacks and that
/// would hold something: the folder of mirrored content its note
/// hides ('hidden_mirrored_content') and the folder of mirrored
/// content the user keeps elsewhere ('integrated_mirrored_content').
/// Each is appended (and then kept in its place, first and second,
/// 'keep_subfolders_in_place'); new, its members are drawn folded
/// ('Walk::folders_whose_drawn_members_are_folded'). Empty, it goes
/// ('folder_goes_when_empty'). The diff view draws none of the three
/// folders.
pub(super) fn add_mirrored_content_subfolders (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) {
  if walk . is_diff_view ()
     || ! matches! ( tree . get (parent) . unwrap () . value () . kind,
                     ViewnodeKind::Folder (Folder::MirroredContent) )
  { return; }
  let Some (x_treeid) : Option<NodeId> = described_node (tree, parent) else { return; };
  let Some (x) : Option<ID> =
    tree . get (x_treeid) . unwrap () . value () . occurrence_gnid () . cloned ()
    else { return; };
  for kind in [ Folder::HiddenMirroredContent, Folder::IntegratedMirroredContent ] {
    if child_folder (tree, parent, &kind) . is_some () { continue; }
    let holds_something : bool = ! match kind {
      Folder::HiddenMirroredContent =>
        hidden_mirrored_content (tree, x_treeid, &x, walk),
      _ => integrated_mirrored_content (tree, x_treeid, &x, walk), }
      . is_empty ();
    if ! holds_something { continue; }
    let subfolder : NodeId = tree . get_mut (parent) . unwrap ()
      . append ( viewnode_of ( ViewnodeKind::Folder (kind) )) . id ();
    walk . folders_whose_drawn_members_are_folded . insert (subfolder); }}

/// The child of 'under' that is a folder of the kind of 'folder' (a
/// flags folder whatever its text), if any.
pub(super) fn child_folder (
  tree   : &Tree<Viewnode>,
  under  : NodeId,
  folder : &Folder,
) -> Option<NodeId> {
  tree . get (under) . unwrap () . children ()
    . find ( |child| matches! (
      &child . value () . kind,
      ViewnodeKind::Folder (present)
        if discriminant (present) == discriminant (folder) ))
    . map ( |child| child . id () ) }
