//! The folders the refresh adds to an occurrence: those a request
//! names ('folders_of_relation', 'add_folders'), the forks folder's
//! hidden-outside folder ('add_hidden_outside_folder'), the
//! mirrored-content folder's folder of mirrored content its note hides
//! ('add_hidden_mirrored_content_folder'), and the lookup of a child
//! folder of one kind ('child_folder'). The visit's
//! own steps ('visit.rs'), its requests ('requests.rs'), substitution,
//! reinstate and the containerward chain call them.

use crate::dbs::in_rust_graph::mirrors::mirrors_of;
use crate::refresh::ancestry::described_node;
use crate::refresh::goal::forks_folder::hidden_outside_of_fork_partners;
use crate::refresh::goal::mirrored_content::hidden_mirrored_content;
use crate::refresh::Walk;
use crate::types::misc::ID;
use crate::types::tree::moves::move_to_first_child;
use crate::types::viewnode::{Viewnode, ViewnodeKind, viewnode_of};
use crate::types::viewnode::folder::{Folder, FolderRelation};

use ego_tree::{NodeId, Tree};
use std::mem::discriminant;

/// The folders a '(folder RELNAME)' request adds: both of the
/// relation's, or the one whose other side the node shows without a
/// folder (its content, its links).
pub(super) fn folders_of_relation (
  relation : FolderRelation,
) -> Vec<Folder> {
  match relation {
    FolderRelation::Aliases       => vec! [ Folder::Alias ],
    FolderRelation::Hides => vec! [ Folder::Hider, Folder::Hidden ],
    FolderRelation::Forks         => vec! [ Folder::Forks ],
    FolderRelation::Containers    => vec! [ Folder::Container ],
    FolderRelation::Mentioners    => vec! [ Folder::Mentioner ], } }

/// Add each of 'folders' the occurrence at 'treeid' lacks, ahead of
/// its other children, in the order given, and to a forks folder its
/// hidden-outside folder ('add_hidden_outside_folder'). A forks folder
/// lists the mirrors of the occurrence's node
/// ('Walk::pids_whose_mirrors_are_listed').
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
    if matches! ( folder, Folder::Forks ) {
      let forker : Option<ID> =
        tree . get (treeid) . unwrap () . value () . occurrence_gnid () . cloned ();
      if let Some (forker) = forker {
        walk . pids_whose_mirrors_are_listed . extend ( mirrors_of (
          walk . truth . graph, walk . truth . restriction, &forker, None ) . pids () );
        add_hidden_outside_folder (tree, folder_treeid, &forker, walk); }}}
  for folder_treeid in added . into_iter () . rev () {
    move_to_first_child (tree, treeid, folder_treeid)
      . expect ("add_folders: the folder was just added"); }}

/// In the forks folder at 'forks_folder', of 'hider', the
/// compound folder of what it hides outside its fork partners, when it
/// hides something there and the folder lacks one; new, its members
/// are drawn folded ('Walk::folders_whose_drawn_members_are_folded').
pub(super) fn add_hidden_outside_folder (
  tree              : &mut Tree<Viewnode>,
  forks_folder      : NodeId,
  hider             : &ID,
  walk              : &mut Walk,
) {
  if child_folder (tree, forks_folder, &Folder::HiddenOutsideOfForkPartners) . is_none ()
     && ! hidden_outside_of_fork_partners (hider, walk) . is_empty ()
  { let hidden_outside : NodeId = tree . get_mut (forks_folder) . unwrap ()
      . append ( viewnode_of (
        ViewnodeKind::Folder (Folder::HiddenOutsideOfForkPartners) )) . id ();
    walk . folders_whose_drawn_members_are_folded . insert (hidden_outside); }}

/// At the visit of a mirrored-content folder of a content view, at
/// 'parent', the folder of mirrored content its note hides
/// ('hidden_mirrored_content'), when the note hides some and the
/// folder lacks one, appended (and kept last,
/// 'keep_hidden_subfolders_last'); new, its members are drawn folded
/// ('Walk::folders_whose_drawn_members_are_folded'). Empty, it goes
/// ('folder_goes_when_empty'). The diff view draws neither folder.
pub(super) fn add_hidden_mirrored_content_folder (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) {
  if walk . is_diff_view ()
     || ! matches! ( tree . get (parent) . unwrap () . value () . kind,
                     ViewnodeKind::Folder (Folder::MirroredContent) )
     || child_folder (tree, parent, &Folder::HiddenMirroredContent) . is_some ()
  { return; }
  let Some (x_treeid) : Option<NodeId> = described_node (tree, parent) else { return; };
  let Some (x) : Option<ID> =
    tree . get (x_treeid) . unwrap () . value () . occurrence_gnid () . cloned ()
    else { return; };
  if hidden_mirrored_content (tree, x_treeid, &x, walk) . is_empty () { return; }
  let hidden : NodeId = tree . get_mut (parent) . unwrap ()
    . append ( viewnode_of ( ViewnodeKind::Folder (Folder::HiddenMirroredContent) )) . id ();
  walk . folders_whose_drawn_members_are_folded . insert (hidden); }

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
