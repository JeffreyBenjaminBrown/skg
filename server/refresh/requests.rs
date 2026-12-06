//! The eighth rung of the refresh: fulfilling each child's view
//! requests ('fulfill_view_requests'), as
//! 'docs/data-model_technical.org' says ("The walk and the refresh's
//! rungs"). The folders a request adds are 'folders.rs'.

use crate::refresh::editability::write_protect_occurrence;
use crate::refresh::folders::{
  add_folders, folders_of_relation, redraw_follows_folder_for_mirrored_content};
use crate::refresh::visit::children_of;
use crate::refresh::Walk;
use crate::types::viewnode::{ViewRequest, Viewnode, ViewnodeKind, Vognode};
use crate::types::viewnode::folder::{Folder, FolderRelation};

use ego_tree::{NodeId, Tree};
use std::error::Error;

/// Fulfill and drop each child's view requests: a write-protect
/// request write-protects the occurrence (and, for the subtree form,
/// its content subtree); a folder or flags request adds the folders,
/// which their own visits fill from their goals, a
/// '(folder mirroredContent)' request drawing the followed-and-followers folder the
/// child holds afresh first ('redraw_follows_folder_for_mirrored_content').
/// The diff view, which draws no mirrored-content folder, drops that
/// request and draws nothing for it. An editable-view request stays
/// for the child's own visit to consume
/// ('consume_editableView_request'), and a follow request is the save's:
/// it stays too.
pub(super) fn fulfill_view_requests (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  for child in children_of (tree, parent) {
    let requests : Vec<ViewRequest> =
      match &tree . get (child) . unwrap () . value () . kind {
        ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
          occurrence . view_requests . iter () . copied ()
          . filter ( |request| ! request_stays (request) )
          . collect (),
        _ => continue, };
    if requests . is_empty () { continue; }
    let mut requests : Vec<ViewRequest> = requests;
    requests . sort_by_key (folder_request_rank);
    let mut folders : Vec<Folder> = Vec::new ();
    for request in &requests {
      match request {
        ViewRequest::WriteProtected =>
          write_protect_occurrence (tree, child, walk),
        ViewRequest::WriteProtectedSubtree =>
          write_protect_content_subtree (tree, child, walk),
        ViewRequest::Folder (FolderRelation::MirroredContent)
          if walk . is_diff_view () => {},
        ViewRequest::Folder (FolderRelation::MirroredContent) => {
          redraw_follows_folder_for_mirrored_content (tree, child, walk) ?;
          folders . extend ( folders_of_relation (FolderRelation::MirroredContent) ); },
        ViewRequest::Folder (relation) =>
          folders . extend ( folders_of_relation (*relation) ),
        ViewRequest::Flags => folders . push (Folder::flags ()),
        ViewRequest::Editable | ViewRequest::Follow => {}, }}
    add_folders (tree, child, &folders, walk);
    if let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &mut tree . get_mut (child) . unwrap () . value () . kind
    { occurrence . view_requests . retain (request_stays); }}
  Ok (( )) }

fn request_stays (
  request : &ViewRequest,
) -> bool {
  matches! ( request, ViewRequest::Editable | ViewRequest::Follow ) }

/// Where the folders a request adds stand among those added at one
/// visit, first first: the containers folder, the mentioners, the
/// aliases, then the followed-and-followers folder, the mirrored-content folder (which
/// 'add_folders' puts right after the followed-and-followers folder in any case) and
/// the hiding folders, the flags last. (A node's view requests are a
/// set.)
fn folder_request_rank (
  request : &ViewRequest,
) -> usize {
  match request {
    ViewRequest::Folder (FolderRelation::Containers)    => 0,
    ViewRequest::Folder (FolderRelation::Mentioners)    => 1,
    ViewRequest::Folder (FolderRelation::Aliases)       => 2,
    ViewRequest::Folder (FolderRelation::Follows)         => 3,
    ViewRequest::Folder (FolderRelation::MirroredContent) => 4,
    ViewRequest::Folder (FolderRelation::Hides) => 5,
    ViewRequest::Flags                                  => 6,
    ViewRequest::Editable | ViewRequest::WriteProtected
      | ViewRequest::WriteProtectedSubtree
      | ViewRequest::Follow                               => 7, } }

fn write_protect_content_subtree (
  tree   : &mut Tree<Viewnode>,
  treeid : NodeId,
  walk   : &mut Walk,
) {
  let mut pending : Vec<NodeId> = vec! [ treeid ];
  while let Some (occurrence) = pending . pop () {
    write_protect_occurrence (tree, occurrence, walk);
    pending . extend (
      tree . get (occurrence) . unwrap () . children ()
      . filter ( |child| child . value () . is_occurrence () )
      . map ( |child| child . id () )); }}
