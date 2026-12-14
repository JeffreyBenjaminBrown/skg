//! The ancestry table: which ancestors each kind of descriptor may
//! stand under. A descriptor is a headline that describes its
//! viewparent rather than standing for a gnid: a folder, a property
//! member or a change viewnode. A descriptor whose ancestors are not
//! the kinds its row requires is unsayable, and the refresh
//! entombstones it ('visit.rs', "re-kind"); its children stay under
//! the tombstone. A vognode has no row: an occurrence is never
//! unsayable.
//!
//! The stats pass reads a folder's ancestors through the table too
//! ('required_ancestors'). What the table's rows say stays in this
//! module: its callers get positions in the tree, never a place in a
//! row. The gnids a view shows above a headline are read here too
//! ('plain_container_gnids').

use crate::dbs::in_rust_graph::InRustGraph;
use crate::types::misc::ID;
use crate::types::viewnode::{
  PropertyMember, Viewnode, ViewnodeKind, Vognode};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::ChangeViewnode;

use ego_tree::iter::Ancestors;
use ego_tree::{NodeId, NodeRef, Tree};
use std::collections::HashSet;
use std::mem::discriminant;

/// One position in a descriptor's required ancestry, matched against
/// the actual ancestor at that depth.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExpectedAncestor {
  /// An occurrence ('Vognode::Occurrence').
  Occurrence,
  /// A folder of this kind (a flags folder, whatever its text).
  Folder (Folder),
  /// A ghost: the viewparent of an acquired-by folder.
  Ghost,
  /// An occurrence or a ghost, as the diff view draws change viewnodes.
  OccurrenceOrGhost,
  /// The old text of a node: the viewparent of its body diff.
  OldText,
}

// The rows, nearest ancestor first: row[i] is matched against the
// ancestor i+1 generations up.
const ANC_OCCURRENCE : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Occurrence ];
const ANC_HIDDEN_OUTSIDE : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Folder (Folder::Follows),
     ExpectedAncestor::Occurrence ];
const ANC_IN_A_MIRRORED_CONTENT_FOLDER : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Folder (Folder::MirroredContent),
     ExpectedAncestor::Occurrence ];
const ANC_UNDER_A_MEMBER_AS_SUCH : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Occurrence,
     ExpectedAncestor::Folder (Folder::Follows),
     ExpectedAncestor::Occurrence ];
const ANC_GHOST : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Ghost ];
const ANC_ALIAS_FOLDER : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Folder (Folder::Alias) ];
const ANC_ID_FOLDER : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Folder (Folder::ID) ];
const ANC_FLAGS_FOLDER : &[ExpectedAncestor] =
  &[ ExpectedAncestor::Folder (Folder::Flags {
       title : String::new (), body : None }) ];
const ANC_OCCURRENCE_OR_GHOST : &[ExpectedAncestor] =
  &[ ExpectedAncestor::OccurrenceOrGhost ];
const ANC_OLD_TEXT : &[ExpectedAncestor] =
  &[ ExpectedAncestor::OldText ];
const ANC_NONE : &[ExpectedAncestor] = &[];

/// Whether the headline at 'treeid' is unsayable where it stands:
/// some ancestor its kind's row requires is of another kind, or
/// missing.
pub fn is_unsayable (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
) -> bool {
  let node : NodeRef<Viewnode> = tree . get (treeid) . unwrap ();
  let mut ancestors : Ancestors<Viewnode> = node . ancestors ();
  required_ancestry (&node . value () . kind) . iter ()
    . any ( |expected| match ancestors . next () {
      Some (ancestor) => ! matches_expected (&ancestor . value () . kind, expected),
      None => true, } ) }

/// Whether the save reads the claims of the children of 'parent': an
/// editable occurrence, or an editable folder whose node is an
/// editable occurrence. Under any other parent no child claims
/// membership, whatever it carries, and the printer writes no
/// 'noClaim' there.
pub fn parent_reads_claims (
  tree   : &Tree<Viewnode>,
  parent : NodeId,
) -> bool {
  match &tree . get (parent) . unwrap () . value () . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
      ! occurrence . is_writeProtected (),
    ViewnodeKind::Folder (folder) if folder . is_editable () =>
      described_node (tree, parent)
        . and_then ( |described| tree . get (described) )
        . is_some_and ( |described| described . value () . editable_gnid () . is_some () ),
    _ => false, } }

/// The node the folder at 'folder' describes, whose relationships,
/// properties or hides it shows: for a compound folder that shows a
/// hide, the member as such it stands under (in the folder of what
/// the note hides in that member, or of what that member hides of the
/// note's content), or the note whose hides outside its follow partners,
/// or among its mirrored content, the folder shows
/// ('compound_folder_parties'); for the folder of mirrored content the
/// user keeps elsewhere, which shows no hide, the note two
/// generations up, whose mirrored content it lists; for any other
/// folder, the integrated-elsewhere folder among them, its viewparent. None if
/// 'folder' is no folder, or stands where its ancestry is missing.
pub fn described_node (
  tree   : &Tree<Viewnode>,
  folder : NodeId,
) -> Option<NodeId> {
  let ViewnodeKind::Folder (kind) : &ViewnodeKind =
    &tree . get (folder) ? . value () . kind else { return None; };
  match kind {
    Folder::HiddenInFollowPartner => {
      let parties : CompoundFolderParties = compound_folder_parties (tree, folder) ?;
      parties . container },
    Folder::HiddenOutsideOfFollowPartners | Folder::HiddenByFollower
      | Folder::HiddenMirroredContent => {
      let parties : CompoundFolderParties = compound_folder_parties (tree, folder) ?;
      Some ( parties . hider ) },
    Folder::IntegratedMirroredContent =>
      required_ancestors (tree, folder) . get (1) . copied (),
    _ => required_ancestors (tree, folder) . first () . copied (), } }

/// The gnids of the headline at 'treeid's plain container: the note
/// the view plainly shows containing it. That is its viewparent, when
/// a vognode; or, when its viewparent is a folder whose label says its
/// note contains its members (what a member as such contains that the
/// user keeps elsewhere, or that the note hides in it), that folder's
/// viewparent. Of that vognode, the gnid it stands for, and an
/// occurrence's collected gnid too when it is shown in place of
/// another note, as its pid in 'graph' (its '(inPlaceOf N)' may say an
/// extra ID). Under any other folder there are none. These are what a
/// containers folder leaves out ('Folder::omits_plain_container'):
/// where the plain container contains the note, the view says so, and
/// that case is everywhere; a container further up is kept, since that
/// it contains the note is not plain from the view.
pub fn plain_container_gnids (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
  graph  : &InRustGraph,
) -> HashSet<ID> {
  let Some (node) : Option<NodeRef<Viewnode>> = tree . get (treeid)
    else { return HashSet::new (); };
  let plain : Option<NodeRef<Viewnode>> = node . parent () . and_then ( |parent|
    match &parent . value () . kind {
      ViewnodeKind::Folder ( Folder::IntegratedElsewhere
                             | Folder::HiddenInFollowPartner ) => parent . parent (),
      _ => Some (parent), } );
  plain . into_iter ()
    . flat_map ( |ancestor| match &ancestor . value () . kind {
      ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
        vec! [ occurrence . gnid . clone (),
               graph . pid_else_raw_id ( &occurrence . collected_gnid () ) ],
      ViewnodeKind::Vognode (vognode) => vec! [ vognode . gnid () . clone () ],
      _ => Vec::new (), } )
    . collect () }

/// A compound folder's two parties, where they stand: the note whose
/// hides it shows (the 'hider'), and, for the folders under a member
/// as such of a flock folder, the note whose content holds what is
/// hidden (the 'container'). In
///   note > flockFolder > member > hiddenInFollowPartnerFolder
/// (what the note hides of the member's content) the member is the
/// container, the folder's viewparent, and the note the hider, three
/// generations up; in
///   note > flockFolder > follower > hiddenByFollowerFolder
/// (what a follower as such hides of the note's content) the follower is
/// the hider and the note the container; in
///   note > flockFolder > hiddenOutsideOfFollowPartnersFolder
/// the note is the hider, two up, and there is no container; so too in
///   note > mirroredContentFolder > hiddenMirroredContentFolder.
/// The
/// integrated-elsewhere folder, under a member as such, shows no hide,
/// so it has no parties: its goal reads the member, its viewparent,
/// and the note whose flock folder holds it ('note_of_member_as_such').
/// Nor has the folder of mirrored content the user keeps elsewhere:
/// its goal reads the note two generations up ('described_node').
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CompoundFolderParties {
  pub hider      : NodeId,
  pub container  : Option<NodeId>,
}

/// The parties of the compound folder at 'folder', as
/// 'described_node' gives the node a folder describes. None for any
/// other headline, or where the folder's ancestry is missing.
pub fn compound_folder_parties (
  tree   : &Tree<Viewnode>,
  folder : NodeId,
) -> Option<CompoundFolderParties> {
  let ViewnodeKind::Folder (kind) : &ViewnodeKind =
    &tree . get (folder) ? . value () . kind else { return None; };
  let required : Vec<NodeId> = required_ancestors (tree, folder);
  match kind { // the places are those of the rows ANC_UNDER_A_MEMBER_AS_SUCH, ANC_HIDDEN_OUTSIDE and ANC_IN_A_MIRRORED_CONTENT_FOLDER
    Folder::HiddenInFollowPartner => Some ( CompoundFolderParties {
      hider      : *required . get (2) ?,
      container  : Some ( *required . first () ? ) } ),
    Folder::HiddenByFollower => Some ( CompoundFolderParties {
      hider      : *required . first () ?,
      container  : Some ( *required . get (2) ? ) } ),
    Folder::HiddenOutsideOfFollowPartners
      | Folder::HiddenMirroredContent => Some ( CompoundFolderParties {
      hider      : *required . get (1) ?,
      container  : None } ),
    _ => None, } }

/// The ancestors the row of the descriptor at 'treeid' requires, as
/// they stand, nearest first: as many as the row lists, or fewer
/// where the tree has fewer.
pub fn required_ancestors (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
) -> Vec<NodeId> {
  let Some (node) : Option<NodeRef<Viewnode>> = tree . get (treeid)
    else { return Vec::new (); };
  node . ancestors ()
    . take ( required_ancestry (&node . value () . kind) . len () )
    . map ( |ancestor| ancestor . id () )
    . collect () }

/// The required ancestry of a kind, nearest first. A vognode, a
/// tombstone and the buffer root require none.
pub fn required_ancestry (
  kind : &ViewnodeKind,
) -> &'static [ExpectedAncestor] {
  match kind {
    ViewnodeKind::Folder (folder) => match folder {
      Folder::Alias | Folder::ID | Folder::Flags { .. }
        | Folder::Follows | Folder::MirroredContent
        | Folder::Hider | Folder::Hidden
        | Folder::Container | Folder::Mentioner
        | Folder::Acquired | Folder::IllegalEdit { .. } => ANC_OCCURRENCE,
      Folder::AcquiredBy => ANC_GHOST,
      Folder::HiddenOutsideOfFollowPartners => ANC_HIDDEN_OUTSIDE,
      Folder::HiddenMirroredContent
        | Folder::IntegratedMirroredContent => ANC_IN_A_MIRRORED_CONTENT_FOLDER,
      Folder::IntegratedElsewhere | Folder::HiddenInFollowPartner
        | Folder::HiddenByFollower => ANC_UNDER_A_MEMBER_AS_SUCH, },
    ViewnodeKind::PropertyMember (member) => match member {
      PropertyMember::Alias { .. } => ANC_ALIAS_FOLDER,
      PropertyMember::ID { .. }    => ANC_ID_FOLDER,
      PropertyMember::Flag { .. }  => ANC_FLAGS_FOLDER, },
    ViewnodeKind::ChangeViewnode (change) => match change {
      ChangeViewnode::BodyDiff { .. } => ANC_OLD_TEXT,
      ChangeViewnode::OldText { .. }
        | ChangeViewnode::HomeSkgrepoMove { .. }
        | ChangeViewnode::RelRepoMove { .. }
        | ChangeViewnode::ChangesetMarker { .. }
        | ChangeViewnode::OtherChanges { .. } => ANC_OCCURRENCE_OR_GHOST, },
    ViewnodeKind::Vognode (_)
      | ViewnodeKind::BufferRoot
      | ViewnodeKind::Tombstone => ANC_NONE, } }

/// Whether 'actual' is what 'expected' requires.
pub fn matches_expected (
  actual   : &ViewnodeKind,
  expected : &ExpectedAncestor,
) -> bool {
  match expected {
    ExpectedAncestor::Occurrence =>
      matches! ( actual, ViewnodeKind::Vognode (Vognode::Occurrence (_)) ),
    ExpectedAncestor::Folder (required) =>
      matches! ( actual, ViewnodeKind::Folder (folder)
                         if discriminant (folder) == discriminant (required) ),
    ExpectedAncestor::Ghost =>
      matches! ( actual, ViewnodeKind::Vognode (Vognode::Ghost (_)) ),
    ExpectedAncestor::OccurrenceOrGhost =>
      matches! ( actual, ViewnodeKind::Vognode (
        Vognode::Occurrence (_) | Vognode::Ghost (_) )),
    ExpectedAncestor::OldText =>
      matches! ( actual, ViewnodeKind::ChangeViewnode (
        ChangeViewnode::OldText { .. } )), } }
