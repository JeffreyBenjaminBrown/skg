//! A folder: a viewnode grouping the children of one kind of
//! relationship of its viewparent ('Folder', with the per-kind rules
//! the save, the refresh and the heralds consult), which relation's
//! folders a view request builds ('FolderRelation'), and the roles a
//! member of the followed-and-followers folder may play ('FOLLOWS_FOLDER_MEMBER_ROLES').
//! The mirrored-content folder and its two subfolders are drawn
//! beside the followed-and-followers folder ('server/refresh/goal/mirrored_content.rs').
//! The viewnode that holds a folder is 'super'.

use crate::dbs::in_rust_graph::relation_accessors::{
  BinaryRolePosition, NodeRelation, RelationRole};

/// A viewnode grouping the children of one kind of relationship of
/// its viewparent: the fourteen partner folders, whose members are
/// nodes (five of one relation each, the seven compound partner folders, and
/// the diff view's two acquisition folders), and the three property
/// folders, whose members are the viewparent's aliases, IDs and true
/// flags.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Folder {
  /// Collects every mirror of its parent, each once
  /// ('follows_folder_goal'): the followees, claiming, then the follower-only
  /// and the indirect members, claiming nothing. Editable: the save
  /// reads its claiming members as the parent's 'follows'.
  Follows,
  Hider, // Collects nodes that hide its parent. Write-protected (editable from the other side of the relationship).
  // This folder is not itself hidden. Its children represent the nodes hidden
  // by the node represented by its parent. The relationships are write-protected
  // here, but editable within the parent's followed-and-followers folder.
  Hidden,
  /// Child of a member as such of a followed-and-followers folder (a followee or follower
  /// as such). Collects the member's content that the user keeps
  /// elsewhere ('integrated_elsewhere'). Write-protected (the user
  /// keeps these in the notes that contain them). Stands first among
  /// the member's folders.
  IntegratedElsewhere,
  HiddenInFollowPartner, // Child of a member as such of a followed-and-followers folder (a followee or follower as such). Collects children of the member that the note whose followed-and-followers folder holds it hides. Write-protected (but these relationships are editable by modifying the listed contents of the member as such).
  HiddenByFollower, // Child of a follower as such. Collects what the follower hides of the content of the note whose followed-and-followers folder holds it. Write-protected (the follower's hides are its owner's, edited in its own view).
  HiddenOutsideOfFollowPartners, // Child of a followed-and-followers folder. Collects things hidden by the followed-and-followers folder's parent but absent from the content of every member the folder shows (its followees, and the followers and indirect members it does not hide), a follower it hides among them. This compound partner folder is editable as an exclusive visible-outside subset; its hide skgrepos remain derived. Shown after every member, under the same followed-and-followers folder.
  /// Child of an occurrence, last among its leading folders, after
  /// its followed-and-followers folder, so right before its content: the mirrored
  /// content of its parent x ('docs/glossary.org', "mirrored
  /// content"), what the members of x's followed-and-followers folder show, each node
  /// once, but what a member drawn editable there shows, which that
  /// member draws ('mirrored_content'), in reverse priority order
  /// ('in_reverse_priority_order'). Its members are drawn
  /// write-protected, raw, with no chain. Editable: its members claim.
  MirroredContent,
  /// Child of a mirrored-content folder, first in it: x's hides that
  /// some member of x's followed-and-followers folder not drawn editable contains and no
  /// member drawn editable contains ('hidden_mirrored_content').
  /// Editable, as the hidden-outside folder is.
  HiddenMirroredContent,
  /// Child of a mirrored-content folder, right after the folder of
  /// mirrored content its note x hides: what the members of x's followed-and-followers
  /// folder not drawn editable there contain that a note of the user's
  /// graph other than x and that member keeps, but what x contains or
  /// hides, what the folder lists among its novel members, and what a
  /// member drawn editable shows or keeps ('integrated_mirrored_content'),
  /// in reverse priority order. Write-protected: it only shows where
  /// the user keeps them.
  IntegratedMirroredContent,
  Container, // Collects nodes that contain its parent. Write-protected (editable from the other side of the relationship).
  Mentioner, // Collects nodes that link to its parent. Write-protected (a link lives in the linking node's text).
  // The diff view's two derived folders. Their membership comes from the extra IDs of the graph straddle's after-graph; both are save-inert.
  AcquiredBy, // Child of a ghost: the node that acquired it by a nodeMerge.
  Acquired, // Child of an acquirer: the ghosts of the nodes it acquired.
  // The three property folders.
  Alias,
  ID,
  /// Its title and body are what the user typed there; a fresh
  /// rendering has neither.
  Flags { title : String, body : Option<String> },
  /// Child of an occurrence of a foreign node: the user's illegal
  /// edits to it, sections of the node in owned skgrepos
  /// ('InRustGraph::illegal_edits'). Its title and body are theirs,
  /// redrawn from the graph at every refresh; its members, what they
  /// contain. Write-protected and save-inert.
  IllegalEdit { title : String, body : Option<String> },
}

/// Which relation's folders a 'Folder' view-request builds. A Folder
/// builds every folder of its relation, so it is named by the relation
/// (relname), unlike a Path, which is named by a single partner role.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FolderRelation {
  Aliases,
  Hides,
  Follows, // the one followed-and-followers folder, holding both sides of the relation
  /// The followed-and-followers folder and, right after it, the mirrored-content
  /// folder, the followed-and-followers folder's members then drawn write-protected
  /// and bare ('docs/follows.org', "Mirrored content, in one folder").
  MirroredContent,
  // These two build one write-protected folder each: their other
  // side is the node's content, or its links, shown without a folder.
  Containers,
  Mentioners,
}

impl FolderRelation {
  pub const ALL : [FolderRelation; 6] = [
    FolderRelation::Aliases,
    FolderRelation::Hides,
    FolderRelation::Follows,
    FolderRelation::MirroredContent,
    FolderRelation::Containers,
    FolderRelation::Mentioners ];

  pub fn relname (
    self,
  ) -> &'static str {
    match self {
      FolderRelation::Aliases                   => "aliases",
      FolderRelation::Hides                     => "hides",
      FolderRelation::Follows                     => "follows",
      FolderRelation::MirroredContent           => "mirroredContent",
      FolderRelation::Containers                => "containers",
      FolderRelation::Mentioners                => "mentioners", } }

  pub fn from_relname (
    s : &str,
  ) -> Option<FolderRelation> {
    FolderRelation::ALL . iter ()
      . find ( |relation| relation . relname () == s )
      . copied () }
}

/// The roles a member of the followed-and-followers folder may play, of which the note
/// the folder describes plays the other: followee (the note follows it,
/// and so it claims) and follower (it follows the note). A mutual plays
/// both.
pub const FOLLOWS_FOLDER_MEMBER_ROLES : [RelationRole; 2] =
  [ RelationRole::FOLLOWEE, RelationRole::FOLLOWER ];

impl Folder {
  pub fn flags () -> Folder {
    Folder::Flags { title : String::new (), body : None } }

  pub fn is_flags (&self) -> bool {
    matches! (self, Folder::Flags { .. }) }

  pub fn illegal_edit () -> Folder {
    Folder::IllegalEdit { title : String::new (), body : None } }

  /// Whether the members are properties of the viewparent (its
  /// aliases, IDs or true flags) rather than nodes.
  pub fn members_are_properties (&self) -> bool {
    matches! ( self, Folder::Alias | Folder::ID | Folder::Flags { .. } ) }

  /// Whether the folder's goal has an order the view follows: that of
  /// a list in the viewparent's own file (for the folder of what a
  /// member as such contains that the user keeps elsewhere, the
  /// member's list; for the hidden-outside folder and the folder of
  /// mirrored content the note hides, the note's hides; in the followed-and-followers
  /// folder the followees lead, and its other members follow in the
  /// order 'follows_folder_goal' gives; in the mirrored-content folder
  /// and its subfolders, reverse priority order, read from the
  /// mirrors' lists, 'in_reverse_priority_order'). False when other
  /// nodes' files record the members, or they are derived or
  /// unordered: the view then keeps the order its members already
  /// have.
  pub fn goal_is_ordered (&self) -> bool {
    match self {
      Folder::Follows | Folder::Hidden
        | Folder::IntegratedElsewhere
        | Folder::HiddenOutsideOfFollowPartners
        | Folder::MirroredContent | Folder::HiddenMirroredContent
        | Folder::IntegratedMirroredContent
        | Folder::Alias
        | Folder::IllegalEdit { .. } => true,
      Folder::Hider
        | Folder::HiddenInFollowPartner | Folder::HiddenByFollower
        | Folder::Container | Folder::Mentioner
        | Folder::AcquiredBy | Folder::Acquired
        | Folder::ID | Folder::Flags { .. } => false, } }

  /// Whether the folder's members claim membership of it
  /// ('parent_reads_claims'), its label carrying no ☮: the folders
  /// whose membership the save reads, so that a member typed or
  /// removed there edits the graph, and the mirrored-content folder and
  /// its hidden subfolder, whose membership no save reads: the save
  /// visits each as a write-protected folder, and refuses every change
  /// in them but the gestures their check names, a member moved
  /// directly under the folder's viewparent or deleted from the
  /// folder ('mirrored_content_edits'). Every other folder (the
  /// folder of mirrored content the user keeps elsewhere among them)
  /// is write-protected: its members are edited from the other
  /// side of the relationship, or derived. (In the followed-and-followers folder only a
  /// claiming member is the note's record: a follower-only member, which
  /// records its own follower, and an indirect member, which records none
  /// with the note, claim nothing.)
  pub fn is_editable (&self) -> bool {
    match self {
      Folder::Follows
        | Folder::HiddenOutsideOfFollowPartners
        | Folder::MirroredContent | Folder::HiddenMirroredContent
        | Folder::Alias => true,
      Folder::Hider
        | Folder::Hidden | Folder::IntegratedElsewhere
        | Folder::IntegratedMirroredContent
        | Folder::HiddenInFollowPartner | Folder::HiddenByFollower
        | Folder::Container | Folder::Mentioner
        | Folder::AcquiredBy | Folder::Acquired
        | Folder::ID | Folder::Flags { .. }
        | Folder::IllegalEdit { .. } => false, } }

  /// Whether the folder leaves out every partner that is a
  /// view-ancestor of the node it describes ('view_ancestor_gnids'):
  /// the containers folder, since the view above the node already
  /// shows such a container. The other partner folders keep theirs,
  /// for no view-ancestry shows their relation.
  pub fn omits_view_ancestors (&self) -> bool {
    matches! ( self, Folder::Container ) }

  /// Whether each member of a folder of this kind carries its
  /// containerward chain directly under it: every kind whose members
  /// are live nodes, partners in a role or members of a compound
  /// partner folder. The diff view's two acquisition folders, which
  /// record a nodeMerge, do not, nor do the property folders; nor,
  /// outside the diff view ('in_the_diff_view'), does the followed-and-followers
  /// folder, whose members carry the chain in a containers folder
  /// instead ('after_drawing' in 'server/refresh/reinstate.rs'), nor, in
  /// any view, does the folder of what a member as such contains that
  /// the user keeps elsewhere, or of the mirrored content the user
  /// keeps elsewhere, whose members do the same; nor do the
  /// mirrored-content folder and its hidden subfolder, whose members
  /// carry neither.
  pub fn members_carry_containerward_chain (
    &self,
    in_the_diff_view : bool,
  ) -> bool {
    ! ( self . members_are_properties ()
        || matches! ( self, Folder::AcquiredBy | Folder::Acquired
                            | Folder::IllegalEdit { .. }
                            | Folder::IntegratedElsewhere
                            | Folder::IntegratedMirroredContent
                            | Folder::MirroredContent
                            | Folder::HiddenMirroredContent )
        || ( matches! ( self, Folder::Follows ) && ! in_the_diff_view )) }

  pub fn repr_in_client (&self) -> &'static str {
    match self {
      Folder::Follows                       => "followsFolder",
      Folder::Hider                       => "hiderFolder",
      Folder::Hidden                      => "hiddenFolder",
      Folder::IntegratedElsewhere         => "integratedElsewhereFolder",
      Folder::HiddenInFollowPartner         => "hiddenInFollowPartnerFolder",
      Folder::HiddenByFollower              => "hiddenByFollowerFolder",
      Folder::HiddenOutsideOfFollowPartners => "hiddenOutsideOfFollowPartnersFolder",
      Folder::MirroredContent             => "mirroredContentFolder",
      Folder::HiddenMirroredContent       => "hiddenMirroredContentFolder",
      Folder::IntegratedMirroredContent   => "integratedMirroredContentFolder",
      Folder::Container                 => "containerFolder",
      Folder::Mentioner                 => "mentionerFolder",
      Folder::AcquiredBy                => "acquiredByFolder",
      Folder::Acquired                  => "acquiredFolder",
      Folder::Alias                     => "aliasFolder",
      Folder::ID                        => "idFolder",
      Folder::Flags { .. }              => "flagsFolder",
      Folder::IllegalEdit { .. }        => "illegalEditFolder",
    }}

  /// The folder a folder atom names ('repr_in_client'); a flags
  /// folder comes with no text.
  pub fn from_client_string (s : &str) -> Option<Folder> {
    Folder::all () . into_iter ()
      . find ( |folder| folder . repr_in_client () == s ) }

  /// Every kind of folder: the fourteen partner folders, the three
  /// property folders, a flags folder with no text, and an
  /// illegal-edit folder with none.
  pub fn all () -> [Folder; 18] {
    fn guard ( folder : &Folder ) { // compile error here = update the list below
      match folder {
        Folder::Follows
        | Folder::Hider | Folder::Hidden
        | Folder::IntegratedElsewhere
        | Folder::HiddenInFollowPartner | Folder::HiddenByFollower
        | Folder::HiddenOutsideOfFollowPartners
        | Folder::MirroredContent | Folder::HiddenMirroredContent
        | Folder::IntegratedMirroredContent
        | Folder::Container | Folder::Mentioner
        | Folder::AcquiredBy | Folder::Acquired
        | Folder::ID | Folder::Alias | Folder::Flags { .. }
        | Folder::IllegalEdit { .. } => () }}
    let _ = guard;
    [ Folder::Follows,
      Folder::Hider, Folder::Hidden,
      Folder::IntegratedElsewhere,
      Folder::HiddenInFollowPartner, Folder::HiddenByFollower,
      Folder::HiddenOutsideOfFollowPartners,
      Folder::MirroredContent, Folder::HiddenMirroredContent,
      Folder::IntegratedMirroredContent,
      Folder::Container, Folder::Mentioner,
      Folder::AcquiredBy, Folder::Acquired,
      Folder::ID, Folder::Alias, Folder::flags (),
      Folder::illegal_edit () ] }

  pub fn title (&self) -> &str {
    match self {
      Folder::Flags { title, .. }
        | Folder::IllegalEdit { title, .. } => title,
      _ => "", } }

  pub fn body (&self) -> Option<&String> {
    match self {
      Folder::Flags { body, .. }
        | Folder::IllegalEdit { body, .. } => body . as_ref (),
      _ => None, } }

  /// The role its members play in the relation the folder shows, of
  /// which the node it describes plays the other; None for a folder that shows no
  /// one relation, and for the followed-and-followers folder, whose members play either
  /// role of 'follows' or both: each reader of a member's role asks
  /// which roles the member plays there ('FOLLOWS_FOLDER_MEMBER_ROLES').
  pub fn relation_member_role (
    &self,
  ) -> Option<RelationRole> {
    match self {
      Folder::Follows =>
        None,
      Folder::Hider =>
        Some (RelationRole::new (
          NodeRelation::Hides, BinaryRolePosition::First)),
      Folder::Hidden =>
        Some (RelationRole::new (
          NodeRelation::Hides, BinaryRolePosition::Second)),
      Folder::Container =>
        Some (RelationRole::new (
          NodeRelation::Contains, BinaryRolePosition::First)),
      Folder::Mentioner =>
        Some (RelationRole::new (
          NodeRelation::LinksTo, BinaryRolePosition::First)),
      Folder::IntegratedElsewhere |
      Folder::HiddenInFollowPartner |
      Folder::HiddenByFollower |
      Folder::HiddenOutsideOfFollowPartners =>
        None,
      // Mirrored content is derived: no one relation records it.
      Folder::MirroredContent |
      Folder::HiddenMirroredContent |
      Folder::IntegratedMirroredContent =>
        None,
      // A nodeMerge is no relation: these come from extra IDs.
      Folder::AcquiredBy |
      Folder::Acquired =>
        None,
      // A property is no relation.
      Folder::Alias | Folder::ID | Folder::Flags { .. } =>
        None,
      // Its members are what an illegal section contains, which is
      // no relationship of the node's.
      Folder::IllegalEdit { .. } =>
        None,
    } }
}
