//! What a headline's '(skg ...)' metadata says, as the parser
//! ('parse_metadata_to_viewnodemd' in 'parse_metadata_sexp.rs') reads
//! it: 'ViewnodeMetadata', the parts every headline may carry, and its
//! 'MetadataKind', one variant per kind of headline, each carrying the
//! parts that kind takes. And the viewnode it makes
//! ('viewnode_from_metadata'), with the errors and warnings of text a
//! kind does not save.

use crate::types::errors::{BufferValidationError, HeadlineName, with_org_subheadlines};
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Flag;
use crate::types::viewnode::{
  FoldAndFocus, GraphnodeStats, ViewnodeStats, NodeEditRequest, ViewRequest,
  PropertyMember, Ghost, GnidOnlyKind, GnidOnlyVognode, Editability,
  RelationshipEditRequest, ViewnodeId, Warrant};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::{
  ChangeFacts, ProcessedRequest, ChangeViewnode};
use crate::types::viewnode::{
    Viewnode, ViewnodeKind, Occurrence,
    Vognode,
};

use std::collections::HashSet;
use uuid::Uuid;

/// What a headline's metadata says: the parts every headline may
/// carry, and its kind ('kind'), which carries the rest.
/// Converted to a Viewnode by 'viewnode_from_metadata'.
#[derive(Debug, Clone, PartialEq)]
pub struct ViewnodeMetadata {
  pub foldAndFocus      : FoldAndFocus,
  pub viewnode_id       : Option<ViewnodeId>,
  /// The processed request inside '(editRequest ...)', on whichever
  /// headline carries it.
  pub processed_request : Option<ProcessedRequest>,
  // The derived facts. The parser skips '(view ...)' and '(diff ...)',
  // so all it reads of them is an occurrence's relRepo, from its
  // '(skgRepos ...)'.
  pub graphStats        : GraphnodeStats,
  pub viewStats         : ViewnodeStats,
  /// The kind the headline names, with the parts that kind takes.
  pub kind              : MetadataKind,
}

/// The kind a headline's metadata names, one variant per kind of
/// headline that 'shared/metadata-fields.json' lists, each carrying
/// the parts that kind's headline writes.
#[derive(Debug, Clone, PartialEq)]
pub enum MetadataKind {
  Occurrence     (OccurrenceMetadata),
  Ghost          (GhostMetadata),
  GnidOnly       (GnidOnlyMetadata), // an unknown viewnode or
                                     // a restricted viewnode
  Alias          (AliasMetadata),
  ID             { claimsMembership : bool },
  Flag           (Flag),
  ChangeViewnode (ChangeViewnode),
  Folder         (Folder),
  Tombstone,
  BufferRoot,
}

/// What an occurrence's headline says. It may leave out its gnid and
/// its home skgrepo; the parse completes them ('org_to_viewforest').
#[derive(Debug, Clone, PartialEq)]
pub struct OccurrenceMetadata {
  pub gnid             : Option<ID>,
  pub home_skgrepo     : Option<SkgrepoName>,
  /// False when the headline carries 'noClaim'.
  pub claimsMembership : bool,
  pub writeProtected   : bool,
  /// True when the headline carries 'contentInPart'
  /// ('Occurrence::shows_content_in_part').
  pub shows_content_in_part : bool,
  /// Load-bearing: save extraction round-trips the original ID
  /// through it.
  pub in_place_of      : Option<ID>,
  pub edit_request     : Option<OccurrenceEditRequest>,
  pub view_requests    : HashSet<ViewRequest>,
}

impl Default for OccurrenceMetadata {
  /// A bare occurrence: what a headline with no metadata says.
  fn default () -> Self {
    OccurrenceMetadata {
      gnid             : None,
      home_skgrepo     : None,
      claimsMembership : true,
      writeProtected   : false,
      shows_content_in_part : false,
      in_place_of      : None,
      edit_request     : None,
      view_requests    : HashSet::new (), } }
}

/// An occurrence's one edit request: about its node (delete, merge,
/// flag), which only an editable occurrence can carry out, or about
/// its relationship to its viewparent (relRepo, restoreRel), which a
/// write-protected one carries too.
#[derive(Debug, Clone, PartialEq)]
pub enum OccurrenceEditRequest {
  OfTheNode         (NodeEditRequest),
  OfTheRelationship (RelationshipEditRequest),
}

/// What a ghost's headline says.
#[derive(Debug, Clone, PartialEq)]
pub struct GhostMetadata {
  pub gnid                : ID,
  /// The refresh supplies HEAD's where the headline leaves it out.
  pub home_skgrepo        : Option<SkgrepoName>,
  pub claimsMembership    : bool,
  pub restoreNode_request : bool,
}

/// What a gnid-only vognode's headline says: its kind, its gnid, the
/// record's relRepo, a relRepo request and its claim. A headline that
/// writes no gnid is refused.
#[derive(Debug, Clone, PartialEq)]
pub struct GnidOnlyMetadata {
  pub kind             : GnidOnlyKind,
  pub gnid             : ID,
  pub relRepo          : Option<SkgrepoName>,
  pub relRepo_request  : Option<SkgrepoName>,
  pub claimsMembership : bool,
}

/// What an alias's headline says beside its text: the record's
/// relRepo, a relRepo request and its claim.
#[derive(Debug, Clone, PartialEq)]
pub struct AliasMetadata {
  pub relRepo          : Option<SkgrepoName>,
  pub relRepo_request  : Option<SkgrepoName>,
  pub claimsMembership : bool,
}

impl MetadataKind {
  /// The atom the kind is known by, in the metadata and in
  /// 'shared/metadata-fields.json'. A message names the kind by it.
  pub fn atom (&self) -> &'static str {
    match self {
      MetadataKind::Occurrence (_)          => "node",
      MetadataKind::Ghost (_)               => "ghost",
      MetadataKind::GnidOnly (gnid_only)    => gnid_only . kind . wire_atom (),
      MetadataKind::Alias (_)               => "alias",
      MetadataKind::ID { .. }               => "id",
      MetadataKind::Flag (_)                => "flag",
      MetadataKind::ChangeViewnode (change) => change . repr_in_client (),
      MetadataKind::Folder (folder)         => folder . repr_in_client (),
      MetadataKind::Tombstone               => "tombstone",
      MetadataKind::BufferRoot              => "forestRoot", } }

  /// The gnid the headline writes: an occurrence's, if it writes one,
  /// a ghost's or a gnid-only vognode's. None for any other kind.
  pub fn gnid (&self) -> Option<&ID> {
    match self {
      MetadataKind::Occurrence (occurrence) => occurrence . gnid . as_ref (),
      MetadataKind::Ghost (ghost)           => Some (&ghost . gnid),
      MetadataKind::GnidOnly (gnid_only)    => Some (&gnid_only . gnid),
      _ => None, } }
}

impl ViewnodeMetadata {
  /// What a message says of the headline that wrote this metadata and
  /// TITLE: the IDs it writes, not any the parse supplies.
  pub fn headline_name (
    &self,
    title : &str,
  ) -> HeadlineName {
    HeadlineName::of (
      self . viewnode_id . as_ref (),
      self . kind . gnid (),
      title ) }}

pub fn default_metadata() -> ViewnodeMetadata {
  ViewnodeMetadata {
    foldAndFocus      : FoldAndFocus::default (),
    viewnode_id       : None,
    processed_request : None,
    graphStats        : GraphnodeStats::default (),
    viewStats         : ViewnodeStats::default (),
    kind              : MetadataKind::Occurrence (
                          OccurrenceMetadata::default () ), }}

/// Create a Viewnode from parsed metadata components.
/// This is the bridge between parsing (ViewnodeMetadata) and runtime (Viewnode).
/// Each kind's arm builds its viewnode from its own parts.
/// Returns (Viewnode, error, warning):
/// - error if a Non-vognode has a body;
/// - warning if a folder header (a property or partner folder) has nonempty
///   title text, which the server discards: folder headlines are
///   titleless server-side (heralds supply their labels), so any
///   text there is a user edit that cannot be saved. Property members
///   are exempt -- their title is their data.
pub fn viewnode_from_metadata (
  metadata : &ViewnodeMetadata,
  title    : String,
  body     : Option < String >,
) -> ( Viewnode, Option < BufferValidationError >, Option < String > ) {
  let headline : HeadlineName =
    metadata . headline_name (&title);
  let (kind, error, warning)
    : (ViewnodeKind, Option<BufferValidationError>, Option<String>)
    = match &metadata . kind {
      MetadataKind::Occurrence (occurrence) =>
        occurrence_from_metadata (
          occurrence, metadata, title, body, &headline ),
      MetadataKind::Ghost (ghost) =>
        ( ViewnodeKind::Vognode (Vognode::Ghost ( Ghost {
            gnid : ghost . gnid . clone (),
            home_skgrepo : ghost . home_skgrepo . clone ()
                           . unwrap_or_else ( || SkgrepoName::from ("")),
            title,
            body,
            restoreNode_request : ghost . restoreNode_request,
            claimsMembership : ghost . claimsMembership,
            warrant : Warrant::ByGraph, // a derived fact: the refresh sets it
          } )), None, None ),
      MetadataKind::GnidOnly (gnid_only) => {
        let relationshipEditRequest : Option<RelationshipEditRequest> =
          gnid_only . relRepo_request . clone ()
          . map (RelationshipEditRequest::RelRepo);
        ( ViewnodeKind::Vognode ( Vognode::GnidOnly ( GnidOnlyVognode {
            relationshipEditRequest,
            .. GnidOnlyVognode::new (
              gnid_only . kind,
              gnid_only . gnid . clone (),
              gnid_only . relRepo . clone (),
              gnid_only . claimsMembership,
              Warrant::ByGraph ) } )), // a derived fact: the refresh sets it
          if body . is_some () || ! title . is_empty () {
            Some ( BufferValidationError::Other ( with_org_subheadlines (
              &format! ( "{} content cannot be edited.",
                         gnid_only . kind . wire_atom () ),
              &[ headline . clone () ] )))
          } else { None },
          None ) },
      MetadataKind::Alias (alias) => {
        let error : Option<BufferValidationError> =
          body_refusal (&body, &title, "alias", &headline);
        ( ViewnodeKind::PropertyMember (PropertyMember::Alias {
            text : title, // the headline's title is the alias
            relRepo : alias . relRepo . clone (),
            relationshipEditRequest : alias . relRepo_request . clone ()
              . map (RelationshipEditRequest::RelRepo),
            claimsMembership : alias . claimsMembership,
            warrant : Warrant::ByGraph }),
          error, None ) },
      MetadataKind::ID { claimsMembership } => {
        let error : Option<BufferValidationError> =
          body_refusal (&body, &title, "id", &headline);
        ( ViewnodeKind::PropertyMember (PropertyMember::ID {
            gnid : title . into (), // the headline's title is the ID
            claimsMembership : *claimsMembership,
            warrant : Warrant::ByGraph }),
          error, None ) },
      MetadataKind::Flag (flag) =>
        ( ViewnodeKind::PropertyMember (
            PropertyMember::flag ( *flag, title, body )),
          None, None ),
      MetadataKind::ChangeViewnode (change) =>
        change_viewnode_from_metadata (change, title, body, &headline),
      MetadataKind::Folder (Folder::Flags { .. }) =>
        ( ViewnodeKind::Folder ( Folder::Flags { title, body } ),
          None, None ),
      // Its text is the illegal sections', which the refresh redraws
      // from the graph; nothing saves it.
      MetadataKind::Folder (Folder::IllegalEdit { .. }) =>
        ( ViewnodeKind::Folder ( Folder::IllegalEdit { title, body } ),
          None, None ),
      MetadataKind::Folder (folder) => {
        let error : Option<BufferValidationError> =
          body_refusal (&body, &title, folder . repr_in_client (), &headline);
        let warning : Option<String> =
          if title . is_empty () { None }
          else { Some ( with_org_subheadlines (
            &format! ( "Headline text on a {} is not saved; discarded: {:?}",
                       folder . repr_in_client (),
                       title ),
            &[ headline . clone () ] )) };
        ( ViewnodeKind::Folder ( folder . clone () ), error, warning ) },
      MetadataKind::Tombstone =>
        ( ViewnodeKind::Tombstone, None, None ),
      MetadataKind::BufferRoot => {
        let error : Option<BufferValidationError> =
          body_refusal (&body, &title, "forestRoot", &headline);
        ( ViewnodeKind::BufferRoot, error, None ) }, };
  ( Viewnode { foldAndFocus      : metadata . foldAndFocus,
                 kind,
                 // derived facts, which the parser skips
                 change_facts      : ChangeFacts::default (),
                 processed_request : metadata . processed_request . clone (),
                 viewnode_id       : metadata . viewnode_id . clone () },
    error, warning ) }

/// The occurrence an occurrence's metadata, title and body say.
/// One without a gnid gets a fresh one. One without a skgrepo gets
/// 'SkgrepoName::not_found', which validation refuses; the parse
/// gives it a real one first wherever one can be found
/// ('complete_occurrence_skgrepo').
fn occurrence_from_metadata (
  occurrence : &OccurrenceMetadata,
  metadata   : &ViewnodeMetadata,
  title      : String,
  body       : Option<String>,
  headline   : &HeadlineName,
) -> (ViewnodeKind, Option<BufferValidationError>, Option<String>) {
  let (edit_request, relationshipEditRequest)
    : (Option<NodeEditRequest>, Option<RelationshipEditRequest>)
    = // the latter lives outside 'Editability'
    match &occurrence . edit_request {
      Some (OccurrenceEditRequest::OfTheNode (request)) =>
        ( Some (request . clone ()), None ),
      Some (OccurrenceEditRequest::OfTheRelationship (request)) =>
        ( None, Some (request . clone ()) ),
      None => ( None, None ), };
  // An edit_request on a write-protected node has nowhere to live
  // (Editability::WriteProtected carries none), so the user's
  // instruction to delete or merge would silently vanish. Emit a
  // validation error instead so the save is rejected with a
  // clear message. We can only report this when the id is
  // known; if it isn't, other validations cover the missing-id
  // case.
  // (A relRepo request is not among these: it belongs to the
  // relationship from the view-parent, so it is the view-parent's
  // instruction. 'writeProtected_relRepo_request_errors' checks
  // that some editable node collects it. Nor is a restoreRel
  // request, which likewise concerns that relationship.)
  let error : Option<BufferValidationError> =
    if occurrence . writeProtected && edit_request . is_some ()
    { occurrence . gnid . clone ()
      . map ( |gnid| BufferValidationError::EditRequestOnWriteProtectedOccurrence (
                gnid, headline . clone () )) }
    else { None };
  let editability : Editability =
    if occurrence . writeProtected
    { Editability::WriteProtected }
    else
    { Editability::Editable { body, edit_request } };
  ( ViewnodeKind::Vognode ( Vognode::Occurrence ( Occurrence {
      title,
      gnid             : occurrence . gnid . clone ()
                         . unwrap_or_else ( || ID (
                           Uuid::new_v4 () . to_string () )),
      home_skgrepo     : occurrence . home_skgrepo . clone ()
                         . unwrap_or_else (SkgrepoName::not_found),
      claimsMembership : occurrence . claimsMembership,
      in_place_of      : occurrence . in_place_of . clone (),
      shows_content_in_part : occurrence . shows_content_in_part,
      graphStats       : metadata . graphStats . clone (),
      viewStats        : metadata . viewStats . clone (),
      relationshipEditRequest,
      view_requests    : occurrence . view_requests . clone (),
      editability, } )),
    error, None ) }

/// The change viewnode a change viewnode's metadata, title and body
/// say. An OldText's text comes from the headline and the body (the
/// parser marks only which aspects it shows), a BodyDiff's and the
/// order diff of an OtherChanges from the body; any other refuses a
/// body.
fn change_viewnode_from_metadata (
  change   : &ChangeViewnode,
  title    : String,
  body     : Option<String>,
  headline : &HeadlineName,
) -> (ViewnodeKind, Option<BufferValidationError>, Option<String>) {
  match change {
    ChangeViewnode::OldText { title : title_changed, body : body_changed } =>
      ( ViewnodeKind::ChangeViewnode ( ChangeViewnode::OldText {
          title : title_changed . as_ref () . map ( |_| title ),
          body  : body_changed . as_ref ()
                  . map ( |_| body . unwrap_or_default () ) } ),
        None, None ),
    ChangeViewnode::BodyDiff { .. } =>
      ( ViewnodeKind::ChangeViewnode ( ChangeViewnode::BodyDiff {
          diff : body . unwrap_or_default () } ),
        None, None ),
    ChangeViewnode::OtherChanges { changes, .. } =>
      ( ViewnodeKind::ChangeViewnode ( ChangeViewnode::OtherChanges {
          changes : changes . clone (),
          orders  : body . unwrap_or_default () } ),
        None, None ),
    other =>
      ( ViewnodeKind::ChangeViewnode ( other . clone () ),
        body_refusal (&body, &title, other . repr_in_client (), headline),
        None ), } }

/// The refusal of body text under a headline of a kind that has no
/// body, known by its atom 'kind_atom'.
fn body_refusal (
  body      : &Option<String>,
  title     : &str,
  kind_atom : &str,
  headline  : &HeadlineName,
) -> Option<BufferValidationError> {
  body . is_some () . then ( || BufferValidationError::Body_of_NonVognode (
    title . to_string (),
    kind_atom . to_string (),
    headline . clone () )) }
