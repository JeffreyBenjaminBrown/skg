//! The errors a save reports to the user: 'SaveError',
//! 'BufferValidationError' (what makes a buffer unsavable), stale
//! graphnodes ('StaleGraphnodeReport'), and 'LinkParseError'. Also how
//! a message names a headline ('HeadlineName', 'org_subheadline').
//! Each error has two texts: a line ('Display') and the Org message
//! the client shows ('format_save_error_as_org', at the end of this
//! file). Finding buffer errors is 'from_text/validate.rs' and the
//! rest of 'from_text/'.

use crate::consts::UNREACHABLE_ECHOED_TITLE;
use super::misc::{ID, SkgrepoName};
use crate::diff_view::named_leaf_set::NamedLeafSet;
use crate::heralds::rule_texts_at_path;
use super::viewnode::folder::Folder;
use super::viewnode::ViewnodeId;
use std::error::Error;
use std::fmt;
use std::io;

/// What a message says of one headline: its title, the graphnode ID it
/// carries, and its viewnode ID. A message names it as an org
/// subheadline ('org_subheadline'). No message invents a viewnode ID.
#[derive (Debug, Clone, PartialEq, Eq, Hash)]
pub struct HeadlineName {
  pub title        : String, // empty when the headline has none
  pub graphnode_id : Option<ID>, // None for a folder, a property, a tombstone, or a typed headline without one
  pub viewnode_id  : Option<ViewnodeId>, // None for a headline typed, or copied, since the last render
}

/// Which merge node of a merge pair a graphnode is.
#[derive (Debug, Clone, Copy, PartialEq, Eq)]
pub enum NodeMergeRole {
  Acquirer,
  Acquiree,
}

/// How a graphnode the save would write changed after its buffer was
/// rendered: what the graph holds now, against the buffer's baseline
/// copy of it.
#[derive (Debug, Clone, PartialEq)]
pub enum StaleGraphnodeReport {
  Deleted, // the graph no longer has the graphnode
  Changed {
    title      : String, // the title it reads as now, under the save's skgrepo restriction ('text_of_note_under')
    aspects    : Vec<StaleAspect>, // only those that differ
    body_lines : Vec<String>, // the body's changed lines, baseline against graph, each prefixed "- " or "+ "; empty when the body did not change
  }, }

/// One aspect of a stale graphnode that differs between a buffer's
/// baseline and the graph: title, body, content, aliases, extra IDs,
/// flags, follows, hides or home skgrepo. These are
/// the stale error's own grain, not the diff aspects of change-forest
/// leaves ('NodeAspect') nor the diff view's 'ChangedAspects': this
/// says "body" where those say "text", and names a relationship list
/// whole where those name each relationship.
#[derive (Debug, Clone, PartialEq)]
pub struct StaleAspect {
  pub name   : &'static str, // as the one-line message names it, e.g. "title"
  pub detail : Option<String>, // what the org message adds in parentheses, e.g. the old and new values
}

#[derive (Debug)]
pub enum LinkParseError {
  InvalidFormat,
  MissingDivider,
}

#[derive (Debug)]
pub enum SaveError {
  ParseError (String),
  DatabaseError(Box<dyn Error>),
  IoError (io::Error),
  // A failed save carries, alongside its errors, the nonfatal
  // warnings collected before the abort (e.g. discarded folder-headline
  // text). Warnings always accompany errors.
  BufferValidationErrors {
    errors   : Vec<BufferValidationError>,
    warnings : Vec<String>, }, }

/// If the user attempts to save a buffer
/// with any of these flags, the server should refuse.
#[derive(Debug, Clone, PartialEq)]
pub enum BufferValidationError {
  Body_of_NonVognode               (String,   // Title from buffer
                                  String,   // Non-vognode kind (e.g. "aliasFolder", "alias")
                                  HeadlineName),
  Multiple_Defining_Viewnodes     (ID, Vec<HeadlineName>), // For any given ID, at most one occurrence can be editable. (Its contents are intended to define those of the node.) The names are the editable occurrences'.
  AmbiguousDeletion              (ID, Vec<HeadlineName>), // The names are the editable occurrences', with and without the delete request.
  ContradictoryProcessedRequests (NamedLeafSet, Vec<HeadlineName>), // The change leaves that one headline requests processed and another unprocessed. The names are those headlines'.
  DuplicatedContent              (ID), // A node has multiple Content children with the same ID
  ModifiedForeignNode            (ID, SkgrepoName), // Attempted to modify a node from a foreign skgrepo - (gnid, repo_name)
  CreatedForeignNode             (ID, SkgrepoName), // Attempted to create a node in a foreign skgrepo - (gnid, repo_name)
  CannotMoveToOrFromForeignSkgrepo (ID,
                                   SkgrepoName, // disk skgrepo
                                   SkgrepoName), // buffer skgrepo
  CannotMoveAndMergeSimultaneously (ID),
  CannotDeleteAndMergeSimultaneously {
    pid   : ID,            // the pid of the merge node the buffer deletes
    title : String,        // the title it reads as, under the save's skgrepo restriction ('text_of_note_under')
    role  : NodeMergeRole, // which merge node of its merge pair it is
  }, // The buffer deletes the acquirer or the acquiree of one of its own merge requests.
  SkgrepoNotInConfig              (ID, SkgrepoName),
  // Follow errors. Editing a foreign node N is read as a request to
  // clone it (the clone C lives in an owned skgrepo and follows N).
  // These are the ways that request can be refused.
  FollowskgrepoUnresolved           (ID), // N's pid: no owned vognode ancestor in the view to inherit C's skgrepo from, and the user set none in the confirmation buffer.
  FollowAlreadyExists              (ID,   // N's pid
                                  ID),  // a note the user owns that already follows N: the follow operation's guard ('validate_follow_specs_in_graph')
  FollowskgrepoRestricted             (ID,           // N's pid
                                  SkgrepoName),  // C's resolved owned skgrepo, which is restricted under the skgrepo restriction
  FollowskgrepoNotOwned             (ID,           // N's pid
                                  SkgrepoName),  // C's chosen skgrepo, which the user does not own (a typed or hand-edited skgrepo the rotation would never offer)
  RecordSkgrepoRestricted        (ID,           // the recorder's pid
                                  String,       // the relation, as the file names it ("contains")
                                  String,       // the member: an ID, or an alias's text
                                  SkgrepoName), // the record's relRepo, which the skgrepo restriction keeps out
  RecordMovedOutOfRestrictedSkgrepo (ID,        // the recorder's pid
                                  String,       // the relation, as the file names it ("contains")
                                  String,       // the member's ID
                                  SkgrepoName), // the relRepo the graph holds the record at, which the skgrepo restriction keeps out
  FollowRequestOnUnknownNode       (ID, HeadlineName),  // An explicit 'skg-follow-node' request on a node whose id is not in the graph (an unsaved headline): nothing exists to clone.
  FollowRequestMultiple            (ID, Vec<HeadlineName>),  // Two headlines for the same id both carry an explicit follow request; at most one is allowed.
  FollowRuleViolation              (String),
  ChangedSinceRendered {
    gnid      : ID, // the node's pid
    change    : StaleGraphnodeReport, // how the graph's graphnode differs from the buffer's baseline copy of it
    headlines : Vec<HeadlineName>, // the buffer's occurrences of the node
  }, // The save would write a node that changed after its buffer was rendered: writing the buffer's text would silently undo that change.
  RenderedUnderAnotherSkgrepoRestriction {
    skgrepos_then : Vec<SkgrepoName>, // the skgrepos the restriction the held view was last rendered under shows, in the config's order
    skgrepos_now  : Vec<SkgrepoName>, // the skgrepos the connection's current restriction shows, in the config's order
  }, // The save is of a held view rendered under a skgrepo restriction that showed other skgrepos than the connection's current one.
  MultipleEditableViewRequestsForSameId    (ID, Vec<HeadlineName>), // Multiple editable view requests for the same ID
  WriteProtectAndEditableViewRequestsOnOneOccurrence (ID, HeadlineName), // One occurrence asks to become both write-protected and the editable one. (On different occurrences of a node, the two requests move editability, and are allowed.)
  EmptyTitle                             (ID),
  ReservedTitle                          (ID, HeadlineName), // The save would write a note that does not echo its title with the title 'UNREACHABLE_ECHOED_TITLE', whose words are reserved. The headline is the note's occurrence.
  LocalStructureViolation        (String, ID, HeadlineName), // (error message, nearest ancestor ID, the headline violating)
  EditRequestOnWriteProtectedOccurrence      (ID, HeadlineName), // Write-protected nodes -- ghosts and unknowns in particular -- cannot carry write instructions like (editRequest delete) or (editRequest (merge X)). The user must visit an editable view of the node first.
  EditedWriteProtectedOccurrence {
    gnid    : ID,
    title    : String, // the title the node reads as, under the save's skgrepo restriction ('text_of_note_under')
    changes  : Vec<String>,
    headline : HeadlineName,
  }, // This occurrence differs from the graph, but a write-protected occurrence emits no fieldIntent for the differing data.
  FlagsSurfaceEdited {
    recorder_gnid : ID,
    recorder_title : String, // the title the recorder reads as, under the save's skgrepo restriction
    changes        : Vec<String>,
    headline       : HeadlineName, // the recorder's occurrence
  },
  FlagEditOnForeignNode                 (ID, SkgrepoName),
  FlagEditOnUnknownNode                 (ID),
  IDFolder_Edited                   (ID,       // recorder of the idFolder
                                  Vec<ID>,  // ids the buffer's idFolder claims
                                  Vec<ID>,  // the recorder's real ids (pid + extra_ids); empty if the recorder is not in the graph
                                  HeadlineName), // the recorder's occurrence
  InPlaceOf_Mismatch         (Option<ID>, // the own ID of the headline bearing the fact
                                  ID,         // the original the fact claims
                                  Option<ID>, // the mirror the graph says stands for that original; None if the graph was unavailable
                                  HeadlineName), // the headline bearing the fact
  MadeEditableByTheirLines (Vec<(HeadlineName, String)>), // The occurrences the baseline drew write-protected that the buffer holds editable, each with the title its note reads as under the save's skgrepo restriction: their 'writeProtected' marks removed by hand, not asked for (C-c s e), or the buffer undone past a redraw ('error_for_occurrences_made_editable_by_their_lines').
  MirroredContentEdit            (MirroredContentEdit), // A change in a mirrored-content folder, or in one of its two subfolders, which no save reads ('mirrored_content_edits').
  Other                          (String),
}

/// A change the save refuses in a mirrored-content folder or in one of
/// its two subfolders, of the mirrored content its note hides and of
/// what the user keeps elsewhere
/// ('server/from_text/mirrored_content_edits.rs'). Each names the
/// headline, or, for one that left a folder, the node, by the title it
/// reads as under the save's skgrepo restriction; and each that advises
/// a move gives the advice that works in the view it is shown in
/// ('MirroredContentFolderName').
#[derive(Debug, Clone, PartialEq)]
pub enum MirroredContentEdit {
  /// A node the folder showed directly is gone from the buffer, where
  /// that hides nothing: from a subfolder, or from the mirrored-content
  /// folder under an occurrence of its note x that does not save what
  /// x hides (x not the user's, write-protected, marked for deletion,
  /// or its content not saved there).
  MemberLeft {
    title    : String,
    folder   : MirroredContentFolderName,
    may_move : bool, // whether it stood there as a note the folder shows, which may move directly under the folder's note
    unwritten : Option<NoteUnwritten>, // why the save writes nothing of what x hides, where x is the user's and editable
  },
  /// A novel member gone from the mirrored-content folder's own
  /// members that still stands deeper in it, under another member: no
  /// deletion, so nothing is hidden.
  MemberLeftButStandsDeeper {
    title  : String,
    folder : MirroredContentFolderName,
    holder : String, // the direct member it still stands under
  },
  /// A headline stands in the folder, directly or deeper, where the
  /// view did not draw it.
  NotDrawnThere {
    headline : HeadlineName,
    title    : String,
    folder   : MirroredContentFolderName, },
  /// A viewnode in the folder was changed in place, or its children
  /// were removed or reordered.
  Changed {
    headline : HeadlineName,
    title    : String,
    holder   : Option<String>, // the direct member holding it, if it is deeper
    folder   : MirroredContentFolderName,
    detached : bool, // whether the change is its claim alone, taken away (C-c s t)
  },
  /// A node the folder showed directly stands somewhere else, which no
  /// gesture there reads.
  MovedOut {
    member                   : ID, // its pid
    headline                 : HeadlineName, // where it stands now
    title                    : String,
    folder                   : MirroredContentFolderName, // where it came from
    now_stands               : String, // its new place, in words
    shown_outside_too        : bool, // whether the view also drew it outside the folders
    only_an_occurrence_moves : bool, // whether it stood in a mirrored-content folder as a restricted or unknown viewnode
  },
  /// A note the mirrored-content folder showed directly, standing
  /// directly under the editable occurrence of the folder's note, where
  /// the one gesture would integrate it, but not integrated.
  NotIntegrated {
    member            : ID, // its pid
    headline          : HeadlineName, // where it stands now
    title             : String,
    folder            : MirroredContentFolderName, // where it came from
    why               : WhyNotIntegrated,
    shown_outside_too : bool, // whether the view also drew it outside the folders, whence it may have come
  },
  /// A folder of any of the three kinds that the view did not draw
  /// there.
  FolderNotDrawnThere {
    headline : HeadlineName,
    folder   : MirroredContentFolderName, },
  /// One of the mirrored-content folder's two subfolders, deleted
  /// while that folder stands.
  SubfolderDismissed {
    folder : MirroredContentFolderName, },
  /// One of the mirrored-content folder's two subfolders, standing
  /// outside any mirrored-content folder: the buffer's structure says
  /// so, before the save compares anything with the baseline
  /// ('subfolder_outside_its_folder_error').
  SubfolderOutsideItsFolder {
    headline  : HeadlineName, // the subfolder's, titled as the clients label it
    subfolder : Folder, // its kind
  },
}

/// Why the save writes nothing of what x hides through an editable
/// occurrence of x, x the user's ('MirroredContentEdit::MemberLeft').
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum NoteUnwritten {
  MarkedForDeletion, // its line carries a delete request
  ContentNotSaved, // it stands as a member of a followed-and-followers folder, or shows its content in part ('contentInPart')
}

/// Why a note moved out of the mirrored-content folder directly under
/// its note x was not integrated ('MirroredContentEdit::NotIntegrated').
#[derive(Debug, Clone, PartialEq)]
pub enum WhyNotIntegrated {
  ChangedOnTheWay, // it, or what stands under it, differs from what the folder drew
  GoneFromTheGraph, // as drawn, but its note left the graph after the view was drawn
}

/// Which of the three folders a message speaks of, the title of the
/// note x it stands under, and the two facts that decide what can be
/// done with a member of it from the view: whose x is, and how the
/// folder's occurrence of x is drawn.
#[derive(Debug, Clone, PartialEq)]
pub struct MirroredContentFolderName {
  pub kind       : MirroredContentFolderKind,
  pub note       : String,
  pub owner      : NoteOwner,
  pub occurrence : NoteOccurrence,
}

/// The mirrored-content folder, or one of its two subfolders.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MirroredContentFolderKind {
  MirroredContent, // 'Folder::MirroredContent'
  Hidden, // the folder of mirrored content x hides, 'Folder::HiddenMirroredContent'
  KeptElsewhere, // the folder of mirrored content the user keeps elsewhere, 'Folder::IntegratedMirroredContent'
}

/// Whose note a mirrored-content folder stands under. A member moved
/// directly under it edits its content, which for a note not the
/// user's is a follower of it ('docs/follows.org', "The implicit gesture"),
/// which the follower guard refuses where the user follows it already.
#[derive(Debug, Clone, PartialEq)]
pub enum NoteOwner {
  Yours,
  FollowedByYours (String), // not the user's, and the user's note of this title follows it
  NotYours, // not the user's, and no note of the user's followers it
}

/// How the occurrence a mirrored-content folder stands under is drawn.
/// The one gesture moves a member directly under an editable one.
#[derive(Debug, Clone, PartialEq)]
pub enum NoteOccurrence {
  Editable,
  WriteProtected {
    editable_elsewhere : bool, // whether the buffer holds an editable occurrence of the note
  },
}

/// The label the clients draw on a folder of kind 'folder', in the
/// words of the herald rule table ('rule_texts_at_path'): "b hides
/// these, which its mirrors contain." for the folder of mirrored
/// content a note hides, 'b' standing for the note.
pub fn folder_label (
  folder : &Folder,
) -> String {
  rule_texts_at_path ( folder . repr_in_client () ) . join (" ") }

//
// Implementations
//

impl NodeMergeRole {
  /// "the acquirer" or "the acquiree".
  pub fn with_article (
    &self,
  ) -> &'static str {
    match self {
      NodeMergeRole::Acquirer => "the acquirer",
      NodeMergeRole::Acquiree => "the acquiree", }}
}

impl HeadlineName {
  pub fn of (
    viewnode_id  : Option<&ViewnodeId>,
    graphnode_id : Option<&ID>,
    title        : &str,
  ) -> HeadlineName {
    HeadlineName {
      title        : title . to_string (),
      graphnode_id : graphnode_id . cloned (),
      viewnode_id  : viewnode_id . cloned (), }}

  /// The org subheadline naming this headline under a message's
  /// headline, which the clients put at level 2 (see
  /// 'docs/api-and-formats.org', "How a message names a headline"):
  /// the title (or '(untitled)'), then 'graphnode ID: X' when it
  /// carries one, then 'viewnode ID: X' with the command that finds
  /// it, or 'not yet saved'.
  pub fn org_subheadline (
    &self
  ) -> String {
    let viewnode_line : String = match &self . viewnode_id {
      Some (viewnode_id) => format! (
        "- viewnode ID: {}. To find it: C-c g v {}\n",
        viewnode_id, viewnode_id ),
      None => "- not yet saved\n" . to_string (), };
    format! ( "{}{}", self . org_subheadline_of_a_node_this_save_created (),
              viewnode_line ) }

  /// The org subheadline naming a headline from which the save that
  /// sends the message created a node: the title (or '(untitled)')
  /// and 'graphnode ID: X', with no viewnode line, since the headline
  /// is saved and its viewnode ID is the rerender's to give.
  pub fn org_subheadline_of_a_node_this_save_created (
    &self
  ) -> String {
    let heading : &str =
      if self . title . is_empty () { "(untitled)" }
      else { &self . title };
    let graphnode_line : String =
      self . graphnode_id . as_ref ()
      . map ( |gnid| format! ("- graphnode ID: {}\n", gnid . 0) )
      . unwrap_or_default ();
    format! ( "*** {}\n{}", heading, graphnode_line ) }
}

impl fmt::Display for HeadlineName {
  /// 'viewnode ID X', or 'headline "T"': for a one-line description,
  /// as in a log. A message shown to the user names its headlines as
  /// subheadlines instead ('org_subheadline').
  fn fmt (
    &self,
    f : &mut fmt::Formatter<'_>
  ) -> fmt::Result {
    match &self . viewnode_id {
      Some (viewnode_id) =>
        write! (f, "viewnode ID {}", viewnode_id),
      None =>
        write! (f, "headline {:?}", self . title), }}}

/// The subheadlines naming 'names', one after another.
pub fn org_subheadlines (
  names : &[HeadlineName],
) -> String {
  names . iter () . map ( HeadlineName::org_subheadline )
    . collect::<Vec<String>> () . concat () }

/// A message's text followed by the subheadlines naming 'names': the
/// text ends its line, and the subheadlines come after it, so that
/// nothing of the message falls under one of them.
pub fn with_org_subheadlines (
  text  : &str,
  names : &[HeadlineName],
) -> String {
  format! ( "{}\n{}", text . trim_end_matches ('\n'),
            org_subheadlines (names) ) }

/// Several occurrences' names on one line: 'viewnode IDs X, Y' when
/// every one has a viewnode ID, else each named as 'HeadlineName'
/// displays it.
pub fn name_headlines (
  names : &[HeadlineName],
) -> String {
  match viewnode_ids_of_all (names) {
    Some (viewnode_ids) if names . len () > 1 =>
      format! ("viewnode IDs {}", viewnode_ids),
    _ =>
      names . iter () . map ( |name| name . to_string () )
      . collect::<Vec<String>> () . join (", "), }}

/// The viewnode IDs, comma-separated, if every name has one.
fn viewnode_ids_of_all (
  names : &[HeadlineName],
) -> Option<String> {
  let viewnode_ids : Vec<&str> =
    names . iter ()
    . map ( |name| name . viewnode_id . as_ref ()
            . map ( |viewnode_id| viewnode_id . 0 . as_str () ))
    . collect::<Option<Vec<&str>>> () ?;
  Some ( viewnode_ids . join (", ") ) }

impl fmt::Display for MirroredContentFolderName {
  /// "the mirrored-content folder of 'x'", "the folder of mirrored
  /// content 'x' hides", or "the folder of the mirrored content of 'x'
  /// you keep elsewhere".
  fn fmt (
    &self,
    f : &mut fmt::Formatter<'_>
  ) -> fmt::Result {
    match self . kind {
      MirroredContentFolderKind::MirroredContent =>
        write! (f, "the mirrored-content folder of '{}'", self . note),
      MirroredContentFolderKind::Hidden =>
        write! (f, "the folder of mirrored content '{}' hides", self . note),
      MirroredContentFolderKind::KeptElsewhere =>
        write! (f, "the folder of the mirrored content of '{}' you keep elsewhere",
                self . note), }}}

/// What follows a change in the folder of mirrored content the user
/// keeps elsewhere: why nothing there is saved, and where to make it.
const KEPT_ELSEWHERE_ONLY_SHOWS : &str =
  "That folder only shows where you keep what its mirrors contain; nothing in it is saved. Change it where you keep it.";

impl MirroredContentEdit {
  /// The headline the error names, if it still stands in the buffer.
  pub fn headline (
    &self
  ) -> Option<&HeadlineName> {
    match self {
      MirroredContentEdit::NotDrawnThere { headline, .. }
        | MirroredContentEdit::Changed { headline, .. }
        | MirroredContentEdit::MovedOut { headline, .. }
        | MirroredContentEdit::NotIntegrated { headline, .. }
        | MirroredContentEdit::FolderNotDrawnThere { headline, .. }
        | MirroredContentEdit::SubfolderOutsideItsFolder { headline, .. } =>
        Some (headline),
      MirroredContentEdit::MemberLeft { .. }
        | MirroredContentEdit::MemberLeftButStandsDeeper { .. }
        | MirroredContentEdit::SubfolderDismissed { .. } =>
        None, }}

  /// What the user is told: what changed, and what is allowed, as far
  /// as it can be done from the view the message is shown in.
  pub fn text (
    &self
  ) -> String {
    match self {
      MirroredContentEdit::MemberLeft { title, folder, .. }
        if folder . kind == MirroredContentFolderKind::Hidden =>
        format! ( "'{}' left {}. The save does not read changes there yet. To dismiss the folder, delete the mirrored-content folder's headline with everything under it.",
                  title, folder ),
      MirroredContentEdit::MemberLeft { title, folder, .. }
        if folder . kind == MirroredContentFolderKind::KeptElsewhere =>
        format! ( "'{}' left {}. {} To dismiss the folder, delete the mirrored-content folder's headline with everything under it.",
                  title, folder, KEPT_ELSEWHERE_ONLY_SHOWS ),
      MirroredContentEdit::MemberLeft {
        title, folder, unwritten : Some (NoteUnwritten::MarkedForDeletion), .. } =>
        format! ( "'{}' left {}. '{}' is marked for deletion; nothing is filed in it or hidden from it. To dismiss the folder, delete its headline with everything under it.",
                  title, folder, folder . note ),
      MirroredContentEdit::MemberLeft {
        title, folder, unwritten : Some (NoteUnwritten::ContentNotSaved), .. } =>
        format! ( "'{}' left {}. This occurrence of '{}' stands as a member of a followed-and-followers folder, or shows its content only in part, so the save writes nothing of what it hides. {} To dismiss the folder, delete its headline with everything under it.",
                  title, folder, folder . note, folder . hide_in_the_view_of_the_note (title) ),
      MirroredContentEdit::MemberLeft { title, folder, may_move, .. } =>
        format! ( "'{}' left {}. {}",
                  title, folder, folder . after_a_member_left (title, *may_move) ),
      MirroredContentEdit::MemberLeftButStandsDeeper { title, folder, holder } =>
        format! ( "'{}' left the members of {} but still stands under '{}' there, so it was not hidden: deleting a member hides it only where it then stands nowhere in the folder. To hide it, undo; then delete the mirrored-content folder's headline with everything under it, save, ask for the folder again (C-c l f; in skg-for-ai, 'forest mirroredContent'), which draws every member write-protected with nothing under it, and delete '{}' there.",
                  title, folder, holder, title ),
      MirroredContentEdit::NotDrawnThere { title, folder, .. } =>
        format! ( "'{}' was not drawn in {}. Nothing typed or moved into these folders is saved.",
                  title, folder ),
      MirroredContentEdit::Changed { title, folder, detached : true, .. } =>
        format! ( "'{}' in {} was detached ('noClaim'), but nothing in that folder belongs to a list a save reads, so nothing there can be detached: undo it.",
                  title, folder ),
      MirroredContentEdit::Changed { title, folder, .. }
        if folder . kind == MirroredContentFolderKind::Hidden =>
        format! ( "'{}' in {} was changed; edits there are not saved.",
                  title, folder ),
      MirroredContentEdit::Changed { title, folder, .. }
        if folder . kind == MirroredContentFolderKind::KeptElsewhere =>
        format! ( "'{}' in {} was changed. {}",
                  title, folder, KEPT_ELSEWHERE_ONLY_SHOWS ),
      MirroredContentEdit::Changed { title, holder, folder, .. } => {
        let integrated : String = match holder {
          None => format! ("'{}'", title),
          Some (holder) => format! ("'{}', which holds it,", holder), };
        format! ( "'{}' in {} was changed; edits there are not saved. {}",
                  title, folder, folder . integrate_first_then_edit (&integrated) ) },
      MirroredContentEdit::MovedOut {
        title, folder, now_stands, shown_outside_too,
        only_an_occurrence_moves, .. } => {
        let allowed : String =
          if folder . kind == MirroredContentFolderKind::Hidden {
            "Nothing may move out of that folder for now." . to_string ()
          } else if folder . kind == MirroredContentFolderKind::KeptElsewhere {
            format! ( "Nothing may move out of that folder. {}", KEPT_ELSEWHERE_ONLY_SHOWS )
          } else if *only_an_occurrence_moves {
            format! ( "Only a note the folder shows may move out of it, directly under '{}'; a restricted or unknown viewnode may not.",
                      folder . note )
          } else { folder . where_a_member_may_move (title) };
        let (what, another) : (String, String) =
          if *shown_outside_too {
            ( format! ( "'{}', which {} shows, now stands {}, where this view did not draw it.",
                        title, folder, now_stands ),
              format! ( " If you moved another occurrence of '{}', dismiss the folder and save first, then move it.",
                        title ))
          } else {
            ( format! ( "'{}' came from {} and now stands {}.", title, folder, now_stands ),
              String::new () ) };
        format! ( "{} {} If you deleted or outdented a headline alone, the headlines below it moved with it: undo, and delete the folder with everything under it, or move the member with its subtree.{}",
                  what, allowed, another ) },
      MirroredContentEdit::NotIntegrated {
        title, folder, why : WhyNotIntegrated::ChangedOnTheWay, shown_outside_too, .. } => {
        let what : String =
          if *shown_outside_too {
            format! ( "'{}' stands directly under '{}', but not as {} drew it, so it is not integrated. If you moved another occurrence of '{}', from elsewhere in this view, dismiss the folder and save first, then move it.",
                      title, folder . note, folder, title )
          } else {
            format! ( "'{}' came from {} and stands directly under '{}', but not as the folder drew it, so it is not integrated.",
                      title, folder, folder . note ) };
        let then : String = match &folder . owner {
          NoteOwner::FollowedByYours (_) =>
            folder . nothing_here_integrates (&format! ("'{}'", title), false),
          _ => format! ( "Move it there as drawn, with everything under it, and save; then edit it there in a later save.{}",
                         folder . which_follows_it (&format! ("'{}'", title)) ), };
        format! ("{} {}", what, then) },
      MirroredContentEdit::NotIntegrated {
        title, folder, why : WhyNotIntegrated::GoneFromTheGraph, .. } =>
        format! ( "'{}' came from {} and stands directly under '{}', but its note is gone from the graph since this view was drawn (a pull or another view removed it), so it cannot be integrated. This view is stale: undo the move and save, then integrate only what the redrawn folder shows.",
                  title, folder, folder . note ),
      MirroredContentEdit::FolderNotDrawnThere { folder, .. }
        if folder . kind != MirroredContentFolderKind::MirroredContent =>
        format! ( "{} stands where this view did not draw it: typed, pasted, or saved without the view's baseline. Nothing in it is saved; delete it.",
                  capitalized (&folder . to_string ()) ),
      MirroredContentEdit::FolderNotDrawnThere { folder, .. } =>
        format! ( "A mirrored-content folder under '{}' that this view did not draw there: typed, pasted, outdented, or saved without the view's baseline. Nothing in it is saved; delete it with everything under it.",
                  folder . note ),
      MirroredContentEdit::SubfolderDismissed { folder } =>
        format! ( "{} is drawn again at every save; it cannot be dismissed apart from the mirrored-content folder.",
                  capitalized (&folder . to_string ()) ),
      MirroredContentEdit::SubfolderOutsideItsFolder { subfolder, .. } => {
        let after : &str = match subfolder {
          Folder::IntegratedMirroredContent =>
            "Nothing in these folders is saved. Undo that. To dismiss the mirrored-content folder, delete its headline with everything under it; what this folder lists you change where you keep it.",
          _ => "Nothing in either folder is saved. Undo that. To dismiss the mirrored-content folder, delete its headline with everything under it; to integrate a member, move it, with everything under it, directly under the note the folder stands under.", };
        format! ( "The folder \"{}\" no longer stands in the mirrored-content folder, \"{}\": that folder's headline was deleted alone, and the headlines under it fell under the headline above, or this folder was moved out of it. {}",
                  folder_label (subfolder),
                  folder_label (&Folder::MirroredContent),
                  after ) }, }}
}

impl MirroredContentFolderName {
  /// What follows "'y' left the mirrored-content folder of 'x'. ...":
  /// how to integrate 'y' (if 'may_move'), how to dismiss the folder,
  /// and how to hide 'y', each as far as it can be done from this view.
  fn after_a_member_left (
    &self,
    title    : &str,
    may_move : bool,
  ) -> String {
    let dismiss : &str =
      "To dismiss the folder, delete its headline with everything under it.";
    if let NoteOwner::FollowedByYours (_) = &self . owner {
      return format! ( "{} {}", self . nothing_here_integrates (&format! ("'{}'", title), true),
                       dismiss ); }
    let integrate : String =
      if may_move { format! ( "{} ", self . how_to_integrate (&format! ("'{}'", title)) ) }
      else { String::new () };
    format! ( "{}{} {}", integrate, dismiss, self . how_to_hide (title) ) }

  /// How to integrate 'member' (its title quoted, perhaps followed by
  /// a clause) from this view, in a sentence or two.
  fn how_to_integrate (
    &self,
    member : &str,
  ) -> String {
    let note : &str = &self . note;
    let how : String = match &self . occurrence {
      NoteOccurrence::Editable =>
        format! ( "To integrate {}, move it directly under '{}'.", member, note ),
      NoteOccurrence::WriteProtected { editable_elsewhere : true } =>
        format! ( "To integrate {}, move it directly under the editable occurrence of '{}' in this buffer; this one is write-protected.",
                  member, note ),
      NoteOccurrence::WriteProtected { editable_elsewhere : false } =>
        format! ( "To integrate {}, open the view of '{}' (C-c g r on it; in skg-for-ai, 'view') and move it there directly under '{}'; this occurrence of '{}' is write-protected.",
                  member, note, note, note ), };
    format! ( "{}{}", how, self . which_follows_it (member) ) }

  /// The advice of a member changed in place: integrate 'member' first,
  /// then edit it.
  fn integrate_first_then_edit (
    &self,
    member : &str,
  ) -> String {
    match (&self . owner, &self . occurrence) {
      (NoteOwner::FollowedByYours (_), _) =>
        self . nothing_here_integrates (member . trim_end_matches (','), false),
      (_, NoteOccurrence::Editable) =>
        format! ( "Move {} directly under '{}' first, then edit it there.{}",
                  member, self . note, self . which_follows_it (member) ),
      _ => format! ( "{} Then edit it there.", self . how_to_integrate (member) ), }}

  /// What rule B allows a member of the mirrored-content folder: where
  /// it may move, from this view.
  fn where_a_member_may_move (
    &self,
    title : &str,
  ) -> String {
    let note : &str = &self . note;
    match (&self . owner, &self . occurrence) {
      (NoteOwner::FollowedByYours (_), _) =>
        self . nothing_here_integrates (&format! ("'{}'", title), false),
      (_, NoteOccurrence::Editable) =>
        format! ( "It may move only directly under '{}' for now.{}",
                  note, self . which_follows_it (&format! ("'{}'", title)) ),
      (_, NoteOccurrence::WriteProtected { editable_elsewhere : true }) =>
        format! ( "It may move only directly under the editable occurrence of '{}' in this buffer; this one is write-protected.{}",
                  note, self . which_follows_it (&format! ("'{}'", title)) ),
      (_, NoteOccurrence::WriteProtected { editable_elsewhere : false }) =>
        format! ( "It may move only directly under an editable occurrence of '{}', and this buffer holds none: open the view of '{}' (C-c g r on it; in skg-for-ai, 'view') and move it there.{}",
                  note, note, self . which_follows_it (&format! ("'{}'", title)) ), }}

  /// Where the note is not the user's and no note of his followers it, the
  /// sentence saying that the move follows it; else nothing.
  fn which_follows_it (
    &self,
    member : &str,
  ) -> String {
    match &self . owner {
      NoteOwner::NotYours =>
        format! ( " Since '{}' is not yours, that save will ask to follow it, and your follower will contain {}.",
                  self . note, member . trim_end_matches (',') ),
      _ => String::new (), }}

  /// Where the note is not the user's and his note follows it: nothing
  /// here can integrate 'member' (or hide it, if 'or_hide'), since
  /// that would follow the note again; his follower can.
  fn nothing_here_integrates (
    &self,
    member  : &str,
    or_hide : bool,
  ) -> String {
    let follow : &str = match &self . owner {
      NoteOwner::FollowedByYours (follow) => follow,
      _ => "", };
    format! ( "'{}' is not yours, and your note '{}' follows it, so nothing here can integrate {}{}: open '{}' and do it there.",
              self . note, follow, member,
              if or_hide { " or hide it" } else { "" }, follow ) }

  /// How to hide 'title', a member of the folder, from the note, from
  /// this view: in the mirrored-content folder under an editable
  /// occurrence of the note, the user's, deleting it there hides it.
  fn how_to_hide (
    &self,
    title : &str,
  ) -> String {
    let note : &str = &self . note;
    match (&self . owner, &self . occurrence) {
      (NoteOwner::Yours, NoteOccurrence::Editable) =>
        format! ( "To hide '{}', delete it from the folder with everything under it.",
                  title ),
      (NoteOwner::Yours, NoteOccurrence::WriteProtected { editable_elsewhere : true }) =>
        format! ( "To hide '{}', delete it from the mirrored-content folder under the editable occurrence of '{}' in this buffer (if it has none, ask for one there with C-c l f).",
                  title, note ),
      (NoteOwner::Yours, NoteOccurrence::WriteProtected { editable_elsewhere : false }) =>
        self . hide_in_the_view_of_the_note (title),
      _ => format! ( "Since '{}' is not yours, nothing can hide '{}' from it.",
                     note, title ), }}

  /// How to hide 'title', a member of the folder, from the note in the
  /// note's own view.
  fn hide_in_the_view_of_the_note (
    &self,
    title : &str,
  ) -> String {
    format! ( "To hide '{}', open the view of '{}' with its mirrored-content folder (C-c g r on it, then C-c l f; in skg-for-ai, 'forest mirroredContent') and delete '{}' there.",
              title, self . note, title ) }
}

/// What the user is told of the occurrences the baseline drew
/// write-protected that the buffer holds editable, each with the title
/// its note reads as: their titles, then, once, why the save refuses
/// them and the two ways a buffer comes to hold them. It names the
/// Emacs key alone, which the Neovim client translates as it does every
/// server message's ('with_neovim_bindings' in 'nvim/lua/skg/messages.lua').
fn made_editable_by_their_lines_text (
  occurrences : &[(HeadlineName, String)],
) -> String {
  let titles : Vec<String> =
    occurrences . iter () . map ( |(_, title)| format! ("'{}'", title) ) . collect ();
  let (named, verb) : (String, &str) = match titles . as_slice () {
    [one] => (one . clone (), "was drawn write-protected and is editable here"),
    [rest @ .., last] => ( format! ( "{} and {}", rest . join (", "), last ),
                           "were drawn write-protected and are editable here" ),
    [] => ( "No occurrence" . to_string (), "was" ), };
  format! ( "{} {}. Read from its line alone, such an occurrence would save as a note with no body and no content: erasing an owned note's, following a foreign note empty, or hiding what a mirror showed. So nothing was saved. If you undid past a save or a redraw, this buffer is older than the view the server last drew: redo, or reopen the view, and make your edit again. If you removed a 'writeProtected' mark by hand, restore it and ask for an editable view instead (C-c s e; in skg-for-ai, the word 'editable'), then save.",
            named, verb ) }

/// 'text' with its first letter in capitals.
fn capitalized (
  text : &str,
) -> String {
  let mut chars : std::str::Chars = text . chars ();
  match chars . next () {
    Some (first) => first . to_uppercase () . chain (chars) . collect (),
    None => String::new (), }}

impl std::fmt::Display for LinkParseError {
  fn fmt (
    &self,
    f: &mut std::fmt::Formatter <'_>
  ) -> std::fmt::Result {
    match self {
      LinkParseError::InvalidFormat =>
        write! (
          f, "Invalid link format. Expected [[id:ID][LABEL]]" ),
      LinkParseError::MissingDivider =>
        write! (
          f, "Missing divider between ID and label. Expected ][" ),
    } } }

impl Error for LinkParseError {}

impl std::fmt::Display for BufferValidationError {
  fn fmt(
    &self,
    f: &mut std::fmt::Formatter<'_>
  ) -> std::fmt::Result {
    match self {
      BufferValidationError::Body_of_NonVognode(title, kind, headline) =>
        write!(f, "{} node ({}) should not have a body. Node title: '{}'",
               kind, headline, title),
      BufferValidationError::Multiple_Defining_Viewnodes (gnid, headlines) =>
        write!(f, "Multiple occurrences of node {:?} are editable ({})",
               gnid, name_headlines (headlines)),
      BufferValidationError::AmbiguousDeletion (gnid, headlines) =>
        write!(f, "Ambiguous deletion request for ID {:?} ({})",
               gnid, name_headlines (headlines)),
      BufferValidationError::ContradictoryProcessedRequests (leaf, headlines) =>
        write!(f, "Contradictory processed requests for {} ({})",
               leaf . describe (), name_headlines (headlines)),
      BufferValidationError::DuplicatedContent (gnid) =>
        write!(f, "Node has multiple Content children with the same ID {:?}", gnid),
      BufferValidationError::ModifiedForeignNode(gnid, skgrepo) =>
        write!(f, "Cannot modify node {:?} from foreign repo '{}'", gnid, skgrepo),
      BufferValidationError::CreatedForeignNode(gnid, skgrepo) =>
        write!(f, "Cannot create node {:?} in foreign repo '{}'", gnid, skgrepo),
      BufferValidationError::CannotMoveToOrFromForeignSkgrepo(gnid, disk_skgrepo, buffer_skgrepo) =>
        write!(f, "Cannot move node {:?} between repos '{}' and '{}': one or both are foreign", gnid, disk_skgrepo, buffer_skgrepo),
      BufferValidationError::CannotMoveAndMergeSimultaneously(gnid) =>
        write!(f, "Cannot move and merge node {:?} in the same save", gnid),
      BufferValidationError::CannotDeleteAndMergeSimultaneously { pid, title, role } =>
        write!(f, "Cannot delete and merge node {:?} ('{}', {}) in the same save",
               pid, title, role . with_article ()),
      BufferValidationError::SkgrepoNotInConfig(gnid, skgrepo) =>
        write!(f, "Node {:?} references repo '{}' which does not exist in config", gnid, skgrepo),
      BufferValidationError::FollowskgrepoUnresolved(gnid) =>
        write!(f, "Cannot follow node {:?}: no owned repo to put the clone in. It has no owned ancestor in the view to inherit a repo from; set the clone's repo in the confirmation buffer (C-c s s).", gnid),
      BufferValidationError::FollowAlreadyExists(original, existing) =>
        write!(f, "Cannot follow node {:?}: you already follow it; your follower is {:?}. Edit that follow instead. To follow it a second time deliberately, make another note of yours follow it.", original, existing),
      BufferValidationError::FollowskgrepoRestricted(gnid, skgrepo) =>
        write!(f, "Cannot follow node {:?}: the clone's repo '{}' is kept out by the skgrepo restriction. Activate it first; an invisible clone is never created silently.", gnid, skgrepo),
      BufferValidationError::RecordSkgrepoRestricted(recorder, relation, member, skgrepo) =>
        write!(f, "Cannot save node {:?}: its {} record of {} would land in repo '{}', which the skgrepo restriction keeps out. Activate it first; an invisible record is never created silently.", recorder, relation, member, skgrepo),
      BufferValidationError::RecordMovedOutOfRestrictedSkgrepo(recorder, relation, member, skgrepo) =>
        write!(f, "Cannot save node {:?}: its {} record of {} would leave repo '{}', which the skgrepo restriction keeps out. Activate it first; a record you cannot see is never moved silently.", recorder, relation, member, skgrepo),
      BufferValidationError::FollowskgrepoNotOwned(gnid, skgrepo) =>
        write!(f, "Cannot follow node {:?}: the clone's repo '{}' is not one you own. Choose an owned repo for the clone (C-c s s in the confirmation buffer).", gnid, skgrepo),
      BufferValidationError::FollowRequestOnUnknownNode(gnid, headline) =>
        write!(f, "Cannot follow node {:?} ({}): it is not in the graph. Only a saved node can be followed; save it first, then follow.", gnid, headline),
      BufferValidationError::FollowRequestMultiple(gnid, headlines) =>
        write!(f, "Multiple follow requests for the same node {:?} ({}). At most one follow request per node is allowed.", gnid, name_headlines (headlines)),
      BufferValidationError::FollowRuleViolation(msg) =>
        write!(f, "{}", msg),
      BufferValidationError::MultipleEditableViewRequestsForSameId (gnid, headlines) =>
        write!(f, "Multiple editable view requests for the same ID {:?} ({}). At most one request per ID is allowed.", gnid, name_headlines (headlines)),
      BufferValidationError::WriteProtectAndEditableViewRequestsOnOneOccurrence (gnid, headline) =>
        write!(f, "An occurrence of node {:?} ({}) requests both write-protection and an editable view. Request one; to move editability, request write-protection on one occurrence (C-c s w) and an editable view on another (C-c s e).", gnid, headline),
      BufferValidationError::EmptyTitle(gnid) =>
        write!(f, "Node {:?} has an empty title. Every editable node must have a non-empty title.", gnid),
      BufferValidationError::ReservedTitle (gnid, headline) =>
        write!(f, "Node {:?} ({}) would be saved with the title \"{}\", whose words skg reserves for a note that echoes its original's title and cannot read it. Give it another title.", gnid, headline, UNREACHABLE_ECHOED_TITLE),
      BufferValidationError::LocalStructureViolation(msg, gnid, headline) =>
        write!(f, "Local structure violation at ID {:?} ({}): {}", gnid, headline, msg),
      BufferValidationError::IDFolder_Edited(recorder, buffer_gnids, real_gnids, headline) =>
        write!(f, "The idFolder under node {:?} ({}) was edited (buffer claims {:?}; real ids are {:?}). Reordering is fine, but IDs cannot be added, removed or edited through the buffer; edit the .skg file directly.", recorder, headline, buffer_gnids, real_gnids),
      BufferValidationError::EditRequestOnWriteProtectedOccurrence (gnid, headline) =>
        write!(f, "Edit request on write-protected node {:?} ({}). Ghosts and unknown viewnodes are write-protected; write-protected nodes cannot carry write instructions. Visit an editable view of the node first (C-c g r).", gnid, headline),
      BufferValidationError::EditedWriteProtectedOccurrence {
        gnid, title, changes, headline } =>
        write!(f, "The write-protected occurrence of node {:?} ({:?}, {}) differs from the graph ({}). A write-protected occurrence saves nothing of its own; edit an editable occurrence instead, or request this one editable (C-c s e).",
               gnid, title, headline, changes . join ("; ")),
      BufferValidationError::FlagsSurfaceEdited {
        recorder_gnid, recorder_title, changes, headline } =>
        write!(f, "The flags surface under node {:?} ({:?}, {}) was edited: {}. It is server-owned and no changes were saved. Use skg-request-flag-search-matching for noSearchMatching; provenance flags have no setter.",
               recorder_gnid, recorder_title, headline, changes . join ("; ")),
      BufferValidationError::FlagEditOnForeignNode (gnid, skgrepo) =>
        write! (f, "Cannot change flags of node {:?} from foreign repo '{}'; this gesture never creates an implicit follower.", gnid, skgrepo),
      BufferValidationError::FlagEditOnUnknownNode (gnid) =>
        write! (f, "Cannot change flags of unsaved or unknown graphnode {:?}; save the node first.", gnid),
      BufferValidationError::InPlaceOf_Mismatch(bearer, original, effective, headline) =>
        write!(f, "Node {:?} ({}) carries the fact (inPlaceOf {:?}), but it is not a mirror of that original (whose mirror shown here is {:?}). The fact looks hand-edited or stale; saving it would rewrite a contains list. Re-render the view and retry.", bearer, headline, original, effective),
      BufferValidationError::ChangedSinceRendered {
        gnid, change : StaleGraphnodeReport::Deleted, headlines } =>
        write!(f, "Node {:?} ({}) was deleted after this buffer was rendered. Nothing was saved; reopen a fresh view and reapply the edit.",
               gnid, name_headlines (headlines)),
      BufferValidationError::ChangedSinceRendered {
        gnid, change : StaleGraphnodeReport::Changed { title, aspects, .. }, headlines } =>
        write!(f, "Node {:?} \"{}\" ({}) changed after this buffer was rendered: {}. Nothing was saved; reopen a fresh view and reapply the edit.",
               gnid, title, name_headlines (headlines),
               aspects . iter () . map ( |aspect| aspect . name )
               . collect::<Vec<&str>> () . join (", ")),
      BufferValidationError::RenderedUnderAnotherSkgrepoRestriction {
        skgrepos_then, skgrepos_now } =>
        write!(f, "{}", rendered_under_another_skgrepo_restriction_text (
          skgrepos_then, skgrepos_now )),
      BufferValidationError::MadeEditableByTheirLines (occurrences) =>
        write!(f, "{}", made_editable_by_their_lines_text (occurrences)),
      BufferValidationError::MirroredContentEdit (edit) =>
        write!(f, "{}", edit . text ()),
      BufferValidationError::Other (msg) =>
        write!(f, "{}", msg), }} }

impl BufferValidationError {
  /// The headlines the error concerns, which its org form names as
  /// subheadlines.
  pub fn named_headlines (
    &self
  ) -> Vec<&HeadlineName> {
    match self {
      BufferValidationError::Body_of_NonVognode (_, _, headline)
        | BufferValidationError::FollowRequestOnUnknownNode (_, headline)
        | BufferValidationError::WriteProtectAndEditableViewRequestsOnOneOccurrence (_, headline)
        | BufferValidationError::LocalStructureViolation (_, _, headline)
        | BufferValidationError::EditRequestOnWriteProtectedOccurrence (_, headline)
        | BufferValidationError::EditedWriteProtectedOccurrence { headline, .. }
        | BufferValidationError::FlagsSurfaceEdited { headline, .. }
        | BufferValidationError::IDFolder_Edited (_, _, _, headline)
        | BufferValidationError::ReservedTitle (_, headline)
        | BufferValidationError::InPlaceOf_Mismatch (_, _, _, headline) =>
        vec! [ headline ],
      BufferValidationError::Multiple_Defining_Viewnodes (_, headlines)
        | BufferValidationError::AmbiguousDeletion (_, headlines)
        | BufferValidationError::ContradictoryProcessedRequests (_, headlines)
        | BufferValidationError::FollowRequestMultiple (_, headlines)
        | BufferValidationError::MultipleEditableViewRequestsForSameId (_, headlines)
        | BufferValidationError::ChangedSinceRendered { headlines, .. } =>
        headlines . iter () . collect (),
      BufferValidationError::MadeEditableByTheirLines (occurrences) =>
        occurrences . iter () . map ( |(headline, _)| headline ) . collect (),
      BufferValidationError::DuplicatedContent (_)
        | BufferValidationError::ModifiedForeignNode (..)
        | BufferValidationError::CreatedForeignNode (..)
        | BufferValidationError::CannotMoveToOrFromForeignSkgrepo (..)
        | BufferValidationError::CannotMoveAndMergeSimultaneously (_)
        | BufferValidationError::CannotDeleteAndMergeSimultaneously { .. }
        | BufferValidationError::SkgrepoNotInConfig (..)
        | BufferValidationError::FollowskgrepoUnresolved (_)
        | BufferValidationError::FollowAlreadyExists (..)
        | BufferValidationError::FollowskgrepoRestricted (..)
        | BufferValidationError::RecordSkgrepoRestricted (..)
        | BufferValidationError::RecordMovedOutOfRestrictedSkgrepo (..)
        | BufferValidationError::FollowskgrepoNotOwned (..)
        | BufferValidationError::FollowRuleViolation (_)
        | BufferValidationError::EmptyTitle (_)
        | BufferValidationError::FlagEditOnForeignNode (..)
        | BufferValidationError::FlagEditOnUnknownNode (_)
        | BufferValidationError::RenderedUnderAnotherSkgrepoRestriction { .. }
        | BufferValidationError::Other (_) =>
        Vec::new (),
      BufferValidationError::MirroredContentEdit (edit) =>
        edit . headline () . into_iter () . collect (), }}
}

/// The refusal of a save of a view rendered under another skgrepo
/// restriction, as both of its forms say it.
pub fn rendered_under_another_skgrepo_restriction_text (
  skgrepos_then : &[SkgrepoName],
  skgrepos_now  : &[SkgrepoName],
) -> String {
  let names = |skgrepos : &[SkgrepoName]| -> String {
    if skgrepos . is_empty () { "no skgrepo" . to_string () }
    else { skgrepos . iter () . map ( |skgrepo| skgrepo . to_string () )
           . collect::<Vec<String>> () . join (", ") }};
  format! ( "This view was rendered under a different skgrepo restriction (then: {}; now: {}). Rerender it, or archive its edits and reopen it.",
            names (skgrepos_then), names (skgrepos_now) ) }

impl Error for BufferValidationError {}

impl std::fmt::Display for SaveError {
  fn fmt (
    &self,
    f : &mut std::fmt::Formatter<'_>
  ) -> std::fmt::Result {
    match self {
      SaveError::ParseError (msg) =>
        write!(f, "Parse error: {}", msg),
      SaveError::DatabaseError (err) =>
        write!(f, "Database error: {}", err),
      SaveError::IoError (err) =>
        write!(f, "IO error: {}", err),
      SaveError::BufferValidationErrors { errors, .. } => {
        write!(f, "Buffer validation errors: {} error(s) found",
               errors . len()) }} }}

impl std::error::Error for SaveError {
  fn source (
    &self
  ) -> Option<&(dyn std::error::Error + 'static)> {
    match self {
      SaveError::DatabaseError (err) => Some(err . as_ref()),
      SaveError::IoError (err) => Some (err),
      _ => None, }} }

/// Formats a SaveError as one message, in org text, for the client:
/// its first line is the message's headline, which the client puts at
/// level 2 ('** '); each error follows as a '** Error N' of its own,
/// any headline it names a level-3 subheadline of that error.
pub fn format_save_error_as_org (
  error : &SaveError
) -> String {
  match error {
    SaveError::ParseError (msg) => {
      format!("NOTHING WAS SAVED\n\nParse error found when interpreting buffer text as save instructions.\n\n** Error Details\n{}",
              msg) },
    SaveError::DatabaseError (err) => {
      format!("NOTHING WAS SAVED\n\nDatabase error found when interpreting buffer text as save instructions.\n\n** Error Details\n{}",
              err) },
    SaveError::IoError (err) => {
      format!("NOTHING WAS SAVED\n\nI/O error found when interpreting buffer text as save instructions.\n\n** Error Details\n{}",
              err) },
    SaveError::BufferValidationErrors { errors, .. } => {
      let mut content : String =
        String::from ("NOTHING WAS SAVED\n\nValidation errors found in buffer.\n\n");
      for (i, error) in errors . iter() . enumerate() {
        content . push_str(&format!("** Error {}\n", i + 1));
        content . push_str(&format_buffer_validation_error (error));
        content . push ('\n'); }
      content }} }

/// One validation error's text, then the subheadlines naming the
/// headlines it concerns, which nest under its '** Error N'.
fn format_buffer_validation_error (
  error : &BufferValidationError
) -> String {
  let named : Vec<HeadlineName> =
    error . named_headlines () . into_iter () . cloned () . collect ();
  let text : String = buffer_validation_error_text (error);
  if named . is_empty () { text }
  else { with_org_subheadlines (&text, &named) }}

/// One validation error's text, without the headlines it names.
fn buffer_validation_error_text (
  error : &BufferValidationError
) -> String {
  match error {
    BufferValidationError::Body_of_NonVognode(title, kind, _) => {
      format!("{} node has a body (not allowed):\n- Title: {}\n",
              kind, title) },
    BufferValidationError::IDFolder_Edited(recorder, buffer_gnids, real_gnids, _) => {
      let fmt_gnids = |gnids : &Vec<ID>| -> String {
        gnids . iter() . map(|i| i . 0 . as_str())
          . collect::<Vec<&str>>() . join(", ") };
      if real_gnids . is_empty() {
        format!("Node {} is not in the graph, so it cannot carry an idFolder:\n- ids claimed by the buffer: {}\n- IDs cannot be created through the buffer. To edit a node's ID list, edit its .skg file directly.\n",
                recorder . 0, fmt_gnids(buffer_gnids))
      } else {
        format!("The idFolder under node {} was edited; saving would not honor that, so the save was aborted:\n- ids claimed by the buffer: {}\n- the node's real ids: {}\n- Reordering is fine, but IDs cannot be added, removed or edited through the buffer. To edit a node's ID list, edit its .skg file directly.\n",
                recorder . 0, fmt_gnids(buffer_gnids), fmt_gnids(real_gnids)) }},
    BufferValidationError::InPlaceOf_Mismatch(bearer, original, effective, _) => {
      let fmt_opt = |gnid : &Option<ID>| -> String {
        gnid . as_ref () . map ( |i| i . 0 . clone () )
          . unwrap_or_else ( || "<none>" . to_string () ) };
      format!("Invalid (inPlaceOf ...) fact; saving it would rewrite a contains list, so the save was aborted:\n- the node carrying the fact: {}\n- the original the fact claims it stands for: {}\n- what the server would show in place of that original: {}\n- The fact looks hand-edited or stale. Re-render the view (close and reopen, or C-c g r) and retry.\n",
              fmt_opt (bearer), original . 0, fmt_opt (effective)) },
    BufferValidationError::Multiple_Defining_Viewnodes (gnid, _) => {
      format!("ID has multiple defining containers:\n- ID: {}\n",
              gnid . 0) },
    BufferValidationError::AmbiguousDeletion (gnid, _) => {
      format!("ID has ambiguous deletion instructions:\n- ID: {}\n",
              gnid . 0) },
    BufferValidationError::ContradictoryProcessedRequests (leaf, _) => {
      format!("Contradictory processed requests: one headline asks that a change be marked processed, another that it be marked unprocessed:\n- the change: {}\n- Remove one of the two requests.\n",
              leaf . describe ()) },
    BufferValidationError::DuplicatedContent (gnid) => {
      format!("Node has multiple Content children with the same ID:\n- ID: {}\n",
              gnid . 0) },
    BufferValidationError::ModifiedForeignNode(gnid, skgrepo) => {
      format!("Cannot modify node from foreign repo:\n- ID: {}\n- Repo: {}\n- Foreign repos can only be viewed, not modified.\n",
              gnid . 0, skgrepo) },
    BufferValidationError::CreatedForeignNode(gnid, skgrepo) => {
      format!("Cannot create node in foreign repo:\n- ID: {}\n- Repo: {}\n- Foreign repos can only be viewed, not modified.\n",
              gnid . 0, skgrepo) },
    BufferValidationError::CannotMoveToOrFromForeignSkgrepo(gnid, disk_skgrepo, buffer_skgrepo) => {
      format!("Cannot move node between repos:\n- ID: {}\n- Repo on disk: {}\n- Repo from buffer: {}\n- One or both repos are foreign.\n",
              gnid . 0, disk_skgrepo, buffer_skgrepo) },
    BufferValidationError::CannotMoveAndMergeSimultaneously(gnid) => {
      format!("Cannot move and merge a node simultaneously:\n- ID: {}\n- Please save the move and merge in separate operations.\n",
              gnid . 0) },
    BufferValidationError::CannotDeleteAndMergeSimultaneously { pid, title, role } => {
      format!("A node this save would merge is also deleted by it:\n- Title: {}\n- ID: {}\n- It is {} of a merge request in this buffer.\n- Remove either the deletion or the merge request, then save.\n",
              title, pid . 0, role . with_article ()) },
    BufferValidationError::SkgrepoNotInConfig(gnid, skgrepo) => {
      format!("Node references a repo that does not exist in config:\n- ID: {}\n- Repo: {}\n- Please check your config file and ensure this repo is defined.\n",
              gnid . 0, skgrepo) },
    BufferValidationError::FollowskgrepoUnresolved(gnid) => {
      format!("Cannot follow a foreign node -- no owned repo for the clone:\n- Foreign node: {}\n- It has no owned ancestor in the view to inherit a repo from.\n- Set the clone's repo in the follow-confirmation buffer (C-c s s), then approve.\n",
              gnid . 0) },
    BufferValidationError::FollowAlreadyExists(original, existing) => {
      format!("Cannot follow a node you already follow:\n- Foreign node: {}\n- Your follower of it: {}\n- Edit that follow instead. To follow it a second time deliberately, make another note of yours follow it.\n",
              original . 0, existing . 0) },
    BufferValidationError::FollowskgrepoRestricted(gnid, skgrepo) => {
      format!("Cannot follow into a restricted repo:\n- Foreign node: {}\n- Clone's resolved repo: {}\n- That repo is not in the skgrepo restriction. Activate it first; an invisible clone is never created silently.\n",
              gnid . 0, skgrepo) },
    BufferValidationError::RecordSkgrepoRestricted(recorder, relation, member, skgrepo) => {
      format!("Cannot save a record into a restricted repo:\n- Recorder: {}\n- Relation: {}\n- Member: {}\n- The record's repo: {}\n- That repo is not in the skgrepo restriction. Activate it first; an invisible record is never created silently.\n",
              recorder . 0, relation, member, skgrepo) },
    BufferValidationError::RecordMovedOutOfRestrictedSkgrepo(recorder, relation, member, skgrepo) => {
      format!("Cannot move a record out of a restricted repo:\n- Recorder: {}\n- Relation: {}\n- Member: {}\n- The record's repo: {}\n- That repo is not in the skgrepo restriction. Activate it first; a record you cannot see is never moved silently.\n",
              recorder . 0, relation, member, skgrepo) },
    BufferValidationError::FollowskgrepoNotOwned(gnid, skgrepo) => {
      format!("Cannot follow into a repo you do not own:\n- Foreign node: {}\n- Clone's chosen repo: {}\n- Pick an owned repo for the clone (C-c s s in the confirmation buffer).\n",
              gnid . 0, skgrepo) },
    BufferValidationError::FollowRequestOnUnknownNode(gnid, _) => {
      format!("Cannot follow an unsaved node:\n- Node: {}\n- It is not in the graph. Only a saved node can be followed; save it first, then follow.\n",
              gnid . 0) },
    BufferValidationError::FollowRequestMultiple(gnid, _) => {
      format!("Multiple follow requests for the same node:\n- Node: {}\n- At most one follow request per node is allowed.\n",
              gnid . 0) },
    BufferValidationError::FollowRuleViolation(msg) => {
      format!("{}\n", msg) },
    BufferValidationError::MultipleEditableViewRequestsForSameId (gnid, _) => {
      format!("Multiple editable view requests for the same ID:\n- ID: {}\n- At most one editable view request per ID is allowed.\n",
              gnid . 0) },
    BufferValidationError::WriteProtectAndEditableViewRequestsOnOneOccurrence (gnid, _) => {
      format!("Contradictory view requests on one occurrence:\n- ID: {}\n- It requests both write-protection and an editable view.\n- To move editability, request write-protection on one occurrence (C-c s w) and an editable view on another (C-c s e).\n",
              gnid . 0) },
    BufferValidationError::EmptyTitle(gnid) => {
      format!("Node has an empty title:\n- ID: {}\n- Every editable node must have a non-empty title.\n",
              gnid . 0) },
    BufferValidationError::ReservedTitle (gnid, _) => {
      format!("A title whose words are reserved:\n- ID: {}\n- Title: {}\n- Skg shows these words in place of a title that a note follows from its original and cannot read here, so no note may hold them as its own title. Give the headline another title.\n",
              gnid . 0, UNREACHABLE_ECHOED_TITLE) },
    BufferValidationError::LocalStructureViolation(msg, gnid, _) => {
      format!("Local structure violation:\n- ID: {}\n- {}\n",
              gnid . 0, msg) },
    BufferValidationError::EditRequestOnWriteProtectedOccurrence (gnid, _) => {
      format!("Edit request on a write-protected node (possibly a ghost or an unknown viewnode):\n- ID: {}\n- Write-protected nodes cannot carry write instructions.\n- To delete or merge this node, visit an editable view of it first (C-c g r).\n",
              gnid . 0) },
    BufferValidationError::EditedWriteProtectedOccurrence {
      gnid, title, changes, .. } => {
      format!("Write-protected occurrence differs from the graph:\n- ID: {}\n- Title: {}\n- Differences: {}\n- A write-protected occurrence saves nothing of its own; no changes were saved.\n- Edit an editable occurrence instead, or request this one editable (C-c s e).\n",
              gnid . 0, title, changes . join ("; ")) },
    BufferValidationError::FlagsSurfaceEdited {
      recorder_gnid, recorder_title, changes, .. } => {
      format!("Edited server-owned flags surface:\n- Recorder ID: {}\n- Recorder title: {}\n- Changes: {}\n- No changes were saved. Use skg-request-flag-search-matching for noSearchMatching. HadId and WasOverloaded are provenance and have no setter.\n",
              recorder_gnid . 0, recorder_title, changes . join ("; ")) },
    BufferValidationError::FlagEditOnForeignNode (gnid, skgrepo) => {
      format!("Cannot change a flag on a foreign node:\n- ID: {}\n- Repo: {}\n- Flag changes never create an implicit follower. Visit an owned node instead.\n",
              gnid . 0, skgrepo) },
    BufferValidationError::FlagEditOnUnknownNode (gnid) => {
      format!("Cannot change a flag on an unsaved or unknown graphnode:\n- ID: {}\n- Save the node first, then run the flag setter.\n",
              gnid . 0) },
    BufferValidationError::ChangedSinceRendered { gnid, change, .. } => {
      format!("A node this save would write changed after the buffer was rendered:\n{}- Saving would undo that change. Archive your edits if you need them (M-x skg-show-unsaved-changes in Emacs, :SkgShowUnsavedChanges in Neovim), reopen a fresh view, and reapply them there.\n",
              change_since_rendered_lines (gnid, change)) },
    BufferValidationError::RenderedUnderAnotherSkgrepoRestriction {
      skgrepos_then, skgrepos_now } => {
      format!("{}\n", rendered_under_another_skgrepo_restriction_text (
        skgrepos_then, skgrepos_now )) },
    BufferValidationError::MadeEditableByTheirLines (occurrences) => {
      format!("{}\n", made_editable_by_their_lines_text (occurrences)) },
    BufferValidationError::MirroredContentEdit (edit) => {
      format!("{}\n", edit . text ()) },
    BufferValidationError::Other (msg) => {
      format!("{}\n", msg) }, }}

/// The lines of a stale-write error between its first line and its
/// advice: the graphnode, and what changed in it.
fn change_since_rendered_lines (
  gnid   : &ID,
  change : &StaleGraphnodeReport,
) -> String {
  match change {
    StaleGraphnodeReport::Deleted =>
      format! ("- ID: {}\n- It was deleted after this buffer was rendered.\n",
               gnid . 0),
    StaleGraphnodeReport::Changed { title, aspects, body_lines } => {
      let aspects_text : String =
        aspects . iter ()
        . map ( |aspect| match &aspect . detail {
          Some (detail) => format! ("the {} ({})", aspect . name, detail),
          None          => format! ("the {}", aspect . name), } )
        . collect::<Vec<String>> () . join ("; ");
      let body_text : String =
        if body_lines . is_empty () { String::new () }
        else { format! (
          "- The body's changed lines, then against now:\n{}",
          body_lines . iter ()
          . map ( |line| format! ("  {}\n", line) )
          . collect::<String> () ) };
      format! ("- Title: {}\n- ID: {}\n- Changed since this buffer was rendered: {}.\n{}",
               title, gnid . 0, aspects_text, body_text) }, }}
