//! What a save accepts in the mirrored-content folder and in its two
//! subfolders, the folder of mirrored content its note hides and the
//! folder of mirrored content the user keeps elsewhere
//! ('docs/glossary.org', "mirrored content"; 'docs/follows.org',
//! "Mirrored content, in one folder"). The save's traverse reads
//! nothing from any of the three: it visits them as write-protected
//! folders. This check names the changes there that the save carries
//! out, the /mirrored-content gestures/, and refuses every other before
//! anything is written, judged against the baseline, the text the
//! server last drew for the buffer, which every client sends with a
//! save, parsed by the save's own parser against the same graph
//! ('what_the_baseline_shows'). Two gestures:
//! - Plan 1's: a member moved directly under the editable occurrence
//!   of the folder's viewparent x, claiming, which x's contents then
//!   read as any child of x, so that x contains it.
//! - Gesture 1: a novel member (one standing directly in the
//!   mirrored-content folder, in neither subfolder) deleted with its
//!   subtree: gone from the folder at every depth (but a containers
//!   folder, which names who contains a node), standing nowhere new
//!   outside it. Read only under an occurrence of x whose content the
//!   save writes: editable, x the user's, not marked for deletion, and
//!   neither a member of a followed-and-followers folder nor marked 'contentInPart'.
//!   Returned as a 'MemberDeleted', which visibility resolution turns
//!   into a hide in x ('apply_mirrored_content_gestures'). A restricted
//!   viewnode deleted, or a member whose note left the graph, is passed
//!   and hides nothing.
//! Three rules:
//! - Every folder of the three kinds in the buffer matches one the
//!   baseline held: the same kind, under an occurrence of the same
//!   note, editable in both or write-protected in both, each subfolder
//!   inside its folder, paired with the baseline's of its kind. Folders under several
//!   write-protected occurrences of one note are matched as a
//!   multiset.
//! - Each matched folder shows what the baseline's showed: the same
//!   direct children in any order (the refresh restores it), each
//!   with the same subtree, children in order, once four things that
//!   write nothing are set aside ('as_compared'), but for the gestures:
//!   a direct occurrence member of the mirrored-content folder that
//!   the buffer shows directly under x's editable occurrence, or that
//!   it deleted, may be absent. A folder the buffer lacks is dismissed,
//!   which reads no gesture, but neither subfolder may be dismissed
//!   alone.
//! - A node the baseline showed directly in any of the three stands
//!   outside them only where the baseline also showed it,
//!   or, once, as plan 1's gesture. Places are counted per node and place.
//!   That gesture moves the member as the folder drew it, everything
//!   under it alike (which is then counted nowhere), and its note
//!   still in the graph ('Arrival').
//! So whatever the parser makes of an outline edit's stars, a save
//! writes nothing through the folders but the gestures, and reads no
//! gesture where anything there is refused: a line deleted alone that
//! leaves its body or children to the line above changes that line, so
//! it reads as no deletion. Each refusal says what can be
//! done from the view it is shown in ('MirroredContentFolderName').
//! A folder dismissed has the followed-and-followers folder beside it drawn afresh at
//! the save's redraw
//! ('draw_afresh_the_follows_folders_beside_dismissed_folders'). What the baseline drew
//! write-protected stays write-protected here as in every save
//! ('error_for_occurrences_made_editable_by_their_lines'); a headline
//! that rule names is named for that alone, and where it names one no
//! gesture is read.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::echoed_text::title_of_note_under_else_gnid;
use crate::from_text::follow::existing_owned_follow_of;
use crate::from_text::local_fieldintent_collection::predicates::children_are_its_whole_content;
use crate::refresh::remove_viewnode_transferring_focus;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::errors::{
  BufferValidationError, HeadlineName, MirroredContentEdit,
  MirroredContentFolderKind, MirroredContentFolderName, NoteOccurrence, NoteOwner,
  NoteUnwritten, WhyNotIntegrated};
use crate::types::misc::ID;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::{
  FoldAndFocus, GraphnodeStats, NodeEditRequest, ViewRequest, Viewnode,
  ViewnodeKind, ViewnodeStats, Vognode, Warrant};

use ego_tree::{NodeId, NodeRef};
use std::collections::{BTreeMap, BTreeSet};
use std::error::Error;

/// What a viewforest shows of the three folders
/// ('mirrored_content_folders_in'): the baseline's, gathered from the
/// viewforest 'what_the_baseline_shows' parses, and the saved
/// buffer's.
#[derive(Debug, Default)]
pub struct MirroredContentFolders {
  /// Each mirrored-content folder standing under an occurrence, with
  /// its subfolders inside it.
  pub folders : Vec<FolderUnderANote>,
  /// Each node standing directly in a folder of any of the three
  /// kinds, by pid.
  pub members : BTreeMap<ID, MemberInTheBaseline>,
}

/// A mirrored-content folder and the occurrence it stands under.
#[derive(Debug, Clone)]
pub struct FolderUnderANote {
  pub note          : ID, // the pid of the occurrence the folder stands under, its viewparent x
  pub note_editable : bool, // whether that occurrence is editable
  pub note_deleted  : bool, // whether that occurrence carries a delete request
  pub note_in_part  : bool, // whether that occurrence stands as a member of a followed-and-followers folder or shows its content in part, so that the save does not write its content
  pub folder        : Subtree,
}

/// What the check reads from the three folders: each change there that
/// the save carries out, a /mirrored-content gesture/
/// ('docs/glossary.org', "mirrored content"). Recognised only where the
/// buffer differs from its baseline, and only when nothing there is
/// refused ('mirrored_content_edits'); the baseline's own reading has
/// none. The save writes them in 'apply_mirrored_content_gestures'.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct MirroredContentGestures {
  /// Each novel member deleted from the mirrored-content folder of an
  /// occurrence of x whose content the save writes, which x is then to
  /// hide: by x's pid and the member's.
  pub hides : Vec<MemberDeleted>,
}

/// A novel member deleted from the mirrored-content folder of its note
/// x: absent from the folder at every depth, and from nowhere new
/// outside it.
#[derive(Debug, Clone, PartialEq)]
pub struct MemberDeleted {
  pub note   : ID, // x's pid
  pub member : ID, // the member's pid
}

/// A viewnode as the check compares it ('as_compared'), and those
/// standing under it, in order.
#[derive(Debug, Clone)]
pub struct Subtree {
  pub viewnode : Viewnode,
  pub headline : HeadlineName, // as parsed
  pub identity : Identity,
  pub children : Vec<Subtree>,
}

/// What pairs a viewnode of the buffer with one of the baseline: the
/// pid of a vognode, the kind of a folder, else the viewnode as
/// compared, which must then be equal anyway.
#[derive(Debug, Clone, PartialEq)]
pub enum Identity {
  Node   (ID),
  Folder (&'static str), // its atom
  Other  (Viewnode),
}

/// Where a node stands: what its parent is.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Place {
  BufferRoot,
  Under (ID), // a vognode's pid
  InFolder (&'static str, ID), // a folder's atom, and the pid of the vognode it stands under
  Elsewhere, // under a property, a change viewnode or a tombstone
}

/// A node the baseline shows directly in a folder of any of the three
/// kinds.
#[derive(Debug, Clone, Default)]
pub struct MemberInTheBaseline {
  /// Each folder it stands in directly: its kind, its viewparent's
  /// pid, and whether that occurrence is editable.
  pub folders : Vec<(Folder, ID, bool)>,
  /// The viewparents of the mirrored-content folders it stands in
  /// directly as an occurrence, the notes it may move under, each with
  /// the member's subtree as each such folder drew it.
  pub integrable_into : BTreeMap<ID, Vec<Subtree>>,
  /// Every place the baseline shows it outside the three folders.
  pub places_outside : Vec<Place>,
}

/// The gestures the buffer makes in the three folders, as the module
/// doc says; or, where anything there is refused, one error per refused
/// change, or per headline that left one, but none naming a headline in
/// 'named', which another error names already.
pub fn mirrored_content_edits (
  viewforest  : &ViewForest,
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  baseline    : &MirroredContentFolders,
  named       : &[&HeadlineName],
) -> Result<MirroredContentGestures, Vec<BufferValidationError>> {
  let buffer : MirroredContentFolders =
    // The buffer's folders and members, gathered as the baseline's are.
    mirrored_content_folders_in (graph, viewforest);
  if buffer . folders . is_empty () && baseline . folders . is_empty () {
    return Ok ( MirroredContentGestures::default () ); }
  let mut check : Check = Check {
    graph, config, restriction, baseline,
    standings : standings_in (graph, viewforest, baseline),
    arrivals  : BTreeMap::new (),
    notes_editable_here : notes_editable_in (graph, viewforest), };
  let arrivals : BTreeMap<NodeId, Arrival> = check . arrivals_in_the_buffer ();
  check . arrivals = arrivals;
  let mut edits : Vec<MirroredContentEdit> =
    check . nodes_moved_out_of_the_folders ();
  let moved_out : BTreeSet<ID> =
    edits . iter () . filter_map ( |edit| match edit {
      MirroredContentEdit::MovedOut { member, .. }
        | MirroredContentEdit::NotIntegrated { member, .. } =>
        Some (member . clone ()),
      _ => None, } )
    . collect ();
  let (folder_edits, gestures) : (Vec<MirroredContentEdit>, MirroredContentGestures) =
    check . folder_edits (&buffer . folders, &moved_out);
  edits . extend (folder_edits);
  edits . retain ( |edit|
    ! edit . headline () . is_some_and ( |headline| named . contains (&headline) ));
  let mut errors : Vec<BufferValidationError> = Vec::new ();
  for edit in edits {
    let error : BufferValidationError =
      BufferValidationError::MirroredContentEdit (edit);
    if ! errors . contains (&error) { errors . push (error); }}
  if errors . is_empty () { Ok (gestures) } else { Err (errors) }}

/// Where the saved buffer dismissed a mirrored-content folder the
/// baseline held (its headline deleted with everything under it), the
/// followed-and-followers folder beside it drawn afresh by the save's redraw, as a followed-and-followers
/// folder is drawn where no mirrored-content folder stands: its members
/// leave the saved view, so that its own visit draws each again, with
/// what it shows under it (beside the folder they were drawn bare,
/// 'docs/follows.org', "Mirrored content, in one folder"). The save has
/// read the buffer already, so nothing it holds is lost. A dismissed
/// folder is paired with its note as the check pairs folders: a
/// baseline's folder under an occurrence of the note, editable or not,
/// that the buffer holds one fewer of. Each occurrence of that note,
/// so drawn, holding a followed-and-followers folder and no mirrored-content folder, has
/// its followed-and-followers folder drawn afresh: where the same note stood twice so,
/// both are, which draws from the graph and writes nothing.
pub fn draw_afresh_the_follows_folders_beside_dismissed_folders (
  viewforest : &mut ViewForest,
  graph      : &InRustGraph,
  baseline   : &MirroredContentFolders,
) -> Result<(), Box<dyn Error>> {
  if baseline . folders . is_empty () { return Ok (( )); }
  let mut dismissed : Vec<(ID, bool)> =
    baseline . folders . iter ()
    . map ( |folder| ( folder . note . clone (), folder . note_editable ))
    . collect ();
  for folder in mirrored_content_folders_in (graph, viewforest) . folders {
    if let Some (at) = dismissed . iter () . position ( |note|
         *note == ( folder . note . clone (), folder . note_editable ))
    { dismissed . remove (at); }}
  if dismissed . is_empty () { return Ok (( )); }
  let members : Vec<NodeId> =
    viewforest . root () . descendants ()
    . filter ( |node| match &node . value () . kind {
      ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
        dismissed . contains (&( graph . pid_else_raw_id (&occurrence . gnid),
                                 ! occurrence . is_writeProtected () ))
        && ! node . children () . any ( |child| matches! (
               child . value () . kind, ViewnodeKind::Folder (Folder::MirroredContent) )),
      _ => false, } )
    . flat_map ( |note| note . children ()
                 . filter ( |child| matches! (
                   child . value () . kind, ViewnodeKind::Folder (Folder::Follows) ))
                 . flat_map ( |follows_folder| follows_folder . children () )
                 . filter ( |member| matches! ( member . value () . kind,
                                                ViewnodeKind::Vognode (_) ))
                 . map ( |member| member . id () )
                 . collect::<Vec<NodeId>> () )
    . collect ();
  for member in members {
    remove_viewnode_transferring_focus (viewforest, member) ?; }
  Ok (( )) }

/// The folders of the three kinds in 'viewforest' and their direct
/// members ('MirroredContentFolders').
pub fn mirrored_content_folders_in (
  graph      : &InRustGraph,
  viewforest : &ViewForest,
) -> MirroredContentFolders {
  let mut gathered : MirroredContentFolders =
    MirroredContentFolders::default ();
  for node in viewforest . root () . descendants () {
    let ViewnodeKind::Folder (kind) = &node . value () . kind else { continue; };
    if ! is_a_mirrored_content_folder (kind) { continue; }
    let Some (note) : Option<NodeRef<Viewnode>> =
      note_of_folder (node) else { continue; };
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &note . value () . kind else { continue; };
    let note_pid : ID = graph . pid_else_raw_id (&occurrence . gnid);
    if *kind == Folder::MirroredContent {
      gathered . folders . push ( FolderUnderANote {
        note          : note_pid . clone (),
        note_editable : ! occurrence . is_writeProtected (),
        note_deleted  : matches! ( occurrence . edit_request (),
                                   Some (NodeEditRequest::Delete) ),
        note_in_part  : ! children_are_its_whole_content (occurrence)
                        || note . parent () . is_some_and ( |parent| matches! (
                             parent . value () . kind, ViewnodeKind::Folder (Folder::Follows) )),
        folder        : subtree_of (graph, node), } ); }
    for child in node . children () {
      let Some (pid) : Option<ID> = pid_of_vognode (graph, child)
        else { continue; };
      let member : &mut MemberInTheBaseline =
        gathered . members . entry (pid) . or_default ();
      member . folders . push (( kind . clone (), note_pid . clone (),
                                 ! occurrence . is_writeProtected () ));
      if *kind == Folder::MirroredContent && child . value () . is_occurrence () {
        member . integrable_into . entry ( note_pid . clone () ) . or_default ()
          . push ( subtree_of (graph, child) ); }}}
  if gathered . members . is_empty () { return gathered; }
  for node in viewforest . root () . descendants () {
    let Some (pid) : Option<ID> = pid_of_vognode (graph, node)
      else { continue; };
    if stands_inside_the_folders (node) { continue; }
    if let Some (member) = gathered . members . get_mut (&pid) {
      member . places_outside . push ( place_of (graph, node) ); }}
  gathered }

/// What the check reads, besides each folder pair it compares.
struct Check<'a> {
  graph       : &'a InRustGraph,
  config      : &'a SkgConfig,
  restriction : &'a SkgrepoRestriction,
  baseline    : &'a MirroredContentFolders,
  standings   : BTreeMap<ID, Vec<Standing<'a>>>, // the buffer's vognodes of each node the baseline shows directly in a folder
  arrivals    : BTreeMap<NodeId, Arrival>, // the standings where the one gesture puts a member ('arrival_of')
  notes_editable_here : BTreeSet<ID>, // the pids of the buffer's editable occurrences, where a member may move
}

/// How a vognode of a node the baseline showed directly in a
/// mirrored-content folder, as an occurrence, came to stand directly
/// under the editable occurrence of that folder's note x, where the one
/// gesture puts it ('arrival_of'). Ordered as preferred where several
/// stand there.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Arrival {
  Integrated, // as the folder drew it, everything under it alike, its note in the graph: the one gesture
  Changed, // not as the folder drew it
  Gone, // as drawn, but the graph no longer holds its note
}

/// One vognode of the buffer.
struct Standing<'a> {
  node               : NodeRef<'a, Viewnode>,
  place              : Place,
  inside_the_folders : bool,
}

/// Where in a folder a compared viewnode stands, for its messages.
#[derive(Clone)]
struct Within {
  folder : MirroredContentFolderName,
  holder : Option<String>, // the direct member holding it, if it is deeper
}

impl<'a> Check<'a> {

  /// The third rule: one error per node the baseline showed directly in
  /// a folder that stands outside the three folders at a place more
  /// often than the baseline showed it there, the one gesture aside.
  fn nodes_moved_out_of_the_folders (
    &self,
  ) -> Vec<MirroredContentEdit> {
    let mut edits : Vec<MirroredContentEdit> = Vec::new ();
    for (pid, member) in &self . baseline . members {
      let outside : Vec<&Standing> =
        // What stands under a member moved as the folder drew it moved
        // with it, unchanged.
        self . standings . get (pid) . map ( |standings| standings . iter ()
          . filter ( |standing| ! standing . inside_the_folders
                                && ! self . is_under_a_member_moved_as_drawn (standing . node) )
          . collect () )
        . unwrap_or_default ();
      let mut places : Vec<&Place> =
        outside . iter () . map ( |standing| &standing . place ) . collect ();
      places . sort ();
      places . dedup ();
      for place in places {
        let in_the_buffer : Vec<&&Standing> =
          outside . iter () . filter ( |standing| standing . place == *place ) . collect ();
        let in_the_baseline : usize =
          member . places_outside . iter () . filter ( |shown| *shown == place ) . count ();
        if in_the_buffer . len () <= in_the_baseline { continue; }
        let arrival : Option<(Arrival, &Standing)> =
          if in_the_buffer . len () == in_the_baseline + 1 {
            in_the_buffer . iter ()
              . filter_map ( |standing| self . arrivals . get ( &standing . node . id () )
                             . map ( |arrival| (*arrival, **standing) ))
              . min_by_key ( |(arrival, _)| *arrival )
          } else { None };
        match (arrival, place) {
          (Some ((Arrival::Integrated, _)), _) => continue,
          (Some ((arrival, standing)), Place::Under (note)) => {
            edits . push ( MirroredContentEdit::NotIntegrated {
              member   : pid . clone (),
              headline : standing . node . value () . headline_name (),
              title    : self . name_of_node (pid, standing . node . value () . title ()),
              folder   : self . folder_name (&Folder::MirroredContent, note, true),
              why      : if arrival == Arrival::Gone { WhyNotIntegrated::GoneFromTheGraph }
                         else { WhyNotIntegrated::ChangedOnTheWay },
              shown_outside_too : ! member . places_outside . is_empty (), } );
            break; },
          _ => {}, }
        let (kind, note, note_editable) : &(Folder, ID, bool) = member . folders . first ()
          . expect ("a member stands in some folder");
        let standing : &Standing = in_the_buffer . last () . unwrap ();
        edits . push ( MirroredContentEdit::MovedOut {
          member      : pid . clone (),
          headline    : standing . node . value () . headline_name (),
          title       : self . name_of_node (pid, standing . node . value () . title ()),
          folder      : self . folder_name (kind, note, *note_editable),
          now_stands  : self . description_of (place),
          shown_outside_too : ! member . places_outside . is_empty (),
          only_an_occurrence_moves :
            *kind == Folder::MirroredContent && member . integrable_into . is_empty (), } );
        break; }}
    edits }

  /// The first two rules: each folder of the buffer paired with one of
  /// the baseline's under an occurrence of the same note, editable in
  /// both or in neither; the first pairs tried are those that compare
  /// equal, any gesture aside. One error per folder left unpaired, and
  /// the comparison's errors for each pair; and the gestures of the
  /// pairs.
  fn folder_edits (
    &self,
    buffer_folders : &[FolderUnderANote],
    moved_out      : &BTreeSet<ID>,
  ) -> (Vec<MirroredContentEdit>, MirroredContentGestures) {
    let mut edits : Vec<MirroredContentEdit> = Vec::new ();
    let mut gestures : MirroredContentGestures = MirroredContentGestures::default ();
    let mut unpaired_in_the_baseline : Vec<&FolderUnderANote> =
      self . baseline . folders . iter () . collect ();
    let mut unpaired_in_the_buffer : Vec<&FolderUnderANote> = Vec::new ();
    for folder in buffer_folders {
      let equal : Option<(usize, Vec<MemberDeleted>)> =
        unpaired_in_the_baseline . iter () . enumerate () . find_map ( |(at, shown)| {
          if ! same_note (shown, folder) { return None; }
          let (folder_edits, hides) = self . compare_folders (shown, folder, moved_out);
          if folder_edits . is_empty () { Some ((at, hides)) } else { None }} );
      match equal {
        Some ((at, hides)) => {
          unpaired_in_the_baseline . remove (at);
          gestures . hides . extend (hides); },
        None => unpaired_in_the_buffer . push (folder), }}
    for folder in unpaired_in_the_buffer {
      match unpaired_in_the_baseline . iter () . position ( |shown| same_note (shown, folder) ) {
        Some (at) => {
          let shown : &FolderUnderANote = unpaired_in_the_baseline . remove (at);
          let (folder_edits, hides) = self . compare_folders (shown, folder, moved_out);
          edits . extend (folder_edits);
          gestures . hides . extend (hides); },
        None => edits . push ( MirroredContentEdit::FolderNotDrawnThere {
          headline : folder . folder . headline . clone (),
          folder   : self . folder_name (&Folder::MirroredContent, &folder . note,
                                         folder . note_editable ), } ), }}
    (edits, gestures) }

  /// The second rule, for one pair of mirrored-content folders, and
  /// the members it deletes ('MemberDeleted').
  fn compare_folders (
    &self,
    shown    : &FolderUnderANote, // the baseline's
    folder   : &FolderUnderANote, // the buffer's
    moved_out : &BTreeSet<ID>,
  ) -> (Vec<MirroredContentEdit>, Vec<MemberDeleted>) {
    let mut hides : Vec<MemberDeleted> = Vec::new ();
    let edits : Vec<MirroredContentEdit> = self . compare_members (
      &Folder::MirroredContent, folder,
      &shown . folder, &folder . folder,
      &shown . folder, &folder . folder, moved_out, &mut hides );
    (edits, hides) }

  /// Why the save writes nothing of what x hides through the buffer's
  /// occurrence of x that 'folder' stands under, where x is the user's
  /// and that occurrence editable: none when it writes it (its contains
  /// too, as 'saves_its_contains' in
  /// 'server/from_text/file_what_is_written_in.rs' asks).
  fn unwritten (
    &self,
    folder : &FolderUnderANote,
  ) -> Option<NoteUnwritten> {
    if folder . note_deleted { Some (NoteUnwritten::MarkedForDeletion) }
    else if folder . note_in_part { Some (NoteUnwritten::ContentNotSaved) }
    else { None }}

  /// Whether a member deleted from 'folder' hides it from x: the
  /// occurrence of x it stands under is editable, x is the user's, and
  /// the save writes that occurrence's content.
  fn hides_from_its_note (
    &self,
    folder : &FolderUnderANote,
  ) -> bool {
    folder . note_editable
    && self . owner_of (&folder . note) == NoteOwner::Yours
    && self . unwritten (folder) . is_none () }

  /// The direct children of a folder of any of the three kinds,
  /// 'shown' the baseline's and 'folder' the buffer's, paired in any
  /// order; a subfolder with the baseline's of its kind. Each novel
  /// member deleted (gesture 1, 'MemberDeleted') joins 'hides'.
  fn compare_members (
    &self,
    kind          : &Folder,
    under         : &FolderUnderANote, // the buffer's mirrored-content folder, with the occurrence of x it stands under
    shown         : &Subtree,
    folder        : &Subtree,
    whole_shown   : &Subtree, // the baseline's mirrored-content folder: 'shown', or the one holding it
    whole_folder  : &Subtree, // the buffer's mirrored-content folder: 'folder', or the one holding it
    moved_out     : &BTreeSet<ID>,
    hides         : &mut Vec<MemberDeleted>,
  ) -> Vec<MirroredContentEdit> {
    let note : &ID = &under . note; // the folder's viewparent x
    let note_editable : bool = under . note_editable;
    let name : MirroredContentFolderName = self . folder_name (kind, note, note_editable);
    let mut edits : Vec<MirroredContentEdit> = Vec::new ();
    let mut unpaired : Vec<&Subtree> = shown . children . iter () . collect ();
    for child in &folder . children {
      match unpaired . iter () . position ( |then| then . identity == child . identity ) {
        Some (at) => {
          let then : &Subtree = unpaired . remove (at);
          if let Identity::Folder (atom) = child . identity {
            // A subfolder, matched inside its folder with the
            // baseline's of its kind.
            edits . extend ( self . compare_members (
              &subfolder_of_atom (atom), under, then, child,
              whole_shown, whole_folder, moved_out, hides ));
          } else {
            edits . extend ( self . compare_subtrees (
              then, child,
              &Within { folder : name . clone (),
                        holder : None } )); }}
        None if matches! ( child . identity, Identity::Folder (_) ) =>
          edits . push ( MirroredContentEdit::FolderNotDrawnThere {
            headline : child . headline . clone (),
            folder   : self . folder_name (&subfolder_of_identity (&child . identity),
                                           note, note_editable), } ),
        None => edits . push ( MirroredContentEdit::NotDrawnThere {
          headline : child . headline . clone (),
          title    : self . name_of_headline (child),
          folder   : name . clone (), } ), }}
    for then in unpaired {
      let hides_it : bool = // whether deleting it is gesture 1
        *kind == Folder::MirroredContent
        && ! matches! ( then . viewnode . kind, ViewnodeKind::Vognode (Vognode::Ghost (_)) )
        && self . hides_from_its_note (under);
      let deeper : Option<&Subtree> = // a direct member it still stands under, if gesture 1 would read it
        match &then . identity {
          Identity::Node (pid) if hides_it => holder_within (whole_folder, pid),
          _ => None, };
      match &then . identity {
        Identity::Folder (_) =>
          edits . push ( MirroredContentEdit::SubfolderDismissed {
            folder : self . folder_name (&subfolder_of_identity (&then . identity),
                                         note, note_editable), } ),
        Identity::Node (pid) if standings_within (whole_folder, pid)
                                  >= standings_within (whole_shown, pid)
                                || moved_out . contains (pid) =>
          // Another error names it where it stands: deeper in the
          // folder, where it stands once more than the baseline drew
          // it, or outside the folders.
          {},
        Identity::Node (pid) if *kind == Folder::MirroredContent
                                && then . viewnode . is_occurrence ()
                                && self . is_integrated (pid, note) =>
          // Plan 1's gesture: integrated in x.
          {},
        Identity::Node (_) if deeper . is_some () =>
          // Gone from the folder's own members, but still standing
          // under another member, where the baseline drew it too: no
          // deletion (R4). What a containers folder lists names who
          // contains a node, not a member, and is set aside
          // ('holder_within').
          edits . push ( MirroredContentEdit::MemberLeftButStandsDeeper {
            title  : self . name_of_headline (then),
            folder : name . clone (),
            holder : deeper . map ( |holder| self . name_of_headline (holder) )
                     . unwrap_or_default (), } ),
        Identity::Node (pid) if hides_it =>
          // Gesture 1: deleted, so x hides it; but a restricted
          // viewnode's line edits no relationship, and a member whose
          // node left the graph since the draw is not hidden either:
          // the redraw draws the one again and drops the other.
          if then . viewnode . is_occurrence () && self . graph . pid_of (pid) . is_some () {
            hides . push ( MemberDeleted { note   : note . clone (),
                                           member : pid . clone () } ); },
        _ => edits . push ( MirroredContentEdit::MemberLeft {
          title    : self . name_of_headline (then),
          folder   : name . clone (),
          may_move : *kind == Folder::MirroredContent && then . viewnode . is_occurrence (),
          unwritten : if *kind == Folder::MirroredContent && note_editable
                         && self . owner_of (note) == NoteOwner::Yours
                      { self . unwritten (under) } else { None }, } ), }}
    edits }

  /// A viewnode of the baseline in a folder, 'then', and the buffer's
  /// one paired with it, 'now': equal as compared, with the same
  /// children in the same order, each the same subtree.
  fn compare_subtrees (
    &self,
    then   : &Subtree,
    now    : &Subtree,
    within : &Within,
  ) -> Vec<MirroredContentEdit> {
    let within_now : Within = Within {
      // What stands under 'now' is held by the direct member 'now' is,
      // or holds.
      holder : within . holder . clone ()
               . or_else ( || Some ( self . name_of_headline (now) )),
      .. within . clone () };
    let changed = || MirroredContentEdit::Changed {
      headline : now . headline . clone (),
      title    : self . name_of_headline (now),
      holder   : within . holder . clone (),
      folder   : within . folder . clone (),
      detached : is_detached (&then . viewnode, &now . viewnode), };
    let mut edits : Vec<MirroredContentEdit> = Vec::new ();
    let mut used : Vec<bool> = vec! [ false; then . children . len () ];
    let mut kept_in_order : bool = true;
    let mut last_paired : Option<usize> = None;
    for child in &now . children {
      let pair : Option<usize> =
        then . children . iter () . enumerate ()
        . position ( |(at, earlier)| ! used [at] && earlier . identity == child . identity );
      match pair {
        Some (at) => {
          used [at] = true;
          if last_paired . is_some_and ( |last| last > at ) { kept_in_order = false; }
          last_paired = Some (at);
          edits . extend ( self . compare_subtrees (
            &then . children [at], child, &within_now )); },
        None =>
          // A child new here names itself; its parent is not changed
          // for it.
          edits . push ( MirroredContentEdit::NotDrawnThere {
            headline : child . headline . clone (),
            title    : self . name_of_headline (child),
            folder   : within . folder . clone (), } ), }}
    if then . viewnode != now . viewnode
       || ! kept_in_order
       || used . iter () . any ( |paired| ! paired ) {
      edits . insert (0, changed () ); }
    edits }

  /// Whether the buffer shows 'pid' as the one gesture moves it:
  /// directly under the editable occurrence of 'note', as the folder
  /// drew it ('Arrival::Integrated').
  fn is_integrated (
    &self,
    pid  : &ID,
    note : &ID,
  ) -> bool {
    self . standings . get (pid) . is_some_and ( |standings| standings . iter ()
      . any ( |standing| standing . place == Place::Under ( note . clone () )
                         && self . arrivals . get ( &standing . node . id () )
                            == Some (&Arrival::Integrated) )) }

  /// Each standing where the one gesture puts a member, with how it
  /// came there ('arrival_of').
  fn arrivals_in_the_buffer (
    &self,
  ) -> BTreeMap<NodeId, Arrival> {
    let mut arrivals : BTreeMap<NodeId, Arrival> = BTreeMap::new ();
    for (pid, standings) in &self . standings {
      for standing in standings {
        if let Some (arrival) = self . arrival_of (pid, standing) {
          arrivals . insert ( standing . node . id (), arrival ); }}}
    arrivals }

  /// How 'standing', a vognode of 'pid', came to stand where the one
  /// gesture puts it: outside the folders, as an occurrence, directly
  /// under the editable occurrence of a note x whose mirrored-content
  /// folder the baseline showed it in directly. None if it stands
  /// elsewhere.
  fn arrival_of (
    &self,
    pid      : &ID,
    standing : &Standing,
  ) -> Option<Arrival> {
    let Place::Under (note) = &standing . place else { return None; };
    if standing . inside_the_folders
       || ! stands_directly_under_the_editable (self . graph, standing . node, note)
    { return None; }
    let drawn : &Vec<Subtree> =
      self . baseline . members . get (pid) ? . integrable_into . get (note) ?;
    let now : Subtree = subtree_of (self . graph, standing . node);
    let within : Within = Within {
      folder : self . folder_name (&Folder::MirroredContent, note, true),
      holder : None };
    Some (
      if ! drawn . iter () . any ( |then|
             self . compare_subtrees (then, &now, &within) . is_empty () )
      { Arrival::Changed }
      else if self . graph . pid_of (pid) . is_none () { Arrival::Gone }
      else { Arrival::Integrated } ) }

  /// Whether an arrival as the folder drew it ('Arrival::Integrated'
  /// or 'Arrival::Gone') stands above 'node'.
  fn is_under_a_member_moved_as_drawn (
    &self,
    node : NodeRef<Viewnode>,
  ) -> bool {
    node . ancestors () . any ( |ancestor|
      self . arrivals . get ( &ancestor . id () )
      . is_some_and ( |arrival| *arrival != Arrival::Changed )) }

  /// The folder of kind 'kind' under an occurrence of 'note', editable
  /// or not, as its messages name it, with what can be done there
  /// ('MirroredContentFolderName').
  fn folder_name (
    &self,
    kind          : &Folder,
    note          : &ID,
    note_editable : bool,
  ) -> MirroredContentFolderName {
    MirroredContentFolderName {
      kind       : match kind {
        Folder::HiddenMirroredContent => MirroredContentFolderKind::Hidden,
        Folder::IntegratedMirroredContent => MirroredContentFolderKind::KeptElsewhere,
        _ => MirroredContentFolderKind::MirroredContent, },
      note       : self . title_of (note),
      owner      : self . owner_of (note),
      occurrence :
        if note_editable { NoteOccurrence::Editable }
        else { NoteOccurrence::WriteProtected {
                 editable_elsewhere : self . notes_editable_here . contains (note) }}, } }

  fn title_of (
    &self,
    pid : &ID,
  ) -> String {
    title_of_note_under_else_gnid (self . graph, pid, Some (self . restriction)) }

  /// Whose 'note' is: the user's, where an owned skgrepo homes it;
  /// else, if one of his notes follows it, that one's, as the follower guard
  /// asks ('existing_owned_follow_of').
  fn owner_of (
    &self,
    note : &ID,
  ) -> NoteOwner {
    let owned : bool = self . graph . nodes . get ( &self . graph . pid_else_raw_id (note) )
      . is_some_and ( |node| self . config . skgrepo_is_owned (&node . home_skgrepo) );
    if owned { return NoteOwner::Yours; }
    match existing_owned_follow_of (self . config, self . graph, note) {
      Some (follow) => NoteOwner::FollowedByYours ( self . title_of (&follow) ),
      None => NoteOwner::NotYours, }}

  /// What a message calls the node 'pid': the title it reads as under
  /// the save's skgrepo restriction, or 'typed', the headline's, for a
  /// node the graph lacks.
  fn name_of_node (
    &self,
    pid   : &ID,
    typed : &str,
  ) -> String {
    if self . graph . pid_of (pid) . is_some () {
      title_of_note_under_else_gnid (self . graph, pid, Some (self . restriction))
    } else if typed . is_empty () { "(untitled)" . to_string ()
    } else { typed . to_string () }}

  fn name_of_headline (
    &self,
    subtree : &Subtree,
  ) -> String {
    match &subtree . identity {
      Identity::Node (pid) => self . name_of_node (pid, &subtree . headline . title),
      _ if subtree . headline . title . is_empty () => "(untitled)" . to_string (),
      _ => subtree . headline . title . clone (), }}

  /// Where a message says a node stands.
  fn description_of (
    &self,
    place : &Place,
  ) -> String {
    let title = |pid : &ID| -> String {
      title_of_note_under_else_gnid (self . graph, pid, Some (self . restriction)) };
    match place {
      Place::BufferRoot => "at the top level of the buffer" . to_string (),
      Place::Under (pid) => format! ( "under '{}'", title (pid) ),
      Place::InFolder (atom, pid) => format! ( "in a {} under '{}'", atom, title (pid) ),
      Place::Elsewhere => "elsewhere in the buffer" . to_string (), }}
}

/// Whether 'now', the buffer's viewnode, differs from 'then', the
/// baseline's, only by the claim it lost: a detachment (C-c s t).
fn is_detached (
  then : &Viewnode,
  now  : &Viewnode,
) -> bool {
  let claiming = |viewnode : &Viewnode| -> Viewnode {
    let mut claiming : Viewnode = viewnode . clone ();
    claiming . set_claim (true);
    claiming };
  then . claims () == Some (true) && now . claims () == Some (false)
    && claiming (then) == claiming (now) }

/// The pids of the editable occurrences in 'viewforest'.
fn notes_editable_in (
  graph      : &InRustGraph,
  viewforest : &ViewForest,
) -> BTreeSet<ID> {
  viewforest . root () . descendants ()
    . filter_map ( |node| match &node . value () . kind {
      ViewnodeKind::Vognode (Vognode::Occurrence (occurrence))
        if ! occurrence . is_writeProtected () =>
        Some ( graph . pid_else_raw_id (&occurrence . gnid) ),
      _ => None, } )
    . collect () }

/// The buffer's vognodes of each node the baseline shows directly in a
/// folder of any of the three kinds.
fn standings_in<'a> (
  graph      : &InRustGraph,
  viewforest : &'a ViewForest,
  baseline   : &MirroredContentFolders,
) -> BTreeMap<ID, Vec<Standing<'a>>> {
  let mut standings : BTreeMap<ID, Vec<Standing<'a>>> = BTreeMap::new ();
  for node in viewforest . root () . descendants () {
    let Some (pid) : Option<ID> = pid_of_vognode (graph, node)
      else { continue; };
    if ! baseline . members . contains_key (&pid) { continue; }
    standings . entry (pid) . or_default () . push ( Standing {
      node,
      place              : place_of (graph, node),
      inside_the_folders : stands_inside_the_folders (node), } ); }
  standings }

/// How many vognodes of 'pid' stand anywhere under 'subtree'.
fn standings_within (
  subtree : &Subtree,
  pid     : &ID,
) -> usize {
  subtree . children . iter () . map ( |child|
    usize::from ( child . identity == Identity::Node ( pid . clone () ))
    + standings_within (child, pid) )
    . sum () }

/// Whether 'node' stands directly under the editable occurrence of
/// 'note', as an occurrence: where the one gesture puts a member.
fn stands_directly_under_the_editable (
  graph : &InRustGraph,
  node  : NodeRef<Viewnode>,
  note  : &ID,
) -> bool {
  let ViewnodeKind::Vognode (Vognode::Occurrence (_)) =
    &node . value () . kind else { return false; };
  node . parent () . is_some_and ( |parent| match &parent . value () . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (parent)) =>
      ! parent . is_writeProtected ()
      && graph . pid_else_raw_id (&parent . gnid) == *note,
    _ => false, } ) }

/// Whether a folder of any of the three kinds stands above 'node'.
fn stands_inside_the_folders (
  node : NodeRef<Viewnode>,
) -> bool {
  node . ancestors () . any ( |ancestor| matches! (
    &ancestor . value () . kind,
    ViewnodeKind::Folder (folder) if is_a_mirrored_content_folder (folder) )) }

/// Whether 'folder' is the mirrored-content folder or one of its two
/// subfolders.
fn is_a_mirrored_content_folder (
  folder : &Folder,
) -> bool {
  matches! ( folder, Folder::MirroredContent | Folder::HiddenMirroredContent
                     | Folder::IntegratedMirroredContent ) }

/// The subfolder kind a mirrored-content folder's child folder names
/// by its atom ('Identity::Folder'): the folder of what the user keeps
/// elsewhere, else (the validation has refused any other folder there)
/// the folder of what its note hides.
fn subfolder_of_atom (
  atom : &str,
) -> Folder {
  match Folder::from_client_string (atom) {
    Some (Folder::IntegratedMirroredContent) => Folder::IntegratedMirroredContent,
    _ => Folder::HiddenMirroredContent, }}

fn subfolder_of_identity (
  identity : &Identity,
) -> Folder {
  match identity {
    Identity::Folder (atom) => subfolder_of_atom (atom),
    _ => Folder::HiddenMirroredContent, }}

/// The member of the mirrored-content folder 'folder' (or of one of
/// its subfolders) under which 'pid' stands, at any depth, but inside a
/// containers folder, which names a node's containers, not members:
/// where a novel member gone from the folder's own members may still
/// stand, so that its deletion is no deletion (R4).
fn holder_within<'a> (
  folder : &'a Subtree,
  pid    : &ID,
) -> Option<&'a Subtree> {
  fn stands_under (
    subtree : &Subtree,
    pid     : &ID,
  ) -> bool {
    subtree . children . iter () . any ( |child|
      ! is_a_containers_folder (child)
      && ( child . identity == Identity::Node ( pid . clone () )
           || stands_under (child, pid) )) }
  folder . children . iter () . find_map ( |child| match child . identity {
    Identity::Folder (_) => holder_within (child, pid),
    _ if stands_under (child, pid) => Some (child),
    _ => None, } ) }

fn is_a_containers_folder (
  subtree : &Subtree,
) -> bool {
  matches! ( subtree . identity,
             Identity::Folder (atom)
             if Folder::from_client_string (atom) == Some (Folder::Container) ) }

/// The vognode a folder stands under, past any folder between.
fn note_of_folder<'a> (
  folder : NodeRef<'a, Viewnode>,
) -> Option<NodeRef<'a, Viewnode>> {
  folder . ancestors ()
    . find ( |ancestor| matches! ( &ancestor . value () . kind,
                                   ViewnodeKind::Vognode (_) )) }

fn pid_of_vognode (
  graph : &InRustGraph,
  node  : NodeRef<Viewnode>,
) -> Option<ID> {
  match &node . value () . kind {
    ViewnodeKind::Vognode (vognode) => Some ( graph . pid_else_raw_id (vognode . gnid ()) ),
    _ => None, }}

fn place_of (
  graph : &InRustGraph,
  node  : NodeRef<Viewnode>,
) -> Place {
  let Some (parent) : Option<NodeRef<Viewnode>> = node . parent ()
    else { return Place::BufferRoot; };
  match &parent . value () . kind {
    ViewnodeKind::BufferRoot => Place::BufferRoot,
    ViewnodeKind::Vognode (vognode) =>
      Place::Under ( graph . pid_else_raw_id (vognode . gnid ()) ),
    ViewnodeKind::Folder (folder) =>
      match note_of_folder (parent) . and_then ( |note| pid_of_vognode (graph, note) ) {
        Some (pid) => Place::InFolder (folder . repr_in_client (), pid),
        None => Place::Elsewhere, },
    ViewnodeKind::PropertyMember (_) | ViewnodeKind::ChangeViewnode (_)
      | ViewnodeKind::Tombstone => Place::Elsewhere, }}

/// Whether two folders stand under occurrences of one note, editable
/// in both or in neither.
fn same_note (
  shown  : &FolderUnderANote,
  folder : &FolderUnderANote,
) -> bool {
  shown . note == folder . note && shown . note_editable == folder . note_editable }

fn subtree_of (
  graph : &InRustGraph,
  node  : NodeRef<Viewnode>,
) -> Subtree {
  let viewnode : Viewnode = as_compared ( node . value () );
  Subtree {
    identity : match &viewnode . kind {
      ViewnodeKind::Vognode (vognode) =>
        Identity::Node ( graph . pid_else_raw_id (vognode . gnid ()) ),
      ViewnodeKind::Folder (folder) => Identity::Folder ( folder . repr_in_client () ),
      _ => Identity::Other ( viewnode . clone () ), },
    headline : node . value () . headline_name (),
    children : node . children () . map ( |child| subtree_of (graph, child) ) . collect (),
    viewnode, } }

/// 'viewnode' with the four things set aside that write nothing: its
/// fold and focus atoms, which the client writes and the view keeps;
/// its viewnode ID; its stats, which the refresh derives (and the
/// parser leaves at their defaults but for a relRepo it reads, also
/// derived); and its view requests but 'Follow', which only draw, where a
/// follow request makes a clone. Everything else a headline carries
/// stays: its title, body, claim, editability, home skgrepo, edit and
/// relationship requests.
fn as_compared (
  viewnode : &Viewnode,
) -> Viewnode {
  let mut compared : Viewnode = viewnode . clone ();
  compared . foldAndFocus = FoldAndFocus::default ();
  compared . viewnode_id  = None;
  match &mut compared . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) => {
      occurrence . graphStats = GraphnodeStats::default ();
      occurrence . viewStats  = ViewnodeStats::default ();
      occurrence . view_requests . retain ( |request| *request == ViewRequest::Follow ); },
    ViewnodeKind::Vognode (Vognode::GnidOnly (gnid_only)) => {
      gnid_only . relRepo = None;
      gnid_only . warrant = Warrant::ByGraph; },
    ViewnodeKind::Vognode (Vognode::Ghost (ghost)) => {
      ghost . warrant = Warrant::ByGraph; },
    _ => {}, }
  compared }
