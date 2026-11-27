//! What a save accepts in the mirrored-content folder and in the
//! folder of mirrored content its note hides ('docs/glossary.org',
//! "mirrored content"; 'docs/forks.org', "Mirrored content, in one
//! folder"). The save reads nothing from either: it visits both as
//! write-protected folders. One gesture leaves them: a member moved
//! directly under the editable occurrence of the folder's viewparent
//! x, claiming, which x's contents then read as any child of x, so
//! that x contains it. Every other change there is refused before
//! anything is written, judged against the baseline, the text the
//! server last drew for the buffer, which every client sends with a
//! save, parsed by the save's own parser against the same graph
//! ('what_the_baseline_shows'). Three rules:
//! - Every folder of either kind in the buffer matches one the
//!   baseline held: the same kind, under an occurrence of the same
//!   note, editable in both or write-protected in both, the hidden
//!   subfolder inside its folder. Folders under several
//!   write-protected occurrences of one note are matched as a
//!   multiset.
//! - Each matched folder shows what the baseline's showed: the same
//!   direct children in any order (the refresh restores it), each
//!   with the same subtree, children in order, once four things that
//!   write nothing are set aside ('as_compared'). A direct occurrence
//!   member of the mirrored-content folder that the buffer shows
//!   directly under x's editable occurrence may be absent. A folder
//!   the buffer lacks is dismissed, but the hidden subfolder may not
//!   be dismissed alone.
//! - A node the baseline showed directly in either folder stands
//!   outside the two folders only where the baseline also showed it,
//!   or, once, as that gesture. Places are counted per node and place.
//!   The gesture moves the member as the folder drew it, everything
//!   under it alike (which is then counted nowhere), and its note
//!   still in the graph ('Arrival').
//! So whatever the parser makes of an outline edit's stars, a save
//! writes nothing through the folders. And at or under an occurrence of
//! a note whose mirrored-content folder the baseline holds, what the
//! baseline drew write-protected stays write-protected: with its
//! 'writeProtected' mark removed by hand, an occurrence would be read
//! as editable with no body and no content ('TODO/problems.org').

use crate::dbs::in_rust_graph::InRustGraph;
use crate::followed_text::title_of_note_under_else_gnid;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::errors::{
  BufferValidationError, HeadlineName, MirroredContentEdit,
  MirroredContentFolderName, WhyNotIntegrated};
use crate::types::misc::ID;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::{
  FoldAndFocus, GraphnodeStats, ViewRequest, Viewnode, ViewnodeId,
  ViewnodeKind, ViewnodeStats, Vognode, Warrant};

use ego_tree::{NodeId, NodeRef};
use std::collections::{BTreeMap, BTreeSet};
use std::iter;

/// What a viewforest shows of the two folders
/// ('mirrored_content_folders_in'): the baseline's, gathered from the
/// viewforest 'what_the_baseline_shows' parses, and the saved
/// buffer's.
#[derive(Debug, Default)]
pub struct MirroredContentFolders {
  /// Each mirrored-content folder standing under an occurrence, with
  /// its hidden subfolder inside it.
  pub folders : Vec<FolderUnderANote>,
  /// Each node standing directly in a folder of either kind, by pid.
  pub members : BTreeMap<ID, MemberInTheBaseline>,
  /// Where 'folders' is not empty, each node shown as an occurrence,
  /// by pid.
  pub occurrences : BTreeMap<ID, OccurrencesShown>,
  /// The viewnode IDs of the write-protected occurrences within the
  /// note of a mirrored-content folder ('is_within_a_folders_note').
  pub write_protected_within : BTreeSet<ViewnodeId>,
}

impl MirroredContentFolders {
  /// The viewparents of the mirrored-content folders, by pid.
  pub fn notes_of_folders (
    &self,
  ) -> BTreeSet<ID> {
    self . folders . iter () . map ( |folder| folder . note . clone () ) . collect () }
}

/// What a view shows of a node's occurrences.
#[derive(Debug, Clone, Default)]
pub struct OccurrencesShown {
  pub some_editable : bool,
  pub some_within   : bool, // whether one stands within the note of a mirrored-content folder ('is_within_a_folders_note')
}

/// A mirrored-content folder and the occurrence it stands under.
#[derive(Debug, Clone)]
pub struct FolderUnderANote {
  pub note          : ID, // the pid of the occurrence the folder stands under, its viewparent x
  pub note_editable : bool, // whether that occurrence is editable
  pub folder        : Subtree,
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

/// A node the baseline shows directly in a folder of either kind.
#[derive(Debug, Clone, Default)]
pub struct MemberInTheBaseline {
  /// Each folder it stands in directly: its kind, and its viewparent's
  /// pid.
  pub folders : Vec<(Folder, ID)>,
  /// The viewparents of the mirrored-content folders it stands in
  /// directly as an occurrence, the notes it may move under, each with
  /// the member's subtree as each such folder drew it.
  pub integrable_into : BTreeMap<ID, Vec<Subtree>>,
  /// Every place the baseline shows it outside the two folders.
  pub places_outside : Vec<Place>,
}

/// One error per refused change in either folder, or per headline that
/// left one, as the module doc says.
pub fn errors_for_mirrored_content_edits (
  viewforest  : &ViewForest,
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  baseline    : &MirroredContentFolders,
) -> Vec<BufferValidationError> {
  let buffer : MirroredContentFolders =
    // The buffer's folders and members, gathered as the baseline's are.
    mirrored_content_folders_in (graph, viewforest);
  if buffer . folders . is_empty () && baseline . folders . is_empty () {
    return Vec::new (); }
  let mut check : Check = Check {
    graph, restriction, baseline,
    standings : standings_in (graph, viewforest, baseline),
    arrivals  : BTreeMap::new (), };
  let arrivals : BTreeMap<NodeId, Arrival> = check . arrivals_in_the_buffer ();
  check . arrivals = arrivals;
  let made_editable : Vec<MirroredContentEdit> =
    check . occurrences_made_editable_by_their_lines (viewforest);
  let mut edits : Vec<MirroredContentEdit> =
    check . nodes_moved_out_of_the_folders ();
  let moved_out : BTreeSet<ID> =
    edits . iter () . filter_map ( |edit| match edit {
      MirroredContentEdit::MovedOut { member, .. }
        | MirroredContentEdit::NotIntegrated { member, .. } =>
        Some (member . clone ()),
      _ => None, } )
    . collect ();
  edits . extend ( check . folder_edits (&buffer . folders, &moved_out) );
  edits . retain ( |edit|
    // A headline made editable by its line is named for that alone.
    ! edit . headline () . is_some_and ( |headline|
      made_editable . iter () . any ( |made| made . headline () == Some (headline) )));
  let mut errors : Vec<BufferValidationError> = Vec::new ();
  for edit in made_editable . into_iter () . chain (edits) {
    let error : BufferValidationError =
      BufferValidationError::MirroredContentEdit (edit);
    if ! errors . contains (&error) { errors . push (error); }}
  errors }

/// The folders of the two kinds in 'viewforest' and their direct
/// members ('MirroredContentFolders').
pub fn mirrored_content_folders_in (
  graph      : &InRustGraph,
  viewforest : &ViewForest,
) -> MirroredContentFolders {
  let mut gathered : MirroredContentFolders =
    MirroredContentFolders::default ();
  for node in viewforest . root () . descendants () {
    let ViewnodeKind::Folder (kind @ (Folder::MirroredContent
                                      | Folder::HiddenMirroredContent)) =
      &node . value () . kind else { continue; };
    let Some (note) : Option<NodeRef<Viewnode>> =
      note_of_folder (node) else { continue; };
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &note . value () . kind else { continue; };
    let note_pid : ID = graph . pid_else_raw_id (&occurrence . gnid);
    if *kind == Folder::MirroredContent {
      gathered . folders . push ( FolderUnderANote {
        note          : note_pid . clone (),
        note_editable : ! occurrence . is_writeProtected (),
        folder        : subtree_of (graph, node), } ); }
    for child in node . children () {
      let Some (pid) : Option<ID> = pid_of_vognode (graph, child)
        else { continue; };
      let member : &mut MemberInTheBaseline =
        gathered . members . entry (pid) . or_default ();
      member . folders . push (( kind . clone (), note_pid . clone () ));
      if *kind == Folder::MirroredContent && child . value () . is_occurrence () {
        member . integrable_into . entry ( note_pid . clone () ) . or_default ()
          . push ( subtree_of (graph, child) ); }}}
  if gathered . folders . is_empty () { return gathered; }
  let notes : BTreeSet<ID> = gathered . notes_of_folders ();
  for node in viewforest . root () . descendants () {
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &node . value () . kind else { continue; };
    let within : bool = is_within_a_folders_note (graph, node, &notes);
    let shown : &mut OccurrencesShown =
      gathered . occurrences . entry ( graph . pid_else_raw_id (&occurrence . gnid) )
      . or_default ();
    shown . some_editable |= ! occurrence . is_writeProtected ();
    shown . some_within   |= within;
    if within && occurrence . is_writeProtected () {
      if let Some (viewnode_id) = &node . value () . viewnode_id {
        gathered . write_protected_within . insert ( viewnode_id . clone () ); }}}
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
  restriction : &'a SkgrepoRestriction,
  baseline    : &'a MirroredContentFolders,
  standings   : BTreeMap<ID, Vec<Standing<'a>>>, // the buffer's vognodes of each node the baseline shows directly in a folder
  arrivals    : BTreeMap<NodeId, Arrival>, // the standings where the one gesture puts a member ('arrival_of')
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
  /// a folder that stands outside the two folders at a place more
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
              folder   : self . folder_name (&Folder::MirroredContent, note),
              why      : if arrival == Arrival::Gone { WhyNotIntegrated::GoneFromTheGraph }
                         else { WhyNotIntegrated::ChangedOnTheWay }, } );
            break; },
          _ => {}, }
        let (kind, note) : &(Folder, ID) = member . folders . first ()
          . expect ("a member stands in some folder");
        let standing : &Standing = in_the_buffer . last () . unwrap ();
        edits . push ( MirroredContentEdit::MovedOut {
          member      : pid . clone (),
          headline    : standing . node . value () . headline_name (),
          title       : self . name_of_node (pid, standing . node . value () . title ()),
          folder      : self . folder_name (kind, note),
          now_stands  : self . description_of (place),
          shown_outside_too : ! member . places_outside . is_empty (),
          only_an_occurrence_moves :
            *kind == Folder::MirroredContent && member . integrable_into . is_empty (), } );
        break; }}
    edits }

  /// The first two rules: each folder of the buffer paired with one of
  /// the baseline's under an occurrence of the same note, editable in
  /// both or in neither; the first pairs tried are those that compare
  /// equal. One error per folder left unpaired, and the comparison's
  /// errors for each pair.
  fn folder_edits (
    &self,
    buffer_folders : &[FolderUnderANote],
    moved_out      : &BTreeSet<ID>,
  ) -> Vec<MirroredContentEdit> {
    let mut edits : Vec<MirroredContentEdit> = Vec::new ();
    let mut unpaired_in_the_baseline : Vec<&FolderUnderANote> =
      self . baseline . folders . iter () . collect ();
    let mut unpaired_in_the_buffer : Vec<&FolderUnderANote> = Vec::new ();
    for folder in buffer_folders {
      let equal : Option<usize> =
        unpaired_in_the_baseline . iter () . position ( |shown|
          same_note (shown, folder)
          && self . compare_folders (shown, folder, moved_out) . is_empty () );
      match equal {
        Some (at) => { unpaired_in_the_baseline . remove (at); },
        None => unpaired_in_the_buffer . push (folder), }}
    for folder in unpaired_in_the_buffer {
      match unpaired_in_the_baseline . iter () . position ( |shown| same_note (shown, folder) ) {
        Some (at) => {
          let shown : &FolderUnderANote = unpaired_in_the_baseline . remove (at);
          edits . extend ( self . compare_folders (shown, folder, moved_out) ); },
        None => edits . push ( MirroredContentEdit::FolderNotDrawnThere {
          headline : folder . folder . headline . clone (),
          folder   : self . folder_name (&Folder::MirroredContent, &folder . note), } ), }}
    edits }

  /// The second rule, for one pair of mirrored-content folders.
  fn compare_folders (
    &self,
    shown    : &FolderUnderANote, // the baseline's
    folder   : &FolderUnderANote, // the buffer's
    moved_out : &BTreeSet<ID>,
  ) -> Vec<MirroredContentEdit> {
    self . compare_members (
      &Folder::MirroredContent, &folder . note,
      &shown . folder, &folder . folder,
      &shown . folder, &folder . folder, moved_out ) }

  /// The direct children of a folder of either kind, 'shown' the
  /// baseline's and 'folder' the buffer's, paired in any order.
  fn compare_members (
    &self,
    kind          : &Folder,
    note          : &ID, // the folder's viewparent x
    shown         : &Subtree,
    folder        : &Subtree,
    whole_shown   : &Subtree, // the baseline's mirrored-content folder: 'shown', or the one holding it
    whole_folder  : &Subtree, // the buffer's mirrored-content folder: 'folder', or the one holding it
    moved_out     : &BTreeSet<ID>,
  ) -> Vec<MirroredContentEdit> {
    let name : MirroredContentFolderName = self . folder_name (kind, note);
    let mut edits : Vec<MirroredContentEdit> = Vec::new ();
    let mut unpaired : Vec<&Subtree> = shown . children . iter () . collect ();
    for child in &folder . children {
      match unpaired . iter () . position ( |then| then . identity == child . identity ) {
        Some (at) => {
          let then : &Subtree = unpaired . remove (at);
          if let Identity::Folder (_) = child . identity {
            // The hidden subfolder, matched inside its folder.
            edits . extend ( self . compare_members (
              &Folder::HiddenMirroredContent, note, then, child,
              whole_shown, whole_folder, moved_out ));
          } else {
            edits . extend ( self . compare_subtrees (
              then, child,
              &Within { folder : name . clone (),
                        holder : None } )); }}
        None if matches! ( child . identity, Identity::Folder (_) ) =>
          edits . push ( MirroredContentEdit::FolderNotDrawnThere {
            headline : child . headline . clone (),
            folder   : self . folder_name (&Folder::HiddenMirroredContent, note), } ),
        None => edits . push ( MirroredContentEdit::NotDrawnThere {
          headline : child . headline . clone (),
          title    : self . name_of_headline (child),
          folder   : name . clone (), } ), }}
    for then in unpaired {
      match &then . identity {
        Identity::Folder (_) =>
          edits . push ( MirroredContentEdit::HiddenSubfolderDismissed {
            folder : self . folder_name (&Folder::HiddenMirroredContent, note), } ),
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
          // The one gesture.
          {},
        _ => edits . push ( MirroredContentEdit::MemberLeft {
          title    : self . name_of_headline (then),
          folder   : name . clone (),
          may_move : *kind == Folder::MirroredContent && then . viewnode . is_occurrence (), } ), }}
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
      folder   : within . folder . clone (), };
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
      folder : self . folder_name (&Folder::MirroredContent, note),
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

  /// One error per editable occurrence of the buffer that the baseline
  /// drew write-protected within the note of a mirrored-content folder
  /// ('is_within_a_folders_note'): the baseline's occurrence of its
  /// viewnode ID was write-protected there; or the baseline drew its
  /// node write-protected only, and within such a note, or the
  /// occurrence stands within one now. Only its 'writeProtected' mark
  /// removed by hand makes it so: asked for (C-c s e), it stays
  /// write-protected until the redraw.
  fn occurrences_made_editable_by_their_lines (
    &self,
    viewforest : &ViewForest,
  ) -> Vec<MirroredContentEdit> {
    let notes : BTreeSet<ID> = self . baseline . notes_of_folders ();
    let mut edits : Vec<MirroredContentEdit> = Vec::new ();
    for node in viewforest . root () . descendants () {
      let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
        &node . value () . kind else { continue; };
      if occurrence . is_writeProtected () { continue; }
      let pid : ID = self . graph . pid_else_raw_id (&occurrence . gnid);
      let drawn_write_protected_there : bool =
        node . value () . viewnode_id . as_ref () . is_some_and (
          |viewnode_id| self . baseline . write_protected_within . contains (viewnode_id) );
      let drawn_only_write_protected : bool =
        self . baseline . occurrences . get (&pid) . is_some_and ( |shown|
          ! shown . some_editable
          && ( shown . some_within || is_within_a_folders_note (self . graph, node, &notes) ));
      if drawn_write_protected_there || drawn_only_write_protected {
        edits . push ( MirroredContentEdit::MadeEditableByItsLine {
          headline : node . value () . headline_name (),
          title    : self . name_of_node (&pid, &occurrence . title), } ); }}
    edits }

  fn folder_name (
    &self,
    kind : &Folder,
    note : &ID,
  ) -> MirroredContentFolderName {
    MirroredContentFolderName {
      hidden : *kind == Folder::HiddenMirroredContent,
      note   : title_of_note_under_else_gnid (self . graph, note, Some (self . restriction)), } }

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

/// The buffer's vognodes of each node the baseline shows directly in a
/// folder of either kind.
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

/// Whether 'node' is, or stands under, an occurrence of one of 'notes':
/// within the note of a mirrored-content folder, the forks folder
/// beside it and every repeat of that note included.
fn is_within_a_folders_note (
  graph : &InRustGraph,
  node  : NodeRef<Viewnode>,
  notes : &BTreeSet<ID>, // the viewparents of the view's mirrored-content folders
) -> bool {
  iter::once (node) . chain ( node . ancestors () ) . any ( |vognode|
    match &vognode . value () . kind {
      ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
        notes . contains ( &graph . pid_else_raw_id (&occurrence . gnid) ),
      _ => false, } ) }

/// Whether a folder of either kind stands above 'node'.
fn stands_inside_the_folders (
  node : NodeRef<Viewnode>,
) -> bool {
  node . ancestors () . any ( |ancestor| matches! (
    &ancestor . value () . kind,
    ViewnodeKind::Folder (Folder::MirroredContent | Folder::HiddenMirroredContent) )) }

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
/// derived); and its view requests but 'Fork', which only draw, where a
/// fork request makes a clone. Everything else a headline carries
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
      occurrence . view_requests . retain ( |request| *request == ViewRequest::Fork ); },
    ViewnodeKind::Vognode (Vognode::GnidOnly (gnid_only)) => {
      gnid_only . relRepo = None;
      gnid_only . warrant = Warrant::ByGraph; },
    ViewnodeKind::Vognode (Vognode::Ghost (ghost)) => {
      ghost . warrant = Warrant::ByGraph; },
    _ => {}, }
  compared }
