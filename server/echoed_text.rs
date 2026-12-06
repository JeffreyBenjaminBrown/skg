//! What a note reads as, and the save's echoed-text step
//! ('docs/glossary.org', "follows, echoed field, echoing follower,
//! kept, unreachable-text placeholder" and "echoed text,
//! unreachable, the echoed-text step"; 'docs/follows.org', "A follower
//! that has not changed its text").
//! .
//! A note that echoes its title or body stores no text for it: the
//! graph holds the unreachable-text placeholder for an echoed title
//! and no body for an echoed body. 'text_of_note_under' says what each
//! field reads as under a skgrepo restriction: a kept field, its stored
//! text; a followed one, what the note's first followee reads as, to the
//! end of the follow chain. It is for text that leaves the server (a
//! message, a view, an export), never for a value written to a file or
//! put into the graph or the search index.
//! .
//! 'settle_echoed_fields' is the echoed-text step of a save: for
//! each Save whose title and body came from the buffer, whether each
//! field the graph has its note following stays followed or becomes
//! kept.

use crate::consts::UNREACHABLE_ECHOED_TITLE;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::save_staleness::OccurrenceInTheBaseline;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::{ID, RelPartner};
use crate::types::nodes::complete::{
  EchoedField, EchoedFields, Graphnode, strip_trailing_whitespace_from_body};
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::save::{NodeInstruction, SaveNode};

use std::collections::{BTreeMap, HashMap, HashSet};

/// What one field of a note reads as ('text_of_note_under').
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FieldAsItReads<T> {
  /// The note's stored text where it keeps the field; else the
  /// echoed text; or, unreachable, the unreachable-text placeholder
  /// (a title) or no body.
  pub text        : T,
  pub followed    : bool,
  pub unreachable : bool,
  /// The pids of the notes read through, first followee first: empty for
  /// a kept field. An unreachable field lists those read before the
  /// follow chain ended, dangled, looped or met a note kept out.
  pub follow_chain  : Vec<ID>,
}

/// What a note's title and body read as ('text_of_note_under').
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NoteAsItReads {
  pub title : FieldAsItReads<String>,
  pub body  : FieldAsItReads<Option<String>>,
}

impl NoteAsItReads {
  /// Every pid either field read through, each once, the title's first.
  pub fn pids_read_through (
    &self,
  ) -> Vec<ID> {
    let mut seen : HashSet<&ID> = HashSet::new ();
    self . title . follow_chain . iter ()
      . chain ( self . body . follow_chain . iter () )
      . filter ( |pid| seen . insert (pid) )
      . cloned ()
      . collect () }}

/// What the note 'gnid' names reads as under 'restriction' (the
/// connection's, an export's, or None for no restriction); None when
/// the graph lacks it. For each field:
/// - a field the note keeps reads as its stored text;
/// - an echoed field reads as its first followee under 'restriction'
///   reads: the first member of its 'follows' list whose record the
///   restriction shows. The text is unreachable when there is no such
///   record, when that member names no note of the graph, when the
///   restriction keeps that note out, or when the follow chain already
///   passed through it (a loop); such a followee is never skipped for
///   the next one.
/// An unreachable title reads as the unreachable-text placeholder, an
/// unreachable body as no body.
pub fn text_of_note_under (
  graph       : &InRustGraph,
  gnid        : &ID,
  restriction : Option<&SkgrepoRestriction>,
) -> Option<NoteAsItReads> {
  let note : Graphnode = graphnode_from_graph (graph, gnid) ?;
  let mut note_named = |gnid : &ID| -> Option<Graphnode> {
    graphnode_from_graph (graph, gnid) };
  Some ( NoteAsItReads {
    title : title_as_it_reads (&note, restriction, &mut note_named),
    body  : body_as_it_reads  (&note, restriction, &mut note_named), } ) }

/// The title the note 'gnid' names reads as under 'restriction'
/// ('text_of_note_under'); None when the graph lacks it.
pub fn title_of_note_under (
  graph       : &InRustGraph,
  gnid        : &ID,
  restriction : Option<&SkgrepoRestriction>,
) -> Option<String> {
  let pid : ID = graph . pid_of (gnid) ?;
  let node = graph . get (&pid) ?;
  if ! node . echoed_fields . title {
    return Some ( node . title . clone () ); }
  text_of_note_under (graph, &pid, restriction)
    . map ( |note| note . title . text ) }

/// What a message calls the note 'gnid': the title it reads as under
/// 'restriction', else 'gnid' itself where the graph lacks it.
pub fn title_of_note_under_else_gnid (
  graph       : &InRustGraph,
  gnid        : &ID,
  restriction : Option<&SkgrepoRestriction>,
) -> String {
  title_of_note_under (graph, gnid, restriction)
    . unwrap_or_else ( || gnid . to_string () ) }

/// The title and body 'node' reads as under 'restriction'
/// ('text_of_note_under'), as a view draws them: its stored text where
/// it echoes neither field, read without walking anything.
pub fn title_and_body_of_note_under (
  graph       : &InRustGraph,
  node        : &GraphnodeInRust,
  restriction : Option<&SkgrepoRestriction>,
) -> (String, Option<String>) {
  if node . echoed_fields . is_none () {
    return ( node . title . clone (), node . body . clone () ); }
  match text_of_note_under (graph, &node . pid, restriction) {
    Some (note) => ( note . title . text, note . body . text ),
    None => ( node . title . clone (), node . body . clone () ), }}

/// The pids whose stored text the note 'gnid' names reads through its
/// follow chains under 'restriction' ('NoteAsItReads::pids_read_through'):
/// none for a note that echoes no field, or that the graph lacks.
pub fn pids_a_note_reads_through (
  graph       : &InRustGraph,
  gnid        : &ID,
  restriction : Option<&SkgrepoRestriction>,
) -> Vec<ID> {
  let echoes_a_field : bool =
    graph . pid_of (gnid) . and_then ( |pid| graph . get (&pid) )
    . is_some_and ( |node| ! node . echoed_fields . is_none () );
  if ! echoes_a_field { return Vec::new (); }
  text_of_note_under (graph, gnid, restriction)
    . map ( |note| note . pids_read_through () )
    . unwrap_or_default () }

/// Each note of 'graph' that echoes a field and whose follow chain,
/// under no restriction, passes through a pid of 'pids': the notes
/// whose echoed text a change of those pids may change. A note that
/// echoes nothing is never among them.
pub fn notes_reading_through_any_of (
  graph : &InRustGraph,
  pids  : &HashSet<ID>,
) -> HashSet<ID> {
  graph . nodes . values ()
    . filter ( |node| ! node . echoed_fields . is_none () )
    . filter ( |node| pids_a_note_reads_through (graph, &node . pid, None)
                      . iter () . any ( |pid| pids . contains (pid) ))
    . map ( |node| node . pid . clone () )
    . collect () }

/// 'body' as a view drawn from it reads it back: without the trailing
/// whitespace the parser trims ('strip_trailing_whitespace_from_body'),
/// and none where nothing is left. Bodies are compared so.
pub fn body_as_a_view_reads_it_back (
  body : Option<&str>,
) -> Option<String> {
  body . map (strip_trailing_whitespace_from_body)
    . filter ( |body| ! body . is_empty () ) }

fn title_as_it_reads<F> (
  note        : &Graphnode,
  restriction : Option<&SkgrepoRestriction>,
  note_named  : &mut F,
) -> FieldAsItReads<String>
where F : FnMut (&ID) -> Option<Graphnode> {
  let (source, follow_chain) : (Option<Graphnode>, Vec<ID>) =
    note_whose_text_a_field_reads (
      note, EchoedField::Title, restriction, note_named );
  FieldAsItReads {
    text        : source . as_ref ()
                  . map ( |source| source . title . clone () )
                  . unwrap_or_else ( || UNREACHABLE_ECHOED_TITLE . to_string () ),
    followed    : note . echoed_fields . title,
    unreachable : source . is_none (),
    follow_chain, } }

fn body_as_it_reads<F> (
  note        : &Graphnode,
  restriction : Option<&SkgrepoRestriction>,
  note_named  : &mut F,
) -> FieldAsItReads<Option<String>>
where F : FnMut (&ID) -> Option<Graphnode> {
  let (source, follow_chain) : (Option<Graphnode>, Vec<ID>) =
    note_whose_text_a_field_reads (
      note, EchoedField::Body, restriction, note_named );
  FieldAsItReads {
    text        : source . as_ref () . and_then ( |source| source . body . clone () ),
    followed    : note . echoed_fields . body,
    unreachable : source . is_none (),
    follow_chain, } }

/// The note whose stored text 'field' of 'note' reads under
/// 'restriction', else None (unreachable), and the pids read through
/// to it. 'note_named' answers each followee's gnid with the note as the
/// reader sees it, by its pid. 'note' itself, where it keeps the field.
fn note_whose_text_a_field_reads<F> (
  note        : &Graphnode,
  field       : EchoedField,
  restriction : Option<&SkgrepoRestriction>,
  note_named  : &mut F,
) -> (Option<Graphnode>, Vec<ID>)
where F : FnMut (&ID) -> Option<Graphnode> {
  let mut visited : HashSet<ID> = HashSet::from ([ note . pid . clone () ]);
  let mut follow_chain : Vec<ID> = Vec::new ();
  let mut reader : Graphnode = note . clone ();
  while reader . echoed_fields . includes (field) {
    let Some (followee) : Option<Graphnode> =
      first_followee_under (&reader, restriction, note_named)
      . filter ( |followee| visited . insert ( followee . pid . clone () ))
      else { return (None, follow_chain); };
    follow_chain . push ( followee . pid . clone () );
    reader = followee; }
  (Some (reader), follow_chain) }

/// The first member of 'note''s 'follows' list whose record
/// 'restriction' shows, as 'note_named' reads it; None when there is
/// no such record, when it names no note, or when 'restriction' keeps
/// that note out.
fn first_followee_under<F> (
  note        : &Graphnode,
  restriction : Option<&SkgrepoRestriction>,
  note_named  : &mut F,
) -> Option<Graphnode>
where F : FnMut (&ID) -> Option<Graphnode> {
  let record : &RelPartner<ID> =
    note . follows . or_default () . iter ()
    . find ( |record| restriction . map_or ( true, |restriction|
      SkgrepoRestriction::record_is_visible (restriction, &record . relRepo) )) ?;
  note_named (&record . member)
    . filter ( |followee| restriction . map_or ( true, |restriction|
      ! SkgrepoRestriction::node_is_restricted (restriction, &followee . home_skgrepo) )) }

/// The echoed-text step ('docs/follows.org', "A follower that has not
/// changed its text"), on the Saves of a save, supplemented, before
/// the noop filter. 'from_the_buffer' says, for each instruction, in
/// order, whether it is a Save whose title and body came from the
/// buffer; the step settles those only, and leaves every other Save
/// (one seeded from the graph, 'graph_save_from_graphnode') with the
/// graph's 'echoed_fields' and stored text, as supplementation left
/// it. For a settled Save of a note X the graph has, and each field f
/// the graph has X following, with B the buffer's text for f, D the
/// text the baseline drew for f on an editable occurrence of X
/// ('baseline_occurrences'), and F what f would read as if X followed
/// it ('text_f_would_read_as'): f stays followed when B equals D or F,
/// and becomes kept, holding B, otherwise. A field X keeps stays kept,
/// and a note the graph lacks keeps its text.
pub fn settle_echoed_fields (
  instructions         : Vec<NodeInstruction>,
  from_the_buffer      : &[bool],
  graph                : &InRustGraph,
  restriction          : &SkgrepoRestriction, // the save's
  baseline_occurrences : &BTreeMap<ID, Vec<OccurrenceInTheBaseline>>, // by pid
) -> Vec<NodeInstruction> {
  let settled_by_this_step : Vec<usize> =
    instructions . iter () . zip (from_the_buffer) . enumerate ()
    . filter ( |(_, (instruction, from_buffer))|
               **from_buffer
               && matches! ( instruction, NodeInstruction::Save (_) ))
    . map ( |(at, _)| at )
    . collect ();
  let buffer_save_of : HashMap<ID, usize> = {
    // The first such Save of each pid.
    let mut buffer_save_of : HashMap<ID, usize> = HashMap::new ();
    for at in &settled_by_this_step {
      if let NodeInstruction::Save (SaveNode (node)) = &instructions [*at] {
        buffer_save_of . entry ( node . pid . clone () ) . or_insert (*at); }}
    buffer_save_of };
  let mut step : EchoedTextStep = EchoedTextStep {
    graph, restriction, baseline_occurrences,
    instructions, buffer_save_of,
    settling : HashMap::new (), };
  for at in settled_by_this_step {
    step . settle (at); }
  step . instructions }

/// The state of 'settle_echoed_fields'.
struct EchoedTextStep<'a> {
  graph                : &'a InRustGraph,
  restriction          : &'a SkgrepoRestriction,
  baseline_occurrences : &'a BTreeMap<ID, Vec<OccurrenceInTheBaseline>>,
  instructions         : Vec<NodeInstruction>,
  buffer_save_of       : HashMap<ID, usize>, // pid -> the first Save from the buffer of it, in 'instructions'
  settling             : HashMap<usize, Settling>, // by position in 'instructions'
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Settling { InProgress, Settled }

impl EchoedTextStep<'_> {
  /// Settle the Save at 'at', once. The followees on its follow chain that
  /// this step settles are settled first, as 'text_f_would_read_as'
  /// reaches them.
  fn settle (
    &mut self,
    at : usize,
  ) {
    if self . settling . contains_key (&at) { return; }
    let echoed_in_graph : EchoedFields = match &self . instructions [at] {
      NodeInstruction::Save (SaveNode (node)) =>
        self . graph . pid_of (&node . pid)
        . and_then ( |pid| self . graph . get (&pid) )
        . map ( |in_graph| in_graph . echoed_fields )
        . unwrap_or_default (), // A note the save creates keeps its text.
      NodeInstruction::Delete (_) => EchoedFields::default (), };
    if echoed_in_graph . is_none () { // A field the note keeps stays kept.
      self . settling . insert (at, Settling::Settled);
      return; }
    let NodeInstruction::Save (SaveNode (from_buffer)) = self . instructions [at] . clone ()
      else { return; }; // a Delete, which echoes nothing, was settled above
    self . settling . insert (at, Settling::InProgress);
    let mut settled : Graphnode = from_buffer . clone ();
    for field in [EchoedField::Title, EchoedField::Body] {
      if ! echoed_in_graph . includes (field) { continue; }
      let stays_echoed : bool =
        self . buffer_shows_what_was_drawn (&from_buffer, field)
        || self . buffer_shows_what_it_would_read_as (&from_buffer, field);
      settled = if stays_echoed { with_field_echoed (settled, field) }
                else              { with_field_kept     (settled, field) }; }
    self . instructions [at] = NodeInstruction::Save (SaveNode (settled));
    self . settling . insert (at, Settling::Settled); }

  /// Whether the buffer's text for 'field' of 'from_buffer' (B) is
  /// what the baseline drew for it on an editable occurrence (D).
  fn buffer_shows_what_was_drawn (
    &self,
    from_buffer : &Graphnode,
    field       : EchoedField,
  ) -> bool {
    self . baseline_occurrences . get (&from_buffer . pid)
      . map ( |occurrences| occurrences . iter ()
              . filter ( |occurrence| occurrence . editable )
              . any ( |drawn| match field {
                EchoedField::Title => drawn . title == from_buffer . title,
                EchoedField::Body  =>
                  body_as_a_view_reads_it_back ( drawn . body . as_deref () )
                  == body_as_a_view_reads_it_back ( from_buffer . body . as_deref () ), } ))
      . unwrap_or (false) }

  /// Whether the buffer's text for 'field' of 'from_buffer' (B) is
  /// what the field would read as if the note followed it (F).
  fn buffer_shows_what_it_would_read_as (
    &mut self,
    from_buffer : &Graphnode,
    field       : EchoedField,
  ) -> bool {
    let would_read : Option<Graphnode> =
      self . text_f_would_read_as (from_buffer, field);
    match field {
      EchoedField::Title =>
        from_buffer . title
        == would_read . map ( |source| source . title )
           . unwrap_or_else ( || UNREACHABLE_ECHOED_TITLE . to_string () ),
      EchoedField::Body =>
        body_as_a_view_reads_it_back ( from_buffer . body . as_deref () )
        == body_as_a_view_reads_it_back (
             would_read . as_ref () . and_then ( |source| source . body . as_deref () )), }}

  /// F of the echoed-text step: the note whose stored text 'field'
  /// of 'node' would read if 'node' followed it, under the save's
  /// restriction, through 'node''s 'follows' list as the save leaves it,
  /// each note on the follow chain as this save leaves it
  /// ('note_as_this_save_leaves_it'); None where that text is
  /// unreachable.
  fn text_f_would_read_as (
    &mut self,
    node  : &Graphnode,
    field : EchoedField,
  ) -> Option<Graphnode> {
    let as_if_following : Graphnode = {
      let mut as_if_following : Graphnode = node . clone ();
      match field {
        EchoedField::Title => as_if_following . echoed_fields . title = true,
        EchoedField::Body  => as_if_following . echoed_fields . body  = true, }
      as_if_following };
    let restriction : &SkgrepoRestriction = self . restriction;
    let mut note_named = |gnid : &ID| -> Option<Graphnode> {
      self . note_as_this_save_leaves_it (gnid) };
    note_whose_text_a_field_reads (
      &as_if_following, field, Some (restriction), &mut note_named )
      . 0 }

  /// The note 'gnid' names as this save leaves it: a note with a Save
  /// from the buffer, as this step settles it (settling it now, if it
  /// is not yet); one this step is still settling, where Saves follow
  /// each other in a loop, and any other, as the graph has it.
  fn note_as_this_save_leaves_it (
    &mut self,
    gnid : &ID,
  ) -> Option<Graphnode> {
    let pid : ID = self . graph . pid_else_raw_id (gnid);
    let Some (at) : Option<usize> = self . buffer_save_of . get (&pid) . copied ()
      else { return graphnode_from_graph (self . graph, &pid); };
    self . settle (at);
    match ( self . settling . get (&at), &self . instructions [at] ) {
      ( Some (Settling::Settled), NodeInstruction::Save (SaveNode (node)) ) =>
        Some ( node . clone () ),
      _ => graphnode_from_graph (self . graph, &pid), }}
}

/// 'node' following 'field': it holds the unreachable-text placeholder
/// for an echoed title, and no body for an echoed body.
fn with_field_echoed (
  mut node : Graphnode,
  field    : EchoedField,
) -> Graphnode {
  match field {
    EchoedField::Title => {
      node . echoed_fields . title = true;
      node . title = UNREACHABLE_ECHOED_TITLE . to_string (); },
    EchoedField::Body => {
      node . echoed_fields . body = true;
      node . body = None; }, }
  node }

/// 'node' keeping 'field', holding the text it holds.
fn with_field_kept (
  mut node : Graphnode,
  field    : EchoedField,
) -> Graphnode {
  match field {
    EchoedField::Title => node . echoed_fields . title = false,
    EchoedField::Body  => node . echoed_fields . body  = false, }
  node }
