//! What a note reads as, and the save's followed-text step
//! ('docs/glossary.org', "follows, followed field, following fork,
//! kept, unreachable-text placeholder" and "followed text,
//! unreachable, the followed-text step"; 'docs/forks.org', "A fork
//! that has not changed its text").
//! .
//! A note that follows its title or body stores no text for it: the
//! graph holds the unreachable-text placeholder for a followed title
//! and no body for a followed body. 'text_of_note_under' says what each
//! field reads as under a skgrepo restriction: a kept field, its stored
//! text; a followed one, what the note's first forkee reads as, to the
//! end of the fork chain. It is for text that leaves the server (a
//! message, a view, an export), never for a value written to a file or
//! put into the graph or the search index.
//! .
//! 'settle_followed_fields' is the followed-text step of a save: for
//! each Save whose title and body came from the buffer, whether each
//! field the graph has its note following stays followed or becomes
//! kept.

use crate::consts::UNREACHABLE_FOLLOWED_TITLE;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::save_staleness::OccurrenceInTheBaseline;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::{ID, RelPartner};
use crate::types::nodes::complete::{
  FollowedField, FollowedFields, Graphnode, strip_trailing_whitespace_from_body};
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::save::{NodeInstruction, SaveNode};

use std::collections::{BTreeMap, HashMap, HashSet};

/// What one field of a note reads as ('text_of_note_under').
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FieldAsItReads<T> {
  /// The note's stored text where it keeps the field; else the
  /// followed text; or, unreachable, the unreachable-text placeholder
  /// (a title) or no body.
  pub text        : T,
  pub followed    : bool,
  pub unreachable : bool,
  /// The pids of the notes read through, first forkee first: empty for
  /// a kept field. An unreachable field lists those read before the
  /// fork chain ended, dangled, looped or met a note kept out.
  pub fork_chain  : Vec<ID>,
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
    self . title . fork_chain . iter ()
      . chain ( self . body . fork_chain . iter () )
      . filter ( |pid| seen . insert (pid) )
      . cloned ()
      . collect () }}

/// What the note 'gnid' names reads as under 'restriction' (the
/// connection's, an export's, or None for no restriction); None when
/// the graph lacks it. For each field:
/// - a field the note keeps reads as its stored text;
/// - a followed field reads as its first forkee under 'restriction'
///   reads: the first member of its 'forks' list whose record the
///   restriction shows. The text is unreachable when there is no such
///   record, when that member names no note of the graph, when the
///   restriction keeps that note out, or when the fork chain already
///   passed through it (a loop); such a forkee is never skipped for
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
  if ! node . followed_fields . title {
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
/// it follows neither field, read without walking anything.
pub fn title_and_body_of_note_under (
  graph       : &InRustGraph,
  node        : &GraphnodeInRust,
  restriction : Option<&SkgrepoRestriction>,
) -> (String, Option<String>) {
  if node . followed_fields . is_none () {
    return ( node . title . clone (), node . body . clone () ); }
  match text_of_note_under (graph, &node . pid, restriction) {
    Some (note) => ( note . title . text, note . body . text ),
    None => ( node . title . clone (), node . body . clone () ), }}

/// The pids whose stored text the note 'gnid' names reads through its
/// fork chains under 'restriction' ('NoteAsItReads::pids_read_through'):
/// none for a note that follows no field, or that the graph lacks.
pub fn pids_a_note_reads_through (
  graph       : &InRustGraph,
  gnid        : &ID,
  restriction : Option<&SkgrepoRestriction>,
) -> Vec<ID> {
  let follows_a_field : bool =
    graph . pid_of (gnid) . and_then ( |pid| graph . get (&pid) )
    . is_some_and ( |node| ! node . followed_fields . is_none () );
  if ! follows_a_field { return Vec::new (); }
  text_of_note_under (graph, gnid, restriction)
    . map ( |note| note . pids_read_through () )
    . unwrap_or_default () }

/// Each note of 'graph' that follows a field and whose fork chain,
/// under no restriction, passes through a pid of 'pids': the notes
/// whose followed text a change of those pids may change. A note that
/// follows nothing is never among them.
pub fn notes_reading_through_any_of (
  graph : &InRustGraph,
  pids  : &HashSet<ID>,
) -> HashSet<ID> {
  graph . nodes . values ()
    . filter ( |node| ! node . followed_fields . is_none () )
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
  let (source, fork_chain) : (Option<Graphnode>, Vec<ID>) =
    note_whose_text_a_field_reads (
      note, FollowedField::Title, restriction, note_named );
  FieldAsItReads {
    text        : source . as_ref ()
                  . map ( |source| source . title . clone () )
                  . unwrap_or_else ( || UNREACHABLE_FOLLOWED_TITLE . to_string () ),
    followed    : note . followed_fields . title,
    unreachable : source . is_none (),
    fork_chain, } }

fn body_as_it_reads<F> (
  note        : &Graphnode,
  restriction : Option<&SkgrepoRestriction>,
  note_named  : &mut F,
) -> FieldAsItReads<Option<String>>
where F : FnMut (&ID) -> Option<Graphnode> {
  let (source, fork_chain) : (Option<Graphnode>, Vec<ID>) =
    note_whose_text_a_field_reads (
      note, FollowedField::Body, restriction, note_named );
  FieldAsItReads {
    text        : source . as_ref () . and_then ( |source| source . body . clone () ),
    followed    : note . followed_fields . body,
    unreachable : source . is_none (),
    fork_chain, } }

/// The note whose stored text 'field' of 'note' reads under
/// 'restriction', else None (unreachable), and the pids read through
/// to it. 'note_named' answers each forkee's gnid with the note as the
/// reader sees it, by its pid. 'note' itself, where it keeps the field.
fn note_whose_text_a_field_reads<F> (
  note        : &Graphnode,
  field       : FollowedField,
  restriction : Option<&SkgrepoRestriction>,
  note_named  : &mut F,
) -> (Option<Graphnode>, Vec<ID>)
where F : FnMut (&ID) -> Option<Graphnode> {
  let mut visited : HashSet<ID> = HashSet::from ([ note . pid . clone () ]);
  let mut fork_chain : Vec<ID> = Vec::new ();
  let mut reader : Graphnode = note . clone ();
  while reader . followed_fields . includes (field) {
    let Some (forkee) : Option<Graphnode> =
      first_forkee_under (&reader, restriction, note_named)
      . filter ( |forkee| visited . insert ( forkee . pid . clone () ))
      else { return (None, fork_chain); };
    fork_chain . push ( forkee . pid . clone () );
    reader = forkee; }
  (Some (reader), fork_chain) }

/// The first member of 'note''s 'forks' list whose record
/// 'restriction' shows, as 'note_named' reads it; None when there is
/// no such record, when it names no note, or when 'restriction' keeps
/// that note out.
fn first_forkee_under<F> (
  note        : &Graphnode,
  restriction : Option<&SkgrepoRestriction>,
  note_named  : &mut F,
) -> Option<Graphnode>
where F : FnMut (&ID) -> Option<Graphnode> {
  let record : &RelPartner<ID> =
    note . forks . or_default () . iter ()
    . find ( |record| restriction . map_or ( true, |restriction|
      SkgrepoRestriction::record_is_visible (restriction, &record . relRepo) )) ?;
  note_named (&record . member)
    . filter ( |forkee| restriction . map_or ( true, |restriction|
      ! SkgrepoRestriction::node_is_restricted (restriction, &forkee . home_skgrepo) )) }

/// The followed-text step ('docs/forks.org', "A fork that has not
/// changed its text"), on the Saves of a save, supplemented, before
/// the noop filter. 'from_the_buffer' says, for each instruction, in
/// order, whether it is a Save whose title and body came from the
/// buffer; the step settles those only, and leaves every other Save
/// (one seeded from the graph, 'graph_save_from_graphnode') with the
/// graph's 'followed_fields' and stored text, as supplementation left
/// it. For a settled Save of a note X the graph has, and each field f
/// the graph has X following, with B the buffer's text for f, D the
/// text the baseline drew for f on an editable occurrence of X
/// ('baseline_occurrences'), and F what f would read as if X followed
/// it ('text_f_would_read_as'): f stays followed when B equals D or F,
/// and becomes kept, holding B, otherwise. A field X keeps stays kept,
/// and a note the graph lacks keeps its text.
pub fn settle_followed_fields (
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
  let mut step : FollowedTextStep = FollowedTextStep {
    graph, restriction, baseline_occurrences,
    instructions, buffer_save_of,
    settling : HashMap::new (), };
  for at in settled_by_this_step {
    step . settle (at); }
  step . instructions }

/// The state of 'settle_followed_fields'.
struct FollowedTextStep<'a> {
  graph                : &'a InRustGraph,
  restriction          : &'a SkgrepoRestriction,
  baseline_occurrences : &'a BTreeMap<ID, Vec<OccurrenceInTheBaseline>>,
  instructions         : Vec<NodeInstruction>,
  buffer_save_of       : HashMap<ID, usize>, // pid -> the first Save from the buffer of it, in 'instructions'
  settling             : HashMap<usize, Settling>, // by position in 'instructions'
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Settling { InProgress, Settled }

impl FollowedTextStep<'_> {
  /// Settle the Save at 'at', once. The forkees on its fork chain that
  /// this step settles are settled first, as 'text_f_would_read_as'
  /// reaches them.
  fn settle (
    &mut self,
    at : usize,
  ) {
    if self . settling . contains_key (&at) { return; }
    let followed_in_graph : FollowedFields = match &self . instructions [at] {
      NodeInstruction::Save (SaveNode (node)) =>
        self . graph . pid_of (&node . pid)
        . and_then ( |pid| self . graph . get (&pid) )
        . map ( |in_graph| in_graph . followed_fields )
        . unwrap_or_default (), // A note the save creates keeps its text.
      NodeInstruction::Delete (_) => FollowedFields::default (), };
    if followed_in_graph . is_none () { // A field the note keeps stays kept.
      self . settling . insert (at, Settling::Settled);
      return; }
    let NodeInstruction::Save (SaveNode (from_buffer)) = self . instructions [at] . clone ()
      else { return; }; // a Delete, which follows nothing, was settled above
    self . settling . insert (at, Settling::InProgress);
    let mut settled : Graphnode = from_buffer . clone ();
    for field in [FollowedField::Title, FollowedField::Body] {
      if ! followed_in_graph . includes (field) { continue; }
      let stays_followed : bool =
        self . buffer_shows_what_was_drawn (&from_buffer, field)
        || self . buffer_shows_what_it_would_read_as (&from_buffer, field);
      settled = if stays_followed { with_field_followed (settled, field) }
                else              { with_field_kept     (settled, field) }; }
    self . instructions [at] = NodeInstruction::Save (SaveNode (settled));
    self . settling . insert (at, Settling::Settled); }

  /// Whether the buffer's text for 'field' of 'from_buffer' (B) is
  /// what the baseline drew for it on an editable occurrence (D).
  fn buffer_shows_what_was_drawn (
    &self,
    from_buffer : &Graphnode,
    field       : FollowedField,
  ) -> bool {
    self . baseline_occurrences . get (&from_buffer . pid)
      . map ( |occurrences| occurrences . iter ()
              . filter ( |occurrence| occurrence . editable )
              . any ( |drawn| match field {
                FollowedField::Title => drawn . title == from_buffer . title,
                FollowedField::Body  =>
                  body_as_a_view_reads_it_back ( drawn . body . as_deref () )
                  == body_as_a_view_reads_it_back ( from_buffer . body . as_deref () ), } ))
      . unwrap_or (false) }

  /// Whether the buffer's text for 'field' of 'from_buffer' (B) is
  /// what the field would read as if the note followed it (F).
  fn buffer_shows_what_it_would_read_as (
    &mut self,
    from_buffer : &Graphnode,
    field       : FollowedField,
  ) -> bool {
    let would_read : Option<Graphnode> =
      self . text_f_would_read_as (from_buffer, field);
    match field {
      FollowedField::Title =>
        from_buffer . title
        == would_read . map ( |source| source . title )
           . unwrap_or_else ( || UNREACHABLE_FOLLOWED_TITLE . to_string () ),
      FollowedField::Body =>
        body_as_a_view_reads_it_back ( from_buffer . body . as_deref () )
        == body_as_a_view_reads_it_back (
             would_read . as_ref () . and_then ( |source| source . body . as_deref () )), }}

  /// F of the followed-text step: the note whose stored text 'field'
  /// of 'node' would read if 'node' followed it, under the save's
  /// restriction, through 'node''s 'forks' list as the save leaves it,
  /// each note on the fork chain as this save leaves it
  /// ('note_as_this_save_leaves_it'); None where that text is
  /// unreachable.
  fn text_f_would_read_as (
    &mut self,
    node  : &Graphnode,
    field : FollowedField,
  ) -> Option<Graphnode> {
    let as_if_following : Graphnode = {
      let mut as_if_following : Graphnode = node . clone ();
      match field {
        FollowedField::Title => as_if_following . followed_fields . title = true,
        FollowedField::Body  => as_if_following . followed_fields . body  = true, }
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
/// for a followed title, and no body for a followed body.
fn with_field_followed (
  mut node : Graphnode,
  field    : FollowedField,
) -> Graphnode {
  match field {
    FollowedField::Title => {
      node . followed_fields . title = true;
      node . title = UNREACHABLE_FOLLOWED_TITLE . to_string (); },
    FollowedField::Body => {
      node . followed_fields . body = true;
      node . body = None; }, }
  node }

/// 'node' keeping 'field', holding the text it holds.
fn with_field_kept (
  mut node : Graphnode,
  field    : FollowedField,
) -> Graphnode {
  match field {
    FollowedField::Title => node . followed_fields . title = false,
    FollowedField::Body  => node . followed_fields . body  = false, }
  node }
