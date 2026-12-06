//! This file defines text-claim validation, which is async because
//! it consults disk. A 'MemberAsSuchTextClaim' is the title/body
//! that an editable foreign member as such of a followed-and-followers folder (a
//! followee or follower as such) displayed in the buffer (an owned one
//! saves them instead); since title/body edits of a foreign node in
//! that position are forbidden, each claim must match the node's disk
//! state. Claims for nodes absent from disk are ignored. A field the
//! node follows holds no text on disk: a claim on it must match what
//! the baseline drew for it there, or what it reads as under the
//! save's skgrepo restriction ('text_of_note_under').

use crate::dbs::node_lookup::graphnode_from_graph;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::echoed_text::{
  NoteAsItReads, body_as_a_view_reads_it_back, text_of_note_under};
use crate::from_text::local_fieldintent_collection::types::{
  CollectedFieldIntents, MemberAsSuchTextClaim};
use crate::from_text::save_staleness::OccurrenceInTheBaseline;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::errors::BufferValidationError;
use crate::types::misc::ID;
use crate::types::nodes::complete::Graphnode;

use std::collections::BTreeMap;
use std::error::Error;

pub fn validate_text_claims (
  collected            : &CollectedFieldIntents,
  graph                : &InRustGraph,
  restriction          : &SkgrepoRestriction, // the save's
  baseline_occurrences : &BTreeMap<ID, Vec<OccurrenceInTheBaseline>>, // by pid
) -> Result<(), Box<dyn Error>> {
  for pid in &collected . order {
    let Some (entry) = collected . by_pid . get (pid)
      else { continue; };
    if entry . text_claims . is_empty() {
      continue; }
    let Some (from_disk) =
      graphnode_from_graph (graph, pid)
      else { continue; };
    let drawn : &[OccurrenceInTheBaseline] =
      baseline_occurrences . get (&from_disk . pid)
      . map (Vec::as_slice) . unwrap_or_default ();
    for claim in &entry . text_claims {
      if ! claim_matches (claim, &from_disk, drawn, graph, restriction)
      { return Err (Box::new (BufferValidationError::Other (
          format!( "Cannot edit title/body for node {} ({}), a foreign node shown as a member of a followed-and-followers folder. View the node as itself to edit title/body (an edit there starts the follow operation).",
                    pid, claim . headline )) )); }}}
  Ok (( )) }

/// Whether 'claim' says what 'from_disk' holds: for a field it keeps,
/// its stored text; for a field it echoes, what an editable occurrence
/// of it in the baseline drew ('drawn'), or what the field reads as
/// under 'restriction', each compared as a view reads it back.
fn claim_matches (
  claim       : &MemberAsSuchTextClaim,
  from_disk   : &Graphnode,
  drawn       : &[OccurrenceInTheBaseline],
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
) -> bool {
  let reads_as : Option<NoteAsItReads> =
    if from_disk . echoed_fields . is_none () { None }
    else { text_of_note_under (graph, &from_disk . pid, Some (restriction)) };
  let editable_drawn = || drawn . iter () . filter ( |occurrence| occurrence . editable );
  let read_back = |body : Option<&String>| -> Option<String> {
    body_as_a_view_reads_it_back ( body . map (String::as_str) ) };
  let title_matches : bool =
    if from_disk . echoed_fields . title {
      editable_drawn () . any ( |occurrence| occurrence . title == claim . title )
      || reads_as . as_ref () . is_some_and (
           |reads_as| reads_as . title . text == claim . title )
    } else { claim . title == from_disk . title };
  let body_matches : bool =
    if from_disk . echoed_fields . body {
      editable_drawn () . any ( |occurrence|
        read_back ( occurrence . body . as_ref () ) == read_back ( claim . body . as_ref () ))
      || reads_as . as_ref () . is_some_and ( |reads_as|
           read_back ( reads_as . body . text . as_ref () ) == read_back ( claim . body . as_ref () ))
    } else { claim . body == from_disk . body };
  title_matches && body_matches }
