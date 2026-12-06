//! The follower-visibility step of visibility resolution
//! ('resolve_follower_visibility'); its doc gives its policy.

use super::chain_floor::follow_chain_floor;
use super::{
  follows_folder_members_drawn, kept_elsewhere_before_save,
  members_with_visible_records, owned_notes_containing_after_save,
  refusal_to_change_what_a_foreign_note_hides,
  unhides_shown_under_member};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::local_fieldintent_collection::types::{
  MemberAsSuch, MemberAsSuchVisibility };
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::errors::BufferValidationError;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName, members_of};
use crate::types::nodes::complete::Graphnode;

use std::collections::HashSet;
use std::error::Error;

/// The follower-visibility step ('docs/follows.org', "Cutting from a
/// follower"), for a follower F shown as such in the followed-and-followers folder of a
/// note N (it follows N, or it is an indirect member, or N followed it and
/// the user detached it there). Where the folder showed F before the
/// save ('follows_folder_members_drawn'), the view drew F's content as
/// 'what_the_member_shows' ('server/refresh/goal/users_graph.rs') gives it, by
/// the records the skgrepo restriction shows (the graph before the
/// save). Where it did not, F was typed into the folder in this save,
/// and the view drew nothing under it, so nothing is cut from it: N
/// neither follows F nor hides anything for it. So:
/// - a child of F that N hides, shown claiming under F (moved out of
///   F's folder of what N hides in it), is unhidden in N, as under a
///   followee;
/// - a child F showed that the buffer no longer shows claiming under
///   F, nor in F's folder of what the user keeps elsewhere or of what
///   N hides in it (where a stale buffer may show a child the graph
///   has since stopped keeping or hiding), was cut from it. A cut
///   makes N follow F (by a record at least as private as the follow
///   records that join N to F, 'follow_record_floor'), but for a follower
///   N already follows (a mutual the user detached there, in the same
///   save: the detachment stands),
///   and N hides each child cut that neither N nor an owned note but
///   F contains after the save ('owned_notes_containing_after_save').
/// A foreign N can record neither a follower nor a hide, so a save that
/// cuts from F or unhides under it is refused
/// ('refusal_to_change_what_a_foreign_note_hides'). A child F does not
/// show (one N contains or hides) is absent from under F by design,
/// and is never removed from F's list. A follower the graph lacks
/// (typed there) has no list to lose: what it shows is its contains
/// ('set_contains_of_new_member_as_such').
pub(super) fn resolve_follower_visibility<'a> (
  lowered             : &mut LoweredNodeIntents,
  signals             : impl Iterator<Item = &'a (ID, MemberAsSuchVisibility)>,
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  is_diff_view        : bool,
) -> Result<(), Box<dyn Error>> {
  for (note, signal) in signals {
    let Some (follower_from_disk) : Option<Graphnode> =
      graphnode_from_graph (graph, &signal . member)
      else { lowered . set_contains_of_new_member_as_such (
               &signal . member, &signal . visible );
             continue; };
    let Some (note_from_disk) : Option<Graphnode> =
      graphnode_from_graph (graph, note)
      else { continue; };
    let key : &dyn Fn (&ID) -> ID =
      &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
    let visible : HashSet<ID> =
      signal . visible . iter () . map (key) . collect ();
    let follower_contains : Vec<ID> =
      members_with_visible_records (
        &follower_from_disk . contains, skgrepo_restriction );
    let note_hides : Vec<ID> = // a restricted hide the buffer could not show, so no save removes it
      members_with_visible_records (
        note_from_disk . hides . or_default (), skgrepo_restriction );
    let shown_before : bool = // false for a member typed into the folder in this save
      follows_folder_members_drawn (
        graph, skgrepo_restriction, &note_from_disk, is_diff_view )
      . contains (&follower_from_disk . pid);
    let drawn_before : Vec<ID> = // what the view drew under the follower
      if ! shown_before { Vec::new () } else {
        let hidden_or_contained_by_the_note : HashSet<ID> =
          note_hides . iter ()
          . chain ( members_with_visible_records (
                      &note_from_disk . contains, skgrepo_restriction ) . iter () )
          . map (key) . collect ();
        follower_contains . iter ()
          . filter ( |gnid| ! hidden_or_contained_by_the_note . contains (&key (gnid))
                            && ! kept_elsewhere_before_save (
                                   graph, config, skgrepo_restriction, gnid,
                                   &follower_from_disk . pid ) )
          . cloned () . collect () };
    let cut : Vec<ID> = {
      let set_aside : HashSet<ID> = // shown in F's folder of what the user keeps elsewhere, or of what N hides in it
        signal . in_integratedElsewhere_or_hiddenIn_folder . iter () . map (key) . collect ();
      drawn_before . into_iter ()
        . filter ( |gnid| ! visible . contains (&key (gnid))
                          && ! set_aside . contains (&key (gnid)) )
        . collect () };
    let inferred_unhides : Vec<ID> =
      unhides_shown_under_member (
        &note_hides, &follower_contains, &visible, key );
    if cut . is_empty () && inferred_unhides . is_empty () { continue; }
    if ! config . skgrepo_is_owned (&note_from_disk . home_skgrepo) {
      return Err ( Box::new ( BufferValidationError::Other (
        refusal_to_change_what_a_foreign_note_hides (
          &note_from_disk, &follower_from_disk, MemberAsSuch::Follower ) ))); }
    let inferred_hides : Vec<ID> =
      if cut . is_empty () { Vec::new () }
      else {
        let note_follows_follower : bool = // by any record, a restricted one included
          members_of ( note_from_disk . follows . or_default () ) . iter ()
          . any ( |followee| key (followee) == follower_from_disk . pid );
        if ! note_follows_follower {
          lowered . add_followee_to_note (
            note_from_disk . clone (), &follower_from_disk . pid,
            follow_record_floor ( graph, config, &note_from_disk, &follower_from_disk )); }
        let note_contains : HashSet<ID> =
          lowered . note_contains_after_save (&note_from_disk) . iter ()
          . map (key) . collect ();
        cut . into_iter ()
          . filter ( |gnid| ! note_contains . contains (&key (gnid))
                            && owned_notes_containing_after_save (
                                 lowered, gnid, &follower_from_disk . pid,
                                 graph, config, skgrepo_restriction ) . is_empty () )
          . collect () };
    if inferred_hides . is_empty () && inferred_unhides . is_empty () { continue; }
    lowered . apply_hiderel_delta_to_hider (
      note_from_disk, &inferred_hides, &inferred_unhides ); }
  Ok (( )) }

/// Where the record "'note' follows 'follower'" a cut writes must stand,
/// where that is more private than the save would place a new record:
/// the floor of the follow records, by the graph whatever the skgrepo
/// restriction, that join the note to the follower
/// ('follow_chain_floor'). An indirect member joined to the note only
/// through a private record would otherwise be named as the note's
/// followee in the note's home, telling its readers of that tie. None
/// where the save's own placement is as private.
fn follow_record_floor (
  graph  : &InRustGraph,
  config : &SkgConfig,
  note   : &Graphnode,
  follower : &Graphnode,
) -> Option<SkgrepoName> {
  let floor : SkgrepoName = follow_chain_floor (
    graph, config, &SkgrepoRestriction::unrestricted (config), note, &follower . pid ) ?;
  let placed : SkgrepoName = config . default_relRepo (&note . home_skgrepo, &follower . home_skgrepo);
  config . is_strictly_more_public (&placed, &floor) . then_some (floor) }
