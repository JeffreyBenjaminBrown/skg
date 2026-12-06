//! The followee-visibility step of visibility resolution
//! ('resolve_followee_visibility').
//! .
//! The policy of the followee-visibility step, for follower R
//! viewing followee E, is:
//! .
//! - If N is graph-content of followee E,
//!   and E has a viewchild with ID N and claimsMembership,
//!   then N is intended to be visible through this follower,
//!   so it is removed from the hides of follower R.
//! - If N is graph-content of E that the view drew under E (the
//!   folder showed E before the save, 'follows_folder_members_drawn'; R
//!   neither hid nor contained it, nor did the user keep it in an
//!   owned note but E, before the save, by the graph:
//!   'docs/glossary.org', "what a member shows"; nor does the buffer
//!   show it in E's folder of what the user keeps elsewhere or of what
//!   R hides in it, which a stale buffer may still do after another
//!   view changed the graph), E has no viewchild
//!   with ID N and claimsMembership, N is not graph-content of R after
//!   the save, and no owned note but E contains N after the save
//!   ('owned_notes_containing_after_save'), then N is hidden from R. A
//!   child moved into an owned note is kept there (integrated), and
//!   needs no hide.
//! - If N is a claimsMembership viewchild of E but is not
//!   graph-content of E, then it is not a hiderel edit: the user
//!   placed it there (typed it, or moved it from elsewhere), and it
//!   joins E's content, when the user owns E, and the save is refused
//!   otherwise ('add_children_placed_under_member_as_such').
//! - A foreign R records no hides: a save that would hide or unhide
//!   anything in R is refused ('refusal_to_change_what_a_foreign_note_hides').
//! - An E the graph lacks (typed there) has no list to lose: what it
//!   shows is its contains ('set_contains_of_new_member_as_such').
//! - An E the folder did not show before the save (typed there in
//!   this save) had nothing drawn under it, so nothing is hidden for
//!   it: R follows it, as its claim says, and a child typed under it
//!   joins its content, as above.
//! .
//! The skgrepo restriction limits what can be edited as well as what
//! can be seen ('server/skgrepo_sets.rs'), so both E's content and R's
//! hides are read by the records the
//! skgrepo restriction shows, as the view drew them: a hide whose
//! record is restricted is neither removed nor moved, and no hide is
//! inferred of a member that only a restricted record of E's
//! explains.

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
use crate::types::misc::ID;

use std::collections::HashSet;
use std::error::Error;

/// The followee-visibility step (the module's header gives its policy),
/// for each followee E shown as such in the followed-and-followers folder of a follower R:
/// what the view drew under E that the buffer no longer shows there
/// is hidden in R, unless R or an owned note but E contains it after
/// the save, and what R hides that the buffer shows claiming under E
/// is unhidden. A foreign R records neither, so such a save is
/// refused ('refusal_to_change_what_a_foreign_note_hides').
pub(super) fn resolve_followee_visibility<'a> (
  lowered             : &mut LoweredNodeIntents,
  signals             : impl Iterator<Item = &'a (ID, MemberAsSuchVisibility)>,
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  is_diff_view        : bool,
) -> Result<(), Box<dyn Error>> {
  for (follower, signal) in signals {
    let Some (followee_from_disk) =
      graphnode_from_graph (graph, &signal . member)
    else { lowered . set_contains_of_new_member_as_such (
             &signal . member, &signal . visible );
           continue; };
    let Some (follower_from_disk) =
      graphnode_from_graph (graph, follower)
    else { continue; };
    let key : &dyn Fn (&ID) -> ID =
      &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
    let follower_contains : HashSet<ID> =
      lowered . note_contains_after_save (
        &follower_from_disk ) . iter () . map (key) . collect ();
    let visible_content : HashSet<ID> =
      signal . visible . iter () . map (key) . collect ();
    let followee_contains : Vec<ID> = // what the buffer could show of the followee's content
      members_with_visible_records (
        &followee_from_disk . contains, skgrepo_restriction );
    let follower_hides : Vec<ID> = // a restricted hide the buffer could not show, so no save removes it
      members_with_visible_records (
        follower_from_disk . hides . or_default (),
        skgrepo_restriction );
    let shown_before : bool = // false for a member typed into the folder in this save
      follows_folder_members_drawn (
        graph, skgrepo_restriction, &follower_from_disk, is_diff_view )
      . contains (&key (&signal . member));
    let drawn_before : Vec<ID> = // what the view drew under the followee
      if ! shown_before { Vec::new () } else {
        let hidden_contained_or_set_aside : HashSet<ID> =
          follower_hides . iter ()
          . chain ( members_with_visible_records (
                      &follower_from_disk . contains, skgrepo_restriction ) . iter () )
          . chain ( signal . in_integratedElsewhere_or_hiddenIn_folder . iter () )
          . map (key) . collect ();
        followee_contains . iter ()
          . filter ( |gnid| ! hidden_contained_or_set_aside . contains (&key (gnid))
                            && ! kept_elsewhere_before_save (
                                   graph, config, skgrepo_restriction, gnid,
                                   &followee_from_disk . pid ) )
          . cloned () . collect () };
    let inferred_hides : Vec<ID> =
      drawn_before . iter()
      . filter ( |gnid| ! visible_content . contains (&key (gnid)) )
      . filter ( |gnid| ! follower_contains . contains (&key (gnid)) )
      . filter ( |gnid| owned_notes_containing_after_save (
                          lowered, gnid, &followee_from_disk . pid,
                          graph, config, skgrepo_restriction ) . is_empty () )
      . cloned()
      . collect();
    let inferred_unhides : Vec<ID> =
      unhides_shown_under_member (
        &follower_hides, &followee_contains, &visible_content, key );
    if inferred_hides . is_empty() && inferred_unhides . is_empty()
      { continue; }
    if ! config . skgrepo_is_owned (&follower_from_disk . home_skgrepo) {
      return Err ( Box::new ( BufferValidationError::Other (
        refusal_to_change_what_a_foreign_note_hides (
          &follower_from_disk, &followee_from_disk, MemberAsSuch::Followee ) ))); }
    lowered . apply_hiderel_delta_to_hider (
      follower_from_disk,
      &inferred_hides,
      &inferred_unhides ); }
  Ok (( )) }
