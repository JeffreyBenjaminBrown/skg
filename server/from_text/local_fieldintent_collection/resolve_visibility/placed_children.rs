//! The step of visibility resolution that adds each child placed
//! under a member as such to that member's content
//! ('add_children_placed_under_members_as_such').

use super::{members_with_visible_records, signals_of_role};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::local_fieldintent_collection::types::{
  MemberAsSuch, MemberAsSuchVisibility };
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::errors::BufferValidationError;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, members_of};
use crate::types::nodes::complete::Graphnode;

use std::collections::HashSet;
use std::error::Error;

/// Each child placed under a member as such, of either role, joins
/// its content ('add_children_placed_under_member_as_such'). A signal
/// whose member, or whose note, the graph lacks places nothing here:
/// a member the graph lacks has no list ('set_contains_of_new_member_as_such').
pub(super) fn add_children_placed_under_members_as_such (
  lowered             : &mut LoweredNodeIntents,
  member_as_such_visibility : &[(ID, MemberAsSuchVisibility)],
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Result<(), Box<dyn Error>> {
  let signals : Vec<(&ID, &ID, MemberAsSuch, &[ID])> =
    // the followees' signals, then the followers'
    signals_of_role ( member_as_such_visibility, MemberAsSuch::Followee )
    . chain ( signals_of_role ( member_as_such_visibility, MemberAsSuch::Follower ))
    . map ( |(note, signal)|
            ( note, &signal . member, signal . role, signal . visible . as_slice () ))
    . collect ();
  for (note, member, member_as_such, visible) in signals {
    let Some (member_from_disk) : Option<Graphnode> =
      graphnode_from_graph (graph, member)
      else { continue; };
    if graphnode_from_graph (graph, note) . is_none () { continue; }
    add_children_placed_under_member_as_such (
      lowered, &member_from_disk, member_as_such, visible,
      graph, config, skgrepo_restriction ) ?; }
  Ok (( )) }

/// Each child placed under a member M as such (a claiming child the
/// buffer shows there that M's list does not name) joins M's content
/// when the user owns M, and the save is refused otherwise
/// ('docs/follows.org', "Adding a child under a member as such", which
/// says too why a stale buffer puts back nothing here). It goes right
/// after the sibling it follows in the buffer that M's list names, or
/// another child placed there, first when none precedes it. M's
/// contains is read by the records the skgrepo restriction shows, as
/// the view drew them; disk supplementation keeps the rest where they
/// stand.
fn add_children_placed_under_member_as_such (
  lowered             : &mut LoweredNodeIntents,
  member_from_disk    : &Graphnode,
  member_as_such      : MemberAsSuch,
  shown               : &[ID],
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Result<(), Box<dyn Error>> {
  let key : &dyn Fn (&ID) -> ID =
    &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let mut contains : Vec<ID> =
    members_with_visible_records (
      &member_from_disk . contains, skgrepo_restriction );
  let named : HashSet<ID> =
    members_of (&member_from_disk . contains) . iter () . map (key) . collect ();
  let placed : HashSet<&ID> =
    shown . iter ()
    . filter ( |gnid| ! named . contains (&key (gnid)) )
    . collect ();
  if placed . is_empty () { return Ok (( )); }
  if ! config . skgrepo_is_owned (&member_from_disk . home_skgrepo) {
    return Err ( Box::new ( BufferValidationError::Other ( format! (
      "Cannot add a child under {} ('{}'), a foreign node shown as a {}: only its owner can change its content. To add one, make the node your own first: view it as itself, where an edit starts the follow operation.",
      member_from_disk . pid, member_from_disk . title, member_as_such . word () )))); }
  let mut follows : Option<usize> = None; // where the last sibling the list names, or the last child placed there, stands
  for gnid in shown {
    if placed . contains (gnid) {
      let at : usize = follows . map_or (0, |position| position + 1);
      contains . insert (at, gnid . clone ());
      follows = Some (at);
    } else if let Some (position) =
      contains . iter () . position ( |member| key (member) == key (gnid) )
    { follows = Some (position); }}
  lowered . set_contains_of_member_as_such (member_from_disk . clone (), contains);
  Ok (( )) }
