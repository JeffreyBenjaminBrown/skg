//! The contains-removal step of visibility resolution: a child an
//! owned note stops containing that a member of its followed-and-followers folder
//! contains is hidden in the note, and one it contains again is
//! unhidden ('infer_hides_from_contains_removals'). For each note
//! whose contains the save writes, three sets: the children it removes
//! ('children_the_save_removes'), the hides it drops by containing
//! children again ('hides_of_children_contained_again'), and the hides
//! the removals add ('members_hidden_by_the_removals').

use super::{
  member_it_stands_for, members_with_visible_records,
  owned_notes_containing_after_save};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::refresh::goal::follows_folder::follows_folder_members_shown;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::local_fieldintent_collection::types::MemberAsSuchVisibility;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, MSV, members_of};
use crate::types::nodes::complete::Graphnode;

use std::collections::HashSet;
use std::error::Error;

/// Deleting (or moving away) a child of an owned note F, where
/// that child is disk-content of a member of F's followed-and-followers folder (a node
/// F follows, a follower of F that F does not hide, or an indirect member:
/// 'follows_folder_members_shown'), hides the child from F's followed-and-followers
/// folder -- otherwise the child would reappear under that member as
/// unintegrated content the user just dismissed (docs/sharing-model.org:
/// branches deleted from a clone become hides). Symmetrically,
/// re-adding such a child to F's
/// contains drops a stale hide of it by F. A removed child counts as
/// the member it stands for ('member_it_stands_for'): removing a
/// mirror of a partner's member hides that member, unless the
/// same save leaves F containing the member. Placing a mirror
/// drops no hide, as containing it does not integrate the member
/// ('what_the_member_shows' in 'server/refresh/goal/users_graph.rs' compares
/// IDs): an unhidden member would come back as unintegrated. Details:
/// - Members whose records the skgrepo restriction keeps out were
///   omitted from the buffer, not removed, so they never count as
///   removals ('SkgrepoRestriction::record_is_visible'). A member
///   with a visible record had a headline (a restricted viewnode,
///   where the skgrepo restriction keeps out its node), so its absence
///   is a removal.
/// - A child the same save explicitly shows through a member as such
///   of F's followed-and-followers folder (a followee or follower as such) is not hidden
///   here: the explicit gesture wins. This runs before the signal
///   loops, so signal deltas also land last.
/// - A node with no disk entry removes nothing (a follow clone's
///   creation-time hides are computed in 'build_follow_clone').
/// - Only what the skgrepo restriction shows explains or blocks a
///   hide: the note's followers, its followers, each partner's content
///   and the note's hides are read by their visible records. A
///   member only a restricted record explains is not hidden, and
///   re-adding a member drops no restricted hide of it.
/// - A member the user keeps elsewhere after the save is not hidden,
///   since no partner shows it ('what_the_member_shows'): only where
///   some partner containing it would show it
///   ('owned_notes_containing_after_save') does its removal hide it.
///   Moving a child from F into another owned note records no hide.
pub(super) fn infer_hides_from_contains_removals (
  lowered                : &mut LoweredNodeIntents,
  member_as_such_visibility : &[(ID, MemberAsSuchVisibility)],
  graph                  : &InRustGraph,
  config                 : &SkgConfig,
  skgrepo_restriction    : &SkgrepoRestriction,
) -> Result<(), Box<dyn Error>> {
  for (hider_pid, skgrepo, new_contains, follows_msv)
    in lowered . nodeSaveIntents_with_specified_contains () {
    if ! config . skgrepo_is_owned (&skgrepo) { continue; }
    let Some (hider_from_disk) =
      graphnode_from_graph (graph, &hider_pid)
    else { continue; };
    let new_contains_keys : HashSet<ID> =
      new_contains . iter ()
      . map ( |gnid| graph . pid_else_raw_id (gnid) ) . collect ();
    let removed : Vec<ID> =
      children_the_save_removes (
        &hider_from_disk, &hider_pid, &new_contains_keys,
        member_as_such_visibility, graph, skgrepo_restriction );
    let inferred_unhides : Vec<ID> =
      hides_of_children_contained_again (
        &hider_from_disk, &new_contains_keys, graph, skgrepo_restriction );
    let inferred_hides : Vec<ID> =
      if removed . is_empty () { Vec::new () }
      else { members_hidden_by_the_removals (
               &removed, &hider_from_disk, &hider_pid, &follows_msv,
               &new_contains_keys, lowered, graph, config,
               skgrepo_restriction ) };
    if inferred_hides . is_empty () && inferred_unhides . is_empty ()
      { continue; }
    lowered . apply_hiderel_delta_to_hider (
      hider_from_disk, &inferred_hides, &inferred_unhides ); }
  Ok (( )) }

/// The children of the hider, by records the skgrepo restriction
/// shows, that the save stops containing ('new_contains_keys', its
/// contains resolved), but those the same save explicitly shows through
/// a member as such of the hider's followed-and-followers folder.
fn children_the_save_removes (
  hider_from_disk           : &Graphnode,
  hider_pid                 : &ID,
  new_contains_keys         : &HashSet<ID>,
  member_as_such_visibility : &[(ID, MemberAsSuchVisibility)],
  graph                     : &InRustGraph,
  skgrepo_restriction       : &SkgrepoRestriction,
) -> Vec<ID> {
  let key : &dyn Fn (&ID) -> ID =
    &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let hider_contains : Vec<ID> =
    members_of (&hider_from_disk . contains);
  let visible_contains : HashSet<&ID> =
    hider_from_disk . contains . iter ()
    . filter ( |member| SkgrepoRestriction::record_is_visible (
        skgrepo_restriction, &member . relRepo ))
    . map ( |member| &member . member )
    . collect ();
  let signal_visible : HashSet<ID> = // children the same save explicitly shows through a member as such of this follower's followed-and-followers folder
    member_as_such_visibility . iter ()
    . filter ( |(pid, _)| pid == hider_pid )
    . flat_map ( |(_, signal)| signal . visible . iter () . map (key) )
    . collect ();
  hider_contains . iter ()
    . filter ( |gnid| ! new_contains_keys . contains (&key (gnid)) )
    . filter ( |gnid| ! signal_visible . contains (&key (gnid)) )
    . filter ( |gnid| visible_contains . contains (gnid) )
    . cloned () . collect () }

/// The hides of the hider, as its hides name them and by records the
/// skgrepo restriction shows, of what the save makes it contain
/// ('new_contains_keys', resolved) that it did not contain before.
fn hides_of_children_contained_again (
  hider_from_disk     : &Graphnode,
  new_contains_keys   : &HashSet<ID>,
  graph               : &InRustGraph,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Vec<ID> {
  let key : &dyn Fn (&ID) -> ID =
    &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let disk_contains_keys : HashSet<ID> =
    members_of (&hider_from_disk . contains) . iter () . map (key) . collect ();
  let disk_hides : Vec<ID> = // a restricted hide stays, as the buffer could not show it
    members_with_visible_records (
      hider_from_disk . hides . or_default (),
      skgrepo_restriction );
  disk_hides . into_iter ()
    . filter ( |gnid| new_contains_keys . contains (&key (gnid))
                      && ! disk_contains_keys . contains (&key (gnid)) )
    . collect () }

/// The members of the hider's followed-and-followers folder's members' content that
/// 'removed' (children the save removes from the hider) stand for
/// ('member_it_stands_for'), but those the save leaves the hider
/// containing ('new_contains_keys', resolved), each where some partner
/// containing it would show it after the save: no owned note but that
/// partner keeps it then.
fn members_hidden_by_the_removals (
  removed             : &[ID],
  hider_from_disk     : &Graphnode,
  hider_pid           : &ID,
  follows_msv           : &MSV<ID>,
  new_contains_keys   : &HashSet<ID>,
  lowered             : &LoweredNodeIntents,
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Vec<ID> {
  let key : &dyn Fn (&ID) -> ID =
    &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let partner_contents : Vec<(ID, Vec<ID>)> = // each partner's content, as written
    follows_folder_members_with_their_content (
      graph, skgrepo_restriction, hider_from_disk, hider_pid,
      follows_msv );
  let partner_content : HashSet<ID> =
    partner_contents . iter ()
    . flat_map ( |(_, content)| content . iter () . cloned () )
    . collect ();
  let would_show_under_a_partner : &dyn Fn (&ID) -> bool =
    // Some partner containing it would show it after the save:
    // no owned note but that partner keeps it then.
    &|member : &ID| -> bool {
      partner_contents . iter ()
      . filter ( |(_, content)| content . iter ()
                                . any ( |gnid| key (gnid) == key (member) ))
      . any ( |(partner, _)| owned_notes_containing_after_save (
                lowered, member, partner,
                graph, config, skgrepo_restriction ) . is_empty () ) };
  removed . iter ()
    . filter_map ( |gnid| member_it_stands_for (
      graph, skgrepo_restriction, gnid, &partner_content ))
    . filter ( |member| ! new_contains_keys . contains (&key (member)) )
    . filter ( |member| would_show_under_a_partner (member) )
    . collect () }

/// Each member of the hider's followed-and-followers folder ('follows_folder_members_shown')
/// that the graph has, by its pid, with its content; both by the
/// records the skgrepo restriction shows. The hider's followers are those
/// the save leaves: 'follows_msv' when the save specifies them, else the
/// hider's followers on disk.
fn follows_folder_members_with_their_content (
  graph               : &InRustGraph,
  skgrepo_restriction : &SkgrepoRestriction,
  hider_from_disk     : &Graphnode,
  hider_pid           : &ID,
  follows_msv           : &MSV<ID>,
) -> Vec<(ID, Vec<ID>)> {
  let followees : Vec<ID> = match follows_msv {
    // The post-save follows: unfollowing a node in
    // the same save also stops hides being inferred from it.
    MSV::Specified (followees) => followees . clone (),
    MSV::Unspecified =>
      members_with_visible_records (
        hider_from_disk . follows . or_default (),
        skgrepo_restriction ), };
  let mut contents : Vec<(ID, Vec<ID>)> = Vec::new ();
  for partner in follows_folder_members_shown (
    graph, skgrepo_restriction, hider_pid, &followees )
  { if let Some (partner_from_disk) =
      graphnode_from_graph (graph, &partner)
    { contents . push ((
        partner_from_disk . pid . clone (),
        members_with_visible_records (
          & partner_from_disk . contains,
          skgrepo_restriction ))); }}
  contents }
