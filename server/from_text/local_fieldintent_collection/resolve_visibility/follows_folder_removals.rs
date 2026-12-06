//! The step of visibility resolution that hides in a note each member
//! deleted from its followed-and-followers folder ('resolve_follows_folder_removals').

use super::chain_floor::follow_chain_floor;
use super::follows_folder_members_drawn;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::refresh::goal::follows_folder::follows_folder_members_shown;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::local_fieldintent_collection::types::FollowsFolderMembers;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

use std::collections::HashSet;
use std::error::Error;

/// A note N's followed-and-followers folder shows each member N does not follow claiming
/// nothing (a follower-only or an indirect member) and each mutual
/// claiming; N hides none of them. Deleting one from the folder hides
/// it in N, so that it leaves the folder (where a member N hides is
/// not drawn) for the folder of what N hides outside its follow
/// partners, whence removing it unhides it. So each member of the
/// folder as the view drew it ('follows_folder_members_drawn') that
/// would stand in it claiming nothing
/// after the save (with N's followees as the save leaves them: a deleted
/// mutual's follower the same save ends), that the folder no longer
/// shows, and that N does not hide already, joins N's hides. A followee
/// the deletion unfollows is no member after the save, unless another
/// mirror still joins it to N; nor is what only it joined to N. In
/// the diff view an indirect member was never drawn, so none is
/// hidden. A member whose record the restriction keeps out was never drawn, and
/// one whose node it keeps out stood as a restricted viewnode, whose
/// line edits no relationship, so neither is hidden here. Only an
/// owned N is written. The follow records that join N to the member a
/// hide names, by the graph whatever the restriction, explain the hide
/// as a partner on record would ('follow_chain_floor'), and no partner on
/// record contains the member as a rule, so a member tied to N only
/// through a private record is not named in a more public one. This
/// runs before the edits of the
/// hidden-outside folder, which may unhide it again.
pub(super) fn resolve_follows_folder_removals (
  lowered             : &mut LoweredNodeIntents,
  signals             : &[(ID, FollowsFolderMembers)],
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  is_diff_view        : bool,
) -> Result<(), Box<dyn Error>> {
  for (note, signal) in signals {
    let Some (note_from_disk) : Option<Graphnode> =
      graphnode_from_graph (graph, note)
      else { continue; };
    if ! config . skgrepo_is_owned (&note_from_disk . home_skgrepo) {
      continue; }
    let key : &dyn Fn (&ID) -> ID =
      &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
    let shown : HashSet<ID> = signal . members . iter () . map (key) . collect ();
    let followed_after_save : HashSet<ID> =
      lowered . note_follows_after_save (&note_from_disk) . iter ()
      . map (key) . collect ();
    let hidden : HashSet<ID> =
      lowered . note_hides_after_resolution (&note_from_disk) . iter ()
      . map (key) . collect ();
    let drawn : HashSet<ID> =
      follows_folder_members_drawn (
        graph, skgrepo_restriction, &note_from_disk, is_diff_view );
    let deleted : Vec<ID> =
      follows_folder_members_shown (
        graph, skgrepo_restriction, &note_from_disk . pid,
        &lowered . note_follows_after_save (&note_from_disk) )
      . into_iter ()
      . filter ( |member| drawn . contains (member)
                          && ! shown . contains (member)
                          && ! followed_after_save . contains (member)
                          && ! hidden . contains (member)
                          && ! graph . node_is_restricted (member, skgrepo_restriction) )
      . collect ();
    if deleted . is_empty () { continue; }
    let floors : Vec<(ID, SkgrepoName)> = // each hide no more public than the follow records joining the note to the member it names
      deleted . iter ()
      . filter_map ( |member| follow_chain_floor (
          graph, config, &SkgrepoRestriction::unrestricted (config), &note_from_disk, member )
        . map ( |floor| ( member . clone (), floor ) ))
      . collect ();
    let note_pid : ID = note_from_disk . pid . clone ();
    lowered . apply_hiderel_delta_to_hider (
      note_from_disk, &deleted, &[] );
    for (member, floor) in floors {
      lowered . add_explained_hide_floor (&note_pid, &member, floor, config); }}
  Ok (( )) }
