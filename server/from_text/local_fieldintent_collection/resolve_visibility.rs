//! This file defines visibility resolution, which consumes the
//! visibility signals ('MemberAsSuchVisibility') that collection put
//! in the map.
//! .
//! 'resolve_visibility' runs its steps in order, each in a file of
//! its own: the conflict check ('conflicts'), the contains-removal
//! step ('contains_removals'), the children placed under a member as
//! such ('placed_children'), the followee-visibility step ('followee',
//! whose header gives its policy), the follower-visibility step
//! ('follower'), the removals from a followed-and-followers folder
//! ('follows_folder_removals'), the edits of the hidden-outside
//! folder ('hidden_outside'), and the hides the gestures of the
//! mirrored-content folder write ('mirrored_content'), which its check
//! named against the baseline before extraction. This file keeps the helpers several
//! steps share, and 'member_it_stands_for', which the hide report
//! reads too.
//! .
//! Each step compares children by pid ('InRustGraph::pid_else_raw_id'):
//! a list may name a child by an extra ID (after a nodeMerge), and the
//! buffer shows it by its pid. A hide is written, and an unhide found,
//! as the list it comes from names the child.
//! .
//! A follower shown as such in a followed-and-followers folder gives a visibility signal
//! too, read by the follower-visibility step ('resolve_follower_visibility').
//! .
//! A followed-and-followers folder adds one more signal ('FollowsFolderMembers'), read by
//! 'resolve_follows_folder_removals'.
//! .
//! Resolution cannot run during collection, even in principle: it
//! needs the graph (the followee's contains, the follower's hides)
//! and the follower's own post-save contains -- a finished entry
//! elsewhere in the same map.

mod chain_floor;
mod conflicts;
mod contains_removals;
mod followee;
mod follower;
mod follows_folder_removals;
mod hidden_outside;
mod mirrored_content;
mod placed_children;

use conflicts::validate_no_overlapping_followee_hiderel_conflicts;
use contains_removals::infer_hides_from_contains_removals;
use followee::resolve_followee_visibility;
use follower::resolve_follower_visibility;
use follows_folder_removals::resolve_follows_folder_removals;
use hidden_outside::apply_hiddenoutside_edits;
use mirrored_content::apply_mirrored_content_gestures;
use placed_children::add_children_placed_under_members_as_such;

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::mirrors::{Mirrors, mirrors_of};
use crate::refresh::goal::follows_folder::{
  follows_folder_members_shown, follower_only_members};
use crate::refresh::goal::users_graph::owned_notes_containing;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::mirrored_content_edits::MirroredContentGestures;
use crate::from_text::local_fieldintent_collection::types::{
  FollowsFolderMembers, HiddenOutsideEdit, MemberAsSuch, MemberAsSuchVisibility };
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, RelPartner, SkgrepoName};
use crate::types::nodes::complete::Graphnode;
use crate::types::save::PostSkgsaveCommitNoticeCandidate;

use std::collections::HashSet;
use std::error::Error;
use std::slice::from_ref;

/// The 'member_as_such_visibility' pairs are (the note whose followed-and-followers
/// folder shows the member, signal), as 'lower_collected_fieldIntents'
/// extracted them from the map. 'is_diff_view' says whether the saved buffer is one
/// of the diff view's, whose followed-and-followers folders hold a note's direct follow
/// partners only ('resolve_follows_folder_removals').
/// 'mirrored_content_gestures' are what the check of the
/// mirrored-content folders named ('mirrored_content_edits').
pub fn resolve_visibility (
  mut lowered : LoweredNodeIntents,
  member_as_such_visibility : &[(ID, MemberAsSuchVisibility)],
  hidden_outside : &[(ID, HiddenOutsideEdit)],
  follows_folder_members : &[(ID, FollowsFolderMembers)],
  mirrored_content_gestures : &MirroredContentGestures,
  graph       : &InRustGraph,
  config      : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  is_diff_view : bool,
) -> Result<(LoweredNodeIntents, Vec<PostSkgsaveCommitNoticeCandidate>), Box<dyn Error>> {
  validate_no_overlapping_followee_hiderel_conflicts (
    member_as_such_visibility, graph, config, skgrepo_restriction,
    is_diff_view ) ?;
  infer_hides_from_contains_removals (
    // Before the signal loops below, so that an explicit
    // member-as-such gesture about the same child wins.
    &mut lowered, member_as_such_visibility, graph, config,
    skgrepo_restriction ) ?;
  add_children_placed_under_members_as_such (
    // Before the signal loops, so that a child moved from one member
    // as such to an owned one in the same save counts as contained
    // there after the save, whichever signal comes first.
    &mut lowered, member_as_such_visibility, graph, config,
    skgrepo_restriction ) ?;
  resolve_followee_visibility (
    &mut lowered,
    signals_of_role ( member_as_such_visibility, MemberAsSuch::Followee ),
    graph, config, skgrepo_restriction, is_diff_view ) ?;
  resolve_follower_visibility (
    &mut lowered,
    signals_of_role ( member_as_such_visibility, MemberAsSuch::Follower ),
    graph, config, skgrepo_restriction, is_diff_view ) ?;
  resolve_follows_folder_removals (
    &mut lowered, follows_folder_members, graph, config,
    skgrepo_restriction, is_diff_view ) ?;
  let post_skgsave_commit_notice_candidates = apply_hiddenoutside_edits (
    &mut lowered, hidden_outside, graph, config,
    skgrepo_restriction ) ?;
  apply_mirrored_content_gestures (
    // Last, after every other step's hides, so that what the save
    // leaves x containing is settled.
    &mut lowered, mirrored_content_gestures, graph, config,
    skgrepo_restriction );
  Ok ((lowered, post_skgsave_commit_notice_candidates)) }

/// The refusal of a save that cuts from, or shows again, the content
/// of 'member', a member as such of the followed-and-followers folder of 'note', which
/// the user does not own: a cut there is for the note to hide what it
/// cut (and, from a follower as such, to follow that follower), showing a
/// child again is for it to stop hiding it, and only a note of one's
/// own can record either.
fn refusal_to_change_what_a_foreign_note_hides (
  note           : &Graphnode,
  member         : &Graphnode,
  member_as_such : MemberAsSuch,
) -> String {
  let what_only_a_note_of_your_own_can_do : &str = match member_as_such {
    MemberAsSuch::Followee => "change what it hides",
    MemberAsSuch::Follower => "follow another and change what it hides of that one", };
  format! (
    "Cannot change what {} ('{}') shows of {} ('{}'), {}: {} is foreign, and only a note of your own can {}.",
    note . pid, note . title, member . pid, member . title,
    member_as_such . as_named_beside_the_note (), note . pid, what_only_a_note_of_your_own_can_do ) }

/// The notes of the user's graph, but 'excepted', that contain
/// 'gnid' after this save ('owned_notes_containing' in
/// 'server/refresh/goal/users_graph.rs'): a note the save writes by its contains
/// as the save leaves them ('LoweredNodeIntents::contains_after_save'),
/// any other as the graph has it.
fn owned_notes_containing_after_save (
  lowered             : &LoweredNodeIntents,
  gnid                : &ID,
  excepted            : &ID,
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Vec<ID> {
  owned_notes_containing (
    graph, config, skgrepo_restriction, gnid, from_ref (excepted),
    Some ( &lowered . contains_after_save (graph) )) }

/// Whether, before the save, by the graph, the user kept 'gnid' in an
/// owned note but 'member' ('owned_notes_containing'): a member as
/// such then drew it in its folder of what it contains that the user
/// keeps elsewhere, not among its content.
fn kept_elsewhere_before_save (
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  gnid                : &ID,
  member              : &ID,
) -> bool {
  ! owned_notes_containing (
      graph, config, skgrepo_restriction, gnid, from_ref (member), None )
    . is_empty () }

/// What a hider stops hiding of a member as such of its followed-and-followers folder:
/// each of 'hider_hides' the buffer shows claiming under the member
/// ('visible', by pid) that is among 'member_contains'. As the hider's
/// hides name them. The followee and follower steps share it.
fn unhides_shown_under_member (
  hider_hides     : &[ID],
  member_contains : &[ID],
  visible         : &HashSet<ID>,
  key             : &dyn Fn (&ID) -> ID,
) -> Vec<ID> {
  let member_contains_keys : HashSet<ID> =
    member_contains . iter () . map (key) . collect ();
  hider_hides . iter ()
    . filter ( |gnid| visible . contains (&key (gnid))
                      && member_contains_keys . contains (&key (gnid)) )
    . cloned () . collect () }

/// The members of the followed-and-followers folder of 'note' as the view drew them,
/// each by its pid: by the graph before the save, with the note's
/// followees by the records the skgrepo restriction shows
/// ('follows_folder_members_shown'). A followed-and-followers folder of the diff view
/// holds the note's direct follow partners only
/// ('diff_view::follows_folder_goal'). The graph, not the buffer's
/// baseline, which a save need not carry: a member absent from it was
/// typed into the folder in this save.
fn follows_folder_members_drawn (
  graph               : &InRustGraph,
  skgrepo_restriction : &SkgrepoRestriction,
  note_from_disk      : &Graphnode,
  is_diff_view        : bool,
) -> HashSet<ID> {
  let followees : Vec<ID> = members_with_visible_records (
    note_from_disk . follows . or_default (), skgrepo_restriction );
  if is_diff_view {
    followees . iter () . map ( |followee| graph . pid_else_raw_id (followee) )
      . chain ( follower_only_members (
        graph, skgrepo_restriction, &note_from_disk . pid, &followees ))
      . collect ()
  } else {
    follows_folder_members_shown (
      graph, skgrepo_restriction, &note_from_disk . pid, &followees )
      . into_iter () . collect () }}

/// The members of 'list' whose records the skgrepo restriction shows
/// ('SkgrepoRestriction::record_is_visible'), as written.
fn members_with_visible_records (
  list                : &[RelPartner<ID>],
  skgrepo_restriction : &SkgrepoRestriction,
) -> Vec<ID> {
  list . iter ()
    . filter ( |member| SkgrepoRestriction::record_is_visible (
      skgrepo_restriction, &member . relRepo ))
    . map ( |member| member . member . clone () )
    . collect () }

/// The skgrepo of a record of 'list' naming 'gnid' (by pid) that the
/// skgrepo restriction keeps out, if one does. The buffer cannot have
/// shown that record, and the save keeps it ('preserve_invisible_members'
/// in 'supplement_from_disk.rs'), so it stands after the save whatever
/// the buffer says.
pub(crate) fn skgrepo_of_a_record_out_of_sight (
  list                : &[RelPartner<ID>],
  gnid                : &ID,
  graph               : &InRustGraph,
  skgrepo_restriction : &SkgrepoRestriction,
) -> Option<SkgrepoName> {
  list . iter ()
    . find ( |record| graph . pid_else_raw_id (&record . member) == graph . pid_else_raw_id (gnid)
                      && ! SkgrepoRestriction::record_is_visible (skgrepo_restriction, &record . relRepo) )
    . map ( |record| record . relRepo . clone () ) }

/// The member of 'members' that 'gnid', a child removed from a
/// follower, stands for: 'gnid' itself when it is one; otherwise
/// the member that is a mirror of it under the skgrepo restriction
/// ('server/dbs/in_rust_graph/mirrors.rs'), the nearest along follows
/// first, and among equals the least. Every contains list, a
/// followee's included, records the original; a mirror is shown in
/// its place only where a perspective ranks it first. So when the
/// followee's author follows a member of its content (to answer under
/// a note of the follower's, say), the content still names the
/// original, which the follower's own view draws raw and the
/// author's view draws as the follower. Either way the follower met the
/// same member, so dismissing the follower dismisses it. Any mirror
/// counts, not one perspective's: which member a child stands for is
/// a fact about the child, whichever view the user found it in.
pub(crate) fn member_it_stands_for (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  gnid        : &ID,
  members     : &HashSet<ID>,
) -> Option<ID> {
  if members . contains (gnid) { return Some (gnid . clone ()); }
  let mirrors : Mirrors = mirrors_of (graph, restriction, gnid, None);
  members . iter ()
    . filter_map ( |member| mirrors . members . iter ()
      . find ( |mirror| mirror . pid == graph . pid_else_raw_id (member) )
      . map ( |mirror| ( mirror . distance, member ) ))
    . min ()
    . map ( |(_distance, member)| member . clone () ) }

/// The visibility signals whose member plays 'role', in their order.
fn signals_of_role (
  signals : &[(ID, MemberAsSuchVisibility)],
  role    : MemberAsSuch,
) -> impl Iterator<Item = &(ID, MemberAsSuchVisibility)> {
  signals . iter () . filter ( move |(_, signal)| signal . role == role ) }
