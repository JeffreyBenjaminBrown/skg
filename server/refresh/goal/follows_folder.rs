//! Who stands in a followed-and-followers folder, and what the compound folders beside
//! it hold, by the records the skgrepo restriction shows: the note
//! whose followed-and-followers folder holds a member as such
//! ('note_of_member_as_such', 'note_followed_by_follower_as_such'), the
//! folder's members past the notes its note follows
//! ('follower_only_members', 'indirect_members',
//! 'follows_folder_members_shown'), and what a note hides in a follower
//! partner or outside them all ('hidden_in_follow_partner',
//! 'hidden_outside_of_follow_partners'). The goals read these, and so do
//! the save's visibility inference and its hide report.

use super::resolve_all;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::mirrors::{Mirror, mirrors_of};
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::refresh::Walk;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::ID;
use crate::types::viewnode::{Viewnode, ViewnodeKind, Vognode, Warrant};
use crate::types::viewnode::folder::Folder;

use ego_tree::{NodeId, NodeRef, Tree};
use std::collections::HashSet;
use std::iter::once;

/// When the occurrence at 'treeid' is a member as such of a followed-and-followers
/// folder (a member the folder's goal warrants: a followee as such,
/// which claims, its viewparent following it, or a follower as such,
/// which claims nothing: in a view the refresh draws, a follower-only
/// or an indirect member, which the viewparent does not follow),
/// the note whose folder holds it, the folder's viewparent.
pub(crate) fn note_of_member_as_such (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
) -> Option<ID> {
  let node : NodeRef<Viewnode> = tree . get (treeid) ?;
  let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) : &ViewnodeKind =
    &node . value () . kind else { return None; };
  if occurrence . viewStats . warrant != Warrant::ByGraph { return None; }
  let folder : NodeRef<Viewnode> = node . parent () ?;
  if ! matches! ( folder . value () . kind,
                  ViewnodeKind::Folder (Folder::Follows) ) {
    return None; }
  folder . parent () ? . value () . occurrence_gnid () . cloned () }

/// When the occurrence at 'treeid' is a follower as such that follows the
/// note whose followed-and-followers folder holds it, by a record the skgrepo
/// restriction shows, that note: where the folder of what it hides of
/// the note's content ('Folder::HiddenByFollower') may stand. An
/// indirect member claims nothing too, but follows no such note, and
/// its hides do not apply to the note's content.
pub(crate) fn note_followed_by_follower_as_such (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
  walk   : &Walk,
) -> Option<ID> {
  let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) : &ViewnodeKind =
    &tree . get (treeid) ? . value () . kind else { return None; };
  if occurrence . claimsMembership { return None; } // A follower as such claims nothing; a mutual claims.
  let note : ID = note_of_member_as_such (tree, treeid) ?;
  let follower : ID = occurrence . gnid . clone ();
  let graph : &InRustGraph = walk . truth . graph;
  let note_pid : ID = graph . pid_else_raw_id (&note);
  graph . outbound_gnids_for_relation_gated (
    &follower, NodeRelation::Follows, walk . truth . restriction )
    . iter () . any ( |followee| graph . pid_else_raw_id (followee) == note_pid )
    . then_some (note) }

/// The follower-only members of the followed-and-followers folder describing 'described':
/// the notes that follow it by records the skgrepo restriction shows,
/// in graph order, less those it follows ('followees', as its list has
/// them) and those it hides by such records. A follower it hides stands
/// in the folder of what it hides outside its follow partners instead.
pub(crate) fn follower_only_members (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  described   : &ID,
  followees     : &[ID],
) -> Vec<ID> {
  let left_out : HashSet<ID> =
    resolve_all (followees, graph) . into_iter ()
    . chain ( resolve_all (
      &graph . outbound_gnids_for_relation_gated (
        described, NodeRelation::Hides, restriction ),
      graph ))
    . collect ();
  graph . inbound_pids_for_relation_gated (described, NodeRelation::Follows, restriction)
    . into_iter ()
    . filter ( |follower| ! left_out . contains (follower) )
    . collect () }

/// The indirect members of the followed-and-followers folder describing 'described'
/// ('docs/glossary.org', "the followed-and-followers folder"): its
/// mirrors under the skgrepo restriction, were the notes it follows
/// those 'followees' names ('mirrors_of'), less itself,
/// its follow partners (those 'followees' names and those following it) and
/// those it hides by records the skgrepo restriction shows, nearest
/// first. A mirror reached only through a note it hides is still one:
/// the hide leaves out that note alone.
pub(crate) fn indirect_members (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  described   : &ID,
  followees     : &[ID],
) -> Vec<Mirror> {
  let described_pid : ID = graph . pid_else_raw_id (described);
  let left_out : HashSet<ID> =
    resolve_all (followees, graph) . into_iter ()
    . chain ( graph . inbound_pids_for_relation_gated (
      described, NodeRelation::Follows, restriction ))
    . chain ( resolve_all (
      &graph . outbound_gnids_for_relation_gated (
        described, NodeRelation::Hides, restriction ),
      graph ))
    . chain ( once (described_pid) )
    . collect ();
  mirrors_of (graph, restriction, described, Some (followees))
    . members . into_iter ()
    . filter ( |mirror| ! left_out . contains (&mirror . pid) )
    . collect () }

/// The members of the followed-and-followers folder of 'note', by the records the
/// skgrepo restriction shows: the notes it follows ('followees', which
/// the caller reads as the view drew them or as a save leaves them),
/// each resolved to its pid, then its follower-only members
/// ('follower_only_members'), then its indirect members
/// ('indirect_members'). These are the members that explain a hide
/// of the note's ('docs/glossary.org', "hides"): what one of them
/// contains, the view draws under it, and the note's hide of it
/// stands there.
pub(crate) fn follows_folder_members_shown (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  note        : &ID,
  followees     : &[ID],
) -> Vec<ID> {
  let follower_only : Vec<ID> =
    follower_only_members (graph, restriction, note, followees);
  let indirect : Vec<ID> =
    indirect_members (graph, restriction, note, followees) . into_iter ()
    . map ( |mirror| mirror . pid )
    . collect ();
  resolve_all (followees, graph) . into_iter ()
    . chain (follower_only)
    . chain (indirect)
    . collect () }

/// Whether 'pid' has a follow partner, either way, by a record the
/// skgrepo restriction shows: a note it follows, or one following it
/// (hidden or not). Where it has, the followed-and-followers folder is drawn unasked
/// ('add_default_folders').
pub(crate) fn has_a_follow_partner (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  pid         : &ID,
) -> bool {
  ! graph . outbound_member_keys_for_relation_gated (
      pid, NodeRelation::Follows, restriction ) . is_empty ()
  || ! graph . inbound_pids_for_relation_gated (
         pid, NodeRelation::Follows, restriction ) . is_empty () }

/// What 'hider' hides in the content of 'container', by the records
/// the skgrepo restriction shows, in the order of the hides list: the
/// goal of the compound folder 'HiddenInFollowPartner' under a member
/// as such (the member the container, the note whose followed-and-followers folder
/// holds it the hider), and of the folder of what a follower as such
/// hides of the note's content (the roles swapped).
pub(crate) fn hidden_in_follow_partner (
  container  : &ID,
  hider      : &ID,
  walk       : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let container_contains : HashSet<ID> =
    resolve_all ( &graph . outbound_gnids_for_relation_gated (
                    container, NodeRelation::Contains, walk . truth . restriction ),
                  graph )
    . into_iter () . collect ();
  resolve_all ( &graph . outbound_gnids_for_relation_gated (
                  hider, NodeRelation::Hides, walk . truth . restriction ),
                graph )
    . into_iter ()
    . filter ( |gnid| container_contains . contains (gnid) )
    . collect () }

/// What 'note' hides that none of its follow partners contains, by the
/// records the skgrepo restriction shows: the goal of its compound
/// folder 'HiddenOutsideOfFollowPartners', in the order of its hides
/// list. Its follow partners are the members its followed-and-followers folder shows,
/// followees, followers and indirect members alike
/// ('follows_folder_members_shown'): a hide one of
/// them contains stands under that member instead, in its folder of
/// what the note hides in it. A partner's content is read by the same
/// records, so a hide of something a partner contains only by a
/// restricted record stands here, outside, as it does in the view.
pub(crate) fn hidden_outside_of_follow_partners (
  note       : &ID,
  walk       : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let all_partner_content : HashSet<ID> =
    follows_folder_members_shown (
      graph, restriction, note,
      &graph . outbound_gnids_for_relation_gated (
        note, NodeRelation::Follows, restriction ))
    . iter ()
    . flat_map ( |partner| graph . outbound_gnids_for_relation_gated (
                   &graph . pid_else_raw_id (partner), NodeRelation::Contains, restriction ))
    . map ( |gnid| graph . pid_else_raw_id (&gnid) )
    . collect ();
  resolve_all ( &graph . outbound_gnids_for_relation_gated (
                  note, NodeRelation::Hides, restriction ),
                graph )
    . into_iter ()
    . filter ( |gnid| ! all_partner_content . contains (gnid) )
    . collect () }
