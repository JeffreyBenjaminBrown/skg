//! Who stands in a forks folder, and what the compound folders beside
//! it hold, by the records the skgrepo restriction shows: the note
//! whose forks folder holds a member as such
//! ('note_of_member_as_such', 'note_forked_by_forker_as_such'), the
//! folder's members past the notes its note forks
//! ('forker_only_members', 'indirect_members',
//! 'forks_folder_members_shown'), and what a note hides in a fork
//! partner or outside them all ('hidden_in_fork_partner',
//! 'hidden_outside_of_fork_partners'). The goals read these, and so do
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

/// When the occurrence at 'treeid' is a member as such of a forks
/// folder (a member the folder's goal warrants: a forkee as such,
/// which claims, its viewparent forking it, or a forker as such,
/// which claims nothing: in a view the refresh draws, a forker-only
/// or an indirect member, which the viewparent does not fork),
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
                  ViewnodeKind::Folder (Folder::Forks) ) {
    return None; }
  folder . parent () ? . value () . occurrence_gnid () . cloned () }

/// When the occurrence at 'treeid' is a forker as such that forks the
/// note whose forks folder holds it, by a record the skgrepo
/// restriction shows, that note: where the folder of what it hides of
/// the note's content ('Folder::HiddenByForker') may stand. An
/// indirect member claims nothing too, but forks no such note, and
/// its hides do not apply to the note's content.
pub(crate) fn note_forked_by_forker_as_such (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
  walk   : &Walk,
) -> Option<ID> {
  let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) : &ViewnodeKind =
    &tree . get (treeid) ? . value () . kind else { return None; };
  if occurrence . claimsMembership { return None; } // A forker as such claims nothing; a mutual claims.
  let note : ID = note_of_member_as_such (tree, treeid) ?;
  let forker : ID = occurrence . gnid . clone ();
  let graph : &InRustGraph = walk . truth . graph;
  let note_pid : ID = graph . pid_else_raw_id (&note);
  graph . outbound_gnids_for_relation_gated (
    &forker, NodeRelation::Forks, walk . truth . restriction )
    . iter () . any ( |forkee| graph . pid_else_raw_id (forkee) == note_pid )
    . then_some (note) }

/// The forker-only members of the forks folder describing 'described':
/// the notes that fork it by records the skgrepo restriction shows,
/// in graph order, less those it forks ('forkees', as its list has
/// them) and those it hides by such records. A forker it hides stands
/// in the folder of what it hides outside its fork partners instead.
pub(crate) fn forker_only_members (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  described   : &ID,
  forkees     : &[ID],
) -> Vec<ID> {
  let left_out : HashSet<ID> =
    resolve_all (forkees, graph) . into_iter ()
    . chain ( resolve_all (
      &graph . outbound_gnids_for_relation_gated (
        described, NodeRelation::Hides, restriction ),
      graph ))
    . collect ();
  graph . inbound_pids_for_relation_gated (described, NodeRelation::Forks, restriction)
    . into_iter ()
    . filter ( |forker| ! left_out . contains (forker) )
    . collect () }

/// The indirect members of the forks folder describing 'described'
/// ('docs/glossary.org', "the forks folder"): its
/// mirrors under the skgrepo restriction, were the notes it forks
/// those 'forkees' names ('mirrors_of'), less itself,
/// its fork partners (those 'forkees' names and those forking it) and
/// those it hides by records the skgrepo restriction shows, nearest
/// first. A mirror reached only through a note it hides is still one:
/// the hide leaves out that note alone.
pub(crate) fn indirect_members (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  described   : &ID,
  forkees     : &[ID],
) -> Vec<Mirror> {
  let described_pid : ID = graph . pid_else_raw_id (described);
  let left_out : HashSet<ID> =
    resolve_all (forkees, graph) . into_iter ()
    . chain ( graph . inbound_pids_for_relation_gated (
      described, NodeRelation::Forks, restriction ))
    . chain ( resolve_all (
      &graph . outbound_gnids_for_relation_gated (
        described, NodeRelation::Hides, restriction ),
      graph ))
    . chain ( once (described_pid) )
    . collect ();
  mirrors_of (graph, restriction, described, Some (forkees))
    . members . into_iter ()
    . filter ( |mirror| ! left_out . contains (&mirror . pid) )
    . collect () }

/// The members of the forks folder of 'note', by the records the
/// skgrepo restriction shows: the notes it forks ('forkees', which
/// the caller reads as the view drew them or as a save leaves them),
/// each resolved to its pid, then its forker-only members
/// ('forker_only_members'), then its indirect members
/// ('indirect_members'). These are the members that explain a hide
/// of the note's ('docs/glossary.org', "hides"): what one of them
/// contains, the view draws under it, and the note's hide of it
/// stands there.
pub(crate) fn forks_folder_members_shown (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  note        : &ID,
  forkees     : &[ID],
) -> Vec<ID> {
  let forker_only : Vec<ID> =
    forker_only_members (graph, restriction, note, forkees);
  let indirect : Vec<ID> =
    indirect_members (graph, restriction, note, forkees) . into_iter ()
    . map ( |mirror| mirror . pid )
    . collect ();
  resolve_all (forkees, graph) . into_iter ()
    . chain (forker_only)
    . chain (indirect)
    . collect () }

/// Whether 'pid' has a fork partner, either way, by a record the
/// skgrepo restriction shows: a note it forks, or one forking it
/// (hidden or not). Where it has, the forks folder is drawn unasked
/// ('add_default_folders').
pub(crate) fn has_a_fork_partner (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  pid         : &ID,
) -> bool {
  ! graph . outbound_member_keys_for_relation_gated (
      pid, NodeRelation::Forks, restriction ) . is_empty ()
  || ! graph . inbound_pids_for_relation_gated (
         pid, NodeRelation::Forks, restriction ) . is_empty () }

/// What 'hider' hides in the content of 'container', by the records
/// the skgrepo restriction shows, in the order of the hides list: the
/// goal of the compound folder 'HiddenInForkPartner' under a member
/// as such (the member the container, the note whose forks folder
/// holds it the hider), and of the folder of what a forker as such
/// hides of the note's content (the roles swapped).
pub(crate) fn hidden_in_fork_partner (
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

/// What 'note' hides that none of its fork partners contains, by the
/// records the skgrepo restriction shows: the goal of its compound
/// folder 'HiddenOutsideOfForkPartners', in the order of its hides
/// list. Its fork partners are the members its forks folder shows,
/// forkees, forkers and indirect members alike
/// ('forks_folder_members_shown'): a hide one of
/// them contains stands under that member instead, in its folder of
/// what the note hides in it. A partner's content is read by the same
/// records, so a hide of something a partner contains only by a
/// restricted record stands here, outside, as it does in the view.
pub(crate) fn hidden_outside_of_fork_partners (
  note       : &ID,
  walk       : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let all_partner_content : HashSet<ID> =
    forks_folder_members_shown (
      graph, restriction, note,
      &graph . outbound_gnids_for_relation_gated (
        note, NodeRelation::Forks, restriction ))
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
