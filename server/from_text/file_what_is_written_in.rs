//! A reply typed in the unread list files the message it answers.
//!
//! An owned follower F draws, in its followed-and-followers folder, each
//! followee S as such: S's members that F neither contains nor
//! hides, and that no other owned note keeps
//! ('what_the_member_shows' in 'server/refresh/goal/users_graph.rs').
//! Read as mail, those are the messages F's owner has not touched. Writing in one of them (a reply typed under
//! it, which follows it when it is foreign, or any other edit of it or
//! of its content, at any depth) is touching it, so the save files that
//! member in F: it appends the member to F's contains, by the ID S's
//! list names (the original, as every contains list records it; a follower
//! of it is drawn in its place wherever a perspective ranks that follow
//! first). Then the member is no longer counted unintegrated. The
//! save moves its headline, with what was typed under it, to the end
//! of F's content in the saved view, as the user would have, so that
//! the redrawn view shows the reply there, editable, where it now
//! lives. (Left in place, the headline would hold its node's one
//! editability while the rerender drew the filed member, earlier in
//! level order, write-protected and empty.)
//!
//! Only an editable F the user owns, drawn where the save reads its
//! contains, files anything, and only a member S's list names. Nothing
//! is filed in an F the save would otherwise leave as the graph has it
//! because it changed since the buffer was drawn, nor what F already
//! contains or hides, or holds a mirror of. 'docs/follows.org',
//! "Writing in an unintegrated child integrates it".

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::mirrors::{Mirrors, mirrors_of};
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::local_fieldintent_collection::predicates::occurrence_child_counts_as_content;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, RelPartner, SkgrepoName};
use crate::types::nodes::complete::Graphnode;
use crate::types::save::{Followspec, NodeInstruction, SaveNode};
use crate::types::tree::forest::ViewForest;
use crate::types::tree::moves::move_to_last_child;
use crate::types::viewnode::{
  NodeEditRequest, Occurrence, Viewnode, ViewnodeKind, Vognode};
use crate::types::viewnode::folder::Folder;

use ego_tree::{NodeId, NodeRef};
use std::collections::HashSet;

/// One member to file: the follower's occurrence and ID, and the
/// member's occurrence and the ID its followee's list names.
struct Filing {
  follower_at     : NodeId,
  follower        : ID,
  member_at     : NodeId,
  member        : ID,
}

/// File each followee member the save writes in: append it to the
/// contains of its follower's Save in 'node_instructions' (the
/// planned one if there is one, else one from the graph), and move its
/// headline to the end of the follower's content in 'viewforest'.
/// What the save writes: the nodes 'node_instructions' saves or
/// deletes, and the originals 'follow_specs' clone. 'left_stale' are
/// the pids the save leaves as the graph has them, because they
/// changed since the buffer was drawn and the buffer did not edit them
/// ('without_unedited_stale_saves'): writing one would refuse the save.
pub fn file_followee_members_written_in (
  viewforest        : &mut ViewForest,
  graph             : &InRustGraph,
  config            : &SkgConfig,
  restriction       : &SkgrepoRestriction,
  follow_specs        : &[Followspec],
  left_stale        : &HashSet<ID>,
  node_instructions : &mut Vec<NodeInstruction>,
) -> Result<(), String> {
  let written : HashSet<ID> =
    node_instructions . iter ()
    . map ( |instruction| instruction . gnid () . clone () )
    . chain ( follow_specs . iter () . map ( |spec| spec . original_gnid . clone () ))
    . map ( |gnid| graph . pid_else_raw_id (&gnid) )
    . collect ();
  if written . is_empty () { return Ok (( )); }
  for filing in
    followee_members_written_in (viewforest, graph, config, restriction, &written)
  { if left_stale . contains (&graph . pid_else_raw_id (&filing . follower))
    { continue; }
    if file_in_follower (
         graph, config, restriction, node_instructions,
         &filing . follower, &filing . member )
    { move_to_last_child (
        viewforest, filing . follower_at, filing . member_at ) ?; }}
  Ok (( )) }

/// Each member A of the content of a followee S as such, in the
/// followed-and-followers folder of an occurrence F whose contains the save writes
/// ('saves_its_contains'), such that S's contains names A and an
/// editable occurrence at A or in its content, at any depth, is of a
/// node in 'written'. A child of S that S's list does not name is no
/// member of S, only a node the user placed there ('docs/sharing-model.org').
fn followee_members_written_in (
  viewforest  : &ViewForest,
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  written     : &HashSet<ID>,
) -> Vec<Filing> {
  let mut filings : Vec<Filing> = Vec::new ();
  for folder in viewforest . nodes () {
    if ! matches! ( folder . value () . kind, ViewnodeKind::Folder (Folder::Follows) )
    { continue; }
    let Some (follower) : Option<NodeRef<Viewnode>> = folder . parent ()
      else { continue; };
    let Some (follower_occurrence) : Option<&Occurrence> =
      occurrence_of (follower) else { continue; };
    if ! saves_its_contains (follower, follower_occurrence, config) { continue; }
    for followee in folder . children () {
      let Some (followee_occurrence) : Option<&Occurrence> = occurrence_of (followee)
        else { continue; };
      if ! followee_occurrence . claimsMembership { continue; }
      let its_list : HashSet<ID> =
        graph . outbound_gnids_for_relation_gated (
          &graph . pid_else_raw_id (&followee_occurrence . gnid),
          NodeRelation::Contains, restriction )
        . iter () . map ( |gnid| graph . pid_else_raw_id (gnid) ) . collect ();
      for member in followee . children () {
        let Some (occurrence) : Option<&Occurrence> = occurrence_of (member)
          else { continue; };
        // A shown mirror stands for the original it is shown in
        // place of, which is what the followee's list names.
        let named : ID = occurrence . collected_gnid ();
        if occurrence_child_counts_as_content (occurrence)
           && its_list . contains (&graph . pid_else_raw_id (&named))
           && is_written_in (member, graph, written)
        { filings . push ( Filing {
            follower_at     : follower . id (),
            follower        : follower_occurrence . gnid . clone (),
            member_at     : member . id (),
            member        : named, } ); }}}}
  filings }

/// Whether the occurrence at 'node', or one in its content at any
/// depth, is editable and of a node in 'written'. Folders are not
/// content: what a member's containers folder shows, say, is not
/// written in the member.
fn is_written_in (
  node    : NodeRef<Viewnode>,
  graph   : &InRustGraph,
  written : &HashSet<ID>,
) -> bool {
  let Some (occurrence) : Option<&Occurrence> = occurrence_of (node)
    else { return false; };
  ( ! occurrence . is_writeProtected ()
    && written . contains (&graph . pid_else_raw_id (&occurrence . gnid)) )
  || node . children () . any ( |child| is_written_in (child, graph, written) ) }

/// Whether the save writes the contains of the occurrence at 'node':
/// it is editable, of a node in a skgrepo the user owns, not marked
/// for deletion, and not itself a member as such of a followed-and-followers folder (a
/// followee or follower as such), whose content is shown in part.
fn saves_its_contains (
  node       : NodeRef<Viewnode>,
  occurrence : &Occurrence,
  config     : &SkgConfig,
) -> bool {
  let member_as_such : bool =
    node . parent () . is_some_and ( |parent| matches! (
      parent . value () . kind, ViewnodeKind::Folder (Folder::Follows) ));
  ! occurrence . is_writeProtected ()
  && config . skgrepo_is_owned (&occurrence . home_skgrepo)
  && ! matches! ( occurrence . edit_request (), Some (NodeEditRequest::Delete) )
  && ! member_as_such }

fn occurrence_of<'a> (
  node : NodeRef<'a, Viewnode>,
) -> Option<&'a Occurrence> {
  match &node . value () . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) => Some (occurrence),
    _ => None, } }

/// Append 'member' to the contains of the Save of 'follower' in
/// 'node_instructions', adding one from the graph if there is none,
/// unless that Save deletes the follower or already contains or
/// hides the member, or contains a mirror of it, under the skgrepo
/// restriction (filing the member too could draw that mirror twice
/// there). The record is
/// at the relRepo a new record between the two would take
/// ('SkgConfig::default_relRepo'). Whether it appended.
fn file_in_follower (
  graph             : &InRustGraph,
  config            : &SkgConfig,
  restriction       : &SkgrepoRestriction,
  node_instructions : &mut Vec<NodeInstruction>,
  follower            : &ID,
  member            : &ID,
) -> bool {
  let follower : ID = graph . pid_else_raw_id (follower);
  let planned : Option<usize> =
    node_instructions . iter () . position ( |instruction| match instruction {
      NodeInstruction::Save (SaveNode (node)) => node . pid == follower,
      NodeInstruction::Delete (delete) =>
        graph . pid_else_raw_id (&delete . gnid) == follower, } );
  let mut node : Graphnode = match planned {
    Some (i) => match &node_instructions [i] {
      NodeInstruction::Save (SaveNode (node)) => node . clone (),
      NodeInstruction::Delete (_) => return false, },
    None => match graphnode_from_graph (graph, &follower) {
      Some (node) => node,
      None => return false, }, };
  let member : ID = graph . pid_else_raw_id (member);
  let member_mirrors : Mirrors = mirrors_of (graph, restriction, &member, None);
  let stands_for_member = |gnid : &ID| -> bool {
    let pid : ID = graph . pid_else_raw_id (gnid);
    pid == member || member_mirrors . contains (&pid) };
  if node . contains . iter () . any ( |record| stands_for_member (&record . member) )
     || node . hides . or_default () . iter () . any ( |record|
          graph . pid_else_raw_id (&record . member) == member )
  { return false; }
  let member_home : Option<SkgrepoName> =
    graph . pid_and_skgrepo (&member) . map ( |(_pid, home)| home );
  let relRepo : SkgrepoName = match member_home {
    Some (member_home) => config . default_relRepo (&node . home_skgrepo, &member_home),
    None => node . home_skgrepo . clone (), };
  node . contains . push ( RelPartner::at_relRepo ( relRepo, member ));
  let save : NodeInstruction = NodeInstruction::Save (SaveNode (node));
  match planned {
    Some (i) => node_instructions [i] = save,
    None => node_instructions . push (save), }
  true }
