//! Where a record that a gesture of a note's followed-and-followers folder or
//! mirrored-content folder writes may stand: no more publicly than the
//! records that joined the note to the mirror whose content the gesture
//! acted on ('follow_chain_floor'), and, for a hide, than those that
//! joined it to every mirror that showed the hidden node
//! ('hide_floor_of_the_members_that_showed'). 'docs/sharing-model.org'
//! ("hides") says why: a record of x's naming a node in a skgrepo more
//! public than the follow records that tie x to the mirror holding it
//! tells that skgrepo's readers of a tie only a more private one holds.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

use std::cmp::Reverse;
use std::collections::{BinaryHeap, HashMap};

/// The floor of a record x writes because of 'member', a mirror of x:
/// along each chain of follow relationships, either way, that joins x to
/// 'member' through notes the skgrepo restriction shows, by records it
/// shows, the most private of each record's skgrepo and of the home of
/// each note on it but x ('member' included), and never more public
/// than x's home; across chains, the most public. A foreign skgrepo, which has no rung on the
/// privacy ladder, counts as x's home: the user's own records are what
/// a record of his could betray. None where no chain joins them, or
/// where x is not the user's.
pub(super) fn follow_chain_floor (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  x           : &Graphnode,
  member      : &ID,
) -> Option<SkgrepoName> {
  let ladder : Vec<SkgrepoName> = config . privacy_ladder ();
  let xs_rung : usize = ladder . iter () . position ( |s| s == &x . home_skgrepo ) ?;
  let rung = |skgrepo : &SkgrepoName| -> usize {
    ladder . iter () . position ( |s| s == skgrepo )
      . map_or ( xs_rung, |r| r . max (xs_rung) ) };
  let home_rung = |pid : &ID| -> usize {
    graph . nodes . get (pid) . map_or ( xs_rung, |node| rung (&node . home_skgrepo) ) };
  let steps_from = |pid : &ID| -> Vec<(ID, usize)> {
    // Each follow partner of 'pid', either way, with the rung of the
    // step to it: the more private of the record's skgrepo and the
    // partner's home.
    let records : Vec<(ID, Option<SkgrepoName>)> =
      graph . outbound_pids_for_relation_gated (pid, NodeRelation::Follows, restriction)
      . into_iter ()
      . map ( |followee| { let record : Option<SkgrepoName> = graph . relRepo (pid, NodeRelation::Follows, &followee);
                         (followee, record) } )
      . chain ( graph . inbound_pids_for_relation_gated (pid, NodeRelation::Follows, restriction)
                . into_iter ()
                . map ( |follower| { let record : Option<SkgrepoName> = graph . relRepo (&follower, NodeRelation::Follows, pid);
                                   (follower, record) } ))
      . collect ();
    records . into_iter ()
      . filter ( |(partner, _)| graph . node_is_shown (partner, restriction) )
      . map ( |(partner, record)| {
        let step : usize = record . map_or ( xs_rung, |r| rung (&r) ) . max ( home_rung (&partner) );
        (partner, step) } )
      . collect () };
  let target : ID = graph . pid_else_raw_id (member);
  let mut best : HashMap<ID, usize> = HashMap::from ([ ( x . pid . clone (), xs_rung ) ]);
  let mut frontier : BinaryHeap<Reverse<(usize, ID)>> =
    BinaryHeap::from ([ Reverse (( xs_rung, x . pid . clone () )) ]);
  while let Some (Reverse ((reached_at, pid))) = frontier . pop () {
    // Each note is taken at the most public rung any chain reaches it
    // by, the frontier giving the most public first.
    if pid == target { return Some ( ladder [reached_at] . clone () ); }
    if best . get (&pid) . is_some_and ( |least| *least < reached_at ) { continue; }
    for (partner, step) in steps_from (&pid) {
      let through : usize = reached_at . max (step);
      if best . get (&partner) . is_none_or ( |least| through < *least ) {
        best . insert ( partner . clone (), through );
        frontier . push ( Reverse (( through, partner )) ); }}}
  None }

/// The floor of a hide of 'y' by 'x' that the mirrors 'members' explain,
/// each a member of x's followed-and-followers folder containing 'y': for each, the more
/// private of its chain's floor ('follow_chain_floor'; where none joins
/// it, the more private of x's home and its own) and of each of its
/// records containing 'y' that the skgrepo restriction shows (a foreign
/// one counting for nothing); then the most public of those. None where
/// 'members' names no note the graph has.
pub(super) fn hide_floor_of_the_members_that_showed (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  x           : &Graphnode,
  y           : &ID,
  members     : &[ID],
) -> Option<SkgrepoName> {
  let key = |gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let owned_or_xs_home = |skgrepo : SkgrepoName| -> SkgrepoName {
    if config . skgrepo_is_owned (&skgrepo) { skgrepo }
    else { x . home_skgrepo . clone () } };
  let more_public = |a : SkgrepoName, b : SkgrepoName| -> SkgrepoName {
    if config . is_strictly_more_public (&a, &b) { a } else { b } };
  let y : ID = key (y);
  members . iter ()
    . filter_map ( |member| graphnode_from_graph (graph, member) )
    . flat_map ( |member| {
      let chain_floor : SkgrepoName =
        follow_chain_floor (graph, config, restriction, x, &member . pid)
        . unwrap_or_else ( || config . more_private_of (
            x . home_skgrepo . clone (),
            owned_or_xs_home ( member . home_skgrepo . clone () )) );
      let contains_records : Vec<SkgrepoName> =
        member . contains . iter ()
        . filter ( |record| key (&record . member) == y
                            && SkgrepoRestriction::record_is_visible (restriction, &record . relRepo) )
        . map ( |record| config . more_private_of (
                  chain_floor . clone (), owned_or_xs_home ( record . relRepo . clone () )) )
        . collect ();
      if contains_records . is_empty () { vec! [ chain_floor ] } else { contains_records }} )
    . reduce (more_public) }
