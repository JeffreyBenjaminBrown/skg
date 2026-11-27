//! The last step of visibility resolution: the hides the gestures of
//! the mirrored-content folder write ('apply_mirrored_content_gestures').

use super::{forks_folder_members_drawn, members_with_visible_records};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::mirrored_content_edits::{MemberDeleted, MirroredContentGestures};
use crate::refresh::goal::users_graph::owned_notes_containing;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

/// Gesture 1 ('docs/forks.org', "Mirrored content, in one folder"):
/// for each novel member y deleted from the mirrored-content folder of
/// an occurrence of x whose content the save writes ('MemberDeleted',
/// which only the check of that folder names, against the baseline),
/// x hides y, unless x or a note of the user's graph other than the
/// members that showed y contains y after the save. The members that
/// showed y are read from the graph before the save, as the view drew
/// them ('forks_folder_members_drawn'): each member of x's forks folder
/// containing y, by the records the skgrepo restriction shows. (Where
/// the view drew y novel, each of them showed it; where the graph
/// changed since, it is whatever offers y now: a stale x is then
/// refused, its write of the hide being an edit.) Where none contains
/// it any more (a mirror dropped it since the draw), nothing is
/// hidden: no mirror offers it, and the hide would only stand in the
/// forks folder's folder of what x hides outside its mirrors. x forks no mirror for the hide, so its
/// relRepo is raised to the floor those members give
/// ('hide_floor_of_the_members_that_showed'), read where a new hide's
/// relRepo is chosen. The hide names y as the first such member's list
/// names it.
pub(super) fn apply_mirrored_content_gestures (
  lowered             : &mut LoweredNodeIntents,
  gestures            : &MirroredContentGestures,
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) {
  for MemberDeleted { note, member } in &gestures . hides {
    let Some (x) : Option<Graphnode> = graphnode_from_graph (graph, note)
      else { continue; };
    if graph . pid_of (member) . is_none () { continue; }
    let key = |gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
    let y : ID = key (member);
    let showed : Vec<(ID, ID)> = // each member that showed y, with y as its list names it
      forks_folder_members_drawn (graph, skgrepo_restriction, &x, false)
      . into_iter ()
      . filter_map ( |mirror| {
        let mirror_node : Graphnode = graphnode_from_graph (graph, &mirror) ?;
        let named : ID =
          members_with_visible_records (&mirror_node . contains, skgrepo_restriction)
          . into_iter () . find ( |gnid| key (gnid) == y ) ?;
        Some (( mirror, named )) } )
      . collect ();
    let Some ((_, named)) = showed . first () . cloned () else { continue; };
    let mirrors : Vec<ID> = showed . iter () . map ( |(mirror, _)| mirror . clone () ) . collect ();
    let kept : bool = ! owned_notes_containing (
      graph, config, skgrepo_restriction, &y, &mirrors,
      Some ( &lowered . contains_after_save (graph) )) . is_empty ();
    if kept { continue; }
    let floor : Option<SkgrepoName> =
      hide_floor_of_the_members_that_showed (graph, config, &x, &y, &mirrors);
    let hider : ID = x . pid . clone ();
    lowered . apply_hiderel_delta_to_hider (x, &[named], &[]);
    if let Some (floor) = floor {
      lowered . raise_hide_floor (&hider, &y, floor, config); }}}

/// D15's floor for a hide of 'y' by 'x' that no fork explains: what it
/// would be were every member that showed 'y' a partner on record
/// ('hide_skgrepo' in 'server/from_text/supplement_from_disk.rs'). For
/// each member, the more private of its fork record's skgrepo (x's
/// record of a forkee, the member's of a forker, the more public where
/// both stand; for an indirect member, which records no fork with x,
/// the more private of x's home and the member's, a foreign home
/// counting as x's) and of each of its records containing 'y' (a
/// foreign one counting for nothing); then the most public of those.
/// A foreign result counts as x's home, below which no hide of x's
/// stands. Read from the graph, whatever the skgrepo restriction: it
/// asks who can read the hide's record.
fn hide_floor_of_the_members_that_showed (
  graph   : &InRustGraph,
  config  : &SkgConfig,
  x       : &Graphnode,
  y       : &ID,
  members : &[ID],
) -> Option<SkgrepoName> {
  let key = |gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let owned_or_xs_home = |skgrepo : SkgrepoName| -> SkgrepoName {
    if config . skgrepo_is_owned (&skgrepo) { skgrepo }
    else { x . home_skgrepo . clone () } };
  let more_public = |a : SkgrepoName, b : SkgrepoName| -> SkgrepoName {
    if config . is_strictly_more_public (&a, &b) { a } else { b } };
  members . iter ()
    . filter_map ( |member| graphnode_from_graph (graph, member) )
    . flat_map ( |member| {
      let fork_records : Vec<SkgrepoName> =
        x . forks . or_default () . iter ()
        . filter ( |forkee| key (&forkee . member) == member . pid )
        . map ( |forkee| forkee . relRepo . clone () )
        . chain ( graph . relRepo (&member . pid, NodeRelation::Forks, &x . pid) )
        . map (owned_or_xs_home)
        . collect ();
      let fork_floor : SkgrepoName =
        fork_records . into_iter () . reduce (more_public)
        . unwrap_or_else ( || config . more_private_of (
            x . home_skgrepo . clone (),
            owned_or_xs_home ( member . home_skgrepo . clone () )) );
      let contains_records : Vec<SkgrepoName> =
        member . contains . iter ()
        . filter ( |record| key (&record . member) == *y )
        . map ( |record| config . more_private_of (
                  fork_floor . clone (), owned_or_xs_home ( record . relRepo . clone () )) )
        . collect ();
      if contains_records . is_empty () { vec! [ fork_floor ] } else { contains_records }} )
    . reduce (more_public) }
