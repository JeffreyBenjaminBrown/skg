//! The last step of visibility resolution: the hides the gestures of
//! the mirrored-content folder write ('apply_mirrored_content_gestures').

use super::{follows_folder_members_drawn, members_with_visible_records, skgrepo_of_a_record_out_of_sight};
use super::chain_floor::hide_floor_of_the_members_that_showed;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::mirrored_content_edits::{MemberDeleted, MirroredContentGestures};
use crate::refresh::goal::users_graph::owned_notes_containing;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

/// Gesture 1 ('docs/follows.org', "Mirrored content, in one folder"):
/// for each novel member y deleted from the mirrored-content folder of
/// an occurrence of x whose content the save writes ('MemberDeleted',
/// which only the check of that folder names, against the baseline),
/// x hides y, unless x or a note of the user's graph other than the
/// members that showed y contains y after the save, or x hides y
/// already. A record of x's hiding or containing y that the skgrepo
/// restriction keeps out counts: the view could not show it, and the
/// save keeps it. The members that
/// showed y are read from the graph before the save, as the view drew
/// them ('follows_folder_members_drawn'): each member of x's followed-and-followers folder
/// containing y, by the records the skgrepo restriction shows. (Where
/// the view drew y novel, each of them showed it; where the graph
/// changed since, it is whatever offers y now: a stale x is then
/// refused, its write of the hide being an edit.) Where none contains
/// it any more (a mirror dropped it since the draw), nothing is
/// hidden: no mirror offers it, and the hide would only stand in the
/// followed-and-followers folder's folder of what x hides outside its mirrors. x follows
/// no mirror for the hide, so those members count as partners on
/// record where a new hide's relRepo is chosen, at the floor they give
/// by what this view sees ('hide_floor_of_the_members_that_showed'):
/// the hide stands where the followed-and-followers folder's own cut from one of them
/// would put it. The hide names y as the first such member's list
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
    if skgrepo_of_a_record_out_of_sight (x . hides . or_default (), &y, graph, skgrepo_restriction) . is_some ()
       || skgrepo_of_a_record_out_of_sight (&x . contains, &y, graph, skgrepo_restriction) . is_some ()
    { continue; } // x hides y already, or contains it after the save, by a record this view leaves out
    let showed : Vec<(ID, ID)> = // each member that showed y, with y as its list names it
      follows_folder_members_drawn (graph, skgrepo_restriction, &x, false)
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
      hide_floor_of_the_members_that_showed (
        graph, config, skgrepo_restriction, &x, &y, &mirrors );
    let hider : ID = x . pid . clone ();
    lowered . apply_hiderel_delta_to_hider (x, &[named], &[]);
    if let Some (floor) = floor {
      lowered . add_explained_hide_floor (&hider, &y, floor, config); }}}
