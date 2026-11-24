//! The first step of visibility resolution: a save is refused when
//! two forkees, or a forker as such and a forkee, under the same note
//! say "hide it" and "show it" of one child
//! ('validate_no_overlapping_forkee_hiderel_conflicts').

use super::{
  forks_folder_members_drawn, kept_elsewhere_before_save,
  members_with_visible_records, signals_of_role};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::from_text::local_fieldintent_collection::types::{
  MemberAsSuch, MemberAsSuchVisibility };
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::errors::BufferValidationError;
use crate::types::config::SkgConfig;
use crate::types::misc::ID;
use crate::types::nodes::complete::Graphnode;

use std::collections::{HashMap, HashSet};
use std::error::Error;

/// Checks one forker + content node
/// against all forkee branches under the forker.
/// Rejects the save if one forkee says "hide it"
/// and another says "show it". A forkee's content is read by the
/// records the skgrepo restriction shows, as the view drew it: a
/// child the user kept in an owned note but the forkee before the
/// save stood in its folder of what the user keeps elsewhere, and
/// says nothing ('kept_elsewhere_before_save'), as does a child the
/// buffer shows in that folder or in the folder of what the forker
/// hides in it. A
/// forker as such under the same note says only "show it", of each
/// child of its own it shows: a child absent there is no hide. So
/// does a forkee typed into the folder in this save, under which the
/// view drew nothing ('forks_folder_members_drawn').
/// Children are compared by pid, whichever ID a list names them by.
pub(super) fn validate_no_overlapping_forkee_hiderel_conflicts (
  member_as_such_visibility : &[(ID, MemberAsSuchVisibility)],
  graph               : &InRustGraph,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
  is_diff_view        : bool,
) -> Result<(), Box<dyn Error>> {
  // This needs the visibility signals plus disk contains lists,
  // because the conflict is per forker/forkee-content pair,
  // not just per viewchild shown in the buffer.
  let pid_key : &dyn Fn (&ID) -> ID =
    &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let mut seen : HashMap<(ID, ID), bool> = HashMap::new();
  for (note, signal) in signals_of_role (
    member_as_such_visibility, MemberAsSuch::Forker ) {
    let Some (forker_from_disk) : Option<Graphnode> =
      graphnode_from_graph (graph, &signal . member)
      else { continue; };
    let visible_content : HashSet<ID> =
      signal . visible . iter () . map (pid_key) . collect ();
    for content_gnid in members_with_visible_records (
      &forker_from_disk . contains, skgrepo_restriction ) {
      if visible_content . contains (&pid_key (&content_gnid)) {
        seen . insert ((note . clone (), pid_key (&content_gnid)), true); }}}
  for (forker, signal) in signals_of_role (
    member_as_such_visibility, MemberAsSuch::Forkee ) {
    let forkee_from_disk : Graphnode =
      match graphnode_from_graph (graph, &signal . member)
      { Some (forkee_from_disk) => forkee_from_disk,
        None                        => continue, };
    let visible_content : HashSet<ID> =
      signal . visible . iter () . map (pid_key) . collect ();
    let set_aside : HashSet<ID> =
      signal . in_integratedElsewhere_or_hiddenIn_folder . iter ()
      . map (pid_key) . collect ();
    let shown_before : bool =
      match graphnode_from_graph (graph, forker) {
        Some (forker_from_disk) =>
          forks_folder_members_drawn (
            graph, skgrepo_restriction, &forker_from_disk, is_diff_view )
          . contains (&forkee_from_disk . pid),
        None => false, };
    for content_gnid in members_with_visible_records (
      &forkee_from_disk . contains, skgrepo_restriction ) {
      let content_gnid : ID = pid_key (&content_gnid);
      if kept_elsewhere_before_save (
           graph, config, skgrepo_restriction, &content_gnid, &forkee_from_disk . pid )
         || set_aside . contains (&content_gnid)
         || ( ! shown_before && ! visible_content . contains (&content_gnid) )
      { continue; }
      let key : (ID, ID) =
        (forker . clone(), content_gnid . clone());
      let visible : bool = visible_content . contains (&content_gnid);
      match seen . get (&key) {
        Some (previous_visible) => {
          let previous_visible : &bool = previous_visible;
          if *previous_visible != visible {
            return Err (Box::new (BufferValidationError::Other (
              format!( "Conflicting forkee visibility edits for forker {} and content {}",
                        forker, content_gnid )) )); }},
        None => {}, }
      seen . insert (key, visible); }}
  Ok (( )) }
