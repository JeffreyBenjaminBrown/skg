//! A delete's cleanup of the references to what it deleted: the
//! owned recorders of a deleted graphnode are saved without it
//! ('apply_delete_propagation_cleanup'), and, under a skgrepo
//! restriction, the records it keeps out that name one are counted
//! first ('restricted_records_naming_deleted_graphnodes'), so the save
//! can ask where its deletes strip ('DeleteFrom').

use crate::dbs::in_rust_graph::InRustGraph;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, MSV, RelPartner};
use crate::types::nodes::complete::Graphnode;
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::save::{NodeInstruction, SaveNode};

use std::collections::HashSet;
use std::sync::Arc;

/// What a delete's propagation may strip under a skgrepo restriction,
/// as the user chose it in the delete-from confirmation
/// ('docs/api-and-formats.org', "Save buffer"). The choice rides one
/// save request, as '(delete-from . "visible")' or
/// '(delete-from . "all")', and is never cached.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum DeleteFrom {
  #[default]
  NotChosen,       // the request carries no choice: a save that would strip restricted records stops to ask
  VisibleRecords,  // "visible": strip only the records the skgrepo restriction shows
  AllOwnedRecords, // "all": strip every owned record, restricted ones too
}

/// Cleanup so deletes don't leave dangling references on disk, in
/// two passes, the recorder-collection pass and then the
/// ID-stripping pass:
///
/// Foreign raw references deliberately survive: delete propagation never
/// manufactures or modifies a foreign telescope write.
///
/// The recorder-collection pass (it produces the cleanup SaveNodes): for
/// any owned node N still on disk that references a being-deleted pid
/// in any of its out bound list fields, *maybe* append a verbatim
/// Save(N) to NODE_DEFS so that the ID-stripping pass will rewrite N.
/// But *don't* do that for:
/// - nodes already in NODE_DEFS as Save. The ID-stripping pass covers them.
/// - nodes also being deleted (because why bother)
///
/// The ID-stripping pass: for every Save in NODE_DEFS regardless of
/// origin (which could be the recorder-collection pass or the save
/// itself),
/// remove every id in 'deleted_id_set' from the three
/// outbound list fields (contains, follows, hides).
///
/// 'deleted_id_set' includes both the primary pid of each delete
/// and the extra_ids of that node from the in-Rust graph.
/// Referencers may have stored any of those ids (the graph resolves
/// aliases to their primary IDs, but the on-disk
/// list is whatever the buffer that wrote it had); we want all of
/// them gone.
///
/// 'restricted_records_left' is the skgrepo restriction
/// whose restricted records the cleanup leaves as they are: the user
/// chose, in the delete-from confirmation, to delete from the visible
/// records only. A referencer none of whose records naming a deleted ID
/// is visible then gets no cleanup save, and the dangling ID shows as
/// an unknown viewnode wherever its recorder is shown. The
/// unrestricted skgrepo restriction strips every owned record.
///
/// Skipped fields:
/// - extra_ids of referencers: per the data model, an id can only
///   be an extra_id of one node, so a referencer cannot legitimately
///   carry a deleted node's id in its extra_ids.
/// - mentions: lives in body text; stripping requires body
///   rewriting. Dangling link targets render as Unknown
///   placeholders when followed, so this is non-fatal.
pub(crate) fn apply_delete_propagation_cleanup (
  node_defs               : &mut Vec<NodeInstruction>,
  graph_snap              : &Arc<InRustGraph>,
  config                  : &SkgConfig,
  restricted_records_left : &SkgrepoRestriction,
) {
  let stripped = |record : &RelPartner<ID>, deleted_id_set : &HashSet<ID>| -> bool {
    deleted_id_set . contains (&record . member)
    && SkgrepoRestriction::record_is_visible (
      restricted_records_left, &record . relRepo ) };
  let deleted_primary_pids : HashSet<ID> = node_defs . iter ()
    . filter_map (NodeInstruction::deleted_gnid)
    . cloned () . collect ();
  if deleted_primary_pids . is_empty () { return; }

  let deleted_id_set : HashSet<ID> =
    ids_of_deleted_graphnodes (&deleted_primary_pids, graph_snap);

  { // The recorder-collection pass: append "save-it-unchanged" SaveNodes for recorders of a deleted ID not already covered by the user's nodeInstructions. As-is, these would have no effect, but the ID-stripping pass strips some IDs.
    let user_save_pids : HashSet<ID> = node_defs . iter ()
      . filter_map (NodeInstruction::saved_graphnode)
      . map ( |n| n . pid . clone ())
      . collect ();
    let mut referencer_pids : HashSet<ID> =
      recorders_of_deleted_graphnodes (&deleted_primary_pids, graph_snap);
    referencer_pids . retain ( |p|
      graph_snap . get (p)
      . map ( |node| config . skgrepo_is_owned (&node . home_skgrepo)
              && records_of_graphnodeInRust (node) . into_iter ()
                 . any ( |record| stripped (record, &deleted_id_set) ))
      . unwrap_or (false)
      && ! user_save_pids . contains (p)
      && ! deleted_primary_pids . contains (p) );
    let cleanup_count : usize = referencer_pids . len ();
    for pid in referencer_pids {
      let Some (rust) = graph_snap . get (&pid) else { continue; };
      node_defs . push ( NodeInstruction::Save ( SaveNode (
        Graphnode::from (rust) ))); }
    if cleanup_count > 0 {
      // The target is the module this line lived in before it moved
      // here, which 'server.jsonl' and RUST_LOG filters name.
      tracing::info!(
        target: "skg::save",
        "Adding {} cleanup save(s) to remove references to deleted nodes.",
        cleanup_count); } }

  { // The ID-stripping pass. Strip deleted IDs only from owned saves. A foreign buffer nodeInstruction
    // remains intact so ordinary validation/preflight can reject the write.
    for nd in node_defs . iter_mut () {
      if let NodeInstruction::Save ( SaveNode (nc) ) = nd {
        if ! config . skgrepo_is_owned (&nc . home_skgrepo) { continue; }
        nc . contains . retain ( |record|
          ! stripped (record, &deleted_id_set) );
        for list in [ &mut nc . follows,
                      &mut nc . hides ] {
          if let MSV::Specified (records) = list {
            records . retain ( |record|
              ! stripped (record, &deleted_id_set) ); }} }} } }

/// How many records in sections the skgrepo restriction keeps out name
/// a graphnode 'node_defs' deletes: the records of owned referencers,
/// in any of the three outbound list fields, that the delete's
/// propagation would strip and the user could not see. Zero when the
/// connection is unrestricted.
pub(crate) fn restricted_records_naming_deleted_graphnodes (
  node_defs           : &[NodeInstruction],
  graph_snap          : &Arc<InRustGraph>,
  config              : &SkgConfig,
  skgrepo_restriction : &SkgrepoRestriction,
) -> usize {
  if skgrepo_restriction . is_unrestricted () { return 0; }
  let restriction : &SkgrepoRestriction = skgrepo_restriction;
  let deleted_primary_pids : HashSet<ID> = node_defs . iter ()
    . filter_map (NodeInstruction::deleted_gnid)
    . map ( |gnid| graph_snap . pid_else_raw_id (gnid) )
    . collect ();
  let deleted_id_set : HashSet<ID> =
    ids_of_deleted_graphnodes (&deleted_primary_pids, graph_snap);
  let referencer_pids : HashSet<ID> =
    recorders_of_deleted_graphnodes (&deleted_primary_pids, graph_snap);
  referencer_pids . iter ()
    . filter ( |pid| ! deleted_primary_pids . contains (*pid) )
    . filter_map ( |pid| graph_snap . get (pid) )
    . filter ( |node| config . skgrepo_is_owned (&node . home_skgrepo) )
    . map ( |node| records_of_graphnodeInRust (node) . into_iter ()
            . filter ( |record| deleted_id_set . contains (&record . member)
                       && ! SkgrepoRestriction::record_is_visible (
                         restriction, &record . relRepo ))
            . count () )
    . sum () }

/// The deleted graphnodes' pids and each one's extra IDs, as the graph
/// knows them: a referencer may have recorded any of them.
fn ids_of_deleted_graphnodes (
  deleted_primary_pids : &HashSet<ID>,
  graph_snap           : &InRustGraph,
) -> HashSet<ID> {
  deleted_primary_pids . iter ()
    . flat_map ( |pid| std::iter::once (pid . clone ())
                 . chain ( graph_snap . get (pid) . into_iter ()
                           . flat_map ( |node| node . extra_ids . iter () . cloned () )) )
    . collect () }

/// Every node that contains, follows or hides a deleted graphnode. The
/// recorderward relmaps are keyed by primary pid (id_to_pid_if_found
/// resolves extra_ids during index construction), so the primary pids
/// of the deletes find every recorder. A deleted graphnode can be one.
fn recorders_of_deleted_graphnodes (
  deleted_primary_pids : &HashSet<ID>,
  graph_snap           : &InRustGraph,
) -> HashSet<ID> {
  deleted_primary_pids . iter ()
    . flat_map ( |deleted| [ &graph_snap . contained_by,
                             &graph_snap . followers_of,
                             &graph_snap . hiders_of, ]
                 . into_iter ()
                 . filter_map ( move |inverse| inverse . get (deleted) )
                 . flatten () )
    . cloned ()
    . collect () }

/// Every record of the three outbound list fields of 'node'.
fn records_of_graphnodeInRust (
  node : &GraphnodeInRust,
) -> Vec<&RelPartner<ID>> {
  node . contains . iter ()
    . chain ( node . follows . or_default () . iter () )
    . chain ( node . hides . or_default () . iter () )
    . collect () }
