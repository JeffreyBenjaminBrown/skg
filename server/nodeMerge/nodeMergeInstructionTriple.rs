//! What one nodeMerge writes ('NodeMerge'): the acquirer with the
//! acquiree's IDs and relationships combined into its own (relRepos
//! kept, so a merge publishes nothing), a new node holding the
//! acquiree's title and body, and the acquiree's delete. Built from
//! the graph per pair ('nodeMerge_instructions_from_pairs').

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::{graphnode_by_gnid, graphnode_from_graph};
use crate::from_text::local_fieldintent_collection::lower::nodeMerge_pairs;
use crate::from_text::local_fieldintent_collection::traverse::collect_instructions_locally;
use crate::from_text::local_fieldintent_collection::types::CollectedFieldIntents;
use crate::refresh::goal::follows_folder::follows_folder_members_shown;
use crate::refresh::goal::users_graph::owned_notes_containing;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::save::{NodeMerge, SaveNode, DeleteNode};
use crate::types::config::SkgConfig;
use crate::types::misc::{
  MSV, RelPartner, SkgrepoName, ID, members_of, rel_partners_at_relRepo};
use crate::types::nodes::complete::{
  Flag, EchoedFields, Graphnode, flag_is_true, set_flag};
use crate::types::list::dedup_vector;
use crate::types::tree::forest::ViewForest;

use std::collections::HashSet;
use std::error::Error;

/// PURPOSE: For each nodeMerge request in the viewforest, this
/// creates a NodeMerge:
/// - acquiree_text_preserver: new node containing the acquiree's title and body
/// - updated_acquirer: acquirer node with modified contents and extra IDs
/// - acquiree_to_delete: acquiree marked for deletion
/// It is a convenience wrapper over local fieldIntent collection
/// plus 'nodeMerge_instructions_from_pairs'; the production save
/// pipeline collects once, carries the pairs in its SavePlan, and
/// calls the pair form from 'prepare_save_under_mutation_gate'.
#[allow(non_snake_case)]
pub fn nodeMerge_instructions_from_viewforest (
  viewforest : &ViewForest,
  graph      : &InRustGraph,
  config     : &SkgConfig,
) -> Result<Vec<NodeMerge>, Box<dyn Error>> {
  let collected : CollectedFieldIntents =
    collect_instructions_locally (
      viewforest, & |skgrepo| config . skgrepo_is_owned (skgrepo) )
    . map_err ( |e| -> Box<dyn Error> { e . into() } ) ?;
  nodeMerge_instructions_from_pairs (
    &nodeMerge_pairs (&collected), graph, config ) }

/// This builds the NodeMerge triples for a batch of (acquirer,
/// acquiree) pairs, as collected from the buffer by local
/// instruction collection ('nodeMerge_pairs').
/// Both members are read from 'graph'. The save pipeline passes the
/// graph as the save's ordinary nodeInstructions leave it, so the
/// triples carry the save's own edits to either member.
#[allow(non_snake_case)]
pub fn nodeMerge_instructions_from_pairs (
  pairs  : &[(ID, ID)],
  graph  : &InRustGraph,
  config : &SkgConfig,
) -> Result<Vec<NodeMerge>, Box<dyn Error>> {
  let mut merges : Vec<NodeMerge> =
    Vec::with_capacity (pairs . len());
  for (acquirer_gnid, acquiree_gnid) in pairs {
    merges . push (
      nodeMerge_from_acquirer_and_acquiree (
        acquirer_gnid, acquiree_gnid, graph, config ) ? ); }
  Ok (merges) }

fn nodeMerge_from_acquirer_and_acquiree (
  acquirer_gnid : &ID,
  acquiree_gnid : &ID,
  graph          : &InRustGraph,
  config         : &SkgConfig,
) -> Result<NodeMerge, Box<dyn Error>> {
  let acquirer_before_nodeMerge : Graphnode =
    graphnode_by_gnid (
      graph, acquirer_gnid )?;
  let acquiree_before_nodeMerge : Graphnode =
    graphnode_by_gnid (
      graph, &acquiree_gnid )?;
  let acquiree_text_preserver : Graphnode =
    create_acquiree_text_preserver (&acquiree_before_nodeMerge);
  let shown_pre_merge : HashSet<ID> = {
    // Whatever either member showed as unintegrated content of its
    // follow partners before the merge, the merged node must keep showing,
    // so these ids are dropped from the combined
    // hides below.
    let mut shown : HashSet<ID> =
      gnids_shown_through_follows_folder_members (
        &acquirer_before_nodeMerge, graph, config ) ?;
    shown . extend (
      gnids_shown_through_follows_folder_members (
        &acquiree_before_nodeMerge, graph, config ) ? );
    shown };
  let updated_acquirer : Graphnode =
    acquirer_after_nodeMerge( config,
                              graph,
                              &acquirer_before_nodeMerge,
                              &acquiree_before_nodeMerge,
                              &acquiree_text_preserver,
                              &shown_pre_merge)?;
  Ok(NodeMerge {
    acquiree_text_preserver :
      SaveNode (acquiree_text_preserver),
    updated_acquirer :
      SaveNode (updated_acquirer),
    acquiree_to_delete :
      DeleteNode {
        gnid           : acquiree_before_nodeMerge . pid . clone(), // the pid, even if the merge request named an extra ID
        home_skgrepo : acquiree_before_nodeMerge . home_skgrepo . clone() }} ) }

/// Computes the updated acquirer node with all fields properly merged.
/// Returns a new Graphnode with:
/// - Combined IDs from both nodes
/// - contains: [acquiree_text_preserver] + acquirer's + acquiree's novel contents
///   - 'Novel' = not among the acquirer's contents
/// - Combined follows
/// - Filtered hides: can't hide your own
///   content, and can't hide what either member showed pre-merge
///   ('shown_pre_merge')
/// Members of the lists compare by pid ('InRustGraph::pid_else_raw_id'
/// in 'graph', from before the nodeMerge): a list may name a note by an
/// extra ID. Each record is kept as its list names it, the first of
/// two naming one note.
fn acquirer_after_nodeMerge(
  config: &SkgConfig,
  graph: &InRustGraph,
  acquirer_before_nodeMerge: &Graphnode,
  acquiree_before_nodeMerge: &Graphnode,
  acquiree_text_preserver: &Graphnode,
  shown_pre_merge: &HashSet<ID>,
) -> Result<Graphnode, String> {
  let mut updated_acquirer: Graphnode =
    acquirer_before_nodeMerge . clone();
  // Search exclusion is conservative across a merge: the surviving node is
  // excluded only when both inputs were excluded.  The acquiree's original
  // text is preserved separately below, with its own value unchanged.
  set_flag (
    &mut updated_acquirer . flags,
    Flag::NoSearchMatching,
    flag_is_true (
      &acquirer_before_nodeMerge . flags, Flag::NoSearchMatching)
    && flag_is_true (
      &acquiree_before_nodeMerge . flags, Flag::NoSearchMatching));
  { // Append acquiree's IDs (esp. its PID) to acquirer's extra_ids.
    let mut combined_extra_ids : Vec<ID> =
      acquirer_before_nodeMerge . extra_ids . clone();
    combined_extra_ids . push(
      acquiree_before_nodeMerge . pid . clone() );
    combined_extra_ids . extend(
      acquiree_before_nodeMerge . extra_ids . clone() );
    updated_acquirer . extra_ids =
      dedup_vector (combined_extra_ids); }
  let key = |gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let combine_rel_partners =
    |lists : &[&[RelPartner<ID>]]| -> Vec<RelPartner<ID>> {
      combined_rel_partners (
        lists, & updated_acquirer . home_skgrepo, config, &key ) };
  let new_contains : HashSet<ID> = // acquirer's old content + acquiree's old content, by pid (the preserver is new, and hidden by neither)
    members_of (& acquirer_before_nodeMerge . contains) . iter ()
    . chain ( members_of (& acquiree_before_nodeMerge . contains) . iter () )
    . map (key) . collect ();
  let own_gnids : Vec<ID> = // the merged note's IDs, the acquiree's among them: it may not contain, follow or hide any of them
    updated_acquirer . all_gnids() . cloned() . collect::<Vec<_>>();
  let not_own = |m : &RelPartner<ID>| -> bool {
    ! own_gnids . contains ( &m . member ) };
  updated_acquirer . contains = {
    let mut combined : Vec<RelPartner<ID>> = combine_rel_partners (
      & [ & rel_partners_at_relRepo ( & updated_acquirer . home_skgrepo,
                            vec! [ acquiree_text_preserver . pid . clone() ] ),
          & acquirer_before_nodeMerge . contains,
          & acquiree_before_nodeMerge . contains ] );
    combined . retain (not_own);
    combined };
  { // Union aliases (parallel to extra_ids): a merged node should
    // still be findable by the acquiree's old aliases.
    let combined : Vec<RelPartner<String>> = combined_rel_partners (
      & [ acquirer_before_nodeMerge . aliases . or_default (),
          acquiree_before_nodeMerge . aliases . or_default () ],
      & updated_acquirer . home_skgrepo, config,
      & |alias : &String| -> String { alias . clone () } );
    updated_acquirer . aliases =
      MSV::Specified (combined); }
  { // Combine follows
    let mut combined : Vec<RelPartner<ID>> = combine_rel_partners (
      & [ acquirer_before_nodeMerge . follows . or_default (),
          acquiree_before_nodeMerge . follows . or_default () ] );
    combined . retain (not_own);
    updated_acquirer . follows =
      MSV::Specified (combined); }
  { // Combine hides, filtering to hide
    // nothing that the acquirer contains, and nothing either member
    // showed through its followees pre-merge: if it was
    // contained in one member's followee and unhidden by (and not
    // contained in) that member, the merge keeps showing it -- one
    // member's hide never silences the other's view. ("Something
    // like the intersection": exactly the intersection when both
    // members could see the id through some followee.)
    let mut combined : Vec<RelPartner<ID>> = combine_rel_partners (
      & [ acquirer_before_nodeMerge . hides
            . or_default (),
          acquiree_before_nodeMerge . hides
            . or_default () ] );
    combined . retain ( // if it's in 'new_contains', then it's not here
      |m| ! new_contains . contains ( &key (&m . member) ));
    combined . retain (
      |m| ! shown_pre_merge . contains ( &key (&m . member) ));
    combined . retain (not_own);
    updated_acquirer . hides =
      MSV::Specified (combined); }
  Ok (updated_acquirer) }

/// Combines lists of relation partners (compose both, concatenate
/// acquiree-after-acquirer, dedup, decompose): relRepos are preserved, so
/// a merge cannot silently de-privatize a relationship. On a member both
/// sides carry ('key' says which members are one), the more private
/// skgrepo wins (the safe tie-break); every skgrepo clamps at the
/// acquirer's home, since no section may be more public than its home.
/// Each record is kept as the first list naming its member names it.
fn combined_rel_partners<M : Clone, K : PartialEq> (
  lists  : &[&[RelPartner<M>]],
  home   : &SkgrepoName,
  config : &SkgConfig,
  key    : &dyn Fn (&M) -> K,
) -> Vec<RelPartner<M>> {
  let mut out : Vec<RelPartner<M>> = Vec::new ();
  for list in lists {
    for m in *list {
      let skgrepo : SkgrepoName = config . more_private_of (
        m . relRepo . clone (), home . clone () );
      match out . iter_mut ()
        . find ( |o| key (&o . member) == key (&m . member) ) {
        Some (existing) => {
          existing . relRepo = config . more_private_of (
            existing . relRepo . clone (), skgrepo ); }
        None => out . push ( RelPartner::at_relRepo (
          skgrepo, m . member . clone () )), }} }
  out }

/// The ids 'node' shows as unintegrated content of the members of
/// its followed-and-followers folder: contained by some member its followed-and-followers folder shows
/// ('follows_folder_members_shown': a node it follows, or one following it,
/// or another mirror of it, that it does not hide), neither hidden by
/// it nor among its own contents,
/// and contained by no owned note but that member
/// ('owned_notes_containing'; 'docs/glossary.org', "what a member
/// shows"). Every record counts, since a nodeMerge is built from the
/// graph, not from what a view drew. A partner with no disk entry
/// contributes nothing. Each is its pid, as the lists are compared.
fn gnids_shown_through_follows_folder_members (
  node   : &Graphnode,
  graph  : &InRustGraph,
  config : &SkgConfig,
) -> Result<HashSet<ID>, Box<dyn Error>> {
  let key = |gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let mut shown : HashSet<ID> = HashSet::new ();
  let hides : HashSet<ID> =
    members_of ( node . hides . or_default () ) . iter () . map (key) . collect ();
  let contains : HashSet<ID> =
    members_of ( & node . contains ) . iter () . map (key) . collect ();
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (config);
  for partner_gnid in follows_folder_members_shown (
    graph, &unrestricted, &node . pid,
    &members_of ( node . follows . or_default () ))
  { let Some (partner) = graphnode_from_graph (graph, &partner_gnid)
    else { continue; };
    for gnid in members_of ( & partner . contains ) . iter () . map (key) {
      if ! hides . contains (&gnid)
        && ! contains . contains (&gnid)
        && owned_notes_containing (
             graph, config, &unrestricted, &gnid,
             &[ partner . pid . clone () ], None ) . is_empty ()
      { shown . insert ( gnid ); }} }
  Ok (shown) }

/// The title a nodeMerge gives the acquiree's text preserver.
fn acquiree_text_preserver_title (
  acquiree_title : &str,
) -> String {
  format! ( "MERGED: {}", acquiree_title ) }

/// Create an acquiree_text_preserver from the acquiree's data
fn create_acquiree_text_preserver(acquiree: &Graphnode) -> Graphnode {
  Graphnode {
    title: acquiree_text_preserver_title (&acquiree . title),
    echoed_fields: EchoedFields::default (),
    overPrivateText_telescope: false,
    aliases: MSV::Unspecified,
    home_skgrepo: acquiree . home_skgrepo . clone(),
    pid: ID(uuid::Uuid::new_v4() . to_string()),
    extra_ids: vec![],
    body: acquiree . body . clone(),
    contains                     : vec![],
    follows                        : MSV::Specified(vec![]),
    hides                        : MSV::Specified(vec![]),
    flags                        : if flag_is_true (
      &acquiree . flags, Flag::NoSearchMatching)
      { vec![Flag::NoSearchMatching] }
      else { Vec::new () },
    attribution                  : None,
  }}

#[cfg(test)]
mod flag_tests {
  use super::*;
  use crate::types::config::Skgrepo;
  use crate::types::nodes::complete::{empty_graphnode, flag_is_true};
  use std::collections::HashMap;
  use std::path::PathBuf;

  fn config () -> SkgConfig {
    let skgrepo : SkgrepoName = SkgrepoName::from ("owned");
    SkgConfig::fromSkgreposAndTantivyFolder (
      HashMap::from ([(skgrepo . clone (), Skgrepo {
        name         : skgrepo,
        abbreviation : None,
        path         : PathBuf::from ("owned"),
        owned        : true, })]),
      "/tmp/none" )
  }

  #[test]
  fn merge_search_matching_is_and_while_preserver_keeps_acquiree_value () {
    for (acquirer_value, acquiree_value, expected) in [
      (false, false, false),
      (false, true,  false),
      (true,  false, false),
      (true,  true,  true),
    ] {
      let mut acquirer : Graphnode = Graphnode {
        pid          : ID::from ("A"),
        home_skgrepo : SkgrepoName::from ("owned"),
        .. empty_graphnode () };
      let mut acquiree : Graphnode = Graphnode {
        pid          : ID::from ("B"),
        home_skgrepo : SkgrepoName::from ("owned"),
        .. empty_graphnode () };
      acquirer . flags . extend ([
        Flag::Had_ID_Before_Import,
        Flag::Was_Overloaded]);
      acquiree . flags . push (Flag::Had_ID_Before_Import);
      if acquirer_value {
        acquirer . flags . push (Flag::NoSearchMatching); }
      if acquiree_value {
        acquiree . flags . push (Flag::NoSearchMatching); }
      let preserver : Graphnode = create_acquiree_text_preserver (&acquiree);
      let merged : Graphnode = acquirer_after_nodeMerge (
        &config (),
        &InRustGraph::from_graphnodes (&[ acquirer . clone (), acquiree . clone () ]),
        &acquirer, &acquiree, &preserver, &HashSet::new ())
        . unwrap ();
      assert_eq! ( flag_is_true (
        &merged . flags, Flag::NoSearchMatching), expected );
      assert! (flag_is_true (
        &merged . flags, Flag::Had_ID_Before_Import));
      assert! (flag_is_true (
        &merged . flags, Flag::Was_Overloaded));
      assert_eq! ( flag_is_true (
        &preserver . flags, Flag::NoSearchMatching), acquiree_value );
      assert_eq! (preserver . flags,
        if acquiree_value { vec![Flag::NoSearchMatching] }
        else { Vec::new () }); }
  }

  /// A follower that A does not hide shows its content under A, so what
  /// it adds is shown through it; a follower A hides shows nothing.
  #[test]
  fn what_a_follower_adds_is_shown_through_it_unless_hidden () {
    let owned = |pid : &str| -> Graphnode { Graphnode {
      pid          : ID::from (pid),
      title        : pid . to_string (),
      home_skgrepo : SkgrepoName::from ("owned"),
      .. empty_graphnode () } };
    let at_home = |pids : &[&str]| -> Vec<RelPartner<ID>> {
      rel_partners_at_relRepo (
        &SkgrepoName::from ("owned"),
        pids . iter () . map ( |pid| ID::from (*pid) ) . collect () ) };
    let mut a : Graphnode = owned ("A");
    a . contains = at_home (&["x"]);
    a . hides = MSV::Specified ( at_home (&["G"]) );
    let mut f : Graphnode = owned ("F");
    f . follows = MSV::Specified ( at_home (&["A"]) );
    f . contains = at_home (&["x", "y"]);
    let mut g : Graphnode = owned ("G");
    g . follows = MSV::Specified ( at_home (&["A"]) );
    g . contains = at_home (&["z"]);
    let graph : InRustGraph = InRustGraph::from_graphnodes (
      &[ a . clone (), f, g, owned ("x"), owned ("y"), owned ("z") ] );
    assert_eq! (
      gnids_shown_through_follows_folder_members (&a, &graph, &config ()) . unwrap (),
      HashSet::from ([ ID::from ("y") ]) ); }
}
