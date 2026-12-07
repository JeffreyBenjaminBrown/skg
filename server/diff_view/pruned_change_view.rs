//! The pruned change view: the viewforest the "all changes" buffer of
//! the diff view renders ('docs/diff-view.org', "C, R, U and D").
//!
//! C is the set of changed graphnodes. R is the set of content
//! origins reached from C by walking containerward through the union
//! of the graph straddle, and, where that reaches no settled note of
//! the user's, through mirrors too, to the roots of the user's beyond
//! them ('server/diff_view/root_walk.rs'); U is R, C and every node on
//! those walks; D is R minus the content origins that another kept
//! content origin reaches inside U, containerward or by the walks'
//! follow steps. The view extends contentward from each d in D, and
//! followerward or followeeward along each follow step: a node in U is
//! shown editable with its whole content list, a member outside U is
//! a write-protected member shown without its content. The refresh
//! draws the viewforest in diff-view mode
//! ('server/refresh/diff_view.rs').
//!
//! The merges and skgrepo-changes buffers render pruned change views over
//! subsets of C ('prunedChangeView_sets_for_merges',
//! 'prunedChangeView_sets_for_skgrepo_changes'). The order-only buffer
//! renders no pruned change view: it is a flat list of the nodes whose
//! only change is the order of a list.

use crate::dbs::in_rust_graph::relation_accessors::RelationRole;
use crate::graph_straddle::types::GraphStraddle;
use crate::diff_view::change_leaves::{
  ChangeLeaves, LeafKey, NodeAspect, RelationshipAspect};
use crate::prominence::climb_containerward_to_content_origins_via;
use crate::diff_view::root_walk::{RootWalkGraph, WalkThroughMirrors};
use crate::diff_view::processed_store::ProcessedStore;
use crate::diff_view::processed_requests::set_processed_facts_in_viewforest;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::types::misc::{ID, SkgrepoChange};
use crate::types::tree::forest::{ViewForest, editable_gnids, in_content_position};
use crate::types::viewnode::{Viewnode, ViewnodeKind, Vognode};
use crate::types::viewnode::diff::{ChangeFacts, HomeSkgrepoMoveFact};
use crate::types::views_state::DiffViewBufferKind;

use ego_tree::{NodeId, NodeRef};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::{Arc, Mutex, OnceLock};

/// The sets that define a pruned change view. See the module comment.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct PrunedChangeViewSets {
  pub c : BTreeSet<ID>,
  pub r : BTreeSet<ID>,
  pub u : BTreeSet<ID>,
  pub d : BTreeSet<ID>,
  /// The follow steps the walks through mirrors took, each '(from,
  /// to)': 'to' is drawn above 'from', which stands, editable, in its
  /// flock folder.
  pub follow_steps : BTreeSet<(ID, ID)>,
}

impl PrunedChangeViewSets {
  /// Where the walk within U goes up from 'gnid': its containers, and
  /// the nodes the follow steps from it reach.
  pub fn up_within_walks (
    &self,
    graph : &RootWalkGraph,
    gnid  : &ID,
  ) -> Vec<ID> {
    let mut up : Vec<ID> = graph . containers (gnid);
    up . extend ( self . follow_steps . range (
                    ( gnid . clone (), ID::from ("") ) .. )
                  . take_while ( |(from, _)| from == gnid )
                  . map ( |(_, to)| to . clone () ));
    up }

  /// Whether a follow step reaches 'to' from 'from': the member 'from'
  /// of the flock folder of 'to' is drawn editable.
  pub fn has_follow_step (
    &self,
    from : &ID,
    to   : &ID,
  ) -> bool {
    self . follow_steps . contains (&( from . clone (), to . clone () )) }

  /// Whether a follow step reaches 'to': its flock folder is drawn.
  pub fn is_reached_by_a_follow_step (
    &self,
    to : &ID,
  ) -> bool {
    self . follow_steps . iter () . any ( |(_, reached)| reached == to ) }
}

/// The pruned change view sets of each buffer kind. The graph
/// straddle holds one ('GraphStraddle::prunedChangeView_cache'). The
/// sets of a buffer over all its changes are computed on first use, and
/// persist with the straddle across requests; those of an unprocessed
/// buffer depend on the marks too, and are kept with the store's
/// generation they were computed at ('ProcessedStore::generation'),
/// until another is asked for.
pub struct PrunedChangeViewCache {
  sets_by_buffer_kind :
    HashMap<DiffViewBufferKind, OnceLock<Arc<PrunedChangeViewSets>>>,
  unprocessed_sets_by_buffer_kind :
    Mutex<HashMap<DiffViewBufferKind, (u64, Arc<PrunedChangeViewSets>)>>,
}

impl Default for PrunedChangeViewCache {
  fn default (
  ) -> PrunedChangeViewCache {
    PrunedChangeViewCache {
      sets_by_buffer_kind :
        DiffViewBufferKind::EVERY . into_iter ()
        . map ( |diffView_buffer_kind| (diffView_buffer_kind, OnceLock::new ()) )
        . collect (),
      unprocessed_sets_by_buffer_kind : Mutex::new (HashMap::new ()), } }
}

/// The sets of the pruned change view that a buffer of the diff view
/// renders. The order-only buffer renders no pruned change view: its sets
/// are empty, so each of its roots is shown with its content as
/// write-protected members without their content. A transformed view's
/// C and U are all of C, so that each node it draws shows its changes
/// and a changed node is editable where it is first drawn, and its R
/// and D are empty: it keeps the roots it has. An unprocessed buffer's
/// sets are those of its buffer of all changes over the part of that
/// buffer's C with an unprocessed change ('unprocessed_changed_pids'),
/// by the marks of 'store'. Cached ('PrunedChangeViewCache').
pub fn prunedChangeView_sets_of_buffer (
  straddle             : &GraphStraddle,
  diffView_buffer_kind : DiffViewBufferKind,
  store                : &ProcessedStore,
) -> Arc<PrunedChangeViewSets> {
  let cache : &PrunedChangeViewCache = &straddle . prunedChangeView_cache;
  if diffView_buffer_kind . unprocessed_only () {
    let mut held = cache . unprocessed_sets_by_buffer_kind . lock ()
      . unwrap_or_else ( |poisoned| poisoned . into_inner () );
    if let Some ((generation, sets)) = held . get (&diffView_buffer_kind) {
      if *generation == store . generation () { return sets . clone (); }}
    let sets : Arc<PrunedChangeViewSets> = Arc::new (
      unprocessed_prunedChangeView_sets (straddle, diffView_buffer_kind, store) );
    held . insert ( diffView_buffer_kind, (store . generation (), sets . clone ()) );
    return sets; }
  cache . sets_by_buffer_kind [&diffView_buffer_kind]
    . get_or_init ( || Arc::new ( match diffView_buffer_kind {
      DiffViewBufferKind::AllChanges =>
        prunedChangeView_sets (straddle),
      DiffViewBufferKind::OwningSideChanges =>
        prunedChangeView_sets_over (
          straddle, straddle . changed_pids () . out_changed . clone () ),
      DiffViewBufferKind::Merges =>
        prunedChangeView_sets_for_merges (straddle),
      DiffViewBufferKind::SkgrepoChanges =>
        prunedChangeView_sets_for_skgrepo_changes (straddle),
      DiffViewBufferKind::TransformedView => {
        let c : BTreeSet<ID> = straddle . changed_pids () . all ();
        PrunedChangeViewSets { u : c . clone (), c, .. PrunedChangeViewSets::default () } },
      _ => PrunedChangeViewSets::default (), } ))
    . clone () }

/// The sets of the unprocessed buffer 'diffView_buffer_kind', by the
/// marks of 'store'. The merges buffer's keeps each merge one of whose
/// two nodes has an unprocessed change; the skgrepo-changes buffer's,
/// the recorders of an unprocessed skgrepo move; the order-only
/// buffer's are empty, as its buffer of all changes' are.
fn unprocessed_prunedChangeView_sets (
  straddle             : &GraphStraddle,
  diffView_buffer_kind : DiffViewBufferKind,
  store                : &ProcessedStore,
) -> PrunedChangeViewSets {
  let unprocessed : BTreeSet<ID> = unprocessed_changed_pids (straddle, store);
  match diffView_buffer_kind . of_all_changes () {
    DiffViewBufferKind::AllChanges =>
      prunedChangeView_sets_over (straddle, unprocessed),
    DiffViewBufferKind::OwningSideChanges =>
      prunedChangeView_sets_over (
        straddle, unprocessed_recorders (straddle, store) ),
    DiffViewBufferKind::Merges => {
      let mut c : BTreeSet<ID> = BTreeSet::new ();
      for acquiree in &straddle . changed_pids () . out_changed {
        let Some (acquirer) : Option<ID> = straddle . acquirer_of (acquiree)
          else { continue; };
        if unprocessed . contains (acquiree) || unprocessed . contains (&acquirer) {
          c . insert ( acquiree . clone () );
          c . insert (acquirer); }}
      prunedChangeView_sets_over (straddle, c) },
    DiffViewBufferKind::SkgrepoChanges => {
      let leaves : &ChangeLeaves = straddle . change_leaves ();
      let c : BTreeSet<ID> = leaves . recorders ()
        . filter ( |recorder| leaves . leaves_under (recorder) . iter ()
          . any ( |leaf| leaf_is_a_skgrepo_change (&leaf . key)
                         && ! store . is_processed (&leaf . key, leaf . fingerprint) ))
        . cloned ()
        . collect ();
      prunedChangeView_sets_over (straddle, c) },
    _ => PrunedChangeViewSets::default (), } }

/// The changed nodes with an unprocessed change: C ('docs/diff-view.org',
/// "C") read off the leaves 'store' does not mark at their fingerprints.
/// Each recorder of such a leaf ('unprocessed_recorders'), and the
/// member of each such leaf of a relationship's existence. Only nodes
/// in either graph.
pub fn unprocessed_changed_pids (
  straddle : &GraphStraddle,
  store    : &ProcessedStore,
) -> BTreeSet<ID> {
  let leaves : &ChangeLeaves = straddle . change_leaves ();
  let mut c : BTreeSet<ID> = BTreeSet::new ();
  for recorder in leaves . recorders () {
    for leaf in leaves . leaves_under (recorder) {
      if store . is_processed (&leaf . key, leaf . fingerprint) { continue; }
      c . insert ( recorder . clone () );
      match &leaf . key {
        LeafKey::Relationship {
          relationship, aspect : RelationshipAspect::Existence } =>
          { c . insert ( relationship . member . clone () ); },
        _ => {}, }}}
  c . retain ( |pid| straddle . node_in_either_graph (pid) );
  c }

/// The owning side of the unprocessed changes: each node recording a
/// change-forest leaf that 'store' does not mark at its fingerprint.
pub fn unprocessed_recorders (
  straddle : &GraphStraddle,
  store    : &ProcessedStore,
) -> BTreeSet<ID> {
  let leaves : &ChangeLeaves = straddle . change_leaves ();
  leaves . recorders ()
    . filter ( |recorder| ! leaves . node_is_processed (store, recorder) )
    . cloned ()
    . collect () }

/// The sets of the pruned change view over all of C.
pub fn prunedChangeView_sets (
  straddle : &GraphStraddle,
) -> PrunedChangeViewSets {
  prunedChangeView_sets_over ( straddle, straddle . changed_pids () . all () ) }

/// The sets of a pruned change view over the changed nodes 'c'.
pub fn prunedChangeView_sets_over (
  straddle : &GraphStraddle,
  c        : BTreeSet<ID>,
) -> PrunedChangeViewSets {
  let graph : RootWalkGraph = RootWalkGraph::new (straddle);
  let containers_of = |gnid : &ID| -> Vec<ID> { graph . containers (gnid) };
  let mut sets : PrunedChangeViewSets = PrunedChangeViewSets {
    u : c . clone (), c, .. PrunedChangeViewSets::default () };
  for changed in sets . c . clone () {
    let (walk, content_origins) : (Vec<ID>, HashSet<ID>) =
      climb_containerward_to_content_origins_via (&containers_of, &changed);
    if ! graph . content_origins_are_settled (&content_origins) {
      if let Some (beyond) = graph . walk_through_mirrors (&walk) {
        let WalkThroughMirrors { passed, root, follow_steps } = beyond;
        sets . u . extend (passed);
        sets . r . insert (root);
        sets . follow_steps . extend (follow_steps); }}
    sets . u . extend (walk);
    sets . r . extend (content_origins); }
  sets . u . extend ( sets . r . iter () . cloned () );
  sets . d = {
    let up_of = |gnid : &ID| -> Vec<ID> { sets . up_within_walks (&graph, gnid) };
    kept_content_origins (&sets . r, &sets . u, &up_of, &BTreeSet::new ()) };
  sets }

/// The sets of the merges buffer's pruned change view, over the nodes
/// involved in nodeMerges since HEAD: for each acquiree (a node of the
/// before-graph only, which an after-graph node lists as an extra ID),
/// the acquiree and its acquirer. The acquiree's text preserver is not
/// in C; it is shown as a new member of the acquirer's content.
pub fn prunedChangeView_sets_for_merges (
  straddle : &GraphStraddle,
) -> PrunedChangeViewSets {
  let mut c : BTreeSet<ID> = BTreeSet::new ();
  for acquiree in &straddle . changed_pids () . out_changed {
    let Some (acquirer) : Option<ID> = straddle . acquirer_of (acquiree)
      else { continue; };
    c . insert ( acquiree . clone () );
    c . insert (acquirer); }
  prunedChangeView_sets_over (straddle, c) }

/// The sets of the skgrepo-changes buffer's pruned change view, over
/// the recorders of the change leaves whose aspect is the home skgrepo
/// or the relRepo: the nodes whose home skgrepo moved, and the
/// recorders of the relationships whose relRepo moved.
pub fn prunedChangeView_sets_for_skgrepo_changes (
  straddle : &GraphStraddle,
) -> PrunedChangeViewSets {
  let leaves : &ChangeLeaves = straddle . change_leaves ();
  let c : BTreeSet<ID> =
    leaves . recorders ()
    . filter ( |recorder|
      leaves . leaves_under (recorder) . iter ()
      . any ( |leaf| leaf_is_a_skgrepo_change (&leaf . key) ) )
    . cloned ()
    . collect ();
  prunedChangeView_sets_over (straddle, c) }

/// A home skgrepo move or a relRepo move.
fn leaf_is_a_skgrepo_change (
  key : &LeafKey,
) -> bool {
  matches! ( key,
             LeafKey::Node { aspect : NodeAspect::HomeSkgrepo, .. }
             | LeafKey::Relationship { aspect : RelationshipAspect::RelRepo, .. } ) }

/// The containers of a node in either graph of the straddle, sorted by ID.
pub fn union_containers (
  straddle : &GraphStraddle,
  gnid    : &ID,
) -> Vec<ID> {
  straddle . partners (gnid, RelationRole::CONTAINER) . into_iter ()
    . map ( |partner| partner . id )
    . collect () }

/// D: process R sorted by ID; discard each content origin whose
/// walk within U, up 'up_of' (its containers and the follow steps from
/// it), reaches a content origin still kept. Of
/// two content origins on a shared cycle, exactly one is kept. The
/// 'pinned' nodes (a buffer's standing roots, at a rerender) are kept
/// before the rest is processed, and never discarded; those not in R
/// are not returned.
pub(crate) fn kept_content_origins (
  r      : &BTreeSet<ID>,
  u      : &BTreeSet<ID>,
  up_of  : &dyn Fn (&ID) -> Vec<ID>,
  pinned : &BTreeSet<ID>,
) -> BTreeSet<ID> {
  let mut kept : BTreeSet<ID> = r . union (pinned) . cloned () . collect ();
  for content_origin in r . difference (pinned) {
    let reaches_a_kept_content_origin : bool = {
      let mut seen : HashSet<ID> = HashSet::from ([ content_origin . clone () ]);
      let mut frontier : Vec<ID> = vec! [ content_origin . clone () ];
      let mut found : bool = false;
      while let Some (current) = frontier . pop () {
        for up in up_of (&current) {
          if ! u . contains (&up) || ! seen . insert (up . clone ()) {
            continue; }
          if kept . contains (&up) {
            found = true; break; }
          frontier . push (up); }
        if found { break; }}
      found };
    if reaches_a_kept_content_origin {
      kept . remove (content_origin); }}
  kept . intersection (r) . cloned () . collect () }

/// What a buffer of the diff view gets in the refresh's tail:
/// its '(processed ...)' facts, and in the skgrepo-changes buffer each
/// moved vognode's home skgrepo move
/// ('set_homeSkgrepoMove_facts_in_viewforest').
pub fn set_diffView_facts_in_viewforest (
  viewforest           : &mut ViewForest,
  straddle             : &GraphStraddle,
  diffView_buffer_kind : DiffViewBufferKind,
  store                : &ProcessedStore,
  graph                : &InRustGraph,
) {
  set_processed_facts_in_viewforest (
    viewforest, straddle . change_leaves (), store, graph );
  if diffView_buffer_kind . of_all_changes () == DiffViewBufferKind::SkgrepoChanges {
    set_homeSkgrepoMove_facts_in_viewforest (viewforest, straddle ); }}

/// On each occurrence whose home skgrepo moved: the move,
/// and, when the nearest vognode ancestor whose home moved moved the
/// same way, that ancestor's letter. Computed like
/// 'repoBoundary', against the nearest moved ancestor. On
/// every other occurrence, neither (a rerender may follow
/// a commit that made a move part of HEAD).
pub fn set_homeSkgrepoMove_facts_in_viewforest (
  viewforest : &mut ViewForest,
  straddle   : &GraphStraddle,
) {
  let facts : Vec<(NodeId, Option<HomeSkgrepoMoveFact>)> =
    viewforest . nodes ()
    . filter_map ( |node| {
      let ViewnodeKind::Vognode (Vognode::Occurrence (t)) =
        &node . value () . kind else { return None; };
      let home_skgrepo_move : Option<HomeSkgrepoMoveFact> =
        straddle . node_changes (&t . gnid) . home
        . map ( |skgrepo_change| {
          let moved_like_ancestor : Option<String> =
            nearest_moved_vognode_ancestor (node, straddle)
            . filter ( |(_, ancestor_move)| *ancestor_move == skgrepo_change )
            . map ( |(generation, _)| ancestor_letter (generation) );
          HomeSkgrepoMoveFact { skgrepo_change, moved_like_ancestor } } );
      Some (( node . id (), home_skgrepo_move )) } )
    . collect ();
  for (treeid, home_skgrepo_move) in facts {
    let mut viewnode = // an occurrence, by the filter above
      viewforest . as_internal_tree_mut () . get_mut (treeid) . unwrap ();
    let facts : &mut ChangeFacts = &mut viewnode . value () . change_facts;
    facts . home_skgrepo_move = home_skgrepo_move; }}

/// The ancestor generation (1 = viewparent, counting every viewnode
/// between) and the home skgrepo move of the nearest unrestricted
/// vognode ancestor whose home skgrepo moved.
fn nearest_moved_vognode_ancestor (
  node     : NodeRef<Viewnode>,
  straddle : &GraphStraddle,
) -> Option<(usize, SkgrepoChange)> {
  node . ancestors () . enumerate ()
    . find_map ( |(index, ancestor)| match &ancestor . value () . kind {
      ViewnodeKind::Vognode (Vognode::Occurrence (t)) =>
        straddle . node_changes (&t . gnid) . home
        . map ( |home_skgrepo_move| (index + 1, home_skgrepo_move) ),
      _ => None, } ) }

/// The letter the relationship heralds give an ancestor generation:
/// a for 1 (the viewparent), b for 2, and so on; '{N}' past z.
fn ancestor_letter (
  generation : usize,
) -> String {
  if (1 ..= 26) . contains (&generation) {
    char::from ( b'a' + (generation - 1) as u8 ) . to_string ()
  } else { format! ( "{{{}}}", generation ) }}

/// The nodes a buffer of the diff view makes editable: those it
/// has an editable occurrence of, wherever it sits, and the deleted
/// nodes it shows as ghosts in content position. A
/// ghost in content position counts, since its old
/// content is editable nowhere and shown there. The change-forest
/// leaves these nodes record are the changes editable in the buffer.
pub fn nodes_editable_in_diffView (
  viewforest : &ViewForest,
) -> HashSet<ID> {
  let historical_in_content_position : HashSet<ID> =
    viewforest . nodes () . filter_map ( |node| match &node . value () . kind {
      ViewnodeKind::Vognode (Vognode::Ghost (h))
        if in_content_position (node) =>
        Some ( h . gnid . clone () ),
      _ => None, } )
    . collect ();
  editable_gnids (viewforest) . into_iter ()
    . chain (historical_in_content_position)
    . collect () }