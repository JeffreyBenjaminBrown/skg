//! Processed requests and '(processed ...)' change facts
//! ('docs/diff-view.org', "Processed marks"), the places where the
//! processed store meets a viewforest. Both rest on one
//! rule, 'leaves_named_at': which change-forest leaves a headline
//! names.
//!
//! A save consumes the processed requests of the buffer it saves, in
//! any buffer ('consume_processed_requests'): after the graph edits
//! succeed, each '(editRequest (processed ...))' or '(editRequest (unprocessed
//! ...))' sets or
//! clears the marks of the leaves it names, at their fingerprints in
//! the graph straddle brought up to date with the save. A request that
//! names no current change is dropped with a warning. A save that stops
//! for a confirmation consumes nothing. Validation has refused a save
//! in which two headlines name one leaf, one processed and the other
//! unprocessed ('find_contradictory_processed_requests', which reads
//! 'NamedLeafSet').
//!
//! At the tail of the refresh of a buffer of the diff view, the
//! '(processed ...)' change facts are set from the store, and the
//! '(leaves ...)' facts, which tell the clients what a request on a
//! headline may name, from the same rule
//! ('set_processed_facts_in_viewforest').

use crate::types::tree::forest::stands_in_containerward_chain;
use crate::diff_view::change_leaves::{
  ChangeLeaves, LeafKey, NewNodeWalk, NodeAspect, RelationshipAspect};
use crate::diff_view::named_leaf_set::{
  LeafKinds, NamedLeafSet, NamedLeaves, RelationshipsNamedElsewhere};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::{
  RelationRole, RelationshipKey};
use crate::graph_straddle::build::current_graph_straddle_in_slot;
use crate::graph_straddle::types::GraphStraddle;
use crate::diff_view::processed_store::ProcessedStore;
use crate::types::env::{RuntimeGeneration, SkgEnv};
use crate::types::errors::{HeadlineName, with_org_subheadlines};
use crate::types::misc::ID;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::{
  PropertyMember, Viewnode, ViewnodeKind,
  Vognode};
use crate::types::viewnode::folder::{FOLLOWS_FOLDER_MEMBER_ROLES, Folder};
use crate::types::viewnode::diff::{
  ChangeFacts, ChangesetMarkerKind, LeavesFact, ChangeViewnode, DiffObject,
  NodeChange, ProcessedRequest};

use ego_tree::{NodeId, NodeMut, NodeRef};
use std::collections::{BTreeSet, HashSet};
use std::sync::{Arc, MutexGuard};

/// After a save's graph edits succeeded: apply the saved buffer's
/// processed requests to the store, against the graph straddle in
/// 'graph_straddle_slot' brought up to date with 'runtime', and write the
/// store back. Returns the warnings to show. Builds no straddle when the
/// buffer carries no request.
pub fn consume_processed_requests (
  viewforest          : &ViewForest,
  env                 : &SkgEnv,
  runtime             : &RuntimeGeneration,
  graph_straddle_slot : &mut Option<Arc<GraphStraddle>>,
) -> Vec<String> {
  let requests : Vec<RequestedProcessed> =
    processed_requests_in_viewforest (viewforest, &runtime . graph);
  if requests . is_empty () { return Vec::new (); }
  let straddle : Arc<GraphStraddle> =
    match current_graph_straddle_in_slot (
      graph_straddle_slot, &runtime . config, runtime . graph . clone () ) {
      Ok (straddle) => straddle,
      Err (e) => return vec! [ format! (
        "Processed requests were not applied: {}", e ) ], };
  let mut store : MutexGuard<ProcessedStore> =
    env . runtime . lock_processed_store ();
  let mut warnings : Vec<String> =
    apply_processed_requests (&requests, straddle . change_leaves (), &mut store);
  if let Err (e) = store . save ( &runtime . config . processed_marks_path () ) {
    warnings . push ( format! (
      "The processed marks were applied but not written to disk: {}", e )); }
  warnings }

/// Whether some headline of 'viewforest' carries a processed request.
pub fn viewforest_has_processed_requests (
  viewforest : &ViewForest,
) -> bool {
  viewforest . root () . descendants ()
    . any ( |node| node . value () . processed_request . is_some () ) }

/// One processed request, read from the saved buffer.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RequestedProcessed {
  pub processed : bool,
  pub named    : NamedLeaves,
  /// The headline carrying the request, which a warning names.
  pub headline : HeadlineName,
}

/// Every processed request in the saved buffer, with the leaves it
/// names. IDs resolve through 'graph' (the graph after the save),
/// falling back to the ID as written, except a ghost's,
/// which names a node of the before-graph.
pub fn processed_requests_in_viewforest (
  viewforest : &ViewForest,
  graph      : &InRustGraph,
) -> Vec<RequestedProcessed> {
  let pid_of = |gnid : &ID| -> ID {
    graph . pid_else_raw_id (gnid) };
  viewforest . root () . descendants ()
    . filter_map ( |node| {
      let request : &ProcessedRequest = node . value () . processed_request . as_ref () ?;
      let named : NamedLeaves = leaves_named_at (node, &request . objects, &pid_of) ?;
      Some ( RequestedProcessed {
        processed : request . processed,
        named,
        headline : node . value () . headline_name (), } ) } )
    . collect () }

/// The leaves that a request naming the diff objects 'objects' at
/// 'node' names. No objects names what the headline's '(leaves ...)'
/// can list: on a vognode both of its objects (only 'rel' on an
/// unknown viewnode or a restricted viewnode), on a changeset marker
/// 'rel'; a property member and any other change viewnode have one
/// object. On a vognode 'node' names every leaf its node records but
/// the relationships its 'rel' or a headline under it names
/// ('relationships_named_elsewhere'); on a changeset marker, the own
/// leaves of the members of the relationships it gathers. Beside a
/// walk, 'node' and 'rel' also filter what it reaches
/// ('LeafKinds::named_by_letters_among').
/// On a node of the containerward chain ('stands_in_containerward_chain'),
/// which shows only those two facts, 'node' names its node's existence
/// alone, when it is new or deleted, and 'rel' the containment the line
/// stands for: its node containing the line above it.
/// None for a viewnode that names no leaf.
fn leaves_named_at (
  node    : NodeRef<Viewnode>,
  objects : &BTreeSet<DiffObject>,
  pid_of  : &dyn Fn (&ID) -> ID,
) -> Option<NamedLeaves> {
  let mut named : NamedLeaves = Vec::new ();
  match &node . value () . kind {
    ViewnodeKind::Vognode (vognode) if stands_in_containerward_chain (node, true) => {
      let pid : ID = vognode_leaf_pid (node . value (), pid_of) ?;
      let is_gnid_only : bool = matches! (vognode, Vognode::GnidOnly (_));
      let objects : Vec<DiffObject> =
        if ! objects . is_empty () { objects . iter () . copied () . collect () }
        else if is_gnid_only { vec! [ DiffObject::Rel ] }
        else { vec! [ DiffObject::Node, DiffObject::Rel ] };
      for object in objects {
        match object {
          DiffObject::Node if ! is_gnid_only =>
            named . push ( NamedLeafSet::Leaf ( LeafKey::Node {
              pid : pid . clone (), aspect : NodeAspect::Existence } )),
          DiffObject::Rel =>
            named . extend ( relationships_to_viewparent (
              node, &pid, pid_of, RelationshipAspect::Existence )
              . into_iter () . map (NamedLeafSet::Leaf) ),
          _ => {}, }} },
    ViewnodeKind::Vognode (vognode) => {
      let pid : ID = vognode_leaf_pid (node . value (), pid_of) ?;
      let is_gnid_only : bool = // no node it shows, one relationship
        matches! (vognode, Vognode::GnidOnly (_));
      let objects : Vec<DiffObject> =
        if ! objects . is_empty () {
          objects . iter () . copied () . collect ()
        } else if is_gnid_only { vec! [ DiffObject::Rel ] }
        else { vec! [ DiffObject::Node, DiffObject::Rel ] };
      let walk_leaf_kinds : LeafKinds =
        LeafKinds::named_by_letters_among (&objects);
      for object in objects {
        match object {
          DiffObject::Node if ! is_gnid_only =>
            named . push ( NamedLeafSet::OwnLeavesOf (
              pid . clone (),
              relationships_named_elsewhere (node, pid_of) )),
          DiffObject::Node => {},
          DiffObject::Rel =>
            named . extend ( relationships_to_viewparent (
              node, &pid, pid_of, RelationshipAspect::Existence )
              . into_iter () . map (NamedLeafSet::Leaf) ),
          DiffObject::NewContent =>
            named . push ( NamedLeafSet::NewNodesFrom (
              pid . clone (), NewNodeWalk::Contentward, walk_leaf_kinds )),
          DiffObject::NewOutward =>
            named . push ( NamedLeafSet::NewNodesFrom (
              pid . clone (), NewNodeWalk::Outward, walk_leaf_kinds )), }} },
    ViewnodeKind::PropertyMember (member) => {
      // The change-forest leaf of a property member belongs to the
      // folder's viewparent.
      let pid_of_folders_viewparent : ID =
        pid_of ( &grandparent_pid (node) ? );
      let aspect : NodeAspect = match member {
        PropertyMember::Alias { text, .. } => NodeAspect::Alias (text . clone ()),
        PropertyMember::ID { gnid, .. }    => NodeAspect::ExtraId (gnid . clone ()),
        PropertyMember::Flag { flag, .. }  => NodeAspect::Flag (*flag), };
      named . push ( NamedLeafSet::Leaf ( LeafKey::Node {
        pid : pid_of_folders_viewparent, aspect } )); },
    ViewnodeKind::ChangeViewnode (change) => {
      // A change viewnode hangs under its node.
      let parent : NodeRef<Viewnode> = node . parent () ?;
      let parent_pid = || -> Option<ID> {
        vognode_leaf_pid (parent . value (), pid_of) };
      match change {
        ChangeViewnode::OldText { .. } =>
          named . push ( NamedLeafSet::Leaf ( LeafKey::Node {
            pid : parent_pid () ?, aspect : NodeAspect::Text } )),
        ChangeViewnode::HomeSkgrepoMove { .. } =>
          named . push ( NamedLeafSet::Leaf ( LeafKey::Node {
            pid : parent_pid () ?, aspect : NodeAspect::HomeSkgrepo } )),
        ChangeViewnode::OtherChanges { .. } =>
          named . push ( NamedLeafSet::Leaf ( LeafKey::Node {
            pid : parent_pid () ?, aspect : NodeAspect::OtherChanges } )),
        ChangeViewnode::RelRepoMove { .. } =>
          named . extend ( relationships_to_viewparent (
            parent, &parent_pid () ?, pid_of,
            RelationshipAspect::RelRepo )
            . into_iter () . map (NamedLeafSet::Leaf) ),
        ChangeViewnode::ChangesetMarker { kind } => {
          let aspect : RelationshipAspect = match kind {
            ChangesetMarkerKind::Content   => RelationshipAspect::Existence,
            ChangesetMarkerKind::RelRepo   => RelationshipAspect::RelRepo, };
          let pid : ID = parent_pid () ?;
          if objects . is_empty () || objects . contains (&DiffObject::Rel) {
            named . push ( NamedLeafSet::ContentRelationshipsOf (
              pid . clone (), aspect )); }
          if objects . contains (&DiffObject::Node) {
            let drawn_members : Vec<ID> = parent . children ()
              . filter ( |sibling| matches! ( sibling . value () . kind,
                                              ViewnodeKind::Vognode (_) ))
              . filter_map ( |sibling| vognode_leaf_pid (sibling . value (), pid_of) )
              . collect ();
            named . push ( NamedLeafSet::MembersOwnLeavesOf (
              pid, aspect, drawn_members )); }},
        ChangeViewnode::BodyDiff { .. } =>
          return None, }},
    _ => return None, }
  Some (named) }

/// What 'node' on the vognode 'node' leaves to its 'rel' and the headlines under it
/// ('RelationshipsNamedElsewhere'): the relationship its 'rel' names;
/// that of each vognode under it and of each member of a partner
/// folder under it; and the aspects of the changeset markers under it.
fn relationships_named_elsewhere (
  node   : NodeRef<Viewnode>,
  pid_of : &dyn Fn (&ID) -> ID,
) -> RelationshipsNamedElsewhere {
  let relationship_of = |vognode : NodeRef<Viewnode>| -> Vec<RelationshipKey> {
    let Some (member_pid) : Option<ID> = vognode_leaf_pid (vognode . value (), pid_of)
      else { return Vec::new (); };
    relationships_to_viewparent (
      vognode, &member_pid, pid_of, RelationshipAspect::Existence ) . into_iter ()
    . filter_map ( |leaf| match leaf {
      LeafKey::Relationship { relationship, .. } => Some (relationship),
      LeafKey::Node { .. } => None, } )
    . collect () };
  let mut elsewhere : RelationshipsNamedElsewhere =
    RelationshipsNamedElsewhere::default ();
  elsewhere . relationships . extend ( relationship_of (node) );
  for child in node . children () {
    match &child . value () . kind {
      ViewnodeKind::Vognode (_) =>
        elsewhere . relationships . extend ( relationship_of (child) ),
      ViewnodeKind::Folder (_) =>
        elsewhere . relationships . extend (
          child . children ()
            . filter ( |member| matches! ( member . value () . kind,
                                           ViewnodeKind::Vognode (_) ))
            . flat_map (relationship_of) ),
      ViewnodeKind::ChangeViewnode (
        ChangeViewnode::ChangesetMarker { kind } ) => match kind {
        ChangesetMarkerKind::Content =>
          elsewhere . content_aspects . push (RelationshipAspect::Existence),
        ChangesetMarkerKind::RelRepo =>
          elsewhere . content_aspects . push (RelationshipAspect::RelRepo), },
      _ => {}, }}
  elsewhere }

/// The leaves of 'forest' that 'named' names.
fn keys_in_forest (
  named  : &NamedLeaves,
  forest : &ChangeLeaves,
) -> Vec<LeafKey> {
  named . iter ()
    . flat_map ( |set| set . keys_in_forest (forest) )
    . collect () }

/// Set the '(processed ...)' and '(leaves ...)' change facts of every
/// viewnode that carries them, and clear '(properties changed)' where
/// 'node' names no leaf. An object is processed when it names some
/// leaf of 'forest' and every leaf it names is marked at its current
/// fingerprint ('store'). On a vognode or a changeset marker,
/// '(processed ...)' names the objects of its '(leaves ...)' that are
/// processed; any other processed viewnode has a single object, and writes it bare,
/// '(processed)'. The '(leaves ...)' fact is 'leaves_fact_at'.
/// A modified node's 'Δ' ('(properties changed)') stands for what
/// 'node' names there ('leaves_named_at'), and so is not drawn where
/// its 'rel' and the headlines under it show every change it records.
pub fn set_processed_facts_in_viewforest (
  viewforest : &mut ViewForest,
  forest     : &ChangeLeaves,
  store      : &ProcessedStore,
  graph      : &InRustGraph,
) {
  let pid_of = |gnid : &ID| -> ID {
    graph . pid_else_raw_id (gnid) };
  let object_is_processed = |node : NodeRef<Viewnode>, objects : &[DiffObject]| -> bool {
    let keys : Vec<LeafKey> = keys_named_at (node, objects, forest, &pid_of);
    ! keys . is_empty () && forest . processed_of_leaves (store, &keys) };
  let processed_among = |node : NodeRef<Viewnode>, leaves : &Option<LeavesFact>|
                        -> Option<BTreeSet<DiffObject>> {
    let objects : BTreeSet<DiffObject> =
      leaves . iter () . flat_map ( |leaves| leaves . objects . iter () )
      . filter ( |object| object_is_processed (node, &[ **object ]) )
      . copied () . collect ();
    ( ! objects . is_empty () ) . then_some (objects) };
  let facts : Vec<(NodeId, Option<BTreeSet<DiffObject>>, Option<LeavesFact>, bool)> =
    viewforest . root () . descendants ()
    . filter_map ( |node| {
      let leaves : Option<LeavesFact> = leaves_fact_at (node, forest, &pid_of);
      let properties : bool =
        node . value () . change_facts . change . node
          == Some (NodeChange::PropertiesChanged)
        && leaves . as_ref () . is_some_and ( |leaves|
          leaves . objects . contains (&DiffObject::Node) );
      let processed : Option<BTreeSet<DiffObject>> =
        match &node . value () . kind {
          ViewnodeKind::Vognode (
            Vognode::Occurrence (_) | Vognode::Ghost (_) ) =>
            processed_among (node, &leaves),
          ViewnodeKind::Vognode (Vognode::GnidOnly (_)) =>
            object_is_processed (node, &[]) . then (BTreeSet::new),
          ViewnodeKind::ChangeViewnode ( ChangeViewnode::ChangesetMarker { .. } ) =>
            processed_among (node, &leaves),
          ViewnodeKind::PropertyMember (_) =>
            object_is_processed (node, &[]) . then (BTreeSet::new),
          ViewnodeKind::ChangeViewnode (change)
            if ! matches! (change, ChangeViewnode::BodyDiff { .. }) =>
            object_is_processed (node, &[]) . then (BTreeSet::new),
          _ => return None, };
      Some (( node . id (), processed, leaves, properties )) } )
    . collect ();
  for (treeid, processed, leaves, properties) in facts {
    let mut node_mut : NodeMut<Viewnode> = viewforest . get_mut (treeid) . unwrap ();
    let change_facts : &mut ChangeFacts = &mut node_mut . value () . change_facts;
    change_facts . processed = processed;
    change_facts . leaves = leaves;
    if ! properties
       && change_facts . change . node == Some (NodeChange::PropertiesChanged)
    { change_facts . change . node = None; }}}

/// The '(leaves N OBJECT...)' fact of 'node', from 'leaves_named_at':
/// on an occurrence or a ghost, each of 'node' and 'rel' that names a
/// leaf of 'forest'; on a changeset marker, 'rel' when it names one
/// ('node' there names what its members' own headlines show, so it is
/// never listed); on anything else no object. N is how many distinct
/// leaves of 'forest' a request naming those objects names, or a bare
/// one where none is listed. None when that is none.
fn leaves_fact_at (
  node   : NodeRef<Viewnode>,
  forest : &ChangeLeaves,
  pid_of : &dyn Fn (&ID) -> ID,
) -> Option<LeavesFact> {
  let names_some_leaf = |objects : &[DiffObject]| -> bool {
    ! keys_named_at (node, objects, forest, pid_of) . is_empty () };
  let listable : &[DiffObject] = match &node . value () . kind {
    ViewnodeKind::Vognode (
      Vognode::Occurrence (_)
      | Vognode::Ghost (_) ) => &[ DiffObject::Node, DiffObject::Rel ],
    ViewnodeKind::ChangeViewnode ( ChangeViewnode::ChangesetMarker { .. } ) =>
      &[ DiffObject::Rel ],
    _ => &[], };
  let objects : BTreeSet<DiffObject> =
    listable . iter () . copied ()
    . filter ( |object| names_some_leaf (&[ *object ]) )
    . collect ();
  if objects . is_empty () && ! listable . is_empty () { return None; }
  let count : usize = keys_named_at (
    node, &objects . iter () . copied () . collect::<Vec<_>> (),
    forest, pid_of ) . into_iter () . collect::<HashSet<LeafKey>> () . len ();
  ( count > 0 ) . then_some ( LeavesFact { count, objects } ) }

/// The leaves of 'forest' that a request naming 'objects' at 'node'
/// names. Several objects can name one leaf twice (a walk's 'node'
/// and the headline's own 'node' both name its existence leaf).
fn keys_named_at (
  node    : NodeRef<Viewnode>,
  objects : &[DiffObject],
  forest  : &ChangeLeaves,
  pid_of  : &dyn Fn (&ID) -> ID,
) -> Vec<LeafKey> {
  leaves_named_at ( node, &objects . iter () . copied () . collect (), pid_of )
    . map ( |named| keys_in_forest (&named, forest) )
    . unwrap_or_default () }

/// The ID a vognode's leaves are keyed by: a ghost's as
/// written (a node of the before-graph), any other's resolved by
/// 'pid_of'. None for a non-vognode.
pub(crate) fn vognode_leaf_pid (
  viewnode : &Viewnode,
  pid_of   : &dyn Fn (&ID) -> ID,
) -> Option<ID> {
  match &viewnode . kind {
    ViewnodeKind::Vognode (Vognode::Ghost (h)) =>
      Some ( h . gnid . clone () ),
    ViewnodeKind::Vognode (vognode) =>
      Some ( pid_of ( vognode . gnid () )),
    _ => None, } }

/// Set or clear the marks the requests name, at their fingerprints
/// in 'forest'. Returns a warning for each request that names no
/// current change.
pub fn apply_processed_requests (
  requests : &[RequestedProcessed],
  forest   : &ChangeLeaves,
  store    : &mut ProcessedStore,
) -> Vec<String> {
  let mut warnings : Vec<String> = Vec::new ();
  for request in requests {
    let keys : Vec<LeafKey> = keys_in_forest (&request . named, forest);
    if keys . is_empty () {
      warnings . push ( with_org_subheadlines (
        "A processed request names no current change; it was dropped.",
        &[ request . headline . clone () ] ));
      continue; }
    for key in keys {
      if request . processed {
        let fingerprint : u64 = forest . leaf_fingerprint (&key)
          . expect ("filtered to leaves of the forest");
        store . mark (key, fingerprint);
      } else { store . unmark (&key); }} }
  warnings }

/// The relationships by which a vognode is shown here, read from where
/// it stands: under a vognode, its viewparent's content; under a
/// partner folder, the relation of the folder, between it and the
/// folder's viewparent; under a flock folder, both sides of 'follows'
/// (the viewparent following it, and it following the viewparent), so that
/// the leaf of whichever side changed, or of both, is the member's.
/// For a node of the containerward chain ('stands_in_containerward_chain'),
/// the containment it stands for: it contains its viewparent. None at
/// a root, or under anything else.
pub(crate) fn relationships_to_viewparent (
  node   : NodeRef<Viewnode>,
  pid    : &ID,
  pid_of : &dyn Fn (&ID) -> ID,
  aspect : RelationshipAspect,
) -> Vec<LeafKey> {
  relationship_keys_to_viewparent (node, pid, pid_of, aspect)
    . unwrap_or_default () }

fn relationship_keys_to_viewparent (
  node   : NodeRef<Viewnode>,
  pid    : &ID,
  pid_of : &dyn Fn (&ID) -> ID,
  aspect : RelationshipAspect,
) -> Option<Vec<LeafKey>> {
  let parent : NodeRef<Viewnode> = node . parent () ?;
  let key_for_role = |role : RelationRole, partner : ID| -> LeafKey {
    let (recorder, member) : (ID, ID) =
      if role . is_first_role () { (pid . clone (), partner) } // the node records it
      else { (partner, pid . clone ()) };
    LeafKey::Relationship {
      relationship : RelationshipKey { relation : role . relation, recorder, member },
      aspect } };
  match &parent . value () . kind {
    ViewnodeKind::Vognode (_) if stands_in_containerward_chain (node, true) => {
      let viewparent : ID = vognode_leaf_pid (parent . value (), pid_of) ?;
      Some ( vec! [ key_for_role (RelationRole::CONTAINER, viewparent) ] ) },
    ViewnodeKind::Vognode (_) => {
      let viewparent : ID = vognode_leaf_pid (parent . value (), pid_of) ?;
      Some ( vec! [ key_for_role (RelationRole::CONTENT, viewparent) ] ) },
    ViewnodeKind::Folder (folder) => { // a property folder has no role
      let roles : Vec<RelationRole> = match folder {
        Folder::Follows => FOLLOWS_FOLDER_MEMBER_ROLES . to_vec (),
        _ => vec! [ folder . relation_member_role () ? ], };
      let folder_viewparent : ID = vognode_leaf_pid (
        parent . parent () ? . value (), pid_of ) ?;
      Some ( roles . into_iter ()
             . map ( |role| key_for_role (role, folder_viewparent . clone ()) )
             . collect () ) },
    _ => None, } }

/// The ID of the vognode two levels up: the node that owns a
/// property member's folder.
fn grandparent_pid (
  node : NodeRef<Viewnode>,
) -> Option<ID> {
  match &node . parent () ? . parent () ? . value () . kind {
    ViewnodeKind::Vognode (vognode) => Some ( vognode . gnid () . clone () ),
    _ => None, } }
