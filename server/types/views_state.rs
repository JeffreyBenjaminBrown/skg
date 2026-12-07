//! What one connection knows of the views its client has open.
//! 'OpenViews' maps each buffer ('ViewforestId') to its 'ViewState':
//! its viewforest, the pids in it, its perspective ('Perspective'), and
//! its viewnode IDs ('ViewnodeIdRecord'), and, for a buffer of the diff
//! view, its kind ('DiffViewBufferKind') and whether a reload asked to
//! extend it ('DiffViewBuffer'). The connection that holds it is
//! 'serve.rs'.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::many_to_many::ManyToMany;
use crate::types::tree::forest::{
  ViewForest, holds_containerward_chain, stands_in_containerward_chain};
use crate::types::viewnode::{ViewnodeId, Viewnode, ViewnodeKind, Vognode};
use super::config::SkgConfig;
use super::misc::{ID, SkgrepoName};

use ego_tree::{NodeId, NodeMut, Tree};
use std::collections::{HashMap, HashSet};

//
// Type declarations
//

/// The largest viewnode ID counter a buffer the connection does not
/// hold may carry: half the counter's range, leaving the other half
/// for the fresh viewnode IDs counted past it.
pub const LARGEST_CARRIED_VIEWNODE_ID_COUNTER : u64 = u64::MAX / 2;

/// Identifies a buffer in the client.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum ViewforestId {
  ContentView  (String), // the root gnid
  SearchView   (String), // query
}

/// Per-connection view bookkeeping. Each entry in 'views' is a
/// currently-open buffer (content or search) with its viewforest and PID
/// set. 'root_ids' is the reverse lookup — which view(s) is this
/// ID a root of.
pub struct OpenViews {
  pub views       : HashMap<ViewforestId, ViewState>,
  // Includes both (graph) content views and search result views. See the definition of 'ViewforestId'.
  // TODO ? OPTIMIZE:
  // The reverse lookup (PID -> views) is computed by scanning `views` via views_containing(). This is O(views) per call, fine for < 10 views. If the number of views grows large, consider a bijective map (HashMap<ID, HashSet<ViewforestId>> maintained alongside this one) for O(1) reverse lookups.

  root_gnids        : ManyToMany<ID, ViewforestId>, // Maps every root ID (primary + extra) ↔ ViewforestId. Supports many-to-many because a view can have multiple roots, and an ID could be a root in multiple views. Maintained by register_view / update_view / unregister_view.
}

/// Invariant: all viewforest mutations must go through register_view /
/// update_view, which maintain pids in sync with the viewforest.
/// Direct viewforest mutation would make pids stale.
pub struct ViewState {
  pub viewforest : ViewForest,
  pub pids       : HashSet<ID>, // the occurrences in the buffer (the
                            // kind this view renders meaningfully; see
                            // pids_from_viewforest)
  pub diffView_buffer : Option<DiffViewBuffer>, // Some for a buffer of the diff view
  pub viewnode_id_record : ViewnodeIdRecord,
  pub skgrepo_restriction_at_last_render : SkgrepoRestriction, // the skgrepo restriction the view was last rendered (or registered) under. A save of the view is refused while the connection's shows another set of skgrepos ('error_unless_view_was_rendered_under_current_restriction').
  pub perspective : Perspective, // the perspective the view's rerenders substitute by: set by the "set perspective" request and by each save, which names it
}

/// What the connection knows of an open view that is a buffer of the
/// diff view.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct DiffViewBuffer {
  pub kind : DiffViewBufferKind,
  /// Whether a reload named it: the next "rerender all views" that
  /// rerenders it extends it
  /// ('DiffViewBufferRerender::ExtendingWhereAReloadAsked').
  pub extend_at_next_rerender_all : bool,
}

/// A view's perspective: where a node stands as content, the refresh
/// shows the mirror of it that the perspective's skgrepo list ranks
/// first ('substitute_mirrors' in 'server/refresh/substitution.rs';
/// 'server/dbs/in_rust_graph/mirrors.rs'). The client holds the choice
/// for its buffer and names it in each save; the connection keeps it
/// for the rerenders it starts ('ViewState::perspective'). A fresh
/// view follows its root homes.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub enum Perspective {
  /// Each top-level tree is drawn from its root's home skgrepo: the
  /// home of the node the root stands for
  /// ('perspective_skgrepo_of_tree_containing').
  #[default]
  RootHomes,
  /// Every tree is drawn from one skgrepo, owned or foreign, whatever
  /// its root's home.
  Skgrepo (SkgrepoName),
}

/// The viewnode IDs of one buffer: the counter they are assigned from,
/// and the ones the forest holds.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ViewnodeIdRecord {
  /// Never decreases, so a viewnode ID once used is not used again.
  pub next_viewnode_id_counter : u64,
  /// The viewnode IDs of the forest as last rendered (or registered).
  /// A parsed headline carrying any other is given a fresh one
  /// ('drop_unknown_viewnode_ids_in_parsed_viewforest').
  pub known_viewnode_ids       : HashSet<ViewnodeId>,
}

/// Which open occurrence of a node a "single root content view"
/// request settles for, in place of a new view
/// ('OpenViews::occurrence_to_reuse'; 'docs/api-and-formats.org',
/// "Single-root content view from ID").
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OccurrenceToReuse {
  /// One that is a root of its view.
  Root,
  /// The one nearest a root of its view.
  MostFocused,
  /// The one farthest from a root of its view.
  LeastFocused,
}

/// The four buffers of the diff view
/// ('docs/diff-view.org', "The four buffers"), and a view transformed
/// into one ('docs/diff-view.org', "A view transformed into the diff
/// view").
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum DiffViewBufferKind {
  AllChanges,
  Merges,
  SkgrepoChanges,
  OrderOnlyChanges,
  /// A view, of any roots, that "transform view to diff view" made a
  /// buffer of the diff view: it shows the changes of the nodes it
  /// draws, and keeps its own roots.
  TransformedView,
  /// The four buffers again, each over the nodes of its C with an
  /// unprocessed change ('docs/diff-view.org', "The unprocessed
  /// buffers").
  UnprocessedChanges,
  UnprocessedMerges,
  UnprocessedSkgrepoChanges,
  UnprocessedOrderOnlyChanges,
  /// The all-changes buffer, and its unprocessed twin, over the owning
  /// side of each change alone: C holds only the nodes whose own files
  /// record a change ('docs/diff-view.org', "The owning-side
  /// buffers"). The other three buffers' C holds no other nodes, so
  /// they need no such twin.
  OwningSideChanges,
  UnprocessedOwningSideChanges,
}

impl DiffViewBufferKind {
  /// The buffers C-c v D A opens.
  pub const ALL : [DiffViewBufferKind; 4] = [
    DiffViewBufferKind::AllChanges, DiffViewBufferKind::Merges,
    DiffViewBufferKind::SkgrepoChanges, DiffViewBufferKind::OrderOnlyChanges ];

  /// The buffers C-c v D a opens.
  pub const OWNING_SIDE : [DiffViewBufferKind; 4] = [
    DiffViewBufferKind::OwningSideChanges, DiffViewBufferKind::Merges,
    DiffViewBufferKind::SkgrepoChanges, DiffViewBufferKind::OrderOnlyChanges ];

  /// The buffers C-c v D U opens.
  pub const UNPROCESSED : [DiffViewBufferKind; 4] = [
    DiffViewBufferKind::UnprocessedChanges, DiffViewBufferKind::UnprocessedMerges,
    DiffViewBufferKind::UnprocessedSkgrepoChanges,
    DiffViewBufferKind::UnprocessedOrderOnlyChanges ];

  /// The buffers C-c v D u opens.
  pub const UNPROCESSED_OWNING_SIDE : [DiffViewBufferKind; 4] = [
    DiffViewBufferKind::UnprocessedOwningSideChanges,
    DiffViewBufferKind::UnprocessedMerges,
    DiffViewBufferKind::UnprocessedSkgrepoChanges,
    DiffViewBufferKind::UnprocessedOrderOnlyChanges ];

  /// Every kind.
  pub const EVERY : [DiffViewBufferKind; 11] = [
    DiffViewBufferKind::AllChanges, DiffViewBufferKind::Merges,
    DiffViewBufferKind::SkgrepoChanges, DiffViewBufferKind::OrderOnlyChanges,
    DiffViewBufferKind::TransformedView,
    DiffViewBufferKind::UnprocessedChanges, DiffViewBufferKind::UnprocessedMerges,
    DiffViewBufferKind::UnprocessedSkgrepoChanges,
    DiffViewBufferKind::UnprocessedOrderOnlyChanges,
    DiffViewBufferKind::OwningSideChanges,
    DiffViewBufferKind::UnprocessedOwningSideChanges ];

  /// Whether a "diff view" request may open it.
  pub fn opens (
    self,
  ) -> bool {
    self != DiffViewBufferKind::TransformedView }

  /// The buffer of all changes whose C an unprocessed buffer narrows;
  /// itself for any other.
  pub fn of_all_changes (
    self,
  ) -> DiffViewBufferKind {
    match self {
      DiffViewBufferKind::UnprocessedChanges          => DiffViewBufferKind::AllChanges,
      DiffViewBufferKind::UnprocessedMerges           => DiffViewBufferKind::Merges,
      DiffViewBufferKind::UnprocessedSkgrepoChanges   => DiffViewBufferKind::SkgrepoChanges,
      DiffViewBufferKind::UnprocessedOrderOnlyChanges => DiffViewBufferKind::OrderOnlyChanges,
      DiffViewBufferKind::UnprocessedOwningSideChanges => DiffViewBufferKind::OwningSideChanges,
      other => other, } }

  /// Whether its C holds only the owning side of each change.
  pub fn owning_side_only (
    self,
  ) -> bool {
    self . of_all_changes () == DiffViewBufferKind::OwningSideChanges }

  /// Whether its C holds only the nodes with an unprocessed change.
  pub fn unprocessed_only (
    self,
  ) -> bool {
    self . of_all_changes () != self }

  /// Whether a redraw holds every changed note of its C
  /// ('docs/diff-view.org', "A redraw holds every changed note
  /// definitively"): every kind but a transformed view, which shows
  /// only what its own roots lead to.
  pub fn holds_its_changes (
    self,
  ) -> bool {
    self != DiffViewBufferKind::TransformedView }

  /// The '(buffer . "...")' of a "diff view" request; the
  /// client names the buffer "diff-view: " followed by it.
  pub fn wire_name (
    self,
  ) -> &'static str {
    match self {
      DiffViewBufferKind::AllChanges       => "all changes",
      DiffViewBufferKind::Merges           => "merges",
      DiffViewBufferKind::SkgrepoChanges   => "skgrepo changes",
      DiffViewBufferKind::OrderOnlyChanges => "order-only changes",
      DiffViewBufferKind::TransformedView  => "transformed view",
      DiffViewBufferKind::UnprocessedChanges          => "unprocessed changes",
      DiffViewBufferKind::UnprocessedMerges           => "unprocessed merges",
      DiffViewBufferKind::UnprocessedSkgrepoChanges   => "unprocessed skgrepo changes",
      DiffViewBufferKind::UnprocessedOrderOnlyChanges => "unprocessed order-only changes",
      DiffViewBufferKind::OwningSideChanges            => "owning-side changes",
      DiffViewBufferKind::UnprocessedOwningSideChanges => "unprocessed owning-side changes", } }

  pub fn from_wire_name (
    name : &str,
  ) -> Option<DiffViewBufferKind> {
    DiffViewBufferKind::EVERY . into_iter ()
      . find ( |buffer| buffer . wire_name () == name ) }
}

//
// Implementations
//

impl Perspective {
  /// The '(perspective . "...")' of a save or of a "set perspective"
  /// request: "root homes", or "skgrepo NAME".
  pub fn wire_name (
    &self,
  ) -> String {
    match self {
      Perspective::RootHomes => "root homes" . to_string (),
      Perspective::Skgrepo (skgrepo) =>
        format! ("skgrepo {}", skgrepo . 0), } }

  /// The choice 'name' gives ('wire_name'). "skgrepo NAME" may name
  /// any skgrepo the config lists, owned or foreign. None for any
  /// other name.
  pub fn from_wire_name (
    name   : &str,
    config : &SkgConfig,
  ) -> Option<Perspective> {
    if name == "root homes" { return Some (Perspective::RootHomes); }
    let skgrepo : SkgrepoName =
      SkgrepoName::from ( name . strip_prefix ("skgrepo ") ? );
    config . skgrepos . contains_key (&skgrepo)
      . then_some ( Perspective::Skgrepo (skgrepo) ) }

  /// How a message to the user names the perspective of one skgrepo:
  /// "the perspective of LABEL", LABEL its herald label
  /// ('Skgrepo::herald_label').
  pub fn name_of_skgrepos_perspective (
    skgrepo : &SkgrepoName,
    config  : &SkgConfig,
  ) -> String {
    format! ( "the perspective of {}",
              config . skgrepos . get (skgrepo)
              . map ( |configured| configured . herald_label () )
              . unwrap_or ( &skgrepo . 0 )) }
}

impl OccurrenceToReuse {
  /// What the request's 'reuse-occurrence' field says: 'Root' when
  /// the request has none.
  pub fn from_wire_name (
    name : Option<&str>,
  ) -> Result<OccurrenceToReuse, String> {
    match name {
      None                   => Ok (OccurrenceToReuse::Root),
      Some ("most-focused")  => Ok (OccurrenceToReuse::MostFocused),
      Some ("least-focused") => Ok (OccurrenceToReuse::LeastFocused),
      Some (other)           => Err ( format! (
        "Unknown reuse-occurrence '{}': it is most-focused or least-focused.",
        other )), }}
}

impl ViewforestId {
  /// Serialize to the client string format.
  pub fn repr_in_client ( &self ) -> String {
    match self {
      ViewforestId::ContentView  (s)  => s . clone (),
      ViewforestId::SearchView   (q)  => format! ("search:{}", q) } }
  /// Parse a client string to a ViewforestId.
  pub fn from_client_string ( s : String ) -> ViewforestId {
    if let Some (query) = s . strip_prefix ("search:") {
      ViewforestId::SearchView ( query . to_string () )
    } else {
      ViewforestId::ContentView (s) } }
}

impl OpenViews {
  pub fn new () -> Self {
    OpenViews {
      views       : HashMap::new (),
      root_gnids : ManyToMany::new () }}

  pub fn viewforest_id_to_pids (
    &self,
    viewforest_id : &ViewforestId,
  ) -> Vec<ID> {
    self . views . get (viewforest_id)
      . map ( |vs| vs . pids . iter () . cloned () . collect () )
      . unwrap_or_default () }

  pub fn viewforest_id_to_view (
    &self,
    viewforest_id : &ViewforestId,
  ) -> Option<&ViewForest> {
    self . views . get (viewforest_id)
      . map ( |vs| &vs . viewforest ) }

  /// Returns the first (if any exists) content view proper
  /// ('is_content_view_proper') for which the ID is a root
  /// (level-1 headline).
  pub fn content_viewforest_id_for_root_gnid (
    &self,
    gnid : &ID,
  ) -> Option<&ViewforestId> {
    self . root_gnids . get_right (gnid)
      . and_then ( |viewforest_ids| viewforest_ids . iter ()
                   . find ( |viewforest_id|
                             self . is_content_view_proper (viewforest_id) )) }

  /// The open occurrence of 'gnid' that 'which' asks for, among the
  /// content views proper ('is_content_view_proper'): its view, and
  /// its viewnode ID. None when no such occurrence is open, and the
  /// request draws a new view.
  ///
  /// 'Root' takes a root of a view (a level-1 headline). The other
  /// two take, of every occurrence that is no line of a containerward
  /// chain (a member of a folder of containers, or a container drawn
  /// under one: such a line shows nothing of the node), the one fewest
  /// or most levels below a root; among equals, the first in the view
  /// whose ID sorts first.
  pub fn occurrence_to_reuse (
    &self,
    graph : &InRustGraph,
    gnid  : &ID,
    which : OccurrenceToReuse,
  ) -> Option<(ViewforestId, Option<ViewnodeId>)> {
    let pid : Option<ID> = graph . pid_of (gnid);
    let is_the_node = |occurrence_gnid : &ID| -> bool {
      occurrence_gnid == gnid
        || ( pid . is_some ()
             && graph . pid_of (occurrence_gnid) == pid ) };
    if which == OccurrenceToReuse::Root {
      let viewforest_id : &ViewforestId =
        self . content_viewforest_id_for_root_gnid (gnid) ?;
      let viewnode_id : Option<ViewnodeId> =
        self . views . get (viewforest_id) ?
        . viewforest . roots ()
        . find ( |root| root . value () . occurrence_gnid ()
                        . is_some_and (&is_the_node) )
        . and_then ( |root| root . value () . viewnode_id . clone () );
      return Some (( viewforest_id . clone (), viewnode_id )); }
    let mut viewforest_ids : Vec<&ViewforestId> =
      self . views . keys ()
      . filter ( |viewforest_id|
                 self . is_content_view_proper (viewforest_id) )
      . collect ();
    viewforest_ids . sort_by_key (
      |viewforest_id| viewforest_id . repr_in_client () );
    let mut best : Option<(usize, &ViewforestId, Option<ViewnodeId>)> =
      None;
    for viewforest_id in viewforest_ids {
      for node in self . views [viewforest_id] . viewforest . nodes () {
        if ! node . value () . occurrence_gnid ()
             . is_some_and (&is_the_node)
           || holds_containerward_chain (node, false)
           || stands_in_containerward_chain (node, false)
        { continue; }
        let levels_below_a_root : usize =
          node . ancestors () . count () - 1; // less the forest's hidden root
        let is_better : bool = match &best {
          None => true,
          Some (( best_levels, _, _ )) => match which {
            OccurrenceToReuse::LeastFocused =>
              levels_below_a_root > *best_levels,
            _ => levels_below_a_root < *best_levels, }};
        if is_better {
          best = Some (( levels_below_a_root, viewforest_id,
                         node . value () . viewnode_id . clone () )); }}}
    best . map ( |(_, viewforest_id, viewnode_id)|
                 ( viewforest_id . clone (), viewnode_id ) ) }

  /// Whether 'viewforest_id' is a content view proper: an open
  /// content view whose state marks it as nothing else, such as a
  /// buffer of the diff view.
  pub fn is_content_view_proper (
    &self,
    viewforest_id : &ViewforestId,
  ) -> bool {
    matches! ( viewforest_id, ViewforestId::ContentView (_) )
      && self . views . get (viewforest_id)
         . is_some_and ( |state| state . diffView_buffer . is_none () ) }

  pub fn register_view (
    &mut self,
    graph  : &InRustGraph,
    viewforest_id : ViewforestId,
    viewforest : impl Into<ViewForest>,
    pids   : &[ID],
    rendered_under : &SkgrepoRestriction,
  ) { let viewforest : ViewForest =
        viewforest . into ();
      self . index_root_gnids ( graph, &viewforest_id, &viewforest );
      let pids : HashSet<ID> =
        pids . iter () . cloned () . collect ();
      let viewnode_id_record : ViewnodeIdRecord =
        ViewnodeIdRecord::of_viewforest (&viewforest);
      crate::view_snapshots::record_sent (&viewforest_id, &viewforest);
      let state : ViewState =
        ViewState::newly_held ( viewforest, pids, viewnode_id_record,
                                rendered_under );
      self . views . insert ( viewforest_id, state ); }

  /// 'register_view' for a buffer of the diff view.
  pub fn register_diffView_view (
    &mut self,
    graph                : &InRustGraph,
    viewforest_id        : ViewforestId,
    viewforest           : impl Into<ViewForest>,
    pids                 : &[ID],
    diffView_buffer_kind : DiffViewBufferKind,
    rendered_under       : &SkgrepoRestriction,
  ) { self . register_view ( graph, viewforest_id . clone (), viewforest, pids, rendered_under );
      if let Some (state) = self . views . get_mut (&viewforest_id) {
        state . mark_as_diffView_buffer (diffView_buffer_kind); }}

  /// Record that the open view 'viewforest_id' is a buffer of the
  /// diff view of kind 'diffView_buffer_kind'.
  pub fn mark_as_diffView_buffer (
    &mut self,
    viewforest_id        : &ViewforestId,
    diffView_buffer_kind : DiffViewBufferKind,
  ) {
    if let Some (state) = self . views . get_mut (viewforest_id) {
      state . mark_as_diffView_buffer (diffView_buffer_kind); }}

  /// Record that the open view 'viewforest_id' is no buffer of the
  /// diff view.
  pub fn unmark_as_diffView_buffer (
    &mut self,
    viewforest_id : &ViewforestId,
  ) {
    if let Some (state) = self . views . get_mut (viewforest_id) {
      state . diffView_buffer = None; }}

  /// Set whether the next "rerender all views" that rerenders the
  /// open view 'viewforest_id' extends it, if it is a buffer of the
  /// diff view ('DiffViewBuffer::extend_at_next_rerender_all').
  pub fn set_extend_at_next_rerender_all (
    &mut self,
    viewforest_id : &ViewforestId,
    extend        : bool,
  ) {
    if let Some (buffer) = self . views . get_mut (viewforest_id)
      . and_then ( |state| state . diffView_buffer . as_mut () )
    { buffer . extend_at_next_rerender_all = extend; }}

  /// Record the perspective of the open view 'viewforest_id'.
  pub fn set_perspective (
    &mut self,
    viewforest_id : &ViewforestId,
    perspective : Perspective,
  ) {
    if let Some (state) = self . views . get_mut (viewforest_id) {
      state . perspective = perspective; }}

  /// The perspective of the open view 'viewforest_id'; a view
  /// the connection does not hold is drawn from its root homes.
  pub fn perspective_of_view (
    &self,
    viewforest_id : &ViewforestId,
  ) -> Perspective {
    self . views . get (viewforest_id)
      . map ( |state| state . perspective . clone () )
      . unwrap_or_default () }

  /// Whether any open view is a buffer of the diff view.
  pub fn has_diffView_views (
    &self,
  ) -> bool {
    self . views . values () . any ( |state| state . diffView_buffer . is_some () ) }

  /// The buffer of the diff view that 'viewforest_id' is, if it is one.
  pub fn diffView_buffer_kind_of_view (
    &self,
    viewforest_id : &ViewforestId,
  ) -> Option<DiffViewBufferKind> {
    self . views . get (viewforest_id)
      . and_then ( |state| state . diffView_buffer_kind () ) }

  /// A copy of the viewnode IDs of 'viewforest_id', or an empty record when
  /// no such view is open.
  pub fn viewnode_id_record_of (
    &self,
    viewforest_id : &ViewforestId,
  ) -> ViewnodeIdRecord {
    self . views . get (viewforest_id)
      . map ( |state| state . viewnode_id_record . clone () )
      . unwrap_or_default () }

  /// The record a save checks its parsed buffer's viewnode IDs
  /// against: the view's, when 'viewforest_id' names a view this
  /// connection holds; otherwise the buffer's own
  /// ('ViewnodeIdRecord::of_viewforest' of 'parsed_viewforest', whose
  /// parse already dropped every copy's viewnode ID), so each headline
  /// keeps the one it carries and fresh ones start past them all.
  pub fn viewnode_id_record_for_saved_buffer (
    &self,
    viewforest_id     : Option<&ViewforestId>,
    parsed_viewforest : &Tree<Viewnode>,
  ) -> ViewnodeIdRecord {
    viewforest_id
      . and_then ( |viewforest_id| self . views . get (viewforest_id) )
      . map ( |state| state . viewnode_id_record . clone () )
      . unwrap_or_else ( || ViewnodeIdRecord::of_viewforest (parsed_viewforest) ) }

  /// 'viewnode_id_record' is the record the rerender of
  /// 'new_viewforest' assigned its viewnode IDs from, and
  /// 'rendered_under' the skgrepo restriction it ran under.
  pub fn update_view (
    &mut self,
    graph      : &InRustGraph,
    viewforest_id : &ViewforestId,
    new_viewforest : impl Into<ViewForest>,
    viewnode_id_record : ViewnodeIdRecord,
    rendered_under : &SkgrepoRestriction,
  ) { let new_viewforest : ViewForest =
        new_viewforest . into ();
      crate::view_snapshots::record_sent (viewforest_id, &new_viewforest);
      let pids : HashSet<ID> =
        pids_from_viewforest ( &new_viewforest );
      self . root_gnids . remove_right (viewforest_id);
      self . index_root_gnids ( graph, viewforest_id, &new_viewforest );
      if let Some (vs)
        = self . views . get_mut (viewforest_id)
        { vs . viewforest = new_viewforest;
          vs . pids = pids;
          vs . viewnode_id_record = viewnode_id_record;
          vs . skgrepo_restriction_at_last_render = rendered_under . clone (); }
      else { self . views . insert (
               viewforest_id . clone (),
               ViewState::newly_held ( new_viewforest, pids, viewnode_id_record,
                                       rendered_under ) ); }}

  /// Record every root ID of 'viewforest' ('root_gnids_from_viewforest')
  /// as a root of 'viewforest_id'.
  fn index_root_gnids (
    &mut self,
    graph         : &InRustGraph,
    viewforest_id : &ViewforestId,
    viewforest    : &ViewForest,
  ) {
    let rids : HashSet<ID> =
      root_gnids_from_viewforest ( graph, viewforest );
    for rid in &rids {
      self . root_gnids . insert (
        rid . clone (), viewforest_id . clone () ); }}

  pub fn unregister_view (
    &mut self,
    viewforest_id : &ViewforestId,
  ) { self . root_gnids . remove_right (viewforest_id);
      self . views . remove (viewforest_id); }

  pub fn views_containing (
    &self,
    pid : &ID,
  ) -> Vec<ViewforestId> {
    self . views . iter ()
      . filter ( |(_, vs)| vs . pids . contains (pid) )
      . map ( |(viewforest_id, _)| viewforest_id . clone () )
      . collect () }
}

impl ViewState {
  /// The state of a view the connection starts to hold: no buffer of
  /// the diff view, not to be extended, drawn from its root homes.
  fn newly_held (
    viewforest         : ViewForest,
    pids               : HashSet<ID>,
    viewnode_id_record : ViewnodeIdRecord,
    rendered_under     : &SkgrepoRestriction,
  ) -> ViewState {
    ViewState { viewforest, pids, diffView_buffer : None,
                viewnode_id_record,
                skgrepo_restriction_at_last_render : rendered_under . clone (),
                perspective : Perspective::default () } }

  /// The buffer of the diff view this view is, if it is one.
  pub fn diffView_buffer_kind (
    &self,
  ) -> Option<DiffViewBufferKind> {
    self . diffView_buffer . map ( |buffer| buffer . kind ) }

  /// Make this view a buffer of the diff view of kind
  /// 'diffView_buffer_kind'. Whether a reload asked to extend it
  /// stays as it was.
  fn mark_as_diffView_buffer (
    &mut self,
    diffView_buffer_kind : DiffViewBufferKind,
  ) {
    let extend_at_next_rerender_all : bool = self . diffView_buffer
      . is_some_and ( |buffer| buffer . extend_at_next_rerender_all );
    self . diffView_buffer = Some ( DiffViewBuffer {
      kind : diffView_buffer_kind, extend_at_next_rerender_all } ); }
}

impl ViewnodeIdRecord {
  /// The record a view registered with 'viewforest' starts with: the
  /// counter past every viewnode ID it holds, and those viewnode IDs.
  pub fn of_viewforest (
    viewforest : &Tree<Viewnode>,
  ) -> ViewnodeIdRecord {
    let mut record : ViewnodeIdRecord = ViewnodeIdRecord::default ();
    record . advance_counter_past_viewnode_ids_in (viewforest);
    record . record_known_viewnode_ids_in (viewforest);
    record }

  /// A buffer the connection does not hold keeps the viewnode IDs it
  /// carries, and its record counts fresh ones from past the highest
  /// ('viewnode_id_record_for_saved_buffer'). Refuses a buffer
  /// carrying one past 'LARGEST_CARRIED_VIEWNODE_ID_COUNTER' (one typed
  /// by hand, say), which would leave the counter too little room.
  pub fn error_unless_carried_viewnode_ids_leave_room (
    viewforest : &Tree<Viewnode>,
  ) -> Result<(), String> {
    let too_large : Vec<String> = viewforest . root () . descendants ()
      . filter_map ( |node| node . value () . viewnode_id . as_ref () )
      . filter ( |viewnode_id| viewnode_id . counter_value ()
                 . is_some_and ( |counter| counter > LARGEST_CARRIED_VIEWNODE_ID_COUNTER ))
      . map ( |viewnode_id| viewnode_id . 0 . clone () )
      . collect ();
    if too_large . is_empty () { return Ok (( )); }
    Err ( format! (
      "Nothing was saved: the viewnode ID(s) {} are too large. A buffer the server does not hold keeps the viewnode IDs it carries, and each must be at most '{}'. Remove the '(vnid ...)' of each such headline, and the save gives it a fresh one.",
      too_large . iter () . map ( |id| format! ("'{}'", id) )
        . collect::<Vec<String>> () . join (", "),
      ViewnodeId::from_counter (LARGEST_CARRIED_VIEWNODE_ID_COUNTER) )) }

  /// After a parse, before the refresh runs: drop every viewnode ID
  /// the record does not know -- one typed by hand, or brought back by
  /// an old copy of the buffer's text -- so that its headline gets a
  /// fresh one at the refresh's tail, and the counter is not moved by
  /// it.
  pub fn drop_unknown_viewnode_ids_in_parsed_viewforest (
    &self,
    viewforest : &mut Tree<Viewnode>,
  ) {
    let treeids : Vec<NodeId> =
      viewforest . root () . descendants () . map ( |node| node . id () ) . collect ();
    for treeid in treeids {
      let mut node_mut : NodeMut<Viewnode> =
        viewforest . get_mut (treeid) . unwrap ();
      let viewnode : &mut Viewnode = node_mut . value ();
      let is_unknown : bool =
        viewnode . viewnode_id . as_ref ()
        . is_some_and ( |viewnode_id| ! self . known_viewnode_ids . contains (viewnode_id) );
      if is_unknown {
        viewnode . viewnode_id = None; }}}

  /// The refresh's last step at its tail, after the prune and just before the
  /// text is rendered: give a fresh viewnode ID to every viewnode (but the
  /// buffer root) that lacks one, in buffer order, and make the record
  /// know the viewnode ID of every viewnode the forest holds and
  /// nothing else.
  pub fn assign_viewnode_ids (
    &mut self,
    viewforest : &mut Tree<Viewnode>,
  ) {
    self . advance_counter_past_viewnode_ids_in (viewforest);
    let treeids_without_viewnode_ids : Vec<NodeId> =
      viewforest . root () . descendants ()
      . filter ( |node| node . value () . viewnode_id . is_none ()
                        && node . value () . kind != ViewnodeKind::BufferRoot )
      . map ( |node| node . id () )
      . collect ();
    for treeid in treeids_without_viewnode_ids {
      let viewnode_id : ViewnodeId = self . take_next_viewnode_id ();
      viewforest . get_mut (treeid) . unwrap () . value () . viewnode_id = Some (viewnode_id); }
    self . record_known_viewnode_ids_in (viewforest); }

  /// The next viewnode ID from the counter, skipping any that would read as a
  /// number, since a reader of the sexp would turn it into one and
  /// lose its spelling: Emacs and the Rust sexp crate read '05' and
  /// '1e5' as numbers, and the sexp crate, which parses an atom as
  /// Rust's 'f64' does, also reads 'inf' and 'nan'.
  fn take_next_viewnode_id (
    &mut self,
  ) -> ViewnodeId {
    loop {
      let viewnode_id : ViewnodeId = ViewnodeId::from_counter (self . next_viewnode_id_counter);
      self . next_viewnode_id_counter =
        self . next_viewnode_id_counter . checked_add (1)
        . expect ( "a viewnode ID counter has room: a held view drops the IDs it does not know, and a save refuses an unheld buffer whose IDs leave none ('error_unless_carried_viewnode_ids_leave_room')" );
      if viewnode_id . 0 . parse::<f64> () . is_err () { return viewnode_id; }} }

  fn advance_counter_past_viewnode_ids_in (
    &mut self,
    viewforest : &Tree<Viewnode>,
  ) {
    for node in viewforest . root () . descendants () {
      if let Some (counter) = node . value () . viewnode_id . as_ref ()
        . and_then (ViewnodeId::counter_value)
      { self . next_viewnode_id_counter =
          self . next_viewnode_id_counter . max ( counter . saturating_add (1) ); }} }

  fn record_known_viewnode_ids_in (
    &mut self,
    viewforest : &Tree<Viewnode>,
  ) {
    self . known_viewnode_ids = viewforest . root () . descendants ()
      . filter_map ( |node| node . value () . viewnode_id . clone () )
      . collect (); }
}

//
// Functions
//

/// The pids a view "contains" for collateral detection (views_containing): the
/// primary ids of its occurrences -- the only kind backed by a
/// real, current graphnode that this view renders meaningfully. A tombstone
/// standing for a restricted node shows nothing about the node, so a save
/// touching that node need not re-render this view (its occurrence
/// descendants register themselves). Ghosts and unknowns
/// are excluded too: they are not graph members. The single source of
/// which kinds count: update_view derives its pids through it, and the de-novo
/// caller (multi_root_view_via_runtime) computes the pids it passes to register_view
/// through it too.
pub fn pids_from_viewforest (
  viewforest : &ViewForest,
) -> HashSet<ID> {
  viewforest . nodes ()
    . filter_map ( |n| match &n . value () . kind {
      ViewnodeKind::Vognode (Vognode::Occurrence (t)) =>
        Some ( t . gnid . clone () ),
      _ => None } )
    . collect () }

/// Collect all IDs (primary + extras) for every root
/// -- i.e. every level-1 headline -- in the view.
/// (There can be graph roots at other levels, via noClaim children;
/// this does not return those.)
///
/// Extra IDs are pulled from the operation's captured in-Rust graph.
fn root_gnids_from_viewforest (
  graph      : &InRustGraph,
  viewforest : &ViewForest,
) -> HashSet<ID> {
  let mut gnids : HashSet<ID> = HashSet::new ();
  for child in viewforest . roots () {
    if let Some (root_gnid) = child . value () . occurrence_gnid () {
      gnids . insert ( root_gnid . clone () );
      if let Some (pid) = graph . pid_of ( root_gnid ) {
          if let Some (node) = graph . nodes . get (&pid) {
            gnids . insert ( pid . clone () );
            for extra_id in &node . extra_ids {
              gnids . insert ( extra_id . clone () ); }}}}}
  gnids }
