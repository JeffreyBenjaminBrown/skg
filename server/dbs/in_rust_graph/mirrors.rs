//! Mirrors, and which of a note's mirrors stands in its place.
//! 'docs/mirrors.org', "Mirror substitution", says what the mirrors of
//! a note are ("Mirrors"), how a perspective's skgrepo list and the
//! tie rules choose the one that stands ("Which mirror stands":
//! 'mirror_shown_among'), and from which perspective each tree of a
//! view is drawn ("Perspectives": 'perspective_skgrepo_of_tree_containing').

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::herald_tokens::Side;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::viewnode::{Viewnode, ViewnodeKind, Vognode};
use crate::types::views_state::Perspective;

use ego_tree::NodeRef;
use std::collections::{HashSet, VecDeque};
use std::iter::once;

/// One mirror of a note N.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Mirror {
  pub pid      : ID,
  pub home     : SkgrepoName,
  /// The fewest follow relationships between it and N, in either
  /// direction. N's own is 0.
  pub distance : usize,
}

/// The mirrors of one note N.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Mirrors {
  /// N first, then the others nearest first. Empty when the graph
  /// lacks N.
  pub members : Vec<Mirror>,
}

impl Mirrors {
  pub fn contains (
    &self,
    pid : &ID,
  ) -> bool {
    self . members . iter () . any ( |mirror| &mirror . pid == pid ) }

  pub fn pids (
    &self,
  ) -> Vec<ID> {
    self . members . iter () . map ( |mirror| mirror . pid . clone () ) . collect () }
}

/// The mirror of the note 'gnid' names that stands in its place,
/// under 'restriction', from the perspective of 'skgrepo'. The note's
/// pid when nothing else does (and 'gnid' itself when the graph lacks
/// it).
pub fn mirror_shown (
  config      : &SkgConfig,
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  skgrepo     : &SkgrepoName,
  gnid        : &ID,
) -> ID {
  let original : ID = graph . pid_else_raw_id (gnid);
  mirror_shown_among (
    config, skgrepo, &original,
    &mirrors_of (graph, restriction, &original, None) ) }

/// Which of 'mirrors', the mirrors of 'original', stands in its place
/// from the perspective of 'skgrepo': the first by its skgrepo list,
/// ties broken as 'docs/mirrors.org' says ("Which mirror stands").
pub fn mirror_shown_among (
  config   : &SkgConfig,
  skgrepo  : &SkgrepoName,
  original : &ID,
  mirrors  : &Mirrors,
) -> ID {
  let tied : Vec<Mirror> = first_ranked_mirrors (config, skgrepo, mirrors);
  if tied . iter () . any ( |mirror| &mirror . pid == original ) {
    return original . clone (); }
  tied . into_iter () . map ( |mirror| mirror . pid ) . min ()
    . unwrap_or_else ( || original . clone () ) }

/// The members of 'mirrors' homed in the first skgrepo of the
/// perspective of 'skgrepo''s list that is home to any: the mirrors
/// that tie, for the caller to choose among. Empty when no member is
/// homed in a skgrepo the list names.
pub fn first_ranked_mirrors (
  config  : &SkgConfig,
  skgrepo : &SkgrepoName,
  mirrors : &Mirrors,
) -> Vec<Mirror> {
  let Some (first_home) : Option<SkgrepoName> =
    config . perspective_skgrepo_list (skgrepo) . into_iter ()
    . find ( |listed| mirrors . members . iter ()
             . any ( |mirror| &mirror . home == listed ) )
    else { return Vec::new (); };
  mirrors . members . iter ()
    . filter ( |mirror| mirror . home == first_home )
    . cloned () . collect () }

/// Either of 'candidate' and 'original' may be a pid or an extra ID.
pub fn is_mirror_of (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  original    : &ID,
  candidate   : &ID,
) -> bool {
  mirrors_of (graph, restriction, original, None)
    . contains ( &graph . pid_else_raw_id (candidate) ) }

/// The mirrors of the note 'gnid' names, under 'restriction'
/// (breadth-first, so each member's distance is its least). Where
/// 'start_followees' is given, they are the notes that note follows
/// (visible records, as a view drew them or a save leaves them)
/// rather than those its list names; every other note's
/// relationships are the graph's.
pub fn mirrors_of (
  graph         : &InRustGraph,
  restriction   : &SkgrepoRestriction,
  gnid          : &ID,
  start_followees : Option<&[ID]>,
) -> Mirrors {
  let start : ID = graph . pid_else_raw_id (gnid);
  let Some (start_home) : Option<SkgrepoName> =
    graph . nodes . get (&start) . map ( |node| node . home_skgrepo . clone () )
    else { return Mirrors::default (); };
  let start_followees : Option<HashSet<ID>> =
    start_followees . map ( |followees| followees . iter ()
      . map ( |followee| graph . pid_else_raw_id (followee) )
      . filter ( |followee| graph . node_is_shown (followee, restriction) )
      . collect () );
  let relationship_stands : &dyn Fn (&(ID, ID)) -> bool =
    &|(follower, followee) : &(ID, ID)| -> bool {
      follower != &start
      || start_followees . as_ref () . is_none_or ( |followees| followees . contains (followee) ) };
  let mut mirrors : Mirrors = Mirrors {
    members : vec! [ Mirror { pid : start . clone (), home : start_home, distance : 0 } ] };
  let mut seen : HashSet<ID> = HashSet::from ([ start . clone () ]);
  let mut frontier : VecDeque<(ID, usize)> = VecDeque::from ([ ( start . clone (), 0 ) ]);
  while let Some ((pid, distance)) = frontier . pop_front () {
    let partners : Vec<ID> =
      visible_follow_relationships_of (graph, restriction, &pid) . into_iter ()
      . filter ( |(_partner, follow)| relationship_stands (follow) )
      . map ( |(partner, _follow)| partner )
      . chain ( start_followees . iter () . flatten ()
                . filter ( |_| pid == start )
                . cloned () )
      . collect ();
    for partner in partners {
      if ! seen . insert ( partner . clone () ) { continue; }
      let home : SkgrepoName = graph . nodes . get (&partner)
        . map ( |node| node . home_skgrepo . clone () )
        . expect ("a partner shown is a node of the graph");
      mirrors . members . push ( Mirror {
        pid : partner . clone (), home, distance : distance + 1 } );
      frontier . push_back (( partner, distance + 1 )); }}
  mirrors }

/// The notes one follow relationship from 'pid', either way, that the
/// skgrepo restriction shows, each with that relationship as
/// '(follower, followee)': the relationship's relRepo and the partner's
/// home skgrepo are both visible. A note's direct partners, as the
/// walk of 'mirrors_of' follows them; the members of a note's followed-and-followers
/// folder are 'follows_folder_members_shown'
/// ('server/refresh/goal/follows_folder.rs').
fn visible_follow_relationships_of (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  pid         : &ID,
) -> Vec<(ID, (ID, ID))> {
  let followees : Vec<(ID, (ID, ID))> = graph . outbound_pids_for_relation_gated (
    pid, NodeRelation::Follows, restriction ) . into_iter ()
    . map ( |followee| ( followee . clone (), ( pid . clone (), followee ) ))
    . collect ();
  let followers : Vec<(ID, (ID, ID))> = graph . inbound_pids_for_relation_gated (
    pid, NodeRelation::Follows, restriction ) . into_iter ()
    . map ( |follower| ( follower . clone (), ( follower, pid . clone () ) ))
    . collect ();
  followees . into_iter () . chain (followers)
    . filter ( |(partner, _follow)| graph . node_is_shown (partner, restriction) )
    . collect () }

/// The mirrors of each of 'seeds', whatever any skgrepo restriction
/// shows: every note joined to a seed by follow relationships, followed
/// either way, the seeds included.
pub fn mirror_pids_ignoring_restriction (
  graph : &InRustGraph,
  seeds : &HashSet<ID>,
) -> HashSet<ID> {
  let mut seen : HashSet<ID> = seeds . clone ();
  let mut pending : Vec<ID> = seeds . iter () . cloned () . collect ();
  while let Some (pid) = pending . pop () {
    for partner in graph . outbound_pids_for_relation (&pid, NodeRelation::Follows) . into_iter ()
      . chain ( graph . inbound_pids_for_relation (&pid, NodeRelation::Follows) )
    { if seen . insert ( partner . clone () ) { pending . push (partner); }} }
  seen }

/// Which side of 'original' the mirror 'shown' stands on, as the
/// birth fact of a mirror shown in its place says: 'Side::Out' when
/// 'shown' reaches 'original' followeeward (it follows a note that ...
/// follows 'original'), 'Side::In' when 'original' reaches 'shown'
/// followeeward, None otherwise (a sibling, say). Where both hold
/// (mutual followers), 'Side::Out'.
pub fn side_of_mirror_shown (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  shown       : &ID,
  original    : &ID,
) -> Option<Side> {
  let shown : ID = graph . pid_else_raw_id (shown);
  let original : ID = graph . pid_else_raw_id (original);
  if reaches_followeeward (graph, restriction, &shown, &original) {
    Some (Side::Out)
  } else if reaches_followeeward (graph, restriction, &original, &shown) {
    Some (Side::In)
  } else { None }}

/// Whether 'to' is reached from 'from' followeeward: by following
/// visible 'follows' relationships from follower to followee only.
fn reaches_followeeward (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  from        : &ID,
  to          : &ID,
) -> bool {
  let mut seen : HashSet<ID> = HashSet::from ([ from . clone () ]);
  let mut pending : Vec<ID> = vec! [ from . clone () ];
  while let Some (pid) = pending . pop () {
    for followee in graph . outbound_pids_for_relation_gated (
      &pid, NodeRelation::Follows, restriction ) {
      if ! graph . node_is_shown (&followee, restriction) { continue; }
      if &followee == to { return true; }
      if seen . insert ( followee . clone () ) { pending . push (followee); }} }
  false }

/// The skgrepo from whose perspective the top-level tree containing
/// 'position' is drawn, in a view drawn from 'perspective'.
/// The view's skgrepo, in a view switched to one. Otherwise the root's
/// home: the home skgrepo, as 'graph' knows it, of the node that
/// tree's root, the child of the buffer root, stands for (its
/// '(inPlaceOf N)', else itself: a root another perspective replaced
/// still has its original's home); the first owned skgrepo, else the
/// first declared ('SkgConfig::first_owned_else_first_declared_skgrepo'),
/// when that root is not an occurrence of a node 'graph' knows (a new
/// node, a ghost, a tombstone), or when 'position' is the buffer root
/// itself.
pub fn perspective_skgrepo_of_tree_containing (
  config             : &SkgConfig,
  graph              : &InRustGraph,
  perspective        : &Perspective,
  position           : NodeRef<Viewnode>,
) -> SkgrepoName {
  if let Perspective::Skgrepo (skgrepo) = perspective {
    return skgrepo . clone (); }
  let tree_root : Option<NodeRef<Viewnode>> =
    once (position) . chain ( position . ancestors () )
    . find ( |node| node . parent () . is_some_and ( |parent|
      matches! ( parent . value () . kind, ViewnodeKind::BufferRoot )));
  let root_home : Option<SkgrepoName> =
    tree_root . and_then ( |root| match &root . value () . kind {
      ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
        graph . pid_and_skgrepo (
          occurrence . in_place_of . as_ref () . unwrap_or (&occurrence . gnid) )
        . map ( |(_pid, home)| home ),
      _ => None, } );
  root_home . unwrap_or_else ( || config . first_owned_else_first_declared_skgrepo () ) }
