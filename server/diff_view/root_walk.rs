//! The root walk: how the diff view finds the root a changed node is
//! drawn under ('docs/diff-view.org', "R and U").
//!
//! From each changed node the walk climbs containerward, following
//! single containers, to its content origins
//! ('climb_containerward_to_content_origins_via'). Where those include
//! a settled note of the user's -- an owned node with a container (a
//! multiply-contained one, or a member of a rootlike cycle), or one
//! with no container that follows nothing -- the walk ends there. Where
//! they do not (a follower of the user's with no container, whoever owns
//! what it follows; or someone else's note), the walk goes on
//! through mirrors: from any node it passed, to its followers and its
//! followees, and from each of those up every container and through
//! their mirrors in turn, until it reaches an owned node with no
//! container that follows nothing. The root is the one reached by the
//! fewest follow steps, of those the one with the least ID.
//!
//! Where no such node is reachable, the walk takes the nearest owned
//! node with no container that itself follows something: a follower like
//! the one it began at. That one's own walk may lead on to another,
//! so the walk goes on from it, and ends where a walk finds nothing
//! more. Followers of the user's that follow each other in a ring would
//! send it round for ever; it stops when it comes back to one it
//! passed, and the root is the one of the ring with the least ID, so
//! that every note of the ring, and every note that leads into it,
//! hangs under the same root. Where the least is the follower the walk
//! began at, that one stands as its own root. Where nothing is
//! reachable, the content origins stand as they were. A follow step
//! goes only along a follows relationship of the worktree between two
//! nodes of the worktree, so that the node it reaches draws the other
//! as an occurrence in its followed-and-followers folder.

use crate::dbs::in_rust_graph::relation_accessors::RelationRole;
use crate::graph_straddle::types::GraphStraddle;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::viewnode::diff::Existence;

use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap, HashSet, VecDeque};

/// The part of a root walk beyond the climb: the nodes it passed, in
/// order from the first follow step to the root, the root, and the follow
/// steps it took, each '(from, to)': 'to' is drawn above 'from',
/// which stands in its followed-and-followers folder.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct WalkThroughMirrors {
  pub passed     : Vec<ID>,
  pub root       : ID,
  pub follow_steps : Vec<(ID, ID)>,
}

/// The union graph of a straddle as the root walk reads it, each
/// node's containers and follow partners read once.
pub struct RootWalkGraph<'a> {
  straddle      : &'a GraphStraddle,
  containers    : RefCell<HashMap<ID, Vec<ID>>>,
  follow_partners : RefCell<HashMap<ID, Vec<ID>>>,
  followees       : RefCell<HashMap<ID, bool>>,
  /// The nodes from which no root beyond mirrors is reachable: those
  /// a walk that found none passed beyond its climb, every way up
  /// from each of them tried.
  rootless      : RefCell<HashSet<ID>>,
}

/// How a step of the walk through mirrors reached a node.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Step {
  Container,
  Follow,
}

impl<'a> RootWalkGraph<'a> {
  pub fn new (
    straddle : &'a GraphStraddle,
  ) -> RootWalkGraph<'a> {
    RootWalkGraph { straddle,
                    containers    : RefCell::new (HashMap::new ()),
                    follow_partners : RefCell::new (HashMap::new ()),
                    followees       : RefCell::new (HashMap::new ()),
                    rootless      : RefCell::new (HashSet::new ()) } }

  /// The containers of a node in either graph, sorted by ID.
  pub fn containers (
    &self,
    gnid : &ID,
  ) -> Vec<ID> {
    if let Some (known) = self . containers . borrow () . get (gnid) {
      return known . clone (); }
    let containers : Vec<ID> =
      self . straddle . partners (gnid, RelationRole::CONTAINER) . into_iter ()
      . map ( |partner| partner . id )
      . collect ();
    self . containers . borrow_mut () . insert ( gnid . clone (), containers . clone () );
    containers }

  /// The nodes a follow step from 'gnid' reaches: those it follows and
  /// those following it, by a relationship the worktree holds, each a
  /// node of the worktree, sorted by ID, a mutual once.
  fn follow_partners (
    &self,
    gnid : &ID,
  ) -> Vec<ID> {
    if let Some (known) = self . follow_partners . borrow () . get (gnid) {
      return known . clone (); }
    let partners : Vec<ID> =
      if self . straddle . after . get (gnid) . is_none () { Vec::new () }
      else {
        [ RelationRole::FOLLOWEE, RelationRole::FOLLOWER ] . into_iter ()
        . flat_map ( |role| self . straddle . partners (gnid, role) )
        . filter ( |partner| partner . existence != Some (Existence::Removed)
                             && self . straddle . after . get (&partner . id) . is_some () )
        . map ( |partner| partner . id )
        . collect::<BTreeSet<ID>> () . into_iter () . collect () };
    self . follow_partners . borrow_mut () . insert ( gnid . clone (), partners . clone () );
    partners }

  /// Whether the worktree has 'gnid' follow something.
  fn follows_something (
    &self,
    gnid : &ID,
  ) -> bool {
    if let Some (known) = self . followees . borrow () . get (gnid) {
      return *known; }
    let follows : bool =
      self . straddle . partners (gnid, RelationRole::FOLLOWEE) . iter ()
      . any ( |partner| partner . existence != Some (Existence::Removed) );
    self . followees . borrow_mut () . insert ( gnid . clone (), follows );
    follows }

  /// Whether the user owns the node: its home skgrepo in the
  /// worktree, or at HEAD when the worktree lacks it.
  fn is_owned (
    &self,
    gnid : &ID,
  ) -> bool {
    let home : Option<&SkgrepoName> =
      self . straddle . after . get (gnid)
      . or ( self . straddle . before . get (gnid) )
      . map ( |node| &node . home_skgrepo );
    home . is_some_and ( |home| self . straddle . owned_skgrepos . contains (home) ) }

  /// Whether a climb that ends at 'content_origins' reaches a settled
  /// note of the user's: an owned one with a container, or with none
  /// that follows nothing. A follower with no container is not settled,
  /// whoever owns what it follows: the walk goes on through its mirrors.
  pub fn content_origins_are_settled (
    &self,
    content_origins : &HashSet<ID>,
  ) -> bool {
    content_origins . iter ()
      . any ( |origin| self . is_owned (origin)
                       && ( ! self . containers (origin) . is_empty ()
                            || ! self . follows_something (origin) )) }

  /// Where a walk through mirrors may end: an owned node with no
  /// container.
  fn is_a_root_beyond_mirrors (
    &self,
    gnid : &ID,
  ) -> bool {
    self . is_owned (gnid)
    && self . containers (gnid) . is_empty () }

  /// The walk through mirrors from the nodes 'climbed' (a climb's
  /// path, the changed node first), when it reaches a root. One walk
  /// ('one_walk_through_mirrors') ends at a root that follows nothing,
  /// or else at the nearest follower of the user's with no container;
  /// from such a follower the walk goes on, as that follow's own walk
  /// would, until a walk finds nothing more or comes back to a follower
  /// it passed. Of such a ring the root is the one with the least
  /// ID. None where nothing is reachable, and where the ring's least
  /// is the follower the climb ended at, which stands as its own root.
  pub fn walk_through_mirrors (
    &self,
    climbed : &[ID],
  ) -> Option<WalkThroughMirrors> {
    let mut whole : WalkThroughMirrors = self . one_walk_through_mirrors (climbed) ?;
    // The followers the walk has ended at, in order, each with how much of
    // 'whole' leads to it; first the follower the climb ended at, if it
    // is one, to which nothing leads.
    let mut ends : Vec<(ID, usize, usize)> =
      climbed . last () . into_iter ()
      . filter ( |origin| self . is_a_root_beyond_mirrors (origin) )
      . map ( |origin| ( origin . clone (), 0, 0 ))
      . collect ();
    loop {
      if ! self . follows_something (&whole . root) { return Some (whole); }
      if let Some (first_in_ring) =
        ends . iter () . position ( |(end, _, _)| *end == whole . root )
      { let (least, passed_length, follow_steps_length) : &(ID, usize, usize) =
          ends [first_in_ring ..] . iter ()
          . min_by ( |one, other| one . 0 . cmp (&other . 0) )
          . expect ("a ring has a member");
        if *passed_length == 0 { return None; } // the follower the climb ended at
        whole . passed . truncate (*passed_length);
        whole . follow_steps . truncate (*follow_steps_length);
        whole . root = least . clone ();
        return Some (whole); }
      ends . push (( whole . root . clone (),
                     whole . passed . len (), whole . follow_steps . len () ));
      let Some (further) : Option<WalkThroughMirrors> =
        self . one_walk_through_mirrors ( &[ whole . root . clone () ] )
        else { return Some (whole); };
      whole . passed . extend (further . passed);
      whole . follow_steps . extend (further . follow_steps);
      whole . root = further . root; }}

  /// One walk through mirrors from the nodes 'climbed' (a climb's
  /// path, the changed node first), when it reaches a root: a
  /// breadth-first walk by follow steps, a container step costing
  /// none. From a climbed node it takes only follow steps, the climb
  /// having taken its container steps; from any node beyond, both.
  /// It ends at the owned node with no container that follows nothing
  /// and is the fewest follow steps away; where it reaches none, at
  /// the nearest owned node with no container that follows something.
  /// Of several as near, the one with the least ID.
  fn one_walk_through_mirrors (
    &self,
    climbed : &[ID],
  ) -> Option<WalkThroughMirrors> {
    let mut follow_steps_to : HashMap<ID, usize> = HashMap::new ();
    let mut reached_from : HashMap<ID, (ID, Step)> = HashMap::new ();
    let mut done : HashSet<ID> = HashSet::new ();
    let mut queue : VecDeque<ID> = VecDeque::new ();
    for gnid in climbed {
      if follow_steps_to . insert ( gnid . clone (), 0 ) . is_none () {
        queue . push_back ( gnid . clone () ); }}
    let mut roots_found : BTreeSet<ID> = BTreeSet::new (); // they follow nothing
    let mut fewest : Option<usize> = None;
    let mut follows_found : BTreeSet<ID> = BTreeSet::new (); // roots that follow something
    let mut fewest_to_a_follow : Option<usize> = None;
    while let Some (gnid) = queue . pop_front () {
      if ! done . insert ( gnid . clone () ) { continue; }
      let steps : usize = follow_steps_to [&gnid];
      if fewest . is_some_and ( |fewest| steps > fewest ) { break; }
      if steps > 0 && self . is_a_root_beyond_mirrors (&gnid) {
        if ! self . follows_something (&gnid) {
          roots_found . insert ( gnid . clone () );
          fewest = Some (steps);
          continue; }
        // A follower: kept in case no root that follows nothing is found,
        // and passed through to look for one.
        if fewest_to_a_follow . is_none_or ( |fewest| steps == fewest ) {
          follows_found . insert ( gnid . clone () );
          fewest_to_a_follow = Some (steps); }}
      let rootless : &RefCell<HashSet<ID>> = &self . rootless;
      let mut reach = |next : ID, next_steps : usize, step : Step| {
        if follow_steps_to . get (&next) . is_some_and ( |known| *known <= next_steps )
           || rootless . borrow () . contains (&next) {
          return; }
        follow_steps_to . insert ( next . clone (), next_steps );
        reached_from . insert ( next . clone (), ( gnid . clone (), step ));
        match step {
          Step::Container => queue . push_front (next),
          Step::Follow      => queue . push_back (next), }};
      if steps > 0 {
        for container in self . containers (&gnid) . into_iter () . rev () {
          reach ( container, steps, Step::Container ); }}
      for partner in self . follow_partners (&gnid) {
        reach ( partner, steps + 1, Step::Follow ); }}
    let Some (root) : Option<ID> =
      roots_found . into_iter () . next ()
      . or_else ( || follows_found . into_iter () . next () ) else {
      let every_way_up_tried : bool = // a climbed node with several containers had none tried
        climbed . iter () . all ( |gnid| self . containers (gnid) . len () <= 1 );
      if every_way_up_tried {
        self . rootless . borrow_mut () . extend (
          follow_steps_to . into_iter ()
          . filter ( |(_, steps)| *steps > 0 )
          . map ( |(gnid, _)| gnid ) ); }
      return None; };
    let mut passed : Vec<ID> = Vec::new ();
    let mut follow_steps : Vec<(ID, ID)> = Vec::new ();
    let mut current : ID = root . clone ();
    while let Some ((from, step)) = reached_from . get (&current) {
      passed . push ( current . clone () );
      if *step == Step::Follow {
        follow_steps . push (( from . clone (), current . clone () )); }
      current = from . clone (); }
    passed . reverse ();
    follow_steps . reverse ();
    Some ( WalkThroughMirrors { passed, root, follow_steps } ) }
}
