//! The root walk: how the diff view finds the root a changed node is
//! drawn under ('docs/diff-view.org', "R and U").
//!
//! From each changed node the walk climbs containerward, following
//! single containers, to its content origins
//! ('climb_containerward_to_content_origins_via'). Where those include
//! a settled note of the user's -- an owned node with a container (a
//! multiply-contained one, or a member of a rootlike cycle), or one
//! with no container that forks nothing -- the walk ends there. Where
//! they do not (a fork of the user's with no container, whoever owns
//! what it forks; or someone else's note), the walk goes on
//! through mirrors: from any node it passed, to its forkers and its
//! forkees, and from each of those up every container and through
//! their mirrors in turn, until it reaches an owned node with no
//! container that forks nothing. The root is the one reached by the
//! fewest fork steps, of those the one with the least ID.
//!
//! Where no such node is reachable, the walk takes the nearest owned
//! node with no container that itself forks something: a fork like
//! the one it began at. That one's own walk may lead on to another,
//! so the walk goes on from it, and ends where a walk finds nothing
//! more. Forks of the user's that fork each other in a ring would
//! send it round for ever; it stops when it comes back to one it
//! passed, and the root is the one of the ring with the least ID, so
//! that every note of the ring, and every note that leads into it,
//! hangs under the same root. Where the least is the fork the walk
//! began at, that one stands as its own root. Where nothing is
//! reachable, the content origins stand as they were. A fork step
//! goes only along a forks relationship of the worktree between two
//! nodes of the worktree, so that the node it reaches draws the other
//! as an occurrence in its forks folder.

use crate::dbs::in_rust_graph::relation_accessors::RelationRole;
use crate::graph_straddle::types::GraphStraddle;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::viewnode::diff::Existence;

use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap, HashSet, VecDeque};

/// The part of a root walk beyond the climb: the nodes it passed, in
/// order from the first fork step to the root, the root, and the fork
/// steps it took, each '(from, to)': 'to' is drawn above 'from',
/// which stands in its forks folder.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct WalkThroughMirrors {
  pub passed     : Vec<ID>,
  pub root       : ID,
  pub fork_steps : Vec<(ID, ID)>,
}

/// The union graph of a straddle as the root walk reads it, each
/// node's containers and fork partners read once.
pub struct RootWalkGraph<'a> {
  straddle      : &'a GraphStraddle,
  containers    : RefCell<HashMap<ID, Vec<ID>>>,
  fork_partners : RefCell<HashMap<ID, Vec<ID>>>,
  forkees       : RefCell<HashMap<ID, bool>>,
  /// The nodes from which no root beyond mirrors is reachable: those
  /// a walk that found none passed beyond its climb, every way up
  /// from each of them tried.
  rootless      : RefCell<HashSet<ID>>,
}

/// How a step of the walk through mirrors reached a node.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Step {
  Container,
  Fork,
}

impl<'a> RootWalkGraph<'a> {
  pub fn new (
    straddle : &'a GraphStraddle,
  ) -> RootWalkGraph<'a> {
    RootWalkGraph { straddle,
                    containers    : RefCell::new (HashMap::new ()),
                    fork_partners : RefCell::new (HashMap::new ()),
                    forkees       : RefCell::new (HashMap::new ()),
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

  /// The nodes a fork step from 'gnid' reaches: those it forks and
  /// those forking it, by a relationship the worktree holds, each a
  /// node of the worktree, sorted by ID, a mutual once.
  fn fork_partners (
    &self,
    gnid : &ID,
  ) -> Vec<ID> {
    if let Some (known) = self . fork_partners . borrow () . get (gnid) {
      return known . clone (); }
    let partners : Vec<ID> =
      if self . straddle . after . get (gnid) . is_none () { Vec::new () }
      else {
        [ RelationRole::FORKEE, RelationRole::FORKER ] . into_iter ()
        . flat_map ( |role| self . straddle . partners (gnid, role) )
        . filter ( |partner| partner . existence != Some (Existence::Removed)
                             && self . straddle . after . get (&partner . id) . is_some () )
        . map ( |partner| partner . id )
        . collect::<BTreeSet<ID>> () . into_iter () . collect () };
    self . fork_partners . borrow_mut () . insert ( gnid . clone (), partners . clone () );
    partners }

  /// Whether the worktree has 'gnid' fork something.
  fn forks_something (
    &self,
    gnid : &ID,
  ) -> bool {
    if let Some (known) = self . forkees . borrow () . get (gnid) {
      return *known; }
    let forks : bool =
      self . straddle . partners (gnid, RelationRole::FORKEE) . iter ()
      . any ( |partner| partner . existence != Some (Existence::Removed) );
    self . forkees . borrow_mut () . insert ( gnid . clone (), forks );
    forks }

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
  /// that forks nothing. A fork with no container is not settled,
  /// whoever owns what it forks: the walk goes on through its mirrors.
  pub fn content_origins_are_settled (
    &self,
    content_origins : &HashSet<ID>,
  ) -> bool {
    content_origins . iter ()
      . any ( |origin| self . is_owned (origin)
                       && ( ! self . containers (origin) . is_empty ()
                            || ! self . forks_something (origin) )) }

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
  /// ('one_walk_through_mirrors') ends at a root that forks nothing,
  /// or else at the nearest fork of the user's with no container;
  /// from such a fork the walk goes on, as that fork's own walk
  /// would, until a walk finds nothing more or comes back to a fork
  /// it passed. Of such a ring the root is the one with the least
  /// ID. None where nothing is reachable, and where the ring's least
  /// is the fork the climb ended at, which stands as its own root.
  pub fn walk_through_mirrors (
    &self,
    climbed : &[ID],
  ) -> Option<WalkThroughMirrors> {
    let mut whole : WalkThroughMirrors = self . one_walk_through_mirrors (climbed) ?;
    // The forks the walk has ended at, in order, each with how much of
    // 'whole' leads to it; first the fork the climb ended at, if it
    // is one, to which nothing leads.
    let mut ends : Vec<(ID, usize, usize)> =
      climbed . last () . into_iter ()
      . filter ( |origin| self . is_a_root_beyond_mirrors (origin) )
      . map ( |origin| ( origin . clone (), 0, 0 ))
      . collect ();
    loop {
      if ! self . forks_something (&whole . root) { return Some (whole); }
      if let Some (first_in_ring) =
        ends . iter () . position ( |(end, _, _)| *end == whole . root )
      { let (least, passed_length, fork_steps_length) : &(ID, usize, usize) =
          ends [first_in_ring ..] . iter ()
          . min_by ( |one, other| one . 0 . cmp (&other . 0) )
          . expect ("a ring has a member");
        if *passed_length == 0 { return None; } // the fork the climb ended at
        whole . passed . truncate (*passed_length);
        whole . fork_steps . truncate (*fork_steps_length);
        whole . root = least . clone ();
        return Some (whole); }
      ends . push (( whole . root . clone (),
                     whole . passed . len (), whole . fork_steps . len () ));
      let Some (further) : Option<WalkThroughMirrors> =
        self . one_walk_through_mirrors ( &[ whole . root . clone () ] )
        else { return Some (whole); };
      whole . passed . extend (further . passed);
      whole . fork_steps . extend (further . fork_steps);
      whole . root = further . root; }}

  /// One walk through mirrors from the nodes 'climbed' (a climb's
  /// path, the changed node first), when it reaches a root: a
  /// breadth-first walk by fork steps, a container step costing
  /// none. From a climbed node it takes only fork steps, the climb
  /// having taken its container steps; from any node beyond, both.
  /// It ends at the owned node with no container that forks nothing
  /// and is the fewest fork steps away; where it reaches none, at
  /// the nearest owned node with no container that forks something.
  /// Of several as near, the one with the least ID.
  fn one_walk_through_mirrors (
    &self,
    climbed : &[ID],
  ) -> Option<WalkThroughMirrors> {
    let mut fork_steps_to : HashMap<ID, usize> = HashMap::new ();
    let mut reached_from : HashMap<ID, (ID, Step)> = HashMap::new ();
    let mut done : HashSet<ID> = HashSet::new ();
    let mut queue : VecDeque<ID> = VecDeque::new ();
    for gnid in climbed {
      if fork_steps_to . insert ( gnid . clone (), 0 ) . is_none () {
        queue . push_back ( gnid . clone () ); }}
    let mut roots_found : BTreeSet<ID> = BTreeSet::new (); // they fork nothing
    let mut fewest : Option<usize> = None;
    let mut forks_found : BTreeSet<ID> = BTreeSet::new (); // roots that fork something
    let mut fewest_to_a_fork : Option<usize> = None;
    while let Some (gnid) = queue . pop_front () {
      if ! done . insert ( gnid . clone () ) { continue; }
      let steps : usize = fork_steps_to [&gnid];
      if fewest . is_some_and ( |fewest| steps > fewest ) { break; }
      if steps > 0 && self . is_a_root_beyond_mirrors (&gnid) {
        if ! self . forks_something (&gnid) {
          roots_found . insert ( gnid . clone () );
          fewest = Some (steps);
          continue; }
        // A fork: kept in case no root that forks nothing is found,
        // and passed through to look for one.
        if fewest_to_a_fork . is_none_or ( |fewest| steps == fewest ) {
          forks_found . insert ( gnid . clone () );
          fewest_to_a_fork = Some (steps); }}
      let rootless : &RefCell<HashSet<ID>> = &self . rootless;
      let mut reach = |next : ID, next_steps : usize, step : Step| {
        if fork_steps_to . get (&next) . is_some_and ( |known| *known <= next_steps )
           || rootless . borrow () . contains (&next) {
          return; }
        fork_steps_to . insert ( next . clone (), next_steps );
        reached_from . insert ( next . clone (), ( gnid . clone (), step ));
        match step {
          Step::Container => queue . push_front (next),
          Step::Fork      => queue . push_back (next), }};
      if steps > 0 {
        for container in self . containers (&gnid) . into_iter () . rev () {
          reach ( container, steps, Step::Container ); }}
      for partner in self . fork_partners (&gnid) {
        reach ( partner, steps + 1, Step::Fork ); }}
    let Some (root) : Option<ID> =
      roots_found . into_iter () . next ()
      . or_else ( || forks_found . into_iter () . next () ) else {
      let every_way_up_tried : bool = // a climbed node with several containers had none tried
        climbed . iter () . all ( |gnid| self . containers (gnid) . len () <= 1 );
      if every_way_up_tried {
        self . rootless . borrow_mut () . extend (
          fork_steps_to . into_iter ()
          . filter ( |(_, steps)| *steps > 0 )
          . map ( |(gnid, _)| gnid ) ); }
      return None; };
    let mut passed : Vec<ID> = Vec::new ();
    let mut fork_steps : Vec<(ID, ID)> = Vec::new ();
    let mut current : ID = root . clone ();
    while let Some ((from, step)) = reached_from . get (&current) {
      passed . push ( current . clone () );
      if *step == Step::Fork {
        fork_steps . push (( from . clone (), current . clone () )); }
      current = from . clone (); }
    passed . reverse ();
    fork_steps . reverse ();
    Some ( WalkThroughMirrors { passed, root, fork_steps } ) }
}
