//! The follow rules ('docs/glossary.org'). An owned note's home skgrepo
//! must be configured ('UnknownSkgrepo'), and it may not
//! - follow itself ('SelfFollow'), contain itself ('SelfContains') or hide
//!   itself ('SelfHides'); a link to itself is fine;
//! - both follow and contain one note ('FolloweeContained'): a note it
//!   followers is its mirror, which may stand in its place, and containing
//!   that is like containing itself (a dangling ID, naming no note,
//!   breaks none of these pair rules);
//! - contain a note that follows it, or follow a note that contains it
//!   ('FollowerContained'), for the same reason.
//! Any number of notes, owned or not, may follow one note, and followers may
//! form cycles: mirror substitution ('mirrors.rs') has no cycle case.
//!
//! The whole graph is checked at startup and rebuild
//! ('validate_follow_rules'); a save checks only the notes whose
//! answer it can change ('derive_follow_rule_scope'). A save
//! that leaves a violation is refused. Startup and rebuild refuse only
//! a violation that owned records alone make: one that a foreign
//! note's record takes part in ('foreign_note_taking_part') is a
//! warning there, since only a hand edit of the owned note could
//! otherwise mend what a foreign author did.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};

use std::collections::HashSet;

/// The relations whose records the rules read, besides hides, which
/// only 'SelfHides' reads.
const RELATIONS_THE_RULES_PAIR : [NodeRelation; 2] =
  [ NodeRelation::Contains,
    NodeRelation::Follows ];

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FollowRuleViolation {
  UnknownSkgrepo {
    node: ID,
    skgrepo: SkgrepoName },
  SelfFollow {
    node : ID },
  SelfContains {
    node : ID },
  SelfHides {
    node : ID },
  /// 'follower' follows 'followee' and contains it too.
  FolloweeContained {
    follower : ID,
    followee : ID },
  /// 'followee' contains 'follower', which follows it.
  FollowerContained {
    follower : ID,
    followee : ID }}

pub fn validate_follow_rules (
  config : &SkgConfig,
  graph  : &InRustGraph,
) -> Vec<FollowRuleViolation> {
  let violations : Vec<FollowRuleViolation> =
    graph . nodes . keys ()
    . flat_map ( |pid| violations_of_note (config, graph, pid) )
    . collect ();
  dedup_violations (violations) }

/// The pids whose answer to the rules can differ between 'base' and
/// 'candidate', given that the save touched 'touched_pids' and changed
/// which note answers to each of 'affected_gnids':
/// - the touched notes;
/// - each note a touched note contains or follows: the touched note may
///   be foreign, and the owned partner the one the rules refuse (an
///   owned E following a note that comes to contain it);
/// - each note that contains or follows a touched note: a note created
///   where a dangling ID stood is the first answer to that ID (an
///   untouched R following and containing it then breaks a pair rule);
/// - each note whose contents or follows name an ID a nodeMerge re-keys
///   (an untouched R that follows A and contains B comes to follow and
///   contain one note when B becomes an ID of A).
/// A note's own hides change only when it is touched.
pub fn derive_follow_rule_scope (
  base           : &InRustGraph,
  candidate      : &InRustGraph,
  touched_pids   : &HashSet<ID>,
  affected_gnids : &HashSet<ID>,
) -> HashSet<ID> {
  let mut pids : HashSet<ID> = touched_pids . clone ();
  for pid in touched_pids {
    for relation in RELATIONS_THE_RULES_PAIR {
      pids . extend ( outbound_keys (candidate, pid, relation) );
      pids . extend ( candidate . inbound_pids_for_relation (pid, relation) ); }}
  for raw in affected_gnids {
    let old_key : ID = base . pid_else_raw_id (raw);
    let final_key : ID = candidate . pid_else_raw_id (raw);
    if old_key == final_key { continue; }
    for relation in RELATIONS_THE_RULES_PAIR {
      pids . extend (
        base . inbound_pids_for_relation (&old_key, relation)); }}
  pids }

/// The violations among 'pids', in 'graph'. A valid base makes
/// violations elsewhere irrelevant to this save.
pub fn validate_follow_rules_of_affected_notes (
  config : &SkgConfig,
  graph  : &InRustGraph,
  pids   : &HashSet<ID>,
) -> Vec<FollowRuleViolation> {
  let violations : Vec<FollowRuleViolation> =
    pids . iter ()
    . flat_map ( |pid| violations_of_note (config, graph, pid) )
    . collect ();
  dedup_violations (violations) }

/// What the rules say of the note 'pid': nothing when the graph lacks
/// it or it is foreign, and 'UnknownSkgrepo' when its home is not
/// configured, since then nobody knows whether it is owned.
fn violations_of_note (
  config : &SkgConfig,
  graph  : &InRustGraph,
  pid    : &ID,
) -> Vec<FollowRuleViolation> {
  let Some (node) = graph . nodes . get (pid)
    else { return Vec::new (); };
  match config . skgrepos . get (&node . home_skgrepo) {
    None => vec! [ FollowRuleViolation::UnknownSkgrepo {
      node    : pid . clone (),
      skgrepo : node . home_skgrepo . clone () } ],
    Some (skgrepo) if ! skgrepo . owned => Vec::new (),
    Some (_) => violations_of_owned_note (graph, pid), }}

fn violations_of_owned_note (
  graph : &InRustGraph,
  pid   : &ID,
) -> Vec<FollowRuleViolation> {
  let followees : HashSet<ID> =
    outbound_keys (graph, pid, NodeRelation::Follows);
  let contents : HashSet<ID> =
    outbound_keys (graph, pid, NodeRelation::Contains);
  let hidden : HashSet<ID> =
    outbound_keys (graph, pid, NodeRelation::Hides);
  let followers : HashSet<ID> =
    graph . inbound_pids_for_relation (pid, NodeRelation::Follows)
    . into_iter () . collect ();
  let containers : HashSet<ID> =
    graph . inbound_pids_for_relation (pid, NodeRelation::Contains)
    . into_iter () . collect ();
  let mut violations : Vec<FollowRuleViolation> = Vec::new ();
  if followees . contains (pid) {
    violations . push (
      FollowRuleViolation::SelfFollow { node : pid . clone () } ); }
  if contents . contains (pid) {
    violations . push (
      FollowRuleViolation::SelfContains { node : pid . clone () } ); }
  if hidden . contains (pid) {
    violations . push (
      FollowRuleViolation::SelfHides { node : pid . clone () } ); }
  for followee in followees . iter () . filter ( |followee|
    // A dangling ID names no note, so nothing says it is the same
    // as anything: only the self-rules read the note's own IDs.
    *followee != pid && graph . nodes . contains_key (*followee) )
  { if contents . contains (followee) {
      violations . push (
        FollowRuleViolation::FolloweeContained {
          follower : pid . clone (),
          followee : followee . clone () } ); }
    if containers . contains (followee) {
      violations . push (
        FollowRuleViolation::FollowerContained {
          follower : pid . clone (),
          followee : followee . clone () } ); }}
  for follower in followers . iter () . filter ( |follower| *follower != pid ) {
    if contents . contains (follower) {
      violations . push (
        FollowRuleViolation::FollowerContained {
          follower : follower . clone (),
          followee : pid . clone () } ); }}
  violations }

/// The foreign note, if any, whose record takes part in 'violation'.
/// The self-rules and 'FolloweeContained' read only the owned note's
/// own records. 'FollowerContained' reads the follower's follower and the
/// followee's contents, and the rules check it from either note, so
/// either may be foreign.
pub fn foreign_note_taking_part (
  config    : &SkgConfig,
  graph     : &InRustGraph,
  violation : &FollowRuleViolation,
) -> Option<ID> {
  let is_foreign = |pid : &ID| -> bool {
    graph . nodes . get (pid) . is_some_and ( |node|
      ! config . skgrepo_is_owned (&node . home_skgrepo) ) };
  match violation {
    FollowRuleViolation::FollowerContained { follower, followee } =>
      [ follower, followee ] . into_iter ()
      . find ( |pid| is_foreign (pid) )
      . cloned (),
    FollowRuleViolation::UnknownSkgrepo { .. }
      | FollowRuleViolation::SelfFollow { .. }
      | FollowRuleViolation::SelfContains { .. }
      | FollowRuleViolation::SelfHides { .. }
      | FollowRuleViolation::FolloweeContained { .. } => None, }}

/// The members 'pid' records under 'relation', each as the pid of the
/// note it names, else as the raw ID: how the graph's recorderward
/// relmaps key them.
fn outbound_keys (
  graph    : &InRustGraph,
  pid      : &ID,
  relation : NodeRelation,
) -> HashSet<ID> {
  graph . outbound_gnids_for_relation (pid, relation) . iter ()
    . map ( |gnid| graph . pid_else_raw_id (gnid) )
    . collect () }

fn dedup_violations (
  mut violations : Vec<FollowRuleViolation>,
) -> Vec<FollowRuleViolation> {
  violations . sort_by_key (|violation| format! ("{violation:?}"));
  let mut out : Vec<FollowRuleViolation> = Vec::new ();
  for violation in violations {
    if ! out . contains (&violation) {
      out . push (violation); }}
  out }

/// One violation, as a sentence the user can act on.
pub fn describe_follow_rule_violation (
  violation : &FollowRuleViolation,
) -> String {
  match violation {
    FollowRuleViolation::UnknownSkgrepo { node, skgrepo } =>
      format! ("node {} has unknown repo {}", node, skgrepo),
    FollowRuleViolation::SelfFollow { node } =>
      format! ("node {} follows itself; a note may not follow itself", node),
    FollowRuleViolation::SelfContains { node } =>
      format! ("node {} contains itself; a note may not contain itself", node),
    FollowRuleViolation::SelfHides { node } =>
      format! ("node {} hides itself; a note may not hide itself", node),
    FollowRuleViolation::FolloweeContained { follower, followee } =>
      format! ("node {} both followers and contains node {}; a note may not contain a note it follows", follower, followee),
    FollowRuleViolation::FollowerContained { follower, followee } =>
      format! ("node {} contains node {}, which follows it; a note may not contain a note that follows it, nor follow a note that contains it", followee, follower),
  }}

/// A violation that 'foreign' takes part in, as a startup warning.
pub fn describe_violation_a_foreign_note_takes_part_in (
  violation : &FollowRuleViolation,
  foreign   : &ID,
) -> String {
  format! (
    "{}. Node {} is foreign, so the server starts anyway, but a save of the other, owned note is refused while this holds",
    describe_follow_rule_violation (violation), foreign ) }
