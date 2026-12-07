//! Reply swaths ('docs/diff-view.org', "Marking reply swaths"): a
//! reply is a new note, homed in one skgrepo, that follows a note
//! homed in another; its swath is the reply and every new node homed
//! where the reply is that is reached from it through such nodes'
//! content, recursively ('ChangeLeaves::new_nodes_reached_from_through',
//! 'NewNodeWalk::Contentward'). A node of the content homed elsewhere
//! is not in the swath, nor is anything reached only through it.
//! Marking the swaths of every reply from one skgrepo to another
//! processed marks every leaf each node of a swath records, so that
//! each is processed, and the commit of the processed takes it
//! ('server/serve/handlers/mark_reply_swaths.rs').
//!
//! New means what it means in the diff view: in the worktree and not
//! at HEAD. The followee need not be new. Leaves another node records
//! about a node of a swath (an old container's 'contains', say) are not
//! marked. A node of a swath that contains a new node left out
//! records that 'contains', which is marked; the commit of the
//! processed then holds the container back until that node goes in
//! (it waits), since HEAD would otherwise name a node it lacks.

use crate::diff_view::change_leaves::{ChangeLeaves, LeafKey, NewNodeWalk};
use crate::dbs::in_rust_graph::relation_accessors::{
  NodeRelation, RelationshipKey};
use crate::graph_straddle::types::GraphStraddle;
use crate::types::misc::{ID, SkgrepoName};

use std::collections::BTreeSet;

/// The replies from 'follower_home' to 'followee_home', with the nodes
/// of their swaths and the leaves those record.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ReplySwaths {
  pub replies : BTreeSet<ID>,
  pub nodes   : BTreeSet<ID>,
  pub leaves  : Vec<LeafKey>,
}

/// See the module comment.
pub fn reply_swaths (
  straddle      : &GraphStraddle,
  follower_home : &SkgrepoName,
  followee_home : &SkgrepoName,
) -> ReplySwaths {
  let forest : &ChangeLeaves = straddle . change_leaves ();
  let home_of = |pid : &ID| -> Option<&SkgrepoName> {
    straddle . after . nodes . get (pid) . map ( |node| &node . home_skgrepo ) };
  let replies : BTreeSet<ID> = forest . new_pids () . iter ()
    . filter ( |pid| home_of (pid) == Some (follower_home) )
    . filter ( |pid| forest . leaves_under (pid) . iter () . any (
      |leaf| match &leaf . key {
        LeafKey::Relationship {
          relationship : RelationshipKey { relation, recorder, member }, .. } =>
          *relation == NodeRelation::Follows
          && recorder == *pid
          && home_of (member) == Some (followee_home),
        LeafKey::Node { .. } => false, } ))
    . cloned ()
    . collect ();
  let nodes : BTreeSet<ID> = replies . iter ()
    . flat_map ( |reply|
      forest . new_nodes_reached_from_through (
        reply, NewNodeWalk::Contentward,
        &|pid| home_of (pid) == Some (follower_home) ))
    . collect ();
  let leaves : Vec<LeafKey> = nodes . iter ()
    . flat_map ( |pid| forest . leaves_under (pid) )
    . map ( |leaf| leaf . key . clone () )
    . collect ();
  ReplySwaths { replies, nodes, leaves } }
