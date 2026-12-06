/// These are unit tests for lowering
/// (server/from_text/local_fieldintent_collection/lower.rs), which
/// turns CollectedFieldIntents into ordered NodeIntents plus extracted
/// signals.

use crate::parse_helpers::viewforest_as_written;
use indoc::indoc;
use skg::from_text::local_fieldintent_collection::lower::{
  lower_collected_fieldIntents, nodeMerge_pairs, LoweringOutput };
use skg::from_text::local_fieldintent_collection::traverse::collect_instructions_locally;
use skg::from_text::local_fieldintent_collection::types::{
  CollectedFieldIntents, MemberAsSuch };
use skg::types::misc::{ID, MSV, members_of, members_msv};
use skg::types::nodes::complete::Graphnode;
use skg::types::save::{NodeInstruction, SaveNode, DeleteNode};
use skg::types::tree::forest::ViewForest;

fn collected_from_org (
  input : &str,
) -> CollectedFieldIntents {
  let forest : ViewForest = viewforest_as_written (input);
  collect_instructions_locally (
    &forest, &|skgrepo| skgrepo . as_str () == "main" ) . unwrap() }

#[test]
fn lowering_produces_ordered_nodeInstructions_and_signals () {
  let collected : CollectedFieldIntents =
    collected_from_org ( indoc! {"
      * (skg node (gnid root) (skgRepos (nodeRepo main))) root
      Root body
      ** (skg aliasFolder) aliases
      *** (skg alias) nickname
      ** (skg node (gnid child) (skgRepos (nodeRepo main))) child
      ** (skg followsFolder)
      *** (skg node (gnid e) (skgRepos (nodeRepo theirs))) e
      **** (skg node (gnid visible) (skgRepos (nodeRepo main))) visible
      * (skg node (gnid doomed) (skgRepos (nodeRepo main)) (editRequest delete)) doomed
      "} );
  let LoweringOutput { intents, member_as_such_visibility, .. } =
    lower_collected_fieldIntents (collected) . unwrap();
  { // There is one visibility pair, aimed at the follower.
    assert_eq!( member_as_such_visibility . len(), 1 );
    let (follower, signal) = &member_as_such_visibility [0];
    assert_eq!( follower, &ID::from ("root") );
    assert_eq!( signal . member, ID::from ("e") );
    assert_eq!( signal . role, MemberAsSuch::Followee );
    assert_eq!( signal . visible, vec![ID::from ("visible")] ); }
  let nodeInstructions : Vec<NodeInstruction> =
    intents . into_ordered_intents()
    . into_iter()
    . map ( |intent| intent . into_node_instruction() . unwrap() )
    . collect();
  // 'e' is a foreign followee as such, holding only signals, so it
  // lowers to nothing.
  assert_eq!( nodeInstructions . len(), 4 );
  { let root : &Graphnode = match &nodeInstructions [0] {
      NodeInstruction::Save (SaveNode (node)) => node,
      _ => panic! ("expected Save for root") };
    assert_eq!( root . pid, ID::from ("root") );
    assert_eq!( root . title, "root" );
    assert_eq!( root . body, Some ("Root body" . to_string()) );
    assert_eq!( members_of (&root . contains), vec![ID::from ("child")] );
    assert_eq!( members_msv (&root . aliases),
                MSV::Specified (vec!["nickname" . to_string()]) );
    assert_eq!( members_msv (&root . follows),
                MSV::Specified (vec![ID::from ("e")]) );
    // Unmentioned fields lower to Unspecified; hides is never
    // emitted by collection (resolution sets it later).
    assert_eq!( root . hides,
                MSV::Unspecified ); }
  assert!( matches!( &nodeInstructions [1],
    NodeInstruction::Save (SaveNode (node))
      if node . pid == ID::from ("child") ));
  assert!( matches!( &nodeInstructions [2],
    NodeInstruction::Save (SaveNode (node))
      if node . pid == ID::from ("visible") ));
  assert!( matches!( &nodeInstructions [3],
    NodeInstruction::Delete (DeleteNode { gnid, .. })
      if gnid == &ID::from ("doomed") )); }

#[test]
fn nodeMerge_pairs_come_from_the_map_in_order () {
  let collected : CollectedFieldIntents =
    collected_from_org ( indoc! {"
      * (skg node (gnid a) (skgRepos (nodeRepo main)) (editRequest (merge x))) a
      * (skg node (gnid b) (skgRepos (nodeRepo main))) b
      * (skg node (gnid c) (skgRepos (nodeRepo main)) (editRequest (merge y))) c
      "} );
  assert_eq!(
    nodeMerge_pairs (&collected),
    vec![ (ID::from ("a"), ID::from ("x")),
          (ID::from ("c"), ID::from ("y")) ]); }
