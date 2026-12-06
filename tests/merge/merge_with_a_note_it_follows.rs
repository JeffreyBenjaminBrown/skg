// cargo nextest run --test grouped_saves -E 'test(merge_with_a_note_it_follows)'
//
// A nodeMerge of a note with a note it follows saves, and the merged
// note neither follows nor hides itself: 'acquirer_after_nodeMerge'
// drops the merged note's own IDs from its 'follows' and 'hides', as from
// its contents.
//
// Fixture graph (all owned, at 'main'):
//   a followers b and hides b;
//   b contains x and follows a (a mutual pair of followers).
// The buffer merges b into a.

use indoc::indoc;
use std::error::Error;

use skg::dbs::filesystem::one_node::graphnode_from_pid_and_skgrepo;
use skg::test_utils::{save_ignoring_streamed_messages, empty_views_state, run_with_test_stores, graph_handle_from_config, audit_inrustgraph_or_panic};
use skg::serve::ViewsState;

use skg::dbs::in_rust_graph::InRustGraphHandle;
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, TantivyIndex, SkgrepoName, members_of};
use skg::types::nodes::complete::Graphnode;

#[test]
fn test_merge_with_a_note_it_follows
  () -> Result<(), Box<dyn Error>> {
  run_with_test_stores (
    "skg-test-merge-with-a-note-it-follows",
    "tests/merge/merge_with_a_note_it_follows/fixtures",
    "/tmp/tantivy-test-merge-with-a-note-it-follows",
    |config, tantivy| Box::pin ( async move {
      merge_with_a_note_it_follows_impl (
        config, tantivy ) . await
    } )) }

async fn merge_with_a_note_it_follows_impl (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let input_org_text : &str = indoc! {"
    * (skg node (gnid a) (skgRepos (nodeRepo main)) (editRequest (merge b))) a
  "};
  let graph : InRustGraphHandle =
    graph_handle_from_config (config) ?;
  let mut views_state : ViewsState = empty_views_state ();
  let response = save_ignoring_streamed_messages (
    input_org_text, config, tantivy, &graph,
    &Err ( String::new () ), &mut views_state ) . await ?;
  assert! ( response . errors . is_empty (),
            "the merge must save: {:?}", response . errors );
  let a : Graphnode = graphnode_from_pid_and_skgrepo (
    config, ID::from ("a"), &SkgrepoName::from ("main") ) ?;
  assert! ( a . extra_ids . contains (&ID::from ("b")),
            "a acquired b's ID: {:?}", a . extra_ids );
  let own_ids : [ID; 2] = [ ID::from ("a"), ID::from ("b") ];
  for (relation, members) in [
    ("follows",         members_of ( a . follows . or_default () )),
    ("hides", members_of ( a . hides . or_default () )),
    ("contains",      members_of ( &a . contains )),
  ] {
    assert! ( ! members . iter () . any ( |m| own_ids . contains (m) ),
              "a's {} names one of its own IDs: {:?}", relation, members ); }
  assert! ( members_of ( &a . contains ) . contains (&ID::from ("x")),
            "a adopted b's content x: {:?}", a . contains );
  audit_inrustgraph_or_panic (&graph) ?;
  Ok (( )) }
