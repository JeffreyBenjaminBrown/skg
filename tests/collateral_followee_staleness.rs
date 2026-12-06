// cargo nextest run --test grouped_follows -E 'test(collateral_followee_staleness::)'
//
// Regression for a collateral-rerender staleness. An editable follower
// open in two views: changing its followers in one view and saving must
// refresh the other (collateral) view's followsFolder from the graph,
// not leave it claiming the old followee.
//
// Installs the explicit graph handle (the followee lookups read
// the captured graph), so it lives among the grouped_follows installers.

use std::error::Error;

use crate::git_fixture_helpers::{
  save_and_read_collateral, without_lines_containing};

use skg::skgrepo_sets::SkgrepoRestriction;
use skg::dbs::in_rust_graph::{
  InRustGraphHandle};
use skg::test_utils::{
  empty_views_state,
  run_with_test_stores, graph_handle_from_config};
use skg::test_utils::single_root_view;
use skg::serve::ViewsState;
use skg::types::views_state::ViewforestId;
use skg::types::misc::ID;

#[test]
fn collateral_editable_follower_followsFolder_refreshes
  () -> Result<(), Box<dyn Error>> {
  run_with_test_stores (
    "skg-test-collateral-followee-staleness",
    "tests/collateral_followee_staleness/fixtures",
    "/tmp/tantivy-test-collateral-followee-staleness",
    |config, tantivy| Box::pin ( async move {
      let graph : InRustGraphHandle =
        graph_handle_from_config (config) ?;
      let mut views_state : ViewsState = empty_views_state ();
      let a_viewforest_id : ViewforestId = ViewforestId::ContentView ("S-a" . into ());
      let b_viewforest_id : ViewforestId = ViewforestId::ContentView ("S-b" . into ());

      // View A rooted at S: S is an editable root, its followsFolder
      // shows both followees M and N.
      let (a_view, a_pids, a_vf) =
        single_root_view (
          config, Some (tantivy), &ID::from ("S") ) ?;
      assert! ( a_view . contains ("followsFolder")
                && a_view . contains ("(gnid M)")
                && a_view . contains ("(gnid N)"),
        "view A should show M and N in S's followsFolder:\n{}", a_view );
      views_state . open_views . register_view (
        &graph . load_full (), a_viewforest_id . clone (), a_vf, &a_pids, &SkgrepoRestriction::unrestricted (config) );

      // View B rooted at S too -- the collateral view. S is editable
      // here as well (it is the root).
      let (b_view, b_pids, b_vf) =
        single_root_view (
          config, Some (tantivy), &ID::from ("S") ) ?;
      assert! ( b_view . contains ("(gnid M)")
                && b_view . contains ("(gnid N)"),
        "view B should show M and N in S's followsFolder:\n{}", b_view );
      views_state . open_views . register_view (
        &graph . load_full (), b_viewforest_id . clone (), b_vf, &b_pids, &SkgrepoRestriction::unrestricted (config) );

      // In view A, drop N from S's followsFolder (follows -> [M])
      // and save A.
      let edited_a : String = without_lines_containing (&a_view, "(gnid N)");
      let (_response, collateral_views) =
        save_and_read_collateral (
          &edited_a, &a_viewforest_id, config, tantivy, &graph,
          &mut views_state ) . await ?;

      // The collateral view B must refresh from the just-saved graph:
      // its followsFolder still shows M, and N, no longer a
      // followee, vanishes from it.
      assert_eq! ( collateral_views . len (), 1,
        "exactly view B should be collateral: {:?}", collateral_views );
      let b_collateral : &str = &collateral_views[0];
      assert! ( b_collateral . contains ("(gnid M)"),
        "M must remain in B's followsFolder:\n{}", b_collateral );
      assert! ( ! b_collateral . contains ("(gnid N)"),
        "N must vanish from B's followsFolder (the editable \
         follower refreshes from the graph):\n{}",
        b_collateral );
      Ok (( )) } )) }
