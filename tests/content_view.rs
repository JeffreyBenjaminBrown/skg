// cargo nextest run --test grouped_views -E 'test(content_view::)'

use indoc::indoc;
use std::error::Error;
use std::io::BufReader;
use std::net::TcpStream;
use std::sync::Arc;

use skg::reset_then_run_subtest;
use skg::test_utils::{mk_test_tcp_stream_pair, empty_views_state, multi_root_view, single_root_view, single_root_view_text};
use skg::assert_metadata_eq;
use skg::serve::ViewsState;
use skg::serve::handlers::single_root_view::handle_single_root_view_request;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::test_utils::{extract_string_field_from_sexp, graph_handle_from_config, read_all_lp_messages, run_with_shared_test_stores, skg_env_from_parts};
use skg::types::env::{RuntimeGeneration, SkgEnv};
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, TantivyIndex};
use skg::types::viewnode::Viewnode;
use skg::types::views_state::{DiffViewBufferKind, ViewforestId};

use ego_tree::Tree;


#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-content-view",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-2"),
        test_multi_root_view_logic ( &s . config ) . await);
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-shared-cycle"),
        test_single_root_view_with_cycle ( &s . config ) . await);
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-shared-cycle"),
        test_multi_root_view_with_shared_nodes ( &s . config ) . await);
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-shared-cycle"),
        test_multi_root_view_with_node_limit ( &s . config ) . await);
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-3"),
        test_limit_with_multiple_sibling_groups ( &s . config ) . await);
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-2"),
        a_root_only_of_a_diffView_buffer_gets_a_content_view ( &s . config, &s . tantivy ));
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-2"),
        a_root_of_a_content_view_and_a_diffView_buffer_switches_to_the_content_view ( &s . config, &s . tantivy ));
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-3"),
        a_request_reuses_the_occurrence_it_asks_for ( &s . config, &s . tantivy ));
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-3"),
        a_line_of_the_containerward_chain_is_no_occurrence_to_reuse ( &s . config, &s . tantivy ));
      reset_then_run_subtest! (s . reset ("tests/content_view/fixtures-3"),
        a_diffView_buffer_holds_no_occurrence_to_reuse ( &s . config, &s . tantivy ));
      Ok (( )) } )) }

async fn test_multi_root_view_logic (
  config : &SkgConfig,

) -> Result<(), Box<dyn std::error::Error>> {

  let focii : Vec<ID> = vec![
    ID("1" . to_string()),
    ID("2" . to_string()),
    ID("1" . to_string())
  ];
  let (result, _pids, _)
    : (String, Vec<ID>, _)
    = multi_root_view ( & config, None, & focii
                      ) ?;

  println!("Multi-root view result:\n{}", result);

  let expected = indoc! {"* (skg node (gnid 1) (skgRepos (nodeRepo main))) 1
                          1 has a body
                          * (skg node (gnid 2) (skgRepos (nodeRepo main))) 2
                          "};
                          // The two roots standing for 1 are siblings,
                          // which the refresh merges into the first.
  assert_metadata_eq!(result, expected,
             "Multi-root view should produce exact expected output");

  Ok (( )) }

async fn test_single_root_view_with_cycle (
  config : &SkgConfig,
) -> Result<(), Box<dyn Error>> {
  {
      // Test with node "a" which has a cycle (a -> b -> c -> b)
      let result : String = single_root_view_text ( config, None,
                             &ID ( "a" . to_string () )
                           ) ?;

      println!("Single root view with cycle result:\n{}", result);

      let expected = indoc! {"* (skg node (gnid a) (skgRepos (nodeRepo main)) (view (rels (contains (out 1))))) a
                              ** (skg node (gnid b) (skgRepos (nodeRepo main)) (view (rels (contains (in 2 (ancestors 1)) (out 1))) (birth (contains in 1)))) b
                              b has a body
                              *** (skg node (gnid c) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)) (out 1 (ancestors 1)))) (birth (contains in 1)))) c
                              **** (skg node (gnid b) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (in 2 (ancestors 1)) (out 1 (ancestors 1)))) (birth (contains in 1)) cycle)) b
                              "};
      assert_metadata_eq!(result, expected,
                 "Single root view should detect cycle and mark repeated node");

      Ok (( )) }}

async fn test_multi_root_view_with_shared_nodes (
  config : &SkgConfig,
) -> Result<(), Box<dyn Error>> {
  {
      // Test with multiple roots that share a node
      let focii = vec![
        ID ( "1" . to_string () ),
        ID ( "2" . to_string () )
      ];
      let (result, _pids, _) : (String, Vec<ID>, _) =
        multi_root_view ( config, None, & focii
                        ) ?;

      println!("Multi root view with shared nodes result:\n{}", result);

      // BFS processes all roots (generation 1) before children (generation 2),
      // so node 2 appears first as a root, then as a child (marked
      // write-protected). Node 3, a mirror of 2 (2 and 3 follow 4 and 5,
      // and 5 follows 3), stands as itself: all are in one skgrepo, where
      // a note stands as itself (rule 1 of 'docs/mirrors.org', "Which
      // mirror stands"). Editable nodes with follows get followed-and-followers folder
      // children, and each followed-and-followers folder has the note's follow partners
      // as its children. Each member as such is drawn editable, with
      // its own followed-and-followers folder, until each node's editability is held,
      // in level order: 3 under 1 holds 3's, and 4 and 5 under root 2
      // hold theirs, so 3's members 4 and 5 are write-protected, and
      // a repeat (2, 3 and 5 under 4; 3, 4 and 2 under 5) shows nothing
      // but what was drawn before its visit found the editability
      // held.
      // Because node 2 has node 1 as a container, the root 2 gets a
      // containers folder, whose one write-protected member is node 1;
      // node 1 has no container, so no chain hangs under it.
      let expected = indoc! {
        "* (skg node (gnid 1) (skgRepos (nodeRepo main)) (view (rels (contains (out 2)) (hides (out 2))))) title 1
         This one string could span pages,
         and it can include newlines, no problem.
         ** (skg node (gnid 2) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (in 1 (ancestors 1))) (linksTo (in 1 (substantive 1))) (follows (out 2))) (props (extraIds 1)) (birth (contains in 1)))) title 2
         ** (skg node (gnid 3) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1))) (linksTo (in 1 (substantive 1))) (follows (in 1) (out 2))) (props (extraIds 1)) (birth (contains in 1)))) title 3
         this one string could span pages
         *** (skg followsFolder)
         **** (skg node (gnid 4) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 0 (unintegrated 0))) (follows (in 3 (ancestors 2))) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2)))) This is a [[id:shgulasdghu][test]] of a second kind.
         **** (skg node (gnid 5) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1)) (out 3 (ancestors 2))) (follows (in 2 (ancestors 2)) (out 2 (ancestors 2))) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2) (follows out 2)))) this title includes a [[id:22][textlink to another file]]
         **** (skg node (gnid 2) (skgRepos (nodeRepo main)) noClaim writeProtected (view omittedBody (rels (contains (in 1) (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1))) (follows (out 2))) (props (extraIds 1)))) title 2
         * (skg node (gnid 2) (skgRepos (nodeRepo main)) (view (rels (contains (in 1)) (linksTo (in 1 (substantive 1))) (follows (out 2))) (props (extraIds 1)))) title 2
         this one string could span pages
         ** (skg containerFolder)
         *** (skg node (gnid 1) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 2 (ancestors 2))) (hides (out 2))) (birth (contains out 2)))) title 1
         ** (skg followsFolder)
         *** (skg node (gnid 4) (skgRepos (nodeRepo main)) contentInPart (view (rels (contains (out 0 (unintegrated 0))) (follows (in 3 (ancestors 2))) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2)))) This is a [[id:shgulasdghu][test]] of a second kind.
         this one string could span pages
         *** (skg node (gnid 5) (skgRepos (nodeRepo main)) contentInPart (view (rels (contains (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1)) (out 3 (ancestors 2))) (follows (in 2 (ancestors 2)) (out 2)) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2)))) this title includes a [[id:22][textlink to another file]]
         this body includes more textlinks:  [[id:33][to the third]] and [[id:55][even to itself]]
         *** (skg node (gnid 3) (skgRepos (nodeRepo main)) noClaim writeProtected (view omittedBody (rels (contains (in 1) (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1))) (follows (in 1) (out 2))) (props (extraIds 1)))) title 3
         "};
      assert_metadata_eq!(result, expected,
                 "Multi root view should detect cross-tree duplicates");

      Ok (( )) }}

async fn test_multi_root_view_with_node_limit (
  config : &SkgConfig,
) -> Result<(), Box<dyn Error>> {
  {
      // Test with two roots that share a node, with node limit
      // Tree structure: 1 -> (2, 3), 2 (standalone root)
      // Generations: 1: [1, 2], 2: [2 (repeated), 3]
      // With limit=3, should render 1, 2, then 2 and 3 are both truncated (sibling group)
      let mut test_config = config . clone();
      test_config . initial_node_limit = 3;

      let focii = vec![
        ID ( "1" . to_string () ),
        ID ( "2" . to_string () )
      ];
      let (result, _pids, _) : (String, Vec<ID>, _) =
        multi_root_view ( &test_config, None, & focii
                        ) ?;

      println!("Multi root view with limit=3 result:\n{}", result);

      // §5.5 node budget, limit=3: level-order creation spends the
      // budget on the content children under root 1 (2, shown already
      // as a root, so write-protected, and 3; root 2's containers
      // folder costs nothing). 2, 3, 4 and 5 are mirrors (2 and 3 follow
      // 4 and 5, 5 follows 3 and 4), all in 'main', where each stands as
      // itself (rule 1 of 'docs/mirrors.org', "Which mirror stands").
      // 3 takes the last unit and is drawn editable, with its followed-and-followers
      // folder; root 2 extends its body + default folders (folders are
      // not budget-bound); the members as such of both followed-and-followers folders
      // (4 and 5), and the indirect members (2 in 3's folder, 3 in
      // 2's), find the budget spent and stay write-protected.
      let expected = indoc! {
        "* (skg node (gnid 1) (skgRepos (nodeRepo main)) (view (rels (contains (out 2)) (hides (out 2))))) title 1
         This one string could span pages,
         and it can include newlines, no problem.
         ** (skg node (gnid 2) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (in 1 (ancestors 1))) (linksTo (in 1 (substantive 1))) (follows (out 2))) (props (extraIds 1)) (birth (contains in 1)))) title 2
         ** (skg node (gnid 3) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1))) (linksTo (in 1 (substantive 1))) (follows (in 1) (out 2))) (props (extraIds 1)) (birth (contains in 1)))) title 3
         this one string could span pages
         *** (skg followsFolder)
         **** (skg node (gnid 4) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 0 (unintegrated 0))) (follows (in 3 (ancestors 2))) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2)))) This is a [[id:shgulasdghu][test]] of a second kind.
         **** (skg node (gnid 5) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1)) (out 3 (ancestors 2))) (follows (in 2 (ancestors 2)) (out 2 (ancestors 2))) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2) (follows out 2)))) this title includes a [[id:22][textlink to another file]]
         **** (skg node (gnid 2) (skgRepos (nodeRepo main)) noClaim writeProtected (view omittedBody (rels (contains (in 1) (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1))) (follows (out 2))) (props (extraIds 1)))) title 2
         * (skg node (gnid 2) (skgRepos (nodeRepo main)) (view (rels (contains (in 1)) (linksTo (in 1 (substantive 1))) (follows (out 2))) (props (extraIds 1)))) title 2
         this one string could span pages
         ** (skg containerFolder)
         *** (skg node (gnid 1) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 2 (ancestors 2))) (hides (out 2))) (birth (contains out 2)))) title 1
         ** (skg followsFolder)
         *** (skg node (gnid 4) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 0 (unintegrated 0))) (follows (in 3 (ancestors 2))) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2)))) This is a [[id:shgulasdghu][test]] of a second kind.
         *** (skg node (gnid 5) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1)) (out 3 (ancestors 2))) (follows (in 2 (ancestors 2)) (out 2)) (hides (in 1))) (props (extraIds 1)) (birth (follows in 2)))) this title includes a [[id:22][textlink to another file]]
         *** (skg node (gnid 3) (skgRepos (nodeRepo main)) noClaim writeProtected (view omittedBody (rels (contains (in 1) (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1))) (follows (in 1) (out 2))) (props (extraIds 1)))) title 3
         "};
      assert_metadata_eq!(result, expected,
                 "Multi root view limit=3 truncates by the §5.5 budget");

      Ok (( )) }}

async fn test_limit_with_multiple_sibling_groups (
  config : &SkgConfig,
) -> Result<(), Box<dyn Error>> {
  {
      // Test that truncation correctly stops at sibling group boundaries
      // Tree structure:
      //   1 (gen 1)
      //   ├─ 11 (gen 2)
      //   │  ├─ 111 (gen 3)
      //   │  └─ 112 (gen 3)
      //   └─ 12 (gen 2)
      //      └─ 121 (gen 3)
      //
      // §5.5 node budget, limit=4 (cost 1 per vognode extension): extensions are
      // 1, 11, 12, 111. Each parent shows its whole child group (never a partial
      // sibling set), and once the budget is spent the remaining children stay
      // write-protected: 11's group 111,112 is whole (111 extended, 112 write-protected), and
      // 12's group 121 is whole (write-protected). graphStats(contents N) flags the
      // collapsed nodes, so nothing is silently missing.

      let mut test_config = config . clone();
      test_config . initial_node_limit = 4;

      let result : String = single_root_view_text ( &test_config, None,
                           &ID ( "1" . to_string () )
                         ) ?;

      println!("Result with multiple sibling groups:\n{}", result);

      let expected = indoc! {"* (skg node (gnid 1) (skgRepos (nodeRepo main)) (view (rels (contains (out 2))))) 1
                              1 body
                              ** (skg node (gnid 11) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)) (out 2))) (birth (contains in 1)))) 11
                              11 body
                              *** (skg node (gnid 111) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 111
                              111 body
                              *** (skg node (gnid 112) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 112
                              ** (skg node (gnid 12) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)) (out 1))) (birth (contains in 1)))) 12
                              12 body
                              *** (skg node (gnid 121) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 121
                              "};
      assert_metadata_eq!(result, expected,
                 "limit=4: whole groups shown (111,112 and 121); extension stops at the budget");

      Ok (( )) }}

/// A view request for 1, which is a root only of a buffer of the diff
/// view, renders a content view of 1 and registers it, instead of
/// switching to the diff-view buffer.
fn a_root_only_of_a_diffView_buffer_gets_a_content_view (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let env : SkgEnv =
    skg_env_from_parts (config, tantivy, &graph_handle_from_config (config) ?);
  let mut views_state : ViewsState =
    empty_views_state ();
  register_view_of_1 (
    config, &env, &mut views_state, "diff-view-of-1",
    Some (DiffViewBufferKind::AllChanges) ) ?;
  let messages : Vec<String> =
    request_view_of_1 (config, &env, &mut views_state, "requested-view-of-1");
  assert_eq! ( messages . len (), 1, "{:?}", messages );
  assert! ( extract_string_field_from_sexp (&messages [0], "switch-to-view") . is_none ()
            && messages [0] . contains ("(gnid 1)"),
            "the request renders a content view of 1: {}", messages [0] );
  assert! ( views_state . open_views . is_content_view_proper (
              &ViewforestId::ContentView ( "requested-view-of-1" . to_string () )),
            "the rendered view is registered as a content view proper" );
  Ok (( )) }

/// A view request for 1, which is a root of both a buffer of the diff
/// view and a content view proper, switches to the content view.
fn a_root_of_a_content_view_and_a_diffView_buffer_switches_to_the_content_view (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let env : SkgEnv =
    skg_env_from_parts (config, tantivy, &graph_handle_from_config (config) ?);
  let mut views_state : ViewsState =
    empty_views_state ();
  register_view_of_1 (
    config, &env, &mut views_state, "diff-view-of-1",
    Some (DiffViewBufferKind::AllChanges) ) ?;
  register_view_of_1 (
    config, &env, &mut views_state, "content-view-of-1", None ) ?;
  let messages : Vec<String> =
    request_view_of_1 (config, &env, &mut views_state, "requested-view-of-1");
  assert_eq! ( messages . len (), 1, "{:?}", messages );
  assert_eq! ( extract_string_field_from_sexp (&messages [0], "switch-to-view"),
               Some ( "content-view-of-1" . to_string () ),
               "the request switches to the content view: {}", messages [0] );
  assert! ( ! views_state . open_views . views . contains_key (
              &ViewforestId::ContentView ( "requested-view-of-1" . to_string () )),
            "a switch registers no new view" );
  Ok (( )) }

/// With views of 1 and of 11 open, 111 stands two levels below a
/// root in the first and one level below in the second. A request for
/// 111 switches to the view its 'reuse-occurrence' asks for, naming
/// the headline; with none it draws a view, since 111 is no root. A
/// request for 1 with none switches to the view of 1, naming its root.
fn a_request_reuses_the_occurrence_it_asks_for (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let env : SkgEnv =
    skg_env_from_parts (config, tantivy, &graph_handle_from_config (config) ?);
  let mut views_state : ViewsState =
    empty_views_state ();
  let text_of_1 : String = register_view_of (
    config, &env, &mut views_state, "1", "view-of-1", None ) ?;
  let text_of_11 : String = register_view_of (
    config, &env, &mut views_state, "11", "view-of-11", None ) ?;
  for (reuse, view_id, text) in [
    ( Some ("most-focused"),  "view-of-11", &text_of_11 ),
    ( Some ("least-focused"), "view-of-1",  &text_of_1 ) ]
  { let messages : Vec<String> = request_view_of (
      config, &env, &mut views_state, "111", "requested-view", reuse );
    assert_eq! ( messages . len (), 1, "{:?}", messages );
    assert_eq! ( extract_string_field_from_sexp (&messages [0], "switch-to-view"),
                 Some ( view_id . to_string () ),
                 "{:?} switches to {}: {}", reuse, view_id, messages [0] );
    assert_eq! ( extract_string_field_from_sexp (&messages [0], "viewnode-id"),
                 Some ( viewnode_id_of_headline_of (text, "111") ),
                 "{:?} names the headline of 111 in {}: {}",
                 reuse, view_id, messages [0] ); }
  { let messages : Vec<String> = request_view_of (
      config, &env, &mut views_state, "1", "requested-view", None );
    assert_eq! ( extract_string_field_from_sexp (&messages [0], "switch-to-view"),
                 Some ( "view-of-1" . to_string () ), "{}", messages [0] );
    assert_eq! ( extract_string_field_from_sexp (&messages [0], "viewnode-id"),
                 Some ( viewnode_id_of_headline_of (&text_of_1, "1") ),
                 "a root is named too: {}", messages [0] ); }
  { let messages : Vec<String> = request_view_of (
      config, &env, &mut views_state, "111", "requested-view", None );
    assert! ( extract_string_field_from_sexp (&messages [0], "switch-to-view") . is_none ()
              && messages [0] . contains ("(gnid 111)"),
              "with no reuse-occurrence, a node that is no root gets a view: {}",
              messages [0] ); }
  { let messages : Vec<String> = request_view_of (
      config, &env, &mut views_state, "111", "another-view", Some ("nearest") );
    assert! ( messages [0] . contains ("Unknown reuse-occurrence 'nearest'")
              && ! views_state . open_views . views . contains_key (
                   &ViewforestId::ContentView ( "another-view" . to_string () )),
              "an unknown reuse-occurrence is an error, and draws nothing: {}",
              messages [0] ); }
  Ok (( )) }

/// A view of 11 shows 1 in its containerward chain, which shows
/// nothing of 1: a request for 1 draws a view, whatever it would reuse.
fn a_line_of_the_containerward_chain_is_no_occurrence_to_reuse (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let env : SkgEnv =
    skg_env_from_parts (config, tantivy, &graph_handle_from_config (config) ?);
  let mut views_state : ViewsState =
    empty_views_state ();
  let text_of_11 : String = register_view_of (
    config, &env, &mut views_state, "11", "view-of-11", None ) ?;
  assert! ( text_of_11 . lines () . any ( |line| line . contains ("(gnid 1)") ),
            "the view of 11 shows 1, which contains it: {}", text_of_11 );
  for reuse in [ "most-focused", "least-focused" ] {
    let view_id : String = format! ("requested-{}", reuse);
    let messages : Vec<String> = request_view_of (
      config, &env, &mut views_state, "1", &view_id, Some (reuse) );
    assert! ( extract_string_field_from_sexp (&messages [0], "switch-to-view") . is_none ()
              && views_state . open_views . is_content_view_proper (
                   &ViewforestId::ContentView (view_id) ),
              "{} draws a view of 1: {}", reuse, messages [0] );
    views_state . open_views . unregister_view (
      &ViewforestId::ContentView ( format! ("requested-{}", reuse) )); }
  Ok (( )) }

/// 111 stands in a buffer of the diff view alone: a request for it
/// draws a content view, whatever it would reuse.
fn a_diffView_buffer_holds_no_occurrence_to_reuse (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let env : SkgEnv =
    skg_env_from_parts (config, tantivy, &graph_handle_from_config (config) ?);
  let mut views_state : ViewsState =
    empty_views_state ();
  register_view_of (
    config, &env, &mut views_state, "1", "diff-view-of-1",
    Some (DiffViewBufferKind::AllChanges) ) ?;
  let messages : Vec<String> = request_view_of (
    config, &env, &mut views_state, "111", "requested-view",
    Some ("most-focused") );
  assert! ( extract_string_field_from_sexp (&messages [0], "switch-to-view") . is_none ()
            && messages [0] . contains ("(gnid 111)"),
            "the request renders a content view of 111: {}", messages [0] );
  Ok (( )) }

/// The viewnode ID of the headline of the node 'gnid' in 'text', a
/// view's text.
fn viewnode_id_of_headline_of (
  text : &str,
  gnid : &str,
) -> String {
  let line : &str =
    text . lines ()
    . find ( |line| line . contains ( &format! ("(gnid {})", gnid) ))
    . unwrap_or_else ( || panic! ("no headline of {} in: {}", gnid, text) );
  let after : &str =
    line . split ("(vnid ") . nth (1)
    . unwrap_or_else ( || panic! ("no viewnode ID in: {}", line) );
  after . split (')') . next () . unwrap () . to_string () }

/// 'register_view_of' for the node 1.
fn register_view_of_1 (
  config               : &SkgConfig,
  env                  : &SkgEnv,
  views_state          : &mut ViewsState,
  view_id              : &str,
  diffView_buffer_kind : Option<DiffViewBufferKind>,
) -> Result<(), Box<dyn Error>> {
  register_view_of (
    config, env, views_state, "1", view_id, diffView_buffer_kind )
    . map ( |_| () ) }

/// Register a view of 'gnid' as 'view_id': a buffer of the diff view of
/// kind 'diffView_buffer_kind' if that is given, else an ordinary
/// content view. Returns the view's text.
fn register_view_of (
  config               : &SkgConfig,
  env                  : &SkgEnv,
  views_state          : &mut ViewsState,
  gnid                 : &str,
  view_id              : &str,
  diffView_buffer_kind : Option<DiffViewBufferKind>,
) -> Result<String, Box<dyn Error>> {
  let (text, pids, viewforest) : (String, Vec<ID>, Tree<Viewnode>) =
    single_root_view ( config, None, &ID ( gnid . to_string () )) ?;
  let runtime : Arc<RuntimeGeneration> =
    env . runtime_snapshot ();
  let viewforest_id : ViewforestId =
    ViewforestId::ContentView ( view_id . to_string () );
  let all : SkgrepoRestriction =
    SkgrepoRestriction::unrestricted (config);
  match diffView_buffer_kind {
    Some (kind) =>
      views_state . open_views . register_diffView_view (
        &runtime . graph, viewforest_id, viewforest, &pids, kind, &all ),
    None =>
      views_state . open_views . register_view (
        &runtime . graph, viewforest_id, viewforest, &pids, &all ), }
  Ok (text) }

/// 'request_view_of' for the node 1, with no 'reuse-occurrence'.
fn request_view_of_1 (
  config      : &SkgConfig,
  env         : &SkgEnv,
  views_state : &mut ViewsState,
  view_id     : &str,
) -> Vec<String> {
  request_view_of (config, env, views_state, "1", view_id, None) }

/// Send a single-root view request for 'gnid' carrying 'view_id',
/// and 'reuse' as its 'reuse-occurrence' if that is given, and
/// return every message the server sent.
fn request_view_of (
  config      : &SkgConfig,
  env         : &SkgEnv,
  views_state : &mut ViewsState,
  gnid        : &str,
  view_id     : &str,
  reuse       : Option<&str>,
) -> Vec<String> {
  let (mut server, client) : (TcpStream, TcpStream) =
    mk_test_tcp_stream_pair ();
  let request : String =
    format! ( "((request . \"single root content view\") (id . \"{}\") (view-id . \"{}\"){})",
              gnid, view_id,
              reuse . map ( |reuse| format! (" (reuse-occurrence . \"{}\")", reuse) )
                . unwrap_or_default () );
  let all : SkgrepoRestriction =
    SkgrepoRestriction::unrestricted (config);
  std::thread::scope ( |scope| {
    // The handler runs its own executor, which cannot start inside
    // the one the test stores run the test in.
    scope . spawn ( || handle_single_root_view_request (
      &mut server, &request, env, views_state, &all )); } );
  drop (server);
  read_all_lp_messages (&mut BufReader::new (client)) }
