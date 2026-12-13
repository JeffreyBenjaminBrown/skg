// cargo nextest run --test grouped_repos -E 'test(processed_requests::)'
//
// A save consumes the processed requests of the buffer it saves, at
// the fingerprints of the fresh graph straddle, over a git fixture whose
// HEAD and worktree differ: r is retitled and gains the member a, and
// a gains the alias "ay".

use crate::git_fixture::{Fixture, OwnedSkgrepos, save_view, with_git_fixture};

use skg::diff_view::change_leaves::{LeafKey, NodeAspect, RelationshipAspect};
use skg::dbs::in_rust_graph::relation_accessors::{NodeRelation, RelationshipKey};
use skg::diff_view::processed_store::ProcessedStore;
use skg::graph_straddle::types::GraphStraddle;
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::types::misc::ID;
use skg::types::views_state::ViewforestId;

use std::collections::HashSet;
use std::error::Error;
use std::path::Path;
use std::sync::Arc;

const FIXTURES : &str = "tests/processed_requests/fixtures";

/// Save 'buffer' as a content view.
fn save (
  f      : &mut Fixture,
  buffer : &str,
) -> Result<SaveResponse, Box<dyn Error>> {
  save_view ( f, &ViewforestId::ContentView ("processed" . to_string ()), buffer ) }

fn marked_keys (
  f : &Fixture,
) -> HashSet<LeafKey> {
  ProcessedStore::load ( &f . config . processed_marks_path () ) . marks
    . into_keys () . collect () }

fn r_text () -> LeafKey {
  LeafKey::Node { pid : ID::from ("r"), aspect : NodeAspect::Text } }

fn r_contains_a () -> LeafKey {
  LeafKey::Relationship {
    relationship : RelationshipKey {
      relation : NodeRelation::Contains,
      recorder : ID::from ("r"),
      member   : ID::from ("a") },
    aspect       : RelationshipAspect::Existence } }

fn a_alias () -> LeafKey {
  LeafKey::Node { pid : ID::from ("a"),
                  aspect : NodeAspect::Alias ("ay" . to_string ()) } }

#[test]
fn a_save_marks_and_unmarks_the_leaves_its_requests_name (
) -> Result<(), Box<dyn Error>> {
  with_git_fixture ( Path::new (FIXTURES), OwnedSkgrepos::OnlyMain, &[], |f| {
    { // The relationship object of a member, and an alias leaf.
      let response : SaveResponse = save (f, "\
* (skg node (gnid r) (skgRepos (nodeRepo main))) r, retitled
** (skg node (gnid a) (skgRepos (nodeRepo main)) (editRequest (processed rel))) a
*** (skg aliasFolder)
**** (skg alias (editRequest (processed))) ay
** (skg node (gnid b) (skgRepos (nodeRepo main))) b
") ?;
      assert_eq! ( marked_keys (f),
                   [ r_contains_a (), a_alias () ] . into_iter () . collect () );
      assert! ( ! response . saved_view . contains ("Request"),
                "the save consumes its requests:\n{}", response . saved_view );
      assert! ( response . warnings . is_empty (), "{:?}", response . warnings );
      { // Each mark holds the fingerprint of the change it approved.
        let straddle = f . views_state . graph_straddle . clone ()
          . expect ("consuming requests built the graph straddle");
        let store : ProcessedStore = ProcessedStore::load ( &f . config . processed_marks_path () );
        for key in [ r_contains_a (), a_alias () ] {
          assert! ( store . is_processed (
            &key, straddle . change_leaves () . leaf_fingerprint (&key) . unwrap () )); }} }
    { // 'node' on a node names the leaves it records but those a
      // headline under it shows: r's text, not its containment of a,
      // which a's 'rel' names and here unmarks.
      save (f, "\
* (skg node (gnid r) (skgRepos (nodeRepo main)) (editRequest (processed node))) r, retitled
** (skg node (gnid a) (skgRepos (nodeRepo main)) (editRequest (unprocessed rel))) a
** (skg node (gnid b) (skgRepos (nodeRepo main))) b
") ?;
      assert_eq! ( marked_keys (f),
                   [ r_text (), a_alias () ]
                   . into_iter () . collect () ); }
    { // Unmarking.
      save (f, "\
* (skg node (gnid r) (skgRepos (nodeRepo main)) (editRequest (unprocessed node))) r, retitled
** (skg node (gnid a) (skgRepos (nodeRepo main))) a
** (skg node (gnid b) (skgRepos (nodeRepo main))) b
") ?;
      assert_eq! ( marked_keys (f),
                   [ a_alias () ] . into_iter () . collect () ); }
    { // A request that names no change is dropped, with a warning.
      let response : SaveResponse = save (f, "\
* (skg node (gnid r) (skgRepos (nodeRepo main))) r, retitled
** (skg node (gnid a) (skgRepos (nodeRepo main))) a
** (skg (vnid 0z) node (gnid b) (skgRepos (nodeRepo main)) (editRequest (processed rel))) b
") ?;
      assert_eq! ( marked_keys (f),
                   [ a_alias () ] . into_iter () . collect () );
      assert! ( response . warnings . iter ()
                . any ( |w| w . starts_with (
                  "A processed request names no current change" )
                  && w . ends_with (
                  "\n*** b\n- graphnode ID: [[id:b][b]]\n- viewnode ID: 0z. To find it: C-c g v 0z\n" )),
                "the warning names the headline as a subheadline: {:?}",
                response . warnings ); }
    Ok (( )) }) }

/// A save that only consumes processed requests writes nothing, so the
/// connection keeps its graph straddle, and what the straddle computed
/// (the change-forest, the buffer sets) serves the next request
/// without being computed again. A save that writes, and consumes
/// requests over the straddle, re-pairs it with the new graph.
#[test]
fn a_save_that_writes_nothing_keeps_the_graph_straddle (
) -> Result<(), Box<dyn Error>> {
  with_git_fixture ( Path::new (FIXTURES), OwnedSkgrepos::OnlyMain, &[], |f| {
    save (f, "\
* (skg node (gnid r) (skgRepos (nodeRepo main))) r, retitled
** (skg node (gnid a) (skgRepos (nodeRepo main)) (editRequest (processed rel))) a
** (skg node (gnid b) (skgRepos (nodeRepo main))) b
") ?;
    let first : Arc<GraphStraddle> = f . views_state . graph_straddle . clone ()
      . expect ("consuming requests built the graph straddle");
    save (f, "\
* (skg node (gnid r) (skgRepos (nodeRepo main)) (editRequest (processed node))) r, retitled
** (skg node (gnid a) (skgRepos (nodeRepo main))) a
** (skg node (gnid b) (skgRepos (nodeRepo main))) b
") ?;
    assert_eq! ( marked_keys (f),
                 [ r_contains_a (), r_text () ] . into_iter () . collect () );
    let second : Arc<GraphStraddle> = f . views_state . graph_straddle . clone ()
      . expect ("the straddle stays");
    assert! ( Arc::ptr_eq (&first, &second),
              "a save that writes nothing keeps the graph straddle" );
    save (f, "\
* (skg node (gnid r) (skgRepos (nodeRepo main))) r, retitled again
** (skg node (gnid a) (skgRepos (nodeRepo main)) (editRequest (unprocessed rel))) a
** (skg node (gnid b) (skgRepos (nodeRepo main))) b
") ?;
    let third : Arc<GraphStraddle> = f . views_state . graph_straddle . clone ()
      . expect ("the straddle stays");
    assert! ( ! Arc::ptr_eq (&second, &third),
              "a save that writes re-pairs the graph straddle" );
    assert! ( Arc::ptr_eq (&third . after, &f . graph . load_full ()),
              "with the graph it wrote" );
    Ok (( )) }) }
