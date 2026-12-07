// The unprocessed buffers of the diff view ('docs/diff-view.org', "The
// unprocessed buffers"), over the "sets" fixture: cy2 and mc were
// retitled, r lost del (deleted, with its member delc), and ln gained lo.

use crate::git_fixture::{Fixture, graph_straddle};
use crate::pruned_change_view::common::with_fixture;

use skg::diff_view::change_leaves::{LeafKey, NodeAspect};
use skg::diff_view::processed_store::ProcessedStore;
use skg::diff_view::pruned_change_view::unprocessed_changed_pids;
use skg::graph_straddle::types::GraphStraddle;
use skg::serve::handlers::diff_view::diffView_buffer;
use skg::test_utils::skg_env_from_parts;
use skg::types::env::{RuntimeGeneration, SkgEnv};
use skg::types::misc::ID;
use skg::types::views_state::DiffViewBufferKind;

use std::collections::BTreeSet;
use std::error::Error;
use std::sync::Arc;

type TestResult = Result<(), Box<dyn Error>>;

/// A store marking every leaf of the fixture's change-forest but those
/// 'unmarked' names.
fn store_marking_all_but (
  straddle : &GraphStraddle,
  unmarked : &dyn Fn (&LeafKey) -> bool,
) -> ProcessedStore {
  let mut store : ProcessedStore = ProcessedStore::default ();
  let leaves = straddle . change_leaves ();
  for recorder in leaves . recorders () . cloned () . collect::<Vec<ID>> () {
    for leaf in leaves . leaves_under (&recorder) {
      if ! unmarked (&leaf . key) {
        store . mark ( leaf . key . clone (), leaf . fingerprint ); }}}
  store }

fn buffer_text (
  f     : &Fixture,
  store : &ProcessedStore,
  kind  : DiffViewBufferKind,
) -> Result<Option<String>, Box<dyn Error>> {
  let env : SkgEnv = skg_env_from_parts (&f . config, &f . tantivy, &f . graph);
  let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
  let straddle : GraphStraddle = graph_straddle (f) ?;
  Ok ( diffView_buffer (&runtime, &straddle, store, kind) ?
       . map ( |rendered| rendered . text ) ) }

fn root_gnids (
  buffer : &str,
) -> Vec<String> {
  buffer . lines () . filter ( |line| line . starts_with ("* ") )
    . filter_map ( |line| line . split ("(gnid ") . nth (1)
                   . map ( |rest| rest [ .. rest . find (')') . unwrap () ] . to_string () ))
    . collect () }

/// With nothing marked, the unprocessed buffer is the all-changes
/// buffer. With every change marked but mc's new title, its C is mc
/// alone, and it draws mc's root alone; the all-changes buffer still
/// draws every root. With everything marked, it is empty.
#[test]
fn the_unprocessed_buffer_spans_only_the_unprocessed_changes () -> TestResult {
  with_fixture ( "sets", &["main"], |f| {
    let straddle : GraphStraddle = graph_straddle (f) ?;
    let none : ProcessedStore = ProcessedStore::default ();
    let all_changes : String =
      buffer_text (f, &none, DiffViewBufferKind::AllChanges) ? . unwrap ();
    assert_eq! ( buffer_text (f, &none, DiffViewBufferKind::UnprocessedChanges) ?,
                 Some ( all_changes . clone () ) );
    let mc_title = |key : &LeafKey| matches! ( key,
      LeafKey::Node { pid, aspect : NodeAspect::Text } if pid . 0 == "mc" );
    let all_but_mc : ProcessedStore = store_marking_all_but (&straddle, &mc_title);
    assert_eq! ( unprocessed_changed_pids (&straddle, &all_but_mc),
                 BTreeSet::from ([ ID::from ("mc") ]) );
    let unprocessed : String =
      buffer_text (f, &all_but_mc, DiffViewBufferKind::UnprocessedChanges) ? . unwrap ();
    assert_eq! ( root_gnids (&unprocessed), vec! [ "mc" ], "{}", unprocessed );
    assert! ( unprocessed . contains ("mc, retitled")
              && ! unprocessed . contains ("cy2") && ! unprocessed . contains ("(gnid del)"),
              "{}", unprocessed );
    let still_all : String =
      buffer_text (f, &all_but_mc, DiffViewBufferKind::AllChanges) ? . unwrap ();
    assert_eq! ( root_gnids (&still_all), root_gnids (&all_changes) );
    assert! ( root_gnids (&all_changes) . len () > 1, "{}", all_changes );
    let everything : ProcessedStore = store_marking_all_but (&straddle, &|_| false);
    assert! ( unprocessed_changed_pids (&straddle, &everything) . is_empty () );
    assert_eq! ( buffer_text (f, &everything, DiffViewBufferKind::UnprocessedChanges) ?, None );
    Ok (( )) }) }

/// The unprocessed buffers' sets follow the marks: asked again after a
/// mark changes, the cached sets are recomputed.
#[test]
fn the_unprocessed_sets_follow_the_marks () -> TestResult {
  with_fixture ( "sets", &["main"], |f| {
    let straddle : GraphStraddle = graph_straddle (f) ?;
    let mut store : ProcessedStore = ProcessedStore::default ();
    let before = skg::diff_view::pruned_change_view::prunedChangeView_sets_of_buffer (
      &straddle, DiffViewBufferKind::UnprocessedChanges, &store );
    assert! ( before . c . contains ( &ID::from ("mc") ));
    let mc_title : LeafKey = LeafKey::Node { pid : ID::from ("mc"), aspect : NodeAspect::Text };
    store . mark ( mc_title . clone (),
                   straddle . change_leaves () . leaf_fingerprint (&mc_title) . unwrap () );
    let after = skg::diff_view::pruned_change_view::prunedChangeView_sets_of_buffer (
      &straddle, DiffViewBufferKind::UnprocessedChanges, &store );
    assert! ( ! after . c . contains ( &ID::from ("mc") ), "{:?}", after . c );
    Ok (( )) }) }

/// A change marked in an unprocessed buffer stays drawn there, marked,
/// so that it can be unmarked: the redraw shows the changes of each node
/// of its buffer of all changes' C.
#[test]
fn a_change_marked_in_the_unprocessed_buffer_stays_drawn () -> TestResult {
  with_fixture ( "sets", &["main"], |f| {
    let env : SkgEnv = skg_env_from_parts (&f . config, &f . tantivy, &f . graph);
    let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
    let straddle : GraphStraddle = graph_straddle (f) ?;
    let mc_title : LeafKey = LeafKey::Node { pid : ID::from ("mc"), aspect : NodeAspect::Text };
    let mut store : ProcessedStore =
      store_marking_all_but (&straddle, &|key| *key == mc_title);
    let mut viewforest = diffView_buffer (
      &runtime, &straddle, &store, DiffViewBufferKind::UnprocessedChanges ) ?
      . unwrap () . viewforest;
    let before : String = skg::org_to_text::viewforest_to_string (&viewforest) ?;
    let title_change = |text : &str| -> Option<String> {
      text . lines () . find ( |line| line . contains ("(oldText title)") )
        . map ( |line| line . to_string () ) };
    let unmarked_line : String = title_change (&before) . expect (&before);
    store . mark ( mc_title . clone (),
                   straddle . change_leaves () . leaf_fingerprint (&mc_title) . unwrap () );
    skg::diff_view::buffer_rerender::refresh_diffView_viewforest (
      &runtime, &straddle, DiffViewBufferKind::UnprocessedChanges, &store,
      &skg::skgrepo_sets::SkgrepoRestriction::unrestricted (&f . config),
      &mut viewforest, &mut Default::default () ) ?;
    let after : String = skg::org_to_text::viewforest_to_string (&viewforest) ?;
    let marked_line : String = title_change (&after) . expect (&after);
    assert_ne! ( unmarked_line, marked_line, "{}", after );
    assert! ( marked_line . contains ("processed"), "{}", after );
    Ok (( )) }) }

/// The owning-side buffers ('docs/diff-view.org', "The owning-side
/// buffers"), over the "kinds" fixture: ct dropped k1, its only
/// container. Over both sides, k1 is in C, so it is editable as ct's
/// removed member, with its content. Over the owning side, only ct is:
/// k1 stands write-protected under it, without its content. With
/// nothing marked, each unprocessed twin is its buffer of all changes.
#[test]
fn the_owning_side_buffer_leaves_the_member_side_out_of_c () -> TestResult {
  with_fixture ( "kinds", &["public", "private"], |f| {
    let straddle : GraphStraddle = graph_straddle (f) ?;
    let none : ProcessedStore = ProcessedStore::default ();
    let k1_line = |buffer : &str| -> String {
      buffer . lines () . find ( |line| line . contains ("(gnid k1)") )
        . expect (buffer) . to_string () };
    let both : String =
      buffer_text (f, &none, DiffViewBufferKind::AllChanges) ? . unwrap ();
    let owning : String =
      buffer_text (f, &none, DiffViewBufferKind::OwningSideChanges) ? . unwrap ();
    assert! ( ! k1_line (&both) . contains ("writeProtected"), "{}", both );
    assert! ( k1_line (&owning) . contains ("writeProtected"), "{}", owning );
    assert! ( both . contains ("(gnid k1c)") && ! owning . contains ("(gnid k1c)"),
              "{}", owning );
    let sets = |kind| skg::diff_view::pruned_change_view::prunedChangeView_sets_of_buffer (
      &straddle, kind, &none );
    assert! ( sets (DiffViewBufferKind::AllChanges) . c . contains (&ID::from ("k1")) );
    assert! ( ! sets (DiffViewBufferKind::OwningSideChanges) . c . contains (&ID::from ("k1")) );
    assert_eq! ( sets (DiffViewBufferKind::OwningSideChanges) . c,
                 straddle . changed_pids () . out_changed );
    assert_eq! ( buffer_text (f, &none, DiffViewBufferKind::UnprocessedOwningSideChanges) ?,
                 Some (owning) );
    assert_eq! ( buffer_text (f, &none, DiffViewBufferKind::UnprocessedChanges) ?,
                 Some (both) );
    Ok (( )) }) }
