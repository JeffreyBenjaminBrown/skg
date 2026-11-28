// The root walk through mirrors ('docs/diff-view.org', "R and U";
// 'server/diff_view/root_walk.rs'), on the 'through_mirrors' fixture:
// 'main' owned, 'foreign' not.
// - His example: x (main) is forked by xf (foreign), which contains y
//   (foreign), which yf (main, new) forks. yf is drawn under x,
//   through the two forks folders.
// - The same with xf contained by w2 (foreign): x2's fork xf2 sits in
//   w2, and yf2 (retitled) forks y2, which xf2 contains. Its root is
//   x2, not w2.
// - A settled root stays: oc (retitled) is in o (main), which of
//   (foreign, in F) forks. Its root is o.
// - Nothing of the user's beyond: zf (retitled) forks z, which Z
//   (foreign) contains. Its root is zf, as before.
// - A cycle of forks: pf (retitled) forks p; p and q (foreign) fork
//   each other. Its root is pf; the walk ends.
// - Fewer fork steps win: sf (retitled) forks s (foreign), which S1
//   (main) contains, one fork step away, and which r0 (main) forks,
//   two away. Its root is S1.

use crate::git_fixture::graph_straddle;
use crate::pruned_change_view::common::{
  assert_saves_back_unchanged, ids, open_all_changes_buffer, save, with_fixture_and_foreign};

use skg::diff_view::pruned_change_view::{
  PrunedChangeViewSets, prunedChangeView_sets_of_buffer};
use skg::graph_straddle::types::GraphStraddle;
use skg::metadata_canon::without_viewnode_ids;
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::types::misc::ID;
use skg::types::views_state::DiffViewBufferKind;

use std::collections::BTreeSet;
use std::error::Error;

fn through_mirrors_sets (
) -> Result<PrunedChangeViewSets, Box<dyn Error>> {
  let mut sets : Option<PrunedChangeViewSets> = None;
  with_fixture_and_foreign ("through_mirrors", &["main"], &["foreign"], |f| {
    let straddle : GraphStraddle = graph_straddle (f) ?;
    sets = Some ( prunedChangeView_sets_of_buffer (
      &straddle, DiffViewBufferKind::AllChanges ) . clone () );
    Ok (( )) }) ?;
  Ok ( sets . unwrap () ) }

fn step (
  from : &str,
  to   : &str,
) -> (ID, ID) {
  ( ID::from (from), ID::from (to) ) }

#[test]
fn a_fork_of_the_users_under_someone_elses_note_hangs_from_the_users_root (
) -> Result<(), Box<dyn Error>> {
  let sets : PrunedChangeViewSets = through_mirrors_sets () ?;
  assert! ( sets . d . contains (&ID::from ("x")), "{:?}", sets );
  for gone in [ "xf", "yf", "y" ] {
    assert! ( ! sets . d . contains (&ID::from (gone)),
              "{} is drawn under x, not as a root: {:?}", gone, sets ); }
  assert! ( sets . u . is_superset (&ids (&[ "x", "xf", "y", "yf" ])), "{:?}", sets );
  assert! ( sets . fork_steps . is_superset (
              &[ step ("yf", "y"), step ("xf", "x") ] . into_iter () . collect () ),
            "{:?}", sets . fork_steps );
  Ok (( )) }

#[test]
fn a_fork_step_from_a_contained_mirror_reaches_the_users_root_past_a_foreign_one (
) -> Result<(), Box<dyn Error>> {
  let sets : PrunedChangeViewSets = through_mirrors_sets () ?;
  assert! ( sets . d . contains (&ID::from ("x2")), "{:?}", sets );
  assert! ( ! sets . d . contains (&ID::from ("yf2")), "{:?}", sets );
  assert! ( ! sets . u . contains (&ID::from ("w2")),
            "the walk passed w2 by, so it is not drawn: {:?}", sets . u );
  assert! ( sets . fork_steps . is_superset (
              &[ step ("yf2", "y2"), step ("xf2", "x2") ] . into_iter () . collect () ),
            "{:?}", sets . fork_steps );
  Ok (( )) }

#[test]
fn a_settled_root_of_the_users_is_not_left_for_a_mirror (
) -> Result<(), Box<dyn Error>> {
  let sets : PrunedChangeViewSets = through_mirrors_sets () ?;
  assert! ( sets . d . contains (&ID::from ("o")), "{:?}", sets );
  for passed_by in [ "of", "F" ] {
    assert! ( ! sets . u . contains (&ID::from (passed_by)), "{:?}", sets . u ); }
  assert! ( ! sets . fork_steps . iter () . any ( |(from, _)| *from == ID::from ("o") ),
            "{:?}", sets . fork_steps );
  Ok (( )) }

#[test]
fn with_nothing_of_the_users_beyond_its_mirrors_a_fork_is_its_own_root (
) -> Result<(), Box<dyn Error>> {
  let sets : PrunedChangeViewSets = through_mirrors_sets () ?;
  for own_root in [ "zf", "pf" ] {
    assert! ( sets . d . contains (&ID::from (own_root)), "{}: {:?}", own_root, sets ); }
  for passed_by in [ "z", "Z", "p", "q" ] {
    assert! ( ! sets . u . contains (&ID::from (passed_by)), "{}: {:?}", passed_by, sets . u ); }
  Ok (( )) }

#[test]
fn of_the_users_roots_beyond_mirrors_the_one_fewer_fork_steps_away_wins (
) -> Result<(), Box<dyn Error>> {
  let sets : PrunedChangeViewSets = through_mirrors_sets () ?;
  assert! ( sets . d . contains (&ID::from ("S1")), "{:?}", sets );
  assert! ( ! sets . d . contains (&ID::from ("sf")), "{:?}", sets );
  assert! ( ! sets . u . contains (&ID::from ("r0")),
            "r0 is two fork steps from sf, S1 one: {:?}", sets . u );
  Ok (( )) }

#[test]
fn the_roots_are_the_same_at_every_computation (
) -> Result<(), Box<dyn Error>> {
  let first : PrunedChangeViewSets = through_mirrors_sets () ?;
  for _ in 0 .. 3 {
    assert_eq! ( through_mirrors_sets () ?, first ); }
  assert_eq! ( first . d, ids (&[ "S1", "o", "pf", "x", "x2", "zf" ]), "{:?}", first );
  Ok (( )) }

/// The headlines from 'root' to the next root, each cut before its
/// skgRepos.
fn tree_of (
  buffer : &str,
  root   : &str,
) -> Vec<String> {
  let lines : Vec<&str> = buffer . lines () . collect ();
  let start : usize = lines . iter ()
    . position ( |line| line . starts_with ("* (skg ")
                        && line . contains (&format! (" node (gnid {}) ", root)) )
    . unwrap_or_else ( || panic! ("{} is a root:\n{}", root, buffer) );
  std::iter::once (lines [start])
    . chain ( lines [start + 1 ..] . iter () . copied ()
              . take_while ( |line| ! line . starts_with ("* ") ) )
    . filter ( |line| line . starts_with ("*") )
    . map ( |line| line . split (" (skgRepos") . next () . unwrap ()
                 . replace ("(skg bodyFolded ", "(skg ") )
    . collect () }

#[test]
fn the_buffer_draws_his_example_through_the_forks_folders (
) -> Result<(), Box<dyn Error>> {
  with_fixture_and_foreign ("through_mirrors", &["main"], &["foreign"], |f| {
    let buffer : String = without_viewnode_ids (&open_all_changes_buffer (f) ?);
    assert_eq! ( tree_of (&buffer, "x"), [
      "* (skg node (gnid x)",
      "** (skg forksFolder)",
      "*** (skg node (gnid xf)",
      "**** (skg node (gnid y)",
      "***** (skg forksFolder)",
      "****** (skg node (gnid yf)" ], "{}", buffer );
    for editable in [ "xf", "y", "yf" ] {
      let line : &str = buffer . lines ()
        . find ( |line| line . contains (&format! ("(gnid {})", editable)) ) . unwrap ();
      assert! ( ! line . contains ("writeProtected"),
                "{} is drawn editable, its content under it:\n{}", editable, buffer ); }
    assert_eq! ( buffer . lines () . filter ( |line| line . contains ("(gnid yf)") ) . count (), 1,
                 "yf is drawn once, under x, and is no root of its own:\n{}", buffer );
    Ok (( )) }) }

#[test]
fn every_change_of_the_fixture_is_editable_in_the_buffer_and_it_saves_back (
) -> Result<(), Box<dyn Error>> {
  with_fixture_and_foreign ("through_mirrors", &["main"], &["foreign"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let response : SaveResponse = save (f, &buffer) ?;
    let summary = response . processed_summary
      . expect ("a save of a diff-view buffer reports the processed summary");
    assert_eq! ( summary . changes_not_editable_here, 0, "{:?}\n{}", summary, buffer );
    let buffer : String = open_all_changes_buffer (f) ?;
    assert_saves_back_unchanged (f, DiffViewBufferKind::AllChanges, &buffer) }) }

/// Nothing changed but in the fixture's own changes: the walk adds no
/// node to C.
#[test]
fn the_walk_through_mirrors_changes_no_set_but_r_u_and_d (
) -> Result<(), Box<dyn Error>> {
  let sets : PrunedChangeViewSets = through_mirrors_sets () ?;
  let changed : BTreeSet<ID> = ids (&[ "oc", "pf", "sf", "y", "yf", "yf2", "zf" ]);
  assert_eq! ( sets . c, changed );
  Ok (( )) }
