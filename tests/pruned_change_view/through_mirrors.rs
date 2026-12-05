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

use crate::git_fixture::{Fixture, graph_straddle};
use crate::pruned_change_view::common::{
  all_changes_view, assert_saves_back_unchanged, ids, open_all_changes_buffer,
  rerender_all_views_for_the_all_changes_buffer, rerendered_view_content,
  retitle_in_a_content_view, save, with_fixture, with_fixture_and_foreign,
  write_and_reload_as_another_writer};

use skg::diff_view::buffer_rerender::changed_notes_held_definitively_nowhere;
use skg::graph_straddle::build::current_graph_straddle_in_slot;
use skg::org_to_text::viewforest_to_string;
use skg::serve::handlers::fork_empty::handle_fork_empty_request;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::test_utils::{mk_test_tcp_stream_pair, skg_env_from_parts};
use skg::types::env::SkgEnv;
use skg::types::tree::forest::ViewForest;

use skg::diff_view::pruned_change_view::{
  PrunedChangeViewSets, prunedChangeView_sets_of_buffer};
use skg::graph_straddle::types::GraphStraddle;
use skg::metadata_canon::without_viewnode_ids;
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::types::misc::ID;
use skg::types::views_state::DiffViewBufferKind;

use std::collections::BTreeSet;
use std::error::Error;
use std::io::Read;
use std::net::TcpStream;
use std::sync::Arc;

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

/// The roots of others each change stands in ('others_d'), which the
/// "yours in others' notes" folder would hold: yf stands in y, which
/// xf (foreign) contains; yf2 in y2, under xf2 and w2; zf in z, in Z;
/// pf in p, someone else's with no container. oc stands in o, and sf
/// in s, which S1 contains: both the user's, so neither is there.
#[test]
fn a_change_standing_in_someone_elses_note_has_a_root_of_theirs (
) -> Result<(), Box<dyn Error>> {
  let sets : PrunedChangeViewSets = through_mirrors_sets () ?;
  assert_eq! ( sets . others_d, ids (&[ "Z", "p", "w2", "xf" ]), "{:?}", sets );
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

/// Send the empty fork of 'original' into 'skgrepo' from the "all
/// changes" buffer, as C-c m e does; return what the handler sent.
fn fork_empty_from_the_buffer (
  f        : &mut Fixture,
  original : &str,
  skgrepo  : &str,
) -> Result<String, Box<dyn Error>> {
  let mut env : SkgEnv = skg_env_from_parts (&f . config, &f . tantivy, &f . graph);
  let restriction : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  let (mut stream, mut read_end) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  handle_fork_empty_request (
    &mut stream,
    &format! ( "((request . \"fork-empty\") (id . \"{}\") (into . \"{}\"))", original, skgrepo ),
    &mut env, &mut f . views_state, &restriction );
  drop (stream);
  let mut response : String = String::new ();
  read_end . read_to_string (&mut response) ?;
  Ok (response) }

/// Fail unless every changed note of the "all changes" buffer's C that
/// the commit counts has exactly one definitive occurrence in the
/// buffer the connection holds: none held definitively nowhere
/// ('changed_notes_held_definitively_nowhere'), and none drawn
/// editable twice.
fn assert_every_changed_note_stands_definitively_once (
  f    : &mut Fixture,
  what : &str,
) -> Result<(), Box<dyn Error>> {
  let straddle : Arc<GraphStraddle> = current_graph_straddle_in_slot (
    &mut f . views_state . graph_straddle, &f . config, f . graph . load_full () ) ?;
  let viewforest : &ViewForest = f . views_state . open_views
    . viewforest_id_to_view (&all_changes_view ())
    . ok_or ("the all-changes buffer is registered") ?;
  let nowhere : Vec<ID> = changed_notes_held_definitively_nowhere (
    &straddle, DiffViewBufferKind::AllChanges, viewforest );
  assert! ( nowhere . is_empty (), "{}: held definitively nowhere: {:?}\n{}",
            what, nowhere, viewforest_to_string (viewforest) ? );
  let text : String = viewforest_to_string (viewforest) ?;
  let sets : &PrunedChangeViewSets =
    prunedChangeView_sets_of_buffer (&straddle, DiffViewBufferKind::AllChanges);
  for pid in &sets . c {
    let editable : usize = text . lines ()
      . filter ( |line| line . starts_with ('*')
                        && line . contains (&format! (" node (gnid {}) ", pid))
                        && ! line . contains ("writeProtected") )
      . count ();
    assert! ( editable <= 1, "{}: {} is drawn editable {} times:\n{}", what, pid, editable, text ); }
  Ok (( )) }

/// An empty fork of his own x, made from the buffer (C-c m e), forks a
/// note of his and has no container. Like a fork of someone else's
/// note, it is drawn under what it forks: the redraw appends no root,
/// and the fork stands in x's forks folder, editable, its only
/// occurrence.
#[test]
fn an_empty_fork_of_his_own_note_made_from_the_buffer_stands_in_its_forks_folder (
) -> Result<(), Box<dyn Error>> {
  with_fixture_and_foreign ("through_mirrors", &["main"], &["foreign"], |f| {
    let opened : String = without_viewnode_ids (&open_all_changes_buffer (f) ?);
    let roots_of = |buffer : &str| -> Vec<String> { buffer . lines ()
      . filter ( |line| line . starts_with ("* ") )
      . map ( |line| line . split (" (skgRepos") . next () . unwrap () . to_string () )
      . collect () };
    let response : String = fork_empty_from_the_buffer (f, "x", "main") ?;
    let shown : String = without_viewnode_ids (&rerendered_view_content (&response));
    assert_eq! ( roots_of (&shown), roots_of (&opened),
                 "the redraw appends no root:\n{}", shown );
    let under_x : Vec<&str> = shown . lines ()
      . skip_while ( |line| ! line . starts_with ("* (skg bodyFolded node (gnid x)") )
      . skip (1)
      . take_while ( |line| ! line . starts_with ("* ") )
      . collect ();
    assert_eq! ( under_x . first (), Some (&"** (skg forksFolder)"), "{}", shown );
    let forks : Vec<&str> = under_x . iter () . copied ()
      . filter ( |line| line . starts_with ("*** (skg node (gnid ")
                        && line . contains ("(node added)") )
      . collect ();
    assert! ( forks . len () == 1 && ! forks [0] . contains ("writeProtected"),
              "the new fork stands in x's forks folder, editable:\n{}", shown );
    let fork_id : &str = forks [0] . split (" node (gnid ") . nth (1) . unwrap ()
      . split (')') . next () . unwrap ();
    assert_eq! ( shown . lines ()
                   . filter ( |line| line . contains (&format! (" node (gnid {}) ", fork_id)) )
                   . count (),
                 1, "that is its only occurrence:\n{}", shown );
    assert_every_changed_note_stands_definitively_once (f, "after the empty fork") }) }

/// Forks of the user's that only fork each other have no root that
/// forks nothing ('server/diff_view/root_walk.rs'). The 'fork_ring'
/// fixture: ra and rb fork each other, rc forks rb, none has a
/// container, and all three are retitled. Each one's walk would send
/// it to another, round the ring; the root is the ring's member with
/// the least ID, ra, which stands as its own root. rb is drawn in
/// ra's forks folder and rc in rb's, each editable once, and neither
/// is a root.
#[test]
fn a_ring_of_his_own_forks_hangs_under_its_member_with_the_least_id (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("fork_ring", &["main"], |f| {
    let buffer : String = without_viewnode_ids (&open_all_changes_buffer (f) ?);
    let roots : Vec<&str> = buffer . lines ()
      . filter ( |line| line . starts_with ("* ") ) . collect ();
    assert! ( roots . len () == 1 && roots [0] . starts_with ("* (skg node (gnid ra) "),
              "ra is the one root:\n{}", buffer );
    for (prefix, what) in [ ("*** (skg node (gnid rb) ", "rb, in ra's forks folder"),
                            ("***** (skg node (gnid rc) ", "rc, in rb's forks folder") ] {
      assert_eq! ( buffer . lines ()
                     . filter ( |line| line . starts_with (prefix)
                                       && ! line . contains ("writeProtected") )
                     . count (),
                   1, "{} stands editable once:\n{}", what, buffer ); }
    assert_every_changed_note_stands_definitively_once (f, "as the ring opens") }) }

/// The invariant, on every fixture of the diff view: each changed note
/// the commit counts has exactly one definitive occurrence in the
/// buffer as it opens and after it is saved unchanged.
#[test]
fn every_changed_note_stands_definitively_once_after_every_redraw (
) -> Result<(), Box<dyn Error>> {
  let fixtures : [(&str, &[&str], &[&str]); 12] = [
    ("buffers",            &["public", "private"], &[]),
    ("folder_member",      &["main"],              &[]),
    ("foreign",            &["main"],              &["foreign"]),
    ("fresh",              &["main"],              &[]),
    ("historical_content", &["main"],              &[]),
    ("kinds",              &["public", "private"], &[]),
    ("mirrors",            &["main"],              &[]),
    ("partner_ids",        &["main"],              &[]),
    ("removed_partners",   &["main"],              &[]),
    ("sets",               &["main"],              &[]),
    ("shared",             &["main"],              &[]),
    ("through_mirrors",    &["main"],              &["foreign"]), ];
  for (case, skgrepos, foreign) in fixtures {
    with_fixture_and_foreign (case, skgrepos, foreign, |f| {
      let buffer : String = open_all_changes_buffer (f) ?;
      assert_every_changed_note_stands_definitively_once (f, &format! ("{} opened", case)) ?;
      save (f, &buffer) ?;
      assert_every_changed_note_stands_definitively_once (f, &format! ("{} saved", case)) }) ?; }
  Ok (( )) }

/// How a note absent from the buffer changes, in
/// 'a_changed_note_the_buffer_did_not_show_becomes_a_root_at_the_next_redraw'.
#[derive(Clone, Copy, Debug)]
enum AbsentNoteChange {
  SaveOfAnotherView,
  FileChangeAndReload, }

/// How that buffer is then redrawn.
#[derive(Clone, Copy, Debug)]
enum Redraw {
  RerenderAllViews,
  UnchangedSave, }

/// The roots of 'buffer', each cut before its skgRepos, without
/// viewnode IDs.
fn roots_of (
  buffer : &str,
) -> Vec<String> {
  without_viewnode_ids (buffer) . lines ()
    . filter ( |line| line . starts_with ("* ") )
    . map ( |line| line . split (" (skgRepos") . next () . unwrap () . to_string () )
    . collect () }

/// Jeff's question: a note of his that the open buffer does not show at
/// all changes, by a save of another view or by a file change and the
/// repo reload. In the 'fresh' fixture s, unchanged and contained by
/// nothing, is absent from the buffer, whose roots are q and r. After
/// the change, a redraw of the buffer -- the "rerender all views" a
/// client sends, or a save of the buffer unchanged -- appends s as a
/// root after the standing ones, editable, its old title under it; s
/// stands editable exactly once, and every changed note stands
/// definitively once.
#[test]
fn a_changed_note_the_buffer_did_not_show_becomes_a_root_at_the_next_redraw (
) -> Result<(), Box<dyn Error>> {
  for change in [ AbsentNoteChange::SaveOfAnotherView,
                  AbsentNoteChange::FileChangeAndReload ] {
    for redraw in [ Redraw::RerenderAllViews, Redraw::UnchangedSave ] {
      let what : String = format! ("{:?}, then {:?}", change, redraw);
      with_fixture ("fresh", &["main"], |f| {
        let opened : String = open_all_changes_buffer (f) ?;
        let roots_before : Vec<String> = roots_of (&opened);
        assert! ( ! opened . contains ("(gnid s)"),
                  "{}: s is absent from the buffer as it opens:\n{}", what, opened );
        let held : String = match change {
          AbsentNoteChange::SaveOfAnotherView =>
            retitle_in_a_content_view (f, "s", "s retitled", &opened) ?,
          AbsentNoteChange::FileChangeAndReload => {
            write_and_reload_as_another_writer (
              f, "main", "s", "pid: s\ntitle: s retitled\ncontains:\n- s1\n" ) ?;
            opened . clone () }, };
        let shown : String = match redraw {
          Redraw::RerenderAllViews =>
            rerender_all_views_for_the_all_changes_buffer (f) ?,
          Redraw::UnchangedSave => save (f, &held) ? . saved_view, };
        let roots : Vec<String> = roots_of (&shown);
        assert_eq! ( roots . len (), roots_before . len () + 1,
                     "{}: one root is appended:\n{}", what, shown );
        assert_eq! ( roots [ .. roots_before . len () ], roots_before [..],
                     "{}: the standing roots keep their order:\n{}", what, shown );
        let appended : &str = roots . last () . unwrap ();
        assert! ( appended . contains (" node (gnid s)")
                  && ! appended . contains ("writeProtected"),
                  "{}: s is the appended root, editable:\n{}", what, shown );
        let editable_s : usize = without_viewnode_ids (&shown) . lines ()
          . filter ( |line| line . starts_with ('*')
                            && line . contains (" node (gnid s) ")
                            && ! line . contains ("writeProtected") )
          . count ();
        assert_eq! ( editable_s, 1, "{}: s stands editable once:\n{}", what, shown );
        assert! ( without_viewnode_ids (&shown) . lines ()
                    . any ( |line| line . starts_with ("** (skg (oldText title)") ),
                  "{}: s's old title is shown under it:\n{}", what, shown );
        assert_every_changed_note_stands_definitively_once (f, &what) }) ?; } }
  Ok (( )) }
