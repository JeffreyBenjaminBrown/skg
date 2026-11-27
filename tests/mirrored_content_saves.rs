// cargo nextest run --test grouped_forks -E 'test(mirrored_content_saves::)'
//
// What a save accepts in the mirrored-content folder and in the folder
// of mirrored content its note hides ('docs/forks.org', "Mirrored
// content, in one folder"; 'server/from_text/mirrored_content_edits.rs'):
// one gesture, a member moved directly under the folder's note x,
// which x then contains; every other change there refused, nothing
// written. Each buffer is saved as a client saves it, carrying the view
// the server drew as its baseline; the gestures run both on a view
// without viewnode IDs and on one the server drew with them.
//
// The fixture is 'tests/mirrored_content_folder.rs''s: x's folder holds
// y, z (which contains zc), y2 and F, and the hidden subfolder w. The
// forks-meet fixture ('tests/forks_meet.rs') gives R, whose folder
// holds X4, k1, Y, Z and f1, owned but f1, with no hidden subfolder.

use std::collections::BTreeMap;
use std::error::Error;
use std::fs;
use std::path::PathBuf;

use crate::mirrored_content_folder::{
  FIXTURES, FORKS_MEET_FIXTURES, X_WITH_THE_FOLDER,
  lines_under, member_line, members_of, refreshed, with_view_request};
use crate::view_and_save_helpers::{
  content_of, contains_of, depth, hides_of, ids, is_a_fixpoint_with_its_baseline,
  line_containing, line_of, refusal_of, save_with_baseline, skg_files};
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::in_rust_graph::InRustGraphHandle;
use skg::from_text::buffer_to_validated_saveplan;
use skg::metadata_canon::without_viewnode_ids;
use skg::reset_then_run_subtest;
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::test_utils::{
  empty_views_state, graph_handle_from_config, run_with_shared_test_stores,
  save_with_baseline_ignoring_streamed_messages};
use skg::types::config::SkgConfig;
use skg::types::errors::{SaveError, format_save_error_as_org};
use skg::types::misc::{ID, SkgrepoName, TantivyIndex};
use skg::types::save::SavePlan;
use skg::types::tree::forest::ViewForest;
use skg::types::views_state::ViewforestId;

/// The fragments of the two folders' headlines, with viewnode IDs or
/// without.
const MIRRORED : &str = " mirroredContentFolder)";
const HIDDEN_MIRRORED : &str = " hiddenMirroredContentFolder)";

/// R, its forks folder bare, and its mirrored-content folder.
const R_WITH_THE_FOLDER : &str = "\
* (skg node (gnid R) (skgRepos (nodeRepo main))) R
** (skg forksFolder)
** (skg mirroredContentFolder)
";

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-mirrored-content-saves",
    |s| Box::pin ( async move {
      for with_viewnode_ids in [false, true] {
        reset_then_run_subtest! (s . reset (FIXTURES),
          a_member_moved_directly_under_x_is_integrated (&s . config, &mut s . tantivy, with_viewnode_ids) . await);
        reset_then_run_subtest! (s . reset (FIXTURES),
          a_member_copied_directly_under_x_is_integrated (&s . config, &mut s . tantivy, with_viewnode_ids) . await);
        reset_then_run_subtest! (s . reset (FORKS_MEET_FIXTURES),
          the_last_member_outdented_is_integrated (&s . config, &mut s . tantivy, with_viewnode_ids) . await); }
      reset_then_run_subtest! (s . reset (FORKS_MEET_FIXTURES),
        an_editable_member_moved_under_r_keeps_its_file_and_is_then_edited_there (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_moved_under_a_foreign_note_forks_it (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        deletions_and_detaching_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        outline_edits_that_move_more_than_one_headline_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FORKS_MEET_FIXTURES),
        outline_edits_in_a_folder_without_a_hidden_subfolder_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        typing_and_editing_in_the_folder_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        requests_on_a_member_that_write_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        changes_in_the_hidden_subfolder_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_moved_anywhere_but_directly_under_x_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_restricted_viewnode_may_not_leave_the_folder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_folder_the_view_did_not_draw_there_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_folder_under_a_write_protected_occurrence_is_judged_as_its_own (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        what_only_draws_passes (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        making_members_editable_and_write_protected_passes (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_folder_deleted_whole_is_dismissed (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        edits_outside_the_folders_save_as_they_have (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        stale_views_write_nothing_through_the_folders (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        an_editable_member_changed_on_disk_is_left_as_the_graph_has_it (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_stale_view_of_a_foreign_note_writes_nothing (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        an_undo_past_a_redraw_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_preview_is_refused_as_the_save_is (&s . config, &mut s . tantivy) . await);
      Ok (( )) } )) }

//
// Helpers
//

/// The fragment of a headline showing 'gnid'.
fn g (
  gnid : &str,
) -> String {
  format! ("(gnid {})", gnid) }

/// The first line containing 'fragment' and every line under it, each
/// ending in a newline.
fn subtree_text (
  buf      : &str,
  fragment : &str,
) -> String {
  let mut text : String = format! ("{}\n", line_containing (buf, fragment));
  for line in lines_under (buf, fragment) { text . push_str (&format! ("{}\n", line)); }
  text }

/// 'text', whole headlines, with each headline's stars changed by 'by'.
fn shifted (
  text : &str,
  by   : isize,
) -> String {
  text . lines ()
    . map ( |line| {
      let stars : usize = depth (line);
      if stars == 0 { format! ("{}\n", line) }
      else { format! ( "{}{}\n", "*" . repeat ( (stars as isize + by) as usize ),
                       &line [stars ..] ) }} )
    . collect () }

/// 'buf' with 'text' right after the first line containing 'fragment'
/// and every line under it.
fn with_text_after_subtree (
  buf      : &str,
  fragment : &str,
  text     : &str,
) -> String {
  let subtree : String = subtree_text (buf, fragment);
  buf . replacen ( &subtree, &format! ("{}{}", subtree, text), 1 ) }

/// 'buf' with a copy of the subtree at the first line containing
/// 'moved' made the last child of the first line containing 'parent'.
fn copied_under (
  buf    : &str,
  moved  : &str,
  parent : &str,
) -> String {
  let subtree : String = subtree_text (buf, moved);
  let by : isize = depth ( line_containing (buf, parent) ) as isize + 1
                   - depth ( line_containing (buf, moved) ) as isize;
  with_text_after_subtree ( buf, parent, &shifted (&subtree, by) ) }

/// 'buf' with the subtree at the first line containing 'moved' made the
/// last child of the first line containing 'parent'.
fn moved_under (
  buf    : &str,
  moved  : &str,
  parent : &str,
) -> String {
  let subtree : String = subtree_text (buf, moved);
  let by : isize = depth ( line_containing (buf, parent) ) as isize + 1
                   - depth ( line_containing (buf, moved) ) as isize;
  with_text_after_subtree ( &buf . replacen (&subtree, "", 1), parent, &shifted (&subtree, by) ) }

/// 'buf' less the subtree at the first line containing 'fragment'.
fn without_subtree (
  buf      : &str,
  fragment : &str,
) -> String {
  buf . replacen ( &subtree_text (buf, fragment), "", 1 ) }

/// 'buf' less the first line containing 'fragment' alone: what stood
/// under it stays where it was, at its level.
fn without_line (
  buf      : &str,
  fragment : &str,
) -> String {
  buf . replacen ( &format! ("{}\n", line_containing (buf, fragment)), "", 1 ) }

/// 'buf' with the subtree at the first line containing 'fragment'
/// shifted by 'by' in place: demoted (1) or outdented (-1) with what
/// stands under it.
fn shifted_in_place (
  buf      : &str,
  fragment : &str,
  by       : isize,
) -> String {
  let subtree : String = subtree_text (buf, fragment);
  buf . replacen ( &subtree, &shifted (&subtree, by), 1 ) }

/// 'buf' with the first line containing 'fragment' alone outdented.
fn line_outdented (
  buf      : &str,
  fragment : &str,
) -> String {
  let line : &str = line_containing (buf, fragment);
  buf . replacen ( line, &line [1 ..], 1 ) }

/// 'buf' with the first line containing 'fragment' made 'replaced' by
/// 'change'.
fn with_line_changed (
  buf      : &str,
  fragment : &str,
  change   : &dyn Fn (&str) -> String,
) -> String {
  let line : &str = line_containing (buf, fragment);
  buf . replacen ( line, &change (line), 1 ) }

/// The view 'buf' draws, saved unchanged carrying it as its baseline:
/// the view as the server sends it, viewnode IDs and all.
async fn drawn (
  buf     : &str,
  root    : &str,
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<String, Box<dyn Error>> {
  saves_writing (buf, buf, root, config, tantivy, &[]) . await }

/// Save 'buf', carrying 'baseline': it saves, writing exactly the
/// files 'written' (as 'skg_files' names them). The view it draws, as
/// the server sends it.
async fn saves_writing (
  buf      : &str,
  baseline : &str,
  root     : &str,
  config   : &SkgConfig,
  tantivy  : &mut TantivyIndex,
  written  : &[&str],
) -> Result<String, Box<dyn Error>> {
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_with_baseline (buf, baseline, root, config, tantivy) . await ?;
  assert! ( response . errors . is_empty () && response . fork_confirmation . is_none (),
            "the save must save: {:?}\n{}", response . errors, buf );
  assert_eq! ( files_changed (&before, &skg_files (config) ?), written,
               "what the save wrote:\n{}", buf );
  Ok ( response . saved_view ) }

/// The files that differ between 'before' and 'after', by name.
fn files_changed (
  before : &BTreeMap<String, String>,
  after  : &BTreeMap<String, String>,
) -> Vec<String> {
  let mut names : Vec<String> = before . keys () . chain ( after . keys () )
    . filter ( |name| before . get (*name) != after . get (*name) )
    . cloned () . collect ();
  names . sort ();
  names . dedup ();
  names }

/// Save 'buf', carrying 'baseline': refused, nothing written, the
/// refusal saying each of 'expected'. The refusal.
async fn refused (
  buf      : &str,
  baseline : &str,
  root     : &str,
  config   : &SkgConfig,
  tantivy  : &mut TantivyIndex,
  expected : &[&str],
) -> Result<String, Box<dyn Error>> {
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let refusal : String = match save_with_baseline (buf, baseline, root, config, tantivy) . await {
    Ok (response) => {
      assert! ( ! response . errors . is_empty (),
                "the save must be refused; it saved:\n{}\nfrom:\n{}", response . saved_view, buf );
      format! ("{:?}", response . errors) },
    Err (error) => match error . downcast_ref::<SaveError> () {
      Some (save_error) => format_save_error_as_org (save_error),
      None => error . to_string (), }, };
  for fragment in expected {
    assert! ( refusal . contains (fragment),
              "the refusal says {:?}:\n{}\nof:\n{}", fragment, refusal, buf ); }
  assert_eq! ( skg_files (config) ?, before, "nothing is written:\n{}", buf );
  Ok (refusal) }

/// x's view with the folder, as the server draws it.
fn x_view (
  config : &SkgConfig,
) -> Result<String, Box<dyn Error>> {
  refreshed (config, X_WITH_THE_FOLDER) }

/// x's view with every member of the folder made editable (C-c i c
/// C-c s e on the folder's headline, then a save): the view as the
/// server sends it.
async fn x_view_every_member_editable (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<String, Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let mut requested : String = view . clone ();
  for member in ["y", "z", "y2", "F"] {
    requested = with_view_request (&requested, member, "editableView"); }
  let saved : String = saves_writing (&requested, &view, "x", config, tantivy, &[]) . await ?;
  for member in ["y", "z", "y2", "F"] {
    assert! ( ! member_line (&saved, MIRRORED, member) . contains ("writeProtected"),
              "{} is editable:\n{}", member, saved ); }
  Ok (saved) }

/// The file of the skgrepo 'skgrepo' holding the node 'pid'.
fn file_of (
  config  : &SkgConfig,
  skgrepo : &str,
  pid     : &str,
) -> Result<String, Box<dyn Error>> {
  Ok ( skg_files (config) ? . remove (&format! ("{}/{}.skg", skgrepo, pid))
       . ok_or ( format! ("no file of {} in {}", pid, skgrepo) ) ? ) }

//
// The one gesture
//

/// y moved, cut and pasted, directly under x: x contains it, nothing is
/// hidden, and only x's file is written. Redrawn, the folder lacks y,
/// which stands under x write-protected, its own file as it was; saved
/// unchanged, that view writes nothing.
async fn a_member_moved_directly_under_x_is_integrated (
  config            : &SkgConfig,
  tantivy           : &mut TantivyIndex,
  with_viewnode_ids : bool,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let base : String = if with_viewnode_ids { drawn (&view, "x", config, tantivy) . await ?
                      } else { view };
  let y_file : String = file_of (config, "theirs", "y") ?;
  let saved : String = saves_writing (
    &moved_under (&base, &g ("y"), &g ("x")), &base, "x", config, tantivy,
    &["main/x.skg"] ) . await ?;
  integrated_y (config, &saved, &y_file) ?;
  is_a_fixpoint_with_its_baseline (&saved, "x", config, tantivy) . await ?;
  Ok (( )) }

/// What both forms of the gesture leave: x contains a, then y, and
/// hides w alone; the redrawn folder holds z, y2 and F; y stands under
/// x write-protected, its file 'y_file'.
fn integrated_y (
  config : &SkgConfig,
  saved  : &str,
  y_file : &str,
) -> Result<(), Box<dyn Error>> {
  let saved : String = without_viewnode_ids (saved);
  assert_eq! ( contains_of (config, "x") ?, ids (&["a", "y"]) );
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]), "nothing is hidden" );
  assert_eq! ( members_of (&saved, MIRRORED), vec! ["z", "y2", "F"], "{}", saved );
  assert! ( content_of (&saved, "x") . iter () . any (
              |line| line . contains (&g ("y")) && line . contains ("writeProtected") ),
            "y stands under x, write-protected:\n{}", saved );
  assert_eq! ( file_of (config, "theirs", "y") ?, y_file, "y's file is as it was" );
  Ok (( )) }

/// y copied directly under x, the folder left as it was: the same.
async fn a_member_copied_directly_under_x_is_integrated (
  config            : &SkgConfig,
  tantivy           : &mut TantivyIndex,
  with_viewnode_ids : bool,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let base : String = if with_viewnode_ids { drawn (&view, "x", config, tantivy) . await ?
                      } else { view };
  let y_file : String = file_of (config, "theirs", "y") ?;
  let saved : String = saves_writing (
    &copied_under (&base, &g ("y"), &g ("x")), &base, "x", config, tantivy,
    &["main/x.skg"] ) . await ?;
  integrated_y (config, &saved, &y_file) ?;
  Ok (( )) }

/// In R's view, which draws no hidden subfolder, f1, the last member,
/// outdented: it stands directly under R, after the folder, and R
/// contains it, first.
async fn the_last_member_outdented_is_integrated (
  config            : &SkgConfig,
  tantivy           : &mut TantivyIndex,
  with_viewnode_ids : bool,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, R_WITH_THE_FOLDER) ?;
  let base : String = if with_viewnode_ids { drawn (&view, "R", config, tantivy) . await ?
                      } else { view };
  let saved : String = saves_writing (
    &line_outdented (&base, &g ("f1")), &base, "R", config, tantivy,
    &["main/R.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "R") ?, ids (&["f1", "X1", "X2", "X3"]) );
  assert_eq! ( members_of (&without_viewnode_ids (&saved), MIRRORED),
               vec! ["X4", "k1", "Y", "Z"], "{}", saved );
  Ok (( )) }

/// C-c s e on Y, an owned member, then Y moved with what stands under
/// it directly under R: R contains Y, and Y's file is as it was. In the
/// next save, Y's title edited there saves as any edit of R's content.
async fn an_editable_member_moved_under_r_keeps_its_file_and_is_then_edited_there (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, R_WITH_THE_FOLDER) ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "Y", "editableView"), &view, "R", config, tantivy, &[] ) . await ?;
  assert! ( ! member_line (&y_editable, MIRRORED, "Y") . contains ("writeProtected"),
            "Y is editable:\n{}", y_editable );
  let y_file : String = file_of (config, "main", "Y") ?;
  let moved : String = saves_writing (
    &moved_under (&y_editable, &g ("Y"), &g ("R")), &y_editable, "R", config, tantivy,
    &["main/R.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "R") ?, ids (&["X1", "X2", "X3", "Y"]) );
  assert_eq! ( file_of (config, "main", "Y") ?, y_file, "Y's file is as it was" );
  let retitled : String = with_line_changed (
    &moved, &g ("Y"), &|line : &str| format! ("{} retitled", line) );
  let saved : String = saves_writing (
    &retitled, &moved, "R", config, tantivy, &["main/Y.skg"] ) . await ?;
  assert! ( file_of (config, "main", "Y") ? . contains ("title: Y retitled"),
            "{}", saved );
  Ok (( )) }

/// In T's view, T foreign and forked by no note of the user's, y2
/// moved directly under T: the save asks to fork T, writing nothing;
/// approved, T's clone contains y2. In N's view z moved directly under
/// N is refused as any edit of N's content is, since x forks N already.
async fn a_member_moved_under_a_foreign_note_forks_it (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, "\
* (skg node (gnid T) (skgRepos (nodeRepo other))) T
** (skg forksFolder)
** (skg mirroredContentFolder)
") ?;
  assert_eq! ( members_of (&view, MIRRORED), vec! ["y2", "F", "a"], "{}", view );
  let moved : String = moved_under (&view, &g ("y2"), &g ("T"));
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let view_id : Result<ViewforestId, String> =
    Ok ( ViewforestId::ContentView ("view of T" . to_string ()) );
  let asked : SaveResponse = save_with_baseline_ignoring_streamed_messages (
    &moved, &view, config, tantivy, &graph, &view_id, &mut empty_views_state (),
    false, false ) . await ?;
  assert! ( asked . fork_confirmation . is_some (), "the save asks to fork T: {:?}", asked . errors );
  assert_eq! ( skg_files (config) ?, before, "nothing is written until approved" );
  let approved : SaveResponse = save_with_baseline_ignoring_streamed_messages (
    &moved, &view, config, tantivy, &graph, &view_id, &mut empty_views_state (),
    true, false ) . await ?;
  assert! ( approved . errors . is_empty (), "{:?}", approved . errors );
  let clone_contains_y2 : bool = read_all_skg_files_from_skgrepos (config) ?
    . into_iter ()
    . any ( |node| node . pid != ID::from ("U")
                   && node . forks . or_default () . iter () . any ( |fork| fork . member == ID::from ("T") )
                   && node . contains . iter () . any ( |member| member . member == ID::from ("y2") ));
  assert! ( clone_contains_y2, "T's clone contains y2:\n{}", approved . saved_view );
  let n_view : String = refreshed (config, "\
* (skg node (gnid N) (skgRepos (nodeRepo theirs))) N
** (skg forksFolder)
** (skg mirroredContentFolder)
") ?;
  refused ( &moved_under (&n_view, &g ("z"), &g ("N")), &n_view, "N", config, tantivy,
            &[ "Cannot fork a node you already fork" ] ) . await ?;
  Ok (( )) }

//
// Refused, nothing written
//

/// z deleted, with what stands under it (zc is not drawn: z is
/// write-protected); a member detached (C-c s t).
async fn deletions_and_detaching_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &without_subtree (&view, &g ("z")), &view, "x", config, tantivy,
            &[ "'z' left the mirrored-content folder of 'x'",
               "To integrate 'z', move it directly under 'x'",
               "open the mirror holding it in the forks folder (C-c s e) and delete it there" ] ) . await ?;
  refused ( &with_line_changed ( &view, &g ("z"),
                                 &|line : &str| line . replacen (" writeProtected", " noClaim writeProtected", 1) ),
            &view, "x", config, tantivy,
            &[ "'z' in the mirrored-content folder of 'x' was changed" ] ) . await ?;
  Ok (( )) }

/// Outline edits in x's view that move headlines the user did not
/// touch: z demoted under y, write-protected and then editable; z
/// outdented, y2, F and the hidden subfolder falling under it; an
/// editable member's line deleted alone, its child falling under the
/// member above (T1); the folder's line deleted alone, its members
/// falling into the forks folder; the hidden subfolder's line deleted
/// alone, w falling under F; the folder's headline outdented with what
/// stands under it, x's content falling into it (T4).
async fn outline_edits_that_move_more_than_one_headline_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &shifted_in_place (&view, &g ("z"), 1), &view, "x", config, tantivy,
            &[ "'z' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &line_outdented (&view, &g ("z")), &view, "x", config, tantivy,
            &[ "HiddenMirroredContentFolder must have a MirroredContentFolder parent" ] ) . await ?;
  refused ( &without_line (&view, MIRRORED), &view, "x", config, tantivy,
            &[ "HiddenMirroredContentFolder must have a MirroredContentFolder parent" ] ) . await ?;
  refused ( &shifted_in_place (&view, MIRRORED, -1), &view, "x", config, tantivy,
            &[ "MirroredContentFolder must have an Occurrence parent" ] ) . await ?;
  let editable : String = x_view_every_member_editable (config, tantivy) . await ?;
  refused ( &shifted_in_place (&editable, &g ("z"), 1), &editable, "x", config, tantivy,
            &[ "'z' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &without_line (&editable, &g ("z")), &editable, "x", config, tantivy,
            &[ "'zc' was not drawn in the mirrored-content folder of 'x'",
               "'z' left the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &without_line (&editable, HIDDEN_MIRRORED), &editable, "x", config, tantivy,
            &[ "'w' was not drawn in the mirrored-content folder of 'x'",
               "The folder of mirrored content 'x' hides is drawn again at every save" ] ) . await ?;
  Ok (( )) }

/// The same edits where no hidden subfolder is drawn, in R's view: Y
/// outdented, Z and f1 falling under it; the folder's line deleted
/// alone, its members falling into the forks folder, or into a
/// containers folder standing above it.
async fn outline_edits_in_a_folder_without_a_hidden_subfolder_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, R_WITH_THE_FOLDER) ?;
  refused ( &line_outdented (&view, &g ("Y")), &view, "R", config, tantivy,
            &[ "'Z' came from the mirrored-content folder of 'R' and now stands under 'Y'",
               "'f1' came from the mirrored-content folder of 'R' and now stands under 'Y'",
               "It may move only directly under 'R' for now",
               "If you deleted or outdented a headline alone" ] ) . await ?;
  refused ( &without_line (&view, MIRRORED), &view, "R", config, tantivy,
            &[ "'X4' came from the mirrored-content folder of 'R' and now stands in a forksFolder under 'R'",
               "'f1' came from the mirrored-content folder of 'R' and now stands in a forksFolder under 'R'" ] ) . await ?;
  let with_containers : String = view . replacen (
    "** (skg mirroredContentFolder)\n",
    "** (skg containerFolder)\n** (skg mirroredContentFolder)\n", 1 );
  refused ( &without_line (&with_containers, MIRRORED), &with_containers, "R", config, tantivy,
            &[ "'X4' came from the mirrored-content folder of 'R' and now stands in a containerFolder under 'R'" ] ) . await ?;
  Ok (( )) }

/// A headline typed in the folder, under a write-protected member, and
/// under an editable one; an editable member's title and its body
/// edited; the 'writeProtected' mark removed from a member (C-c v m).
async fn typing_and_editing_in_the_folder_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &with_text_after_subtree (&view, &g ("z"), "*** typed\n"), &view, "x", config, tantivy,
            &[ "'typed' was not drawn in the mirrored-content folder of 'x'",
               "Nothing typed or moved into these folders is saved" ] ) . await ?;
  refused ( &with_text_after_subtree (&view, &g ("z"), "**** typed\n"), &view, "x", config, tantivy,
            &[ "'typed' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &with_line_changed ( &view, &g ("z"), &|line : &str| line . replacen (" writeProtected", "", 1) ),
            &view, "x", config, tantivy,
            &[ "'z' in the mirrored-content folder of 'x' was changed",
               "Move 'z' directly under 'x' first, then edit it there" ] ) . await ?;
  let editable : String = x_view_every_member_editable (config, tantivy) . await ?;
  refused ( &with_text_after_subtree (&editable, &g ("zc"), "**** typed\n"), &editable, "x", config, tantivy,
            &[ "'typed' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &with_line_changed ( &editable, &g ("z"), &|line : &str| format! ("{} retitled", line) ),
            &editable, "x", config, tantivy,
            &[ "'z' in the mirrored-content folder of 'x' was changed" ] ) . await ?;
  refused ( &editable . replacen ("The body of y.", "The body of y, edited.", 1),
            &editable, "x", config, tantivy,
            &[ "'y' in the mirrored-content folder of 'x' was changed" ] ) . await ?;
  refused ( &with_line_changed ( &editable, &g ("zc"), &|line : &str| format! ("{} retitled", line) ),
            &editable, "x", config, tantivy,
            &[ "'zc' in the mirrored-content folder of 'x' was changed",
               "Move 'z', which holds it, directly under 'x' first" ] ) . await ?;
  Ok (( )) }

/// On a member: a relRepo request, a delete request, a home skgrepo
/// move and a fork request. Each is refused, by this check or one
/// before it.
async fn requests_on_a_member_that_write_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let editable : String = x_view_every_member_editable (config, tantivy) . await ?;
  let after_repos = |line : &str, part : &str| -> String {
    let at : usize = line . find ("(skgRepos ") . unwrap ();
    let end : usize = at + line [at ..] . find ("))") . unwrap () + 2;
    format! ( "{} {}{}", &line [.. end], part, &line [end ..] ) };
  for (base, change) in [
    ( &view,     "(editRequest (relRepo main))" ),
    ( &editable, "(editRequest (relRepo main))" ),
    ( &editable, "(editRequest delete)" ),
    ( &editable, "(viewRequests fork)" ), ]
  { refused ( &with_line_changed ( base, &g ("z"), &|line : &str| after_repos (line, change) ),
              base, "x", config, tantivy, &[] ) . await ?; }
  refused ( &with_line_changed ( &editable, &g ("z"),
                                 &|line : &str| line . replacen ("(nodeRepo other)", "(nodeRepo theirs)", 1) ),
            &editable, "x", config, tantivy,
            &[ "'z' in the mirrored-content folder of 'x' was changed" ] ) . await ?;
  Ok (( )) }

/// A member moved into the hidden subfolder; w moved out of it into
/// the folder, and directly under x; w deleted from it; the hidden
/// subfolder deleted with w while the folder stands.
async fn changes_in_the_hidden_subfolder_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &moved_under (&view, &g ("z"), HIDDEN_MIRRORED), &view, "x", config, tantivy,
            &[ "'z' was not drawn in the folder of mirrored content 'x' hides" ] ) . await ?;
  refused ( &moved_under (&view, &g ("w"), MIRRORED), &view, "x", config, tantivy,
            &[ "'w' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &moved_under (&view, &g ("w"), &g ("x")), &view, "x", config, tantivy,
            &[ "'w' came from the folder of mirrored content 'x' hides and now stands under 'x'",
               "Nothing may move out of that folder for now" ] ) . await ?;
  refused ( &without_subtree (&view, &g ("w")), &view, "x", config, tantivy,
            &[ "'w' left the folder of mirrored content 'x' hides" ] ) . await ?;
  refused ( &without_subtree (&view, HIDDEN_MIRRORED), &view, "x", config, tantivy,
            &[ "The folder of mirrored content 'x' hides is drawn again at every save; it cannot be dismissed apart from the mirrored-content folder" ] ) . await ?;
  Ok (( )) }

/// y moved under a, a child of x; under x2, another owned note, a root
/// of the view; under N, write-protected in the forks folder; under x2
/// made editable in the forks folder; into the forks folder. And a, x's
/// own child, moved into the folder.
async fn a_member_moved_anywhere_but_directly_under_x_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &moved_under (&view, &g ("y"), &g ("a")), &view, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and now stands under 'a'" ] ) . await ?;
  let with_x2 : String = format! ( "{}* (skg node (gnid x2) (skgRepos (nodeRepo main))) x2\n", view );
  let with_x2 : String = drawn (&with_x2, "x", config, tantivy) . await ?;
  let x2_root : &str = with_x2 . lines ()
    . find ( |line| line . starts_with ("* ") && line . contains (&g ("x2")) ) . unwrap ();
  refused ( &moved_under (&with_x2, &g ("y"), x2_root), &with_x2, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and now stands under 'x2'" ] ) . await ?;
  refused ( &moved_under (&view, &g ("y"), &g ("N")), &view, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and now stands under 'N'" ] ) . await ?;
  let x2_editable : String = saves_writing (
    &with_view_request (&view, "x2", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( ! line_of (&x2_editable, "x2") . contains ("writeProtected"), "{}", x2_editable );
  refused ( &moved_under (&x2_editable, &g ("y"), &g ("x2")), &x2_editable, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and now stands under 'x2'" ] ) . await ?;
  refused ( &moved_under (&view, &g ("y"), " forksFolder)"), &view, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and now stands in a forksFolder under 'x'" ] ) . await ?;
  refused ( &moved_under (&view, &g ("a"), MIRRORED), &view, "x", config, tantivy,
            &[ "'a' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  Ok (( )) }

/// A restricted viewnode in the folder, deleted, and moved directly
/// under x. (The view is written by hand: G, private, standing there as
/// a restricted viewnode would.)
async fn a_restricted_viewnode_may_not_leave_the_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = with_text_after_subtree (
    &x_view (config) ?, &g ("F"), "*** (skg restricted (gnid G))\n" );
  let refusal : String = refused (
    &without_subtree (&view, &g ("G")), &view, "x", config, tantivy,
    &[ "'G' left the mirrored-content folder of 'x'" ] ) . await ?;
  assert! ( ! refusal . contains ("To integrate 'G'"), "{}", refusal );
  refused ( &moved_under (&view, "(skg restricted", &g ("x")), &view, "x", config, tantivy,
            &[ "now stands under 'x'",
               "a restricted or unknown viewnode may not" ] ) . await ?;
  Ok (( )) }

/// A mirrored-content folder pasted under a, x's child; a buffer
/// holding the folder saved with an empty baseline, and through the
/// plan builder with none.
async fn a_folder_the_view_did_not_draw_there_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &copied_under (&view, MIRRORED, &g ("a")), &view, "x", config, tantivy,
            &[ "A mirrored-content folder under 'a' that this view did not draw there" ] ) . await ?;
  refused ( &view, "", "x", config, tantivy,
            &[ "A mirrored-content folder under 'x' that this view did not draw there",
               "saved without the view's baseline" ] ) . await ?;
  let refusal : String = refusal_of (&view, "x", config, tantivy) . await ?;
  assert! ( refusal . contains ("that this view did not draw there"), "{}", refusal );
  let no_baseline : Result<(ViewForest, SavePlan, Vec<String>), SaveError> =
    buffer_to_validated_saveplan (
    &view, config, &SkgrepoRestriction::unrestricted (config) );
  assert! ( matches! ( &no_baseline, Err (SaveError::BufferValidationErrors { errors, .. })
                       if format! ("{:?}", errors) . contains ("FolderNotDrawnThere") ),
            "{:?}", no_baseline . map ( |_| () ) );
  Ok (( )) }

/// N's view, the folder drawn under x, write-protected in N's forks
/// folder (as slice 3's request would draw it on a search hit), and x
/// a second root, editable. A member deleted from that folder is
/// refused; one moved from it directly under the editable x is
/// integrated.
async fn a_folder_under_a_write_protected_occurrence_is_judged_as_its_own (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let n_view : String = refreshed (config, "\
* (skg node (gnid N) (skgRepos (nodeRepo theirs))) N
** (skg forksFolder)
") ?;
  let n_view : String = without_viewnode_ids ( &drawn (
    &with_view_request (&n_view, "x", "writeProtectedView"), "N", config, tantivy ) . await ? );
  let x_member : &str = line_containing (&n_view, &g ("x"));
  assert! ( x_member . contains ("writeProtected"), "{}", n_view );
  let view : String = drawn ( &format! (
    "{}* (skg node (gnid x) (skgRepos (nodeRepo main))) x\n",
    n_view . replacen ( x_member, &format! ("{}\n**** (skg mirroredContentFolder)", x_member), 1 )),
    "N", config, tantivy ) . await ?;
  let x_root : &str = view . lines ()
    . find ( |line| line . starts_with ("* ") && line . contains (&g ("x")) ) . unwrap ();
  assert! ( members_of (&view, MIRRORED) == vec! ["y", "z", "y2", "F"]
            && ! x_root . contains ("writeProtected"),
            "the write-protected x holds the folder, the root x is editable:\n{}", view );
  refused ( &without_subtree (&view, &g ("y")), &view, "N", config, tantivy,
            &[ "'y' left the mirrored-content folder of 'x'" ] ) . await ?;
  saves_writing ( &moved_under (&view, &g ("y"), x_root), &view, "N", config, tantivy,
                  &["main/x.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "x") ?, ids (&["a", "y"]) );
  Ok (( )) }

//
// Passed, nothing written
//

/// The members reordered (y moved last); the hidden subfolder moved
/// first: each is redrawn as the view was. Every member folded, then
/// unfolded again: the folds are kept, and nothing is written.
async fn what_only_draws_passes (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let reordered : String = moved_under (&view, &g ("y"), MIRRORED);
  let hidden_first : String = view . replacen (
    &format! ("{}\n", line_containing (&view, MIRRORED)),
    &format! ("{}\n{}", line_containing (&view, MIRRORED), subtree_text (&view, HIDDEN_MIRRORED)), 1 )
    . replacen (&format! ("{}{}", subtree_text (&view, HIDDEN_MIRRORED), line_containing (&view, &g ("a"))),
                line_containing (&view, &g ("a")), 1 );
  assert! ( lines_under (&hidden_first, MIRRORED) [0] . contains (HIDDEN_MIRRORED), "{}", hidden_first );
  let folded : String = view . lines ()
    . map ( |line| if depth (line) == 3 && line . contains ("(skg node") && lines_under (&view, MIRRORED) . contains (&line)
                   { format! ("{}\n", line . replacen ("(skg node", "(skg folded node", 1)) }
                   else { format! ("{}\n", line) } )
    . collect ();
  assert! ( folded . contains ("folded node (gnid z)"), "{}", folded );
  for buffer in [ reordered, hidden_first ] {
    let saved : String = saves_writing (&buffer, &view, "x", config, tantivy, &[]) . await ?;
    assert_eq! ( without_viewnode_ids (&saved), view, "redrawn as it was, from:\n{}", buffer ); }
  let saved : String = saves_writing (&folded, &view, "x", config, tantivy, &[]) . await ?;
  assert_eq! ( without_viewnode_ids (&saved), folded, "the members stay folded" );
  let unfolded : String = saves_writing (&saved, &saved, "x", config, tantivy, &[]) . await ?;
  assert_eq! ( without_viewnode_ids (&unfolded), folded, "and saved unchanged, stay so" );
  saves_writing (&view, &saved, "x", config, tantivy, &[]) . await ?;
  Ok (( )) }

/// C-c s e on one member; an editable-view request on every member, as
/// C-c i c C-c s e writes them: every member editable after the save,
/// and saved again unchanged, nothing written. Then C-c s w on y: y
/// write-protected, what stood under it staying, and saved unchanged
/// again, nothing written. A containers folder request on a member.
async fn making_members_editable_and_write_protected_passes (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let z_editable : String = saves_writing (
    &with_view_request (&view, "z", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( ! member_line (&z_editable, MIRRORED, "z") . contains ("writeProtected"), "{}", z_editable );
  let editable : String = x_view_every_member_editable (config, tantivy) . await ?;
  is_a_fixpoint_with_its_baseline (&editable, "x", config, tantivy) . await ?;
  let y_protected : String = saves_writing (
    &with_view_request (&editable, "y", "writeProtectedView"), &editable, "x",
    config, tantivy, &[] ) . await ?;
  assert! ( member_line (&y_protected, MIRRORED, "y") . contains ("writeProtected")
            && lines_under (&y_protected, &g ("y")) . iter () . any ( |line| line . contains (&g ("yc")) ),
            "y is write-protected, yc still under it:\n{}", y_protected );
  is_a_fixpoint_with_its_baseline (&y_protected, "x", config, tantivy) . await ?;
  saves_writing ( &with_view_request (&view, "z", "(folder containers)"), &view, "x",
                  config, tantivy, &[] ) . await ?;
  Ok (( )) }

/// The folder's headline deleted with everything under it: the folder
/// is dismissed, nothing is written, and the redraw draws it no more.
async fn the_folder_deleted_whole_is_dismissed (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let saved : String = saves_writing (
    &without_subtree (&view, MIRRORED), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( ! saved . contains ("mirroredContentFolder"), "{}", saved );
  Ok (( )) }

/// The folders left alone, a save writes only its edit elsewhere: x's
/// body; x2's title, x2 a second root; T deleted from x's forks folder,
/// which hides T, as it has.
async fn edits_outside_the_folders_save_as_they_have (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view_with_x2 (config, tantivy) . await ?;
  saves_writing ( &with_x_body (&view), &view, "x", config, tantivy, &["main/x.skg"] ) . await ?;
  let view : String = x_view_with_x2 (config, tantivy) . await ?;
  saves_writing ( &with_x2_retitled (&view), &view, "x", config, tantivy, &["main/x2.skg"] ) . await ?;
  let view : String = x_view (config) ?;
  saves_writing ( &without_subtree (&view, &g ("T")), &view, "x", config, tantivy,
                  &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "T"]), "x hides T" );
  Ok (( )) }

/// x's view with the folder, then x2 as a second root, as drawn.
async fn x_view_with_x2 (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<String, Box<dyn Error>> {
  let view : String = format! ( "{}* (skg node (gnid x2) (skgRepos (nodeRepo main))) x2\n",
                                x_view (config) ? );
  Ok ( without_viewnode_ids ( &drawn (&view, "x", config, tantivy) . await ? )) }

/// 'view' with a body under x.
fn with_x_body (
  view : &str,
) -> String {
  let x : &str = view . lines () . next () . unwrap ();
  view . replacen ( x, &format! ("{}\nA body for x.", x), 1 ) }

/// 'view' with the root x2 retitled.
fn with_x2_retitled (
  view : &str,
) -> String {
  let x2 : &str = view . lines () . find ( |line| line . starts_with ("* ") && line . contains (&g ("x2")) )
    . unwrap ();
  view . replacen ( x2, &format! ("{} retitled", x2), 1 ) }

/// Stale views, the graph changed under each after it was drawn, saved
/// with an edit of x's body or of x2's title, write only that edit: a
/// mirror gained a child; another view hid y; another integrated y
/// elsewhere; another unhid w.
async fn stale_views_write_nothing_through_the_folders (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let dir = |skgrepo : &str| -> PathBuf {
    config . skgrepos . get (&SkgrepoName::from (skgrepo)) . unwrap () . path . clone () };
  let changes : Vec<(&str, Box<dyn Fn () + '_>)> = vec! [
    ( "T gained a child", Box::new ( || {
      fs::write ( dir ("other") . join ("q.skg"), "pid: q\ntitle: q\n" ) . unwrap ();
      fs::write ( dir ("other") . join ("T.skg"),
                  "pid: T\ntitle: T\ncontains:\n- y\n- z\n- w\n- q\nforks:\n- N\n" ) . unwrap (); } )),
    ( "x hides y", Box::new ( || {
      fs::write ( dir ("main") . join ("x.skg"),
                  "pid: x\ntitle: x\ncontains:\n- a\nforks:\n- N\nhides:\n- w\n- y\n" ) . unwrap (); } )),
    ( "p keeps y", Box::new ( || {
      fs::write ( dir ("private") . join ("p.skg"),
                  "pid: p\ntitle: p\ncontains:\n- v\n- y\n" ) . unwrap (); } )),
    ( "x unhides w", Box::new ( || {
      fs::write ( dir ("main") . join ("x.skg"),
                  "pid: x\ntitle: x\ncontains:\n- a\nforks:\n- N\n" ) . unwrap (); } )), ];
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  for (name, change) in &changes {
    for (edit, written) in [ ( with_x_body as fn (&str) -> String, "main/x.skg" ),
                             ( with_x2_retitled as fn (&str) -> String, "main/x2.skg" ) ] {
      restore (config, &originals) ?;
      let view : String = x_view_with_x2 (config, tantivy) . await ?;
      change ();
      let before : BTreeMap<String, String> = skg_files (config) ?;
      let response : SaveResponse = save_with_baseline (&edit (&view), &view, "x", config, tantivy) . await ?;
      assert! ( response . errors . is_empty (), "{}: {:?}", name, response . errors );
      assert_eq! ( files_changed (&before, &skg_files (config) ?), vec! [ written ],
                   "{}: what the save wrote", name );
      let hides : Vec<ID> = hides_of (config, "x") ?;
      assert! ( match *name { "x hides y"   => hides == ids (&["w", "y"]),
                              "x unhides w" => hides . is_empty (),
                              _             => hides == ids (&["w"]), },
                "{}: the other view's hides stand: {:?}", name, hides ); }}
  restore (config, &originals) ?;
  Ok (( )) }

/// Write back every file of 'originals', and remove the .skg files it
/// lacks.
fn restore (
  config    : &SkgConfig,
  originals : &BTreeMap<String, String>,
) -> Result<(), Box<dyn Error>> {
  for (name, skgrepo) in &config . skgrepos {
    for entry in fs::read_dir (&skgrepo . path) ? {
      let path : PathBuf = entry ? . path ();
      if path . extension () . is_some_and ( |extension| extension == "skg" ) {
        let key : String = format! ( "{}/{}", name, path . file_name () . unwrap () . to_string_lossy () );
        match originals . get (&key) {
          Some (text) => fs::write (&path, text) ?,
          None => fs::remove_file (&path) ?, }}}}
  Ok (( )) }

/// y editable in the folder, its file then changed on disk: a save of
/// the view, with an edit of x's body, leaves y as the graph has it,
/// with the warning, and writes only x.
async fn an_editable_member_changed_on_disk_is_left_as_the_graph_has_it (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "y", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let y_path : PathBuf = config . skgrepos . get (&SkgrepoName::from ("theirs"))
    . unwrap () . path . join ("y.skg");
  fs::write ( &y_path, "pid: y\ntitle: y\nbody: |2-\n  The body of y, changed.\ncontains:\n- yc\n" ) ?;
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_with_baseline (
    &with_x_body (&y_editable), &y_editable, "x", config, tantivy ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert! ( response . warnings . iter () . any ( |warning| warning . contains ("Left as the graph has it: y (y)") ),
            "{:?}", response . warnings );
  assert_eq! ( files_changed (&before, &skg_files (config) ?), vec! ["main/x.skg"] );
  Ok (( )) }

/// N's view with the folder, T then gaining a child: saved unchanged,
/// nothing is written.
async fn a_stale_view_of_a_foreign_note_writes_nothing (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, "\
* (skg node (gnid N) (skgRepos (nodeRepo theirs))) N
** (skg forksFolder)
** (skg mirroredContentFolder)
") ?;
  let other : PathBuf = config . skgrepos . get (&SkgrepoName::from ("other"))
    . unwrap () . path . clone ();
  fs::write ( other . join ("q.skg"), "pid: q\ntitle: q\n" ) ?;
  fs::write ( other . join ("T.skg"), "pid: T\ntitle: T\ncontains:\n- y\n- z\n- w\n- q\nforks:\n- N\n" ) ?;
  let saved : String = saves_writing (&view, &view, "N", config, tantivy, &[]) . await ?;
  assert! ( members_of (&without_viewnode_ids (&saved), MIRRORED) . contains (&"q" . to_string ()),
            "the redraw shows T's new child:\n{}", saved );
  Ok (( )) }

/// C-c s e on T, saved; then C-c s w on T, saved, which draws y and z in
/// the folder again; then the buffer undone past that redraw, to the
/// text it saved, and saved against the new baseline: refused.
async fn an_undo_past_a_redraw_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let t_editable : String = saves_writing (
    &with_view_request (&view, "T", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let asked : String = with_view_request (&t_editable, "T", "writeProtectedView");
  let t_protected : String = saves_writing (&asked, &t_editable, "x", config, tantivy, &[]) . await ?;
  assert_eq! ( members_of (&without_viewnode_ids (&t_protected), MIRRORED),
               vec! ["y", "z", "y2", "F"], "{}", t_protected );
  refused ( &asked, &t_protected, "x", config, tantivy,
            &[ "'y' left the mirrored-content folder of 'x'",
               "'z' left the mirrored-content folder of 'x'" ] ) . await ?;
  Ok (( )) }

/// A preview (skg-for-ai's 'save' without '--yes') of a buffer that
/// deletes a member is refused with the save's message.
async fn a_preview_is_refused_as_the_save_is (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let refusal : String = match save_with_baseline_ignoring_streamed_messages (
    &without_subtree (&view, &g ("z")), &view, config, tantivy, &graph,
    &Ok ( ViewforestId::ContentView ("view of x" . to_string ()) ),
    &mut empty_views_state (), false, true ) . await
  { Ok (response) => format! ("{:?}", response . errors),
    Err (error) => match error . downcast_ref::<SaveError> () {
      Some (save_error) => format_save_error_as_org (save_error),
      None => error . to_string (), }, };
  assert! ( refusal . contains ("'z' left the mirrored-content folder of 'x'"), "{}", refusal );
  Ok (( )) }
