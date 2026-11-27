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
// first the hidden subfolder, w, then F, y2, z (which contains zc) and
// y, in reverse priority order, y next to a, x's content. The
// forks-meet fixture ('tests/forks_meet.rs') gives R, whose folder
// holds f1, Z, Y, k1 and X4, owned but f1, with no hidden subfolder.

use std::collections::BTreeMap;
use std::error::Error;
use std::fs;
use std::path::PathBuf;

use crate::mirrored_content_folder::{
  FIXTURES, FORKS_MEET_FIXTURES, X_WITH_THE_FOLDER,
  lines_under, member_line, members_of, refreshed};
use crate::view_and_save_helpers::{
  content_of, contains_of, depth, drawn, files_changed, forks_of, hides_of, ids, is_a_fixpoint_with_its_baseline,
  line_containing, line_of, refusal_of, refused, save_with_baseline, saves_writing,
  skg_files, with_view_request, with_view_request_on_line};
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

/// The fragments of the three folders' headlines, with viewnode IDs or
/// without.
const MIRRORED : &str = " mirroredContentFolder)";
const HIDDEN_MIRRORED : &str = " hiddenMirroredContentFolder)";
const KEPT_ELSEWHERE : &str = " integratedMirroredContentFolder)";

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
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_folders_line_deleted_alone_without_a_hidden_subfolder_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_folders_end_meets_xs_content (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        xs_first_childs_body_falling_on_the_folder_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        xs_first_childs_child_falling_into_the_folder_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FORKS_MEET_FIXTURES),
        outline_edits_in_a_folder_without_a_hidden_subfolder_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        typing_and_editing_in_the_folder_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        requests_on_a_member_that_write_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        changes_in_the_hidden_subfolder_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        changes_in_the_kept_elsewhere_subfolder_are_refused (&s . config, &mut s . tantivy) . await);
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
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_forks_folder_member_made_editable_by_its_line_beside_the_folder_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FORKS_MEET_FIXTURES),
        a_member_moved_under_r_and_made_editable_by_its_line_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_moved_under_x_and_made_editable_by_its_line_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        an_editable_member_whose_subtree_holds_another_member_moves_under_x (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_direct_member_deleted_while_it_stands_deeper_in_the_folder_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_whose_node_vanished_since_the_draw_is_not_integrated (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        every_view_of_the_folder_saved_unchanged_writes_nothing (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FORKS_MEET_FIXTURES),
        the_view_of_r_saved_unchanged_writes_nothing (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_forks_folder_member_asked_editable_is_drawn_with_its_content (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FORKS_MEET_FIXTURES),
        an_occurrence_made_editable_by_its_line_is_found_by_its_viewnode_id (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_second_x_made_editable_by_its_line_takes_no_member (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_moved_under_x_but_changed_is_not_integrated (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_write_protected_member_with_children_moves_under_x (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        refusals_under_a_note_not_yours_say_what_works_there (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        refusals_under_a_write_protected_x_send_the_member_to_an_editable_one (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_hide_advice_names_the_mirror_and_whether_x_would_fork_it (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_node_moved_from_its_other_place_is_not_said_to_come_from_the_folder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_stale_refusal_names_only_what_changed (&s . config, &mut s . tantivy) . await);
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

/// The folder of the skgrepo 'skgrepo' of the fixture.
fn skgrepo_dir (
  config  : &SkgConfig,
  skgrepo : &str,
) -> PathBuf {
  config . skgrepos . get (&SkgrepoName::from (skgrepo)) . unwrap () . path . clone () }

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
/// hides w alone; the redrawn folder holds F, y2 and z; y stands under
/// x write-protected, its file 'y_file'.
fn integrated_y (
  config : &SkgConfig,
  saved  : &str,
  y_file : &str,
) -> Result<(), Box<dyn Error>> {
  let saved : String = without_viewnode_ids (saved);
  assert_eq! ( contains_of (config, "x") ?, ids (&["a", "y"]) );
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]), "nothing is hidden" );
  assert_eq! ( members_of (&saved, MIRRORED), vec! ["F", "y2", "z"], "{}", saved );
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

/// In R's view, which draws no hidden subfolder, X4, the last member,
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
    &line_outdented (&base, &g ("X4")), &base, "R", config, tantivy,
    &["main/R.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "R") ?, ids (&["X4", "X1", "X2", "X3"]) );
  assert_eq! ( members_of (&without_viewnode_ids (&saved), MIRRORED),
               vec! ["f1", "Z", "Y", "k1"], "{}", saved );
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
  assert_eq! ( members_of (&view, MIRRORED), vec! ["F", "y2", "a"], "{}", view );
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
/// write-protected): the advice names T, the mirror holding z, which x
/// would come to fork. A member detached (C-c s t).
async fn deletions_and_detaching_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &without_subtree (&view, &g ("z")), &view, "x", config, tantivy,
            &[ "'z' left the mirrored-content folder of 'x'",
               "To integrate 'z', move it directly under 'x'",
               "To hide 'z', open 'T', a mirror holding it, in the forks folder (C-c s e; in skg-for-ai, the word 'editable') and delete 'z' there. Since 'x' does not fork 'T', that save will also make 'x' fork it." ] ) . await ?;
  refused ( &with_line_changed ( &view, &g ("z"),
                                 &|line : &str| line . replacen (" writeProtected", " noClaim writeProtected", 1) ),
            &view, "x", config, tantivy,
            &[ "'z' in the mirrored-content folder of 'x' was detached ('noClaim'), but nothing in that folder belongs to a list a save reads, so nothing there can be detached: undo it." ] ) . await ?;
  Ok (( )) }

/// Outline edits in x's view that move headlines the user did not
/// touch: z demoted under y2, write-protected and then editable; z
/// outdented, y, the last member, falling under it, which rule B
/// refuses; an editable member's line deleted alone, its child falling
/// under the member above (T1); the folder's line deleted alone, the
/// hidden subfolder, first in it, falling into the forks folder; the
/// hidden subfolder's line deleted alone, w then two levels below the
/// folder's headline, which the parse refuses; the folder's headline
/// outdented with what stands under it, x's content falling into it
/// (T4).
async fn outline_edits_that_move_more_than_one_headline_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &shifted_in_place (&view, &g ("z"), 1), &view, "x", config, tantivy,
            &[ "'z' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &line_outdented (&view, &g ("z")), &view, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and now stands under 'z'" ] ) . await ?;
  the_subfolders_outside_their_folder_are_refused (
    &without_line (&view, MIRRORED), &view, config, tantivy ) . await ?;
  refused ( &without_line (&view, HIDDEN_MIRRORED), &view, "x", config, tantivy,
            &[ LEVEL_JUMP ] ) . await ?;
  refused ( &shifted_in_place (&view, MIRRORED, -1), &view, "x", config, tantivy,
            &[ "MirroredContentFolder must have an Occurrence parent" ] ) . await ?;
  let editable : String = x_view_every_member_editable (config, tantivy) . await ?;
  refused ( &shifted_in_place (&editable, &g ("z"), 1), &editable, "x", config, tantivy,
            &[ "'z' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &without_line (&editable, &g ("z")), &editable, "x", config, tantivy,
            &[ "'zc' was not drawn in the mirrored-content folder of 'x'",
               "'z' left the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &without_line (&editable, HIDDEN_MIRRORED), &editable, "x", config, tantivy,
            &[ LEVEL_JUMP ] ) . await ?;
  Ok (( )) }

/// What the parse says of a headline more than one level below the
/// one above it.
const LEVEL_JUMP : &str = "Node \"w\" at level 4 jumps too far between levels";

/// Where x hides nothing (w unhidden in the test's copy of the
/// fixture), no hidden subfolder stands, and w, which T contains,
/// stands first among the novel members. The folder's line deleted
/// alone: the folder of what the user keeps elsewhere (v, which p
/// keeps), now first, falls into the forks folder, refused by the
/// structural check. Where p keeps nothing either, no subfolder
/// stands, and v is novel: the folder's members fall into the forks
/// folder, refused by rule B.
async fn the_folders_line_deleted_alone_without_a_hidden_subfolder_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  fs::write ( skgrepo_dir (config, "main") . join ("x.skg"),
              "pid: x\ntitle: x\ncontains:\n- a\nforks:\n- N\n" ) ?;
  let view : String = x_view (config) ?;
  assert! ( ! view . contains ("hiddenMirroredContentFolder")
            && lines_under (&view, MIRRORED) [0] . contains (KEPT_ELSEWHERE)
            && members_of (&view, MIRRORED) == vec! ["w", "F", "y2", "z", "y"],
            "{}", view );
  refused ( &without_line (&view, MIRRORED), &view, "x", config, tantivy,
            &[ "The folder \"☮ Its mirrors contain these, and you keep them elsewhere.\" no longer stands in the mirrored-content folder" ] ) . await ?;
  fs::write ( skgrepo_dir (config, "private") . join ("p.skg"), "pid: p\ntitle: p\n" ) ?;
  let view : String = x_view (config) ?;
  assert! ( ! view . contains ("hiddenMirroredContentFolder")
            && ! view . contains (KEPT_ELSEWHERE)
            && members_of (&view, MIRRORED) == vec! ["w", "F", "y2", "v", "z", "y"],
            "{}", view );
  refused ( &without_line (&view, MIRRORED), &view, "x", config, tantivy,
            &[ "'w' came from the mirrored-content folder of 'x' and now stands in a forksFolder under 'x'",
               "'y' came from the mirrored-content folder of 'x' and now stands in a forksFolder under 'x'" ] ) . await ?;
  Ok (( )) }

/// The folder ends where x's content begins (subfolders first), so its
/// last line and x's first child meet. With the hidden subfolder
/// standing: a, x's first child, demoted into the folder, is refused;
/// y, the last novel member, outdented alone is integrated, x
/// containing it first.
async fn the_folders_end_meets_xs_content (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  refused ( &shifted_in_place (&view, &g ("a"), 1), &view, "x", config, tantivy,
            &[ "'a' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  let saved : String = saves_writing (
    &line_outdented (&view, &g ("y")), &view, "x", config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "x") ?, ids (&["y", "a"]) );
  assert_eq! ( members_of (&without_viewnode_ids (&saved), MIRRORED), vec! ["F", "y2", "z"],
               "{}", saved );
  Ok (( )) }

/// a, x's first child, given a body (in the test's copy of the
/// fixture); its line deleted alone, the body falls on y, the folder's
/// last line, which the folder drew write-protected with no body:
/// refused, nothing written, by the check of write-protected
/// occurrences, which runs before the folders' own and names y.
async fn xs_first_childs_body_falling_on_the_folder_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  fs::write ( skgrepo_dir (config, "theirs") . join ("a.skg"),
              "pid: a\ntitle: a\nbody: |2-\n  The body of a.\n" ) ?;
  let view : String = x_view (config) ?;
  assert! ( view . contains ("The body of a."), "{}", view );
  refused ( &without_line (&view, &g ("a")), &view, "x", config, tantivy,
            &[ "Write-protected occurrence differs from the graph:\n- ID: y",
               "Differences: added body text" ] ) . await ?;
  Ok (( )) }

/// a, x's first child, given a child ac (in the test's copy of the
/// fixture); its line deleted alone, ac falls into the folder, after y:
/// refused, nothing written.
async fn xs_first_childs_child_falling_into_the_folder_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  fs::write ( skgrepo_dir (config, "theirs") . join ("ac.skg"), "pid: ac\ntitle: ac\n" ) ?;
  fs::write ( skgrepo_dir (config, "theirs") . join ("a.skg"),
              "pid: a\ntitle: a\ncontains:\n- ac\n" ) ?;
  let view : String = x_view (config) ?;
  assert! ( content_of (&view, "a") . iter () . any ( |line| line . contains (&g ("ac")) ),
            "{}", view );
  refused ( &without_line (&view, &g ("a")), &view, "x", config, tantivy,
            &[ "'ac' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  Ok (( )) }

/// The same edits where no hidden subfolder is drawn, in R's view: Y
/// outdented, k1 and X4 falling under it; the folder's line deleted
/// alone, its members falling into the forks folder, or into a
/// containers folder standing above it.
async fn outline_edits_in_a_folder_without_a_hidden_subfolder_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, R_WITH_THE_FOLDER) ?;
  refused ( &line_outdented (&view, &g ("Y")), &view, "R", config, tantivy,
            &[ "'k1' came from the mirrored-content folder of 'R' and now stands under 'Y'",
               "'X4' came from the mirrored-content folder of 'R' and now stands under 'Y'",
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
/// edited; the 'writeProtected' mark removed from a member (C-c v m),
/// which is named for that alone.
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
            &[ "'z' was drawn write-protected and is editable here",
               "ask for an editable view instead (C-c s e; in skg-for-ai, the word 'editable')" ] ) . await ?;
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

/// The folder of mirrored content the user keeps elsewhere is a
/// display: v, which it lists (p keeps it), deleted; moved directly
/// under x, under a, into the hidden subfolder, among the novel
/// members; its title changed (the write-protected check refuses it
/// first); its containers folder deleted; a relRepo request on it; the subfolder
/// deleted with v while the folder stands; the subfolder's line
/// deleted alone, v falling into the hidden subfolder above. Each
/// refused, nothing written. Unfolding v, and asking for its
/// containers folder (C-c l c), only draw: saved, nothing is written.
async fn changes_in_the_kept_elsewhere_subfolder_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let kept : &str = "the folder of the mirrored content of 'x' you keep elsewhere";
  let only_shows : &str = "That folder only shows where you keep what its mirrors contain; nothing in it is saved. Change it where you keep it.";
  refused ( &without_subtree (&view, &g ("v")), &view, "x", config, tantivy,
            &[ &format! ("'v' left {}", kept), only_shows ] ) . await ?;
  refused ( &moved_under (&view, &g ("v"), &g ("x")), &view, "x", config, tantivy,
            &[ &format! ("'v' came from {} and now stands under 'x'", kept),
               "Nothing may move out of that folder.", only_shows ] ) . await ?;
  refused ( &moved_under (&view, &g ("v"), &g ("a")), &view, "x", config, tantivy,
            &[ &format! ("'v' came from {} and now stands under 'a'", kept) ] ) . await ?;
  refused ( &moved_under (&view, &g ("v"), HIDDEN_MIRRORED), &view, "x", config, tantivy,
            &[ "'v' was not drawn in the folder of mirrored content 'x' hides" ] ) . await ?;
  refused ( &moved_under (&view, &g ("v"), MIRRORED), &view, "x", config, tantivy,
            &[ "'v' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &with_line_changed ( &view, &g ("v"), &|line : &str| format! ("{} again", line) ),
            &view, "x", config, tantivy,
            &[ "Write-protected occurrence differs from the graph" ] ) . await ?;
  refused ( &without_subtree (&view, "(skg containerFolder)"), &view, "x", config, tantivy,
            &[ &format! ("'v' in {} was changed.", kept), only_shows ] ) . await ?;
  refused ( &with_line_changed (
              &view, &g ("v"),
              &|line : &str| line . replacen ("(skgRepos (nodeRepo other))",
                                              "(skgRepos (nodeRepo other)) (editRequest (relRepo main))", 1) ),
            &view, "x", config, tantivy, &[] ) . await ?;
  refused ( &without_subtree (&view, KEPT_ELSEWHERE), &view, "x", config, tantivy,
            &[ &format! ("{} is drawn again at every save; it cannot be dismissed apart from the mirrored-content folder",
                         capitalize_first (kept)) ] ) . await ?;
  refused ( &without_line (&view, KEPT_ELSEWHERE), &view, "x", config, tantivy,
            &[ "'v' was not drawn in the folder of mirrored content 'x' hides",
               &format! ("{} is drawn again at every save", capitalize_first (kept)) ] ) . await ?;
  let unfolded : String = with_line_changed (
    &view, &g ("v"), &|line : &str| line . replacen ("(skg folded node", "(skg node", 1) );
  assert! ( unfolded != view, "{}", unfolded );
  saves_writing (&unfolded, &view, "x", config, tantivy, &[]) . await ?;
  let containers_asked : String = saves_writing (
    &with_view_request (&view, "v", "(folder containers)"), &view, "x", config, tantivy, &[] ) . await ?;
  assert_eq! ( members_of (&without_viewnode_ids (&containers_asked), KEPT_ELSEWHERE), vec! ["v"],
               "{}", containers_asked );
  Ok (( )) }

/// 'text' with its first letter in capitals.
fn capitalize_first (
  text : &str,
) -> String {
  let mut chars : std::str::Chars = text . chars ();
  match chars . next () {
    Some (first) => first . to_uppercase () . chain (chars) . collect (),
    None => String::new (), }}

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
  assert! ( members_of (&view, MIRRORED) == vec! ["F", "y2", "z", "y"]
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

/// The members reordered (F moved last); the hidden subfolder moved
/// last: each is redrawn as the view was. Every member folded, then
/// unfolded again: the folds are kept, and nothing is written.
async fn what_only_draws_passes (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let reordered : String = moved_under (&view, &g ("F"), MIRRORED);
  assert! ( members_of (&reordered, MIRRORED) . last () == Some (&"F" . to_string ()), "{}", reordered );
  let hidden_last : String = with_text_after_subtree (
    &without_subtree (&view, HIDDEN_MIRRORED), &g ("y"), &subtree_text (&view, HIDDEN_MIRRORED) );
  assert! ( lines_under (&hidden_last, MIRRORED) . last () . is_some_and (
              |line| line . contains (&g ("w")) ), "{}", hidden_last );
  let folded : String = view . lines ()
    . map ( |line| if depth (line) == 3 && line . contains ("(skg node") && lines_under (&view, MIRRORED) . contains (&line)
                   { format! ("{}\n", line . replacen ("(skg node", "(skg folded node", 1)) }
                   else { format! ("{}\n", line) } )
    . collect ();
  assert! ( folded . contains ("folded node (gnid z)"), "{}", folded );
  for buffer in [ reordered, hidden_last ] {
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
  // y2, editable before y, draws y in its own forks folder: the
  // request goes on the member's line.
  let y_protected : String = saves_writing (
    &with_view_request_on_line (&editable, member_line (&editable, MIRRORED, "y"), "writeProtectedView"),
    &editable, "x", config, tantivy, &[] ) . await ?;
  assert! ( member_line (&y_protected, MIRRORED, "y") . contains ("writeProtected")
            && lines_under (&y_protected, member_line (&y_protected, MIRRORED, "y")) . iter ()
               . any ( |line| line . contains (&g ("yc")) ),
            "y is write-protected, yc still under it:\n{}", y_protected );
  is_a_fixpoint_with_its_baseline (&y_protected, "x", config, tantivy) . await ?;
  saves_writing ( &with_view_request (&view, "z", "(folder containers)"), &view, "x",
                  config, tantivy, &[] ) . await ?;
  Ok (( )) }

/// The folder's headline deleted with everything under it: the folder
/// is dismissed, nothing is written, and the redraw draws it no more.
/// The forks folder beside it, whose members it drew bare, is drawn
/// afresh, as in a view that never held the folder (F3 of the final
/// review): each member editable, with what it shows under it. Asked
/// for again (C-c l u), the folder lists the members' content again.
async fn the_folder_deleted_whole_is_dismissed (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let saved : String = saves_writing (
    &without_subtree (&view, MIRRORED), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( ! saved . contains ("mirroredContentFolder"), "{}", saved );
  let saved : String = without_viewnode_ids (&saved);
  let without_the_folder : String = refreshed (config, "\
* (skg node (gnid x) (skgRepos (nodeRepo main))) x
** (skg forksFolder)
") ?;
  assert_eq! ( saved, without_the_folder, "the forks folder is drawn as if the folder never stood" );
  for member in ["N", "T", "U"] {
    assert! ( ! member_line (&saved, "(skg forksFolder)", member) . contains ("writeProtected"),
              "{}:\n{}", member, saved ); }
  assert! ( lines_under (&saved, &g ("T")) . iter () . any ( |line| line . contains (&g ("z")) ),
            "z stands under T again:\n{}", saved );
  is_a_fixpoint_with_its_baseline (&saved, "x", config, tantivy) . await ?;
  let asked_again : String = saves_writing (
    &with_view_request (&saved, "x", "(folder mirroredContent)"), &saved, "x",
    config, tantivy, &[] ) . await ?;
  assert_eq! ( without_viewnode_ids (&asked_again), view, "the folder is drawn again as it was" );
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
  let dir = |skgrepo : &str| -> PathBuf { skgrepo_dir (config, skgrepo) };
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
  let y_path : PathBuf = skgrepo_dir (config, "theirs") . join ("y.skg");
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
  let other : PathBuf = skgrepo_dir (config, "other");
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
               vec! ["F", "y2", "z", "y"], "{}", t_protected );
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

//
// Repairs after the review of slice 2
// ('TODO/flat-fork-view/5_review_of_slice_2.org')
//

/// What the refusal of a headline made editable by its line says.
fn made_editable (
  title : &str,
) -> String {
  format! ( "'{}' was drawn write-protected and is editable here", title ) }

/// Every view the fixtures draw with the folder, saved unchanged,
/// carrying itself as its baseline: nothing is written. x's view
/// without viewnode IDs and with them; R's, T's and N's; x's with y
/// editable, with every member editable, and with T editable in the
/// forks folder; the folder under a write-protected x, in N's view.
async fn every_view_of_the_folder_saved_unchanged_writes_nothing (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let x_view : String = x_view (config) ?;
  let mut views : Vec<(String, &str)> = vec! [
    ( x_view . clone (), "x" ),
    ( drawn (&x_view, "x", config, tantivy) . await ?, "x" ),
    ( refreshed (config, "\
* (skg node (gnid T) (skgRepos (nodeRepo other))) T
** (skg forksFolder)
** (skg mirroredContentFolder)
") ?, "T" ),
    ( refreshed (config, "\
* (skg node (gnid N) (skgRepos (nodeRepo theirs))) N
** (skg forksFolder)
** (skg mirroredContentFolder)
") ?, "N" ),
    ( x_view_every_member_editable (config, tantivy) . await ?, "x" ), ];
  for member in ["y", "T"] {
    views . push (( saves_writing ( &with_view_request (&x_view, member, "editableView"),
                                    &x_view, "x", config, tantivy, &[] ) . await ?, "x" )); }
  views . push (( the_folder_under_a_write_protected_x (config, tantivy) . await ?, "N" ));
  for (view, root) in &views {
    saves_writing (view, view, root, config, tantivy, &[]) . await ?; }
  Ok (( )) }

/// In R's view, the forks-meet fixture: saved unchanged, nothing is
/// written.
async fn the_view_of_r_saved_unchanged_writes_nothing (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, R_WITH_THE_FOLDER) ?;
  saves_writing (&view, &view, "R", config, tantivy, &[]) . await ?;
  let drawn_view : String = drawn (&view, "R", config, tantivy) . await ?;
  saves_writing (&drawn_view, &drawn_view, "R", config, tantivy, &[]) . await ?;
  Ok (( )) }

/// N's view, the folder drawn under x, write-protected in N's forks
/// folder, and x a second root, editable: as the server sends it.
async fn the_folder_under_a_write_protected_x (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<String, Box<dyn Error>> {
  let n_view : String = refreshed (config, "\
* (skg node (gnid N) (skgRepos (nodeRepo theirs))) N
** (skg forksFolder)
") ?;
  let n_view : String = without_viewnode_ids ( &drawn (
    &with_view_request (&n_view, "x", "writeProtectedView"), "N", config, tantivy ) . await ? );
  let x_member : &str = line_containing (&n_view, &g ("x"));
  drawn ( &format! (
    "{}* (skg node (gnid x) (skgRepos (nodeRepo main))) x\n",
    n_view . replacen ( x_member, &format! ("{}\n**** (skg mirroredContentFolder)", x_member), 1 )),
    "N", config, tantivy ) . await }

/// C-c s e on T, a member of x's forks folder beside the folder (the
/// request, not the mark): T is drawn editable, its content under it,
/// and the folder no longer lists what T now shows; saved unchanged,
/// nothing is written.
async fn a_forks_folder_member_asked_editable_is_drawn_with_its_content (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let t_editable : String = saves_writing (
    &with_view_request (&view, "T", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( ! line_of (&t_editable, "T") . contains ("writeProtected"), "{}", t_editable );
  let under_t : Vec<&str> = lines_under (&t_editable, &g ("T"));
  assert! ( ["y", "z"] . iter () . all ( |shown|
              under_t . iter () . any ( |line| line . contains (&g (shown)) )),
            "T's content stands under it:\n{}", t_editable );
  assert_eq! ( members_of (&without_viewnode_ids (&t_editable), MIRRORED), vec! ["F", "y2"],
               "{}", t_editable );
  saves_writing (&t_editable, &t_editable, "x", config, tantivy, &[]) . await ?;
  Ok (( )) }

/// R1. Beside the folder every member of x's forks folder is drawn
/// write-protected. T's 'writeProtected' mark removed (C-c v m) would
/// read it as an editable member as such showing nothing: x would hide
/// all T showed (y, z) and fork T. Refused, as a view drawn by the
/// server, with viewnode IDs, refuses it too.
async fn a_forks_folder_member_made_editable_by_its_line_beside_the_folder_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  for base in [ view . clone (), drawn (&view, "x", config, tantivy) . await ? ] {
    let t_line : &str = base . lines ()
      . find ( |line| line . contains (&g ("T")) && line . contains ("noClaim") ) . unwrap ();
    assert! ( t_line . contains ("writeProtected"), "T is drawn write-protected:\n{}", base );
    let flipped : String = base . replacen ( t_line, &t_line . replacen (" writeProtected", "", 1), 1 );
    refused ( &flipped, &base, "x", config, tantivy,
              &[ &made_editable ("T"), "(C-c s e; in skg-for-ai, the word 'editable')" ] ) . await ?; }
  Ok (( )) }

/// The same mark removed from a note the view also draws editable
/// elsewhere: in R's view, C-c s e on T in the forks folder draws X1
/// under T write-protected (R holds the editable X1). X1 deleted under
/// R and made editable by its line under T: the viewnode ID names the
/// occurrence the baseline drew write-protected. Refused.
async fn an_occurrence_made_editable_by_its_line_is_found_by_its_viewnode_id (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = drawn ( &refreshed (config, R_WITH_THE_FOLDER) ?, "R", config, tantivy ) . await ?;
  let t_line : &str = line_of (&view, "T");
  let t_editable : String = saves_writing (
    &with_view_request_on_line (&view, t_line, "editableView"), &view, "R", config, tantivy, &[] ) . await ?;
  let x1_under_t : &str = lines_under (&t_editable, &g ("T")) . into_iter ()
    . find ( |line| line . contains (&g ("X1")) ) . unwrap ();
  assert! ( x1_under_t . contains ("writeProtected"), "{}", t_editable );
  let x1_under_r : &str = t_editable . lines ()
    . find ( |line| line . starts_with ("** ") && line . contains (&g ("X1")) ) . unwrap ();
  assert! ( ! x1_under_r . contains ("writeProtected"), "{}", t_editable );
  let changed : String = t_editable
    . replacen ( x1_under_t, &x1_under_t . replacen (" writeProtected", "", 1), 1 )
    . replacen ( &format! ("{}\n", x1_under_r), "", 1 );
  refused ( &changed, &t_editable, "R", config, tantivy, &[ &made_editable ("X1") ] ) . await ?;
  Ok (( )) }

/// The folder under a write-protected x (as on a search hit), a second
/// occurrence of x elsewhere in the view, write-protected too; that
/// second x made editable by its line and y moved under it. The save
/// would set x's contents to y alone. Refused.
async fn a_second_x_made_editable_by_its_line_takes_no_member (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = the_folder_under_a_write_protected_x (config, tantivy) . await ?;
  let x_root : &str = view . lines ()
    . find ( |line| line . starts_with ("* ") && line . contains (&g ("x")) ) . unwrap ();
  let both_protected : String = saves_writing (
    &with_view_request_on_line (&view, x_root, "writeProtectedView"), &view, "N",
    config, tantivy, &[] ) . await ?;
  let x_root : &str = both_protected . lines ()
    . find ( |line| line . starts_with ("* ") && line . contains (&g ("x")) ) . unwrap ();
  assert! ( x_root . contains ("writeProtected")
            && members_of (&both_protected, MIRRORED) == vec! ["F", "y2", "z", "y"],
            "both occurrences of x are write-protected, the folder under one:\n{}", both_protected );
  let unmarked : String = both_protected . replacen (
    x_root, &x_root . replacen (" writeProtected", "", 1), 1 );
  refused ( &moved_under (&unmarked, &g ("y"), &x_root . replacen (" writeProtected", "", 1)),
            &both_protected, "N", config, tantivy, &[ &made_editable ("x") ] ) . await ?;
  assert_eq! ( contains_of (config, "x") ?, ids (&["a"]) );
  Ok (( )) }

/// R2, owned. Y, with a body and content, moved directly under R (the
/// gesture) and its 'writeProtected' mark removed there would rewrite
/// Y with no body and no content. Refused.
async fn a_member_moved_under_r_and_made_editable_by_its_line_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  fs::write ( skgrepo_dir (config, "main") . join ("Yc.skg"), "pid: Yc\ntitle: Yc\n" ) ?;
  fs::write ( skgrepo_dir (config, "main") . join ("Y.skg"),
              "pid: Y\ntitle: Y\nbody: |2-\n  The body of Y.\ncontains:\n- Yc\n" ) ?;
  let view : String = refreshed (config, R_WITH_THE_FOLDER) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"Y" . to_string ()), "{}", view );
  let moved : String = with_line_changed (
    &moved_under (&view, &g ("Y"), &g ("R")), &g ("Y"),
    &|line : &str| line . replacen (" writeProtected", "", 1) );
  let refusal : String = refused ( &moved, &view, "R", config, tantivy, &[ &made_editable ("Y") ] ) . await ?;
  assert! ( ! refusal . contains ("came from"), "named for its mark alone:\n{}", refusal );
  Ok (( )) }

/// R2, foreign. The same edit of y in x's view would clone y as a note
/// with no body that hides yc, x containing the clone. Refused.
async fn a_member_moved_under_x_and_made_editable_by_its_line_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let moved : String = with_line_changed (
    &moved_under (&view, &g ("y"), &g ("x")), &g ("y"),
    &|line : &str| line . replacen (" writeProtected", "", 1) );
  refused (&moved, &view, "x", config, tantivy, &[ &made_editable ("y") ]) . await ?;
  Ok (( )) }

/// The gesture moves a member as the folder drew it. y, editable after
/// C-c s e, moved directly under x and retitled in the same save; z
/// moved there with 'noClaim': neither is integrated, and the refusal
/// says to move it as drawn and edit it in a later save.
async fn a_member_moved_under_x_but_changed_is_not_integrated (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "y", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let not_as_drawn = |title : &str| -> String { format! (
    "'{}' came from the mirrored-content folder of 'x' and stands directly under 'x', but not as the folder drew it", title ) };
  refused ( &with_line_changed ( &moved_under (&y_editable, &g ("y"), &g ("x")), &g ("y"),
                                 &|line : &str| format! ("{} retitled", line) ),
            &y_editable, "x", config, tantivy,
            &[ &not_as_drawn ("y"), "then edit it there in a later save" ] ) . await ?;
  refused ( &with_line_changed ( &moved_under (&view, &g ("z"), &g ("x")), &g ("z"),
                                 &|line : &str| line . replacen (" writeProtected", " noClaim writeProtected", 1) ),
            &view, "x", config, tantivy, &[ &not_as_drawn ("z") ] ) . await ?;
  Ok (( )) }

/// R3. C-c s e on y draws y's forks folder (y2 forks y, and y2 is a
/// member too) and yc. y moved with all of that directly under x is the
/// one gesture: x contains y, y's file unchanged. And after C-c s w on
/// y, its children staying under it, the same move writes only x.
async fn an_editable_member_whose_subtree_holds_another_member_moves_under_x (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "y", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( lines_under (&y_editable, &g ("y")) . iter () . any ( |line| line . contains (&g ("y2")) ),
            "y2 stands under the editable y:\n{}", y_editable );
  let y_file : String = file_of (config, "theirs", "y") ?;
  let saved : String = saves_writing (
    &moved_under (&y_editable, &g ("y"), &g ("x")), &y_editable, "x",
    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "x") ?, ids (&["a", "y"]) );
  assert_eq! ( file_of (config, "theirs", "y") ?, y_file );
  is_a_fixpoint_with_its_baseline (&saved, "x", config, tantivy) . await ?;
  Ok (( )) }

/// After C-c s e and then C-c s w on y, y is write-protected with its
/// children still under it; moved with them directly under x, it is
/// integrated, and only x is written.
async fn a_write_protected_member_with_children_moves_under_x (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "y", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let y_protected : String = saves_writing (
    &with_view_request (&y_editable, "y", "writeProtectedView"), &y_editable, "x",
    config, tantivy, &[] ) . await ?;
  assert! ( member_line (&y_protected, MIRRORED, "y") . contains ("writeProtected")
            && lines_under (&y_protected, &g ("y")) . iter () . any ( |line| line . contains (&g ("y2")) ),
            "y is write-protected, y2 still under it:\n{}", y_protected );
  saves_writing ( &moved_under (&y_protected, &g ("y"), &g ("x")), &y_protected, "x",
                  config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "x") ?, ids (&["a", "y"]) );
  Ok (( )) }

/// R4. T contains yc too, so yc is a member, and stands under the
/// editable y as well. yc's line directly in the folder deleted is a
/// deletion there, refused, though yc still stands deeper; moved deeper
/// instead (under z), it is named where it now stands.
async fn a_direct_member_deleted_while_it_stands_deeper_in_the_folder_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  fs::write ( skgrepo_dir (config, "other") . join ("T.skg"),
              "pid: T\ntitle: T\ncontains:\n- y\n- z\n- w\n- yc\nforks:\n- N\n" ) ?;
  let view : String = x_view (config) ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "y", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let direct_yc : &str = member_line (&y_editable, MIRRORED, "yc");
  let deleted : String = y_editable . lines () . filter ( |line| *line != direct_yc )
    . map ( |line| format! ("{}\n", line) ) . collect ();
  refused ( &deleted, &y_editable, "x", config, tantivy,
            &[ "'yc' left the mirrored-content folder of 'x'" ] ) . await ?;
  let refusal : String = refused (
    &moved_under (&y_editable, direct_yc, &member_line (&y_editable, MIRRORED, "z") . to_string ()),
    &y_editable, "x", config, tantivy,
    &[ "'yc' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  assert! ( ! refusal . contains ("'yc' left"), "{}", refusal );
  Ok (( )) }

/// R5. y's file is gone from disk after the view was drawn (a pull
/// removed it): the unchanged save passes; y moved directly under x
/// would write 'y' into x's contains, a node the graph lacks (D29).
/// Refused, saying the view is stale.
async fn a_member_whose_node_vanished_since_the_draw_is_not_integrated (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  fs::remove_file ( skgrepo_dir (config, "theirs") . join ("y.skg") ) ?;
  saves_writing (&view, &view, "x", config, tantivy, &[]) . await ?;
  refused ( &moved_under (&view, &g ("y"), &g ("x")), &view, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and stands directly under 'x', but its note is gone from the graph",
               "This view is stale" ] ) . await ?;
  Ok (( )) }


//
// Repairs after the final review
// ('TODO/flat-fork-view/6_final_review.org')
//

/// F6. The folder's headline deleted alone leaves its two subfolders,
/// first in it, outside it: one refusal for each, naming it by its
/// label, saying what happened and what to do, and nothing of the forks
/// folder they fell into.
async fn the_subfolders_outside_their_folder_are_refused (
  buf     : &str,
  view    : &str,
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let refusal : String = refused (
    buf, view, "x", config, tantivy,
    &[ "The folder \"b hides these, which its mirrors contain.\" no longer stands in the mirrored-content folder, \"Its mirrors contain these.\": that folder's headline was deleted alone, and the headlines under it fell under the headline above, or this folder was moved out of it",
       "Undo that. To dismiss the mirrored-content folder, delete its headline with everything under it; to integrate a member, move it, with everything under it, directly under the note the folder stands under.",
       "*** b hides these, which its mirrors contain.",
       "The folder \"☮ Its mirrors contain these, and you keep them elsewhere.\" no longer stands in the mirrored-content folder, \"Its mirrors contain these.\": that folder's headline was deleted alone",
       "Undo that. To dismiss the mirrored-content folder, delete its headline with everything under it; what this folder lists you change where you keep it.",
       "*** ☮ Its mirrors contain these, and you keep them elsewhere." ] ) . await ?;
  assert! ( ! refusal . contains ("Error 3") && ! refusal . contains ("(untitled)"),
            "two errors, naming the two subfolders:\n{}", refusal );
  Ok (( )) }

/// F2. Under N, foreign and forked by x: nothing there integrates or
/// hides a member (deleted, or edited after C-c s e), and the refusal
/// says to do it in x. Under T,
/// foreign and forked by no note of the user's: integrating forks T,
/// and nothing hides it.
async fn refusals_under_a_note_not_yours_say_what_works_there (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let n_view : String = refreshed (config, "\
* (skg node (gnid N) (skgRepos (nodeRepo theirs))) N
** (skg forksFolder)
** (skg mirroredContentFolder)
") ?;
  let refusal : String = refused (
    &without_subtree (&n_view, &g ("z")), &n_view, "N", config, tantivy,
    &[ "'z' left the mirrored-content folder of 'N'. The save does not read deletions there yet. 'N' is not yours, and your note 'x' forks it, so nothing here can integrate 'z' or hide it: open 'x' and do it there. To dismiss the folder, delete its headline with everything under it." ] ) . await ?;
  assert! ( ! refusal . contains ("To hide") && ! refusal . contains ("To integrate"), "{}", refusal );
  let z_editable : String = saves_writing (
    &with_view_request (&n_view, "z", "editableView"), &n_view, "N", config, tantivy, &[] ) . await ?;
  refused ( &with_line_changed ( &z_editable, &g ("z"), &|line : &str| format! ("{} retitled", line) ),
            &z_editable, "N", config, tantivy,
            &[ "'z' in the mirrored-content folder of 'N' was changed; edits there are not saved. 'N' is not yours, and your note 'x' forks it, so nothing here can integrate 'z': open 'x' and do it there." ] ) . await ?;
  let t_view : String = refreshed (config, "\
* (skg node (gnid T) (skgRepos (nodeRepo other))) T
** (skg forksFolder)
** (skg mirroredContentFolder)
") ?;
  refused ( &without_subtree (&t_view, &g ("y2")), &t_view, "T", config, tantivy,
            &[ "To integrate 'y2', move it directly under 'T'. Since 'T' is not yours, that save will ask to fork it, and your fork will contain 'y2'.",
               "Since 'T' is not yours, nothing can hide 'y2' from it." ] ) . await ?;
  Ok (( )) }

/// F2. The folder under a write-protected x, in N's forks folder (as on
/// a search hit). With no editable x in the buffer, a member deleted is
/// sent to x's own view, and one moved directly under the
/// write-protected x is told so rather than told to move there. With
/// an editable x elsewhere in the buffer, it is sent there.
async fn refusals_under_a_write_protected_x_send_the_member_to_an_editable_one (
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
  let view : String = drawn (
    &n_view . replacen ( x_member, &format! ("{}\n**** (skg mirroredContentFolder)", x_member), 1 ),
    "N", config, tantivy ) . await ?;
  refused ( &without_subtree (&view, &g ("y")), &view, "N", config, tantivy,
            &[ "To integrate 'y', open the view of 'x' (C-c g RET on it; in skg-for-ai, 'view') and move it there directly under 'x'; this occurrence of 'x' is write-protected.",
               "To hide 'y', open the view of 'x' (C-c g RET on it; in skg-for-ai, 'view') and delete it there under a mirror holding it" ] ) . await ?;
  let refusal : String = refused (
    &moved_under (&view, &g ("y"), line_containing (&view, &g ("x"))), &view, "N", config, tantivy,
    &[ "now stands under 'x', where this view did not draw it. It may move only directly under an editable occurrence of 'x', and this buffer holds none: open the view of 'x' (C-c g RET on it; in skg-for-ai, 'view') and move it there." ] ) . await ?;
  assert! ( ! refusal . contains ("It may move only directly under 'x'"), "{}", refusal );
  let with_an_editable_x : String = the_folder_under_a_write_protected_x (config, tantivy) . await ?;
  refused ( &without_subtree (&with_an_editable_x, &g ("y")), &with_an_editable_x, "N", config, tantivy,
            &[ "To integrate 'y', move it directly under the editable occurrence of 'x' in this buffer; this one is write-protected." ] ) . await ?;
  Ok (( )) }

/// F2. The hide advice names a mirror holding the member, one x forks
/// where there is one: y, which N (x's forkee) holds, hides without a
/// fork; z, which only T (a forker of N, not of x) holds, would make x
/// fork T, and the advice says so. Followed, it does.
async fn the_hide_advice_names_the_mirror_and_whether_x_would_fork_it (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let refusal : String = refused (
    &without_subtree (&view, &g ("y")), &view, "x", config, tantivy,
    &[ "To hide 'y', open 'N', a mirror holding it, in the forks folder (C-c s e; in skg-for-ai, the word 'editable') and delete 'y' there." ] ) . await ?;
  assert! ( ! refusal . contains ("fork it"), "{}", refusal );
  refused ( &without_subtree (&view, &g ("z")), &view, "x", config, tantivy,
            &[ "open 'T', a mirror holding it,",
               "Since 'x' does not fork 'T', that save will also make 'x' fork it." ] ) . await ?;
  let t_editable : String = saves_writing (
    &with_view_request (&view, "T", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let z_under_t : String = lines_under (&t_editable, &g ("T")) . into_iter ()
    . find ( |line| line . contains (&g ("z")) ) . unwrap () . to_string ();
  saves_writing ( &without_subtree (&t_editable, &z_under_t), &t_editable, "x", config, tantivy,
                  &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "z"]) );
  assert! ( forks_of (config, "x") ? . contains (&ID::from ("T")), "x forks T" );
  Ok (( )) }

/// F5. a contains z too, so z stands under a (x's content) and in the
/// folder. z moved from under a directly under x is not as the folder
/// drew it (it is editable there, zc under it), so it is not
/// integrated; the refusal does not say it came from the folder, and
/// gives the plan's hint. Moved from under a into the forks folder,
/// the same.
async fn a_node_moved_from_its_other_place_is_not_said_to_come_from_the_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  fs::write ( skgrepo_dir (config, "theirs") . join ("a.skg"), "pid: a\ntitle: a\ncontains:\n- z\n" ) ?;
  let view : String = x_view (config) ?;
  let a_line : &str = view . lines ()
    . find ( |line| line . starts_with ("** ") && line . contains (&g ("a")) ) . unwrap ();
  let z_under_a : String = lines_under (&view, a_line) . into_iter ()
    . find ( |line| line . contains (&g ("z")) ) . unwrap () . to_string ();
  assert! ( ! z_under_a . contains ("writeProtected")
            && members_of (&view, MIRRORED) . contains (&"z" . to_string ()),
            "z stands editable under a, and in the folder:\n{}", view );
  let hint : &str = "If you moved another occurrence of 'z', from elsewhere in this view, dismiss the folder and save first, then move it.";
  let refusal : String = refused (
    &moved_under (&view, &z_under_a, &g ("x")), &view, "x", config, tantivy,
    &[ "'z' stands directly under 'x', but not as the mirrored-content folder of 'x' drew it, so it is not integrated.",
       hint ] ) . await ?;
  assert! ( ! refusal . contains ("came from"), "{}", refusal );
  let refusal : String = refused (
    &moved_under (&view, &z_under_a, " forksFolder)"), &view, "x", config, tantivy,
    &[ "'z', which the mirrored-content folder of 'x' shows, now stands in a forksFolder under 'x', where this view did not draw it.",
       "If you moved another occurrence of 'z', dismiss the folder and save first, then move it." ] ) . await ?;
  assert! ( ! refusal . contains ("came from"), "{}", refusal );
  Ok (( )) }

/// F9. x's view with the folder; another view then integrates y into x.
/// A save of the first view editing x is refused as stale, naming the
/// content's change alone: x's hides did not change.
async fn a_stale_refusal_names_only_what_changed (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  fs::write ( skgrepo_dir (config, "main") . join ("x.skg"),
              "pid: x\ntitle: x\ncontains:\n- a\n- y\nforks:\n- N\nhides:\n- w\n" ) ?;
  let x_line : &str = view . lines () . next () . unwrap ();
  refused ( &view . replacen ( x_line, &format! ("{} retitled", x_line), 1 ), &view, "x",
            config, tantivy,
            &[ "Changed since this buffer was rendered: the content (gained y, lost none).\n" ] ) . await ?;
  Ok (( )) }
