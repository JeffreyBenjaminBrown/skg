// cargo nextest run --test grouped_follows -E 'test(mirrored_content_deletions::)'
//
// Gesture 1 ('docs/follows.org', "Mirrored content, in one folder";
// 'server/from_text/mirrored_content_edits.rs', the check;
// 'resolve_visibility/mirrored_content.rs', the write): a novel member
// deleted from the mirrored-content folder of x, with its subtree, is
// hidden in x, unless an owned note keeps it after the save; its hide
// stands at least as privately as the mirrors that showed it would
// place it. Under an x whose content the save does not write (foreign,
// write-protected, marked for deletion), and where the deletion is no
// deletion (the member still stands deeper in the folder, or its line
// left its body or children to the line above), nothing is written.
// Each buffer is saved as a client saves it, carrying the view the
// server drew as its baseline.
//
// The fixture is 'tests/mirrored_content_folder.rs''s: x's folder holds
// the hidden subfolder (w), the folder of what the user keeps
// elsewhere (v, which p keeps), then F, y2, z and y, y next to a.

use std::collections::BTreeMap;
use std::error::Error;
use std::fs;

use crate::mirrored_content_folder::{FIXTURES, X_WITH_THE_FOLDER, refreshed_from, lines_under, member_line, members_of, refreshed};
use crate::mirrored_content_saves::{
  HIDDEN_MIRRORED, KEPT_ELSEWHERE, MIRRORED, file_of, g, line_outdented,
  moved_under, restore, shifted_in_place, skgrepo_dir, the_folder_under_a_write_protected_x,
  with_text_after_subtree, with_x_body, with_x2_retitled, without_line,
  without_subtree, x_view, x_view_every_member_editable, x_view_with_x2};
use crate::view_and_save_helpers::{
  contains_of, drawn, files_changed, follows_of, hides_of, ids, is_a_fixpoint_with_its_baseline,
  node, refused, save_with_baseline, saves_writing, skg_files, with_view_request,
  with_view_request_on_line};
use skg::dbs::in_rust_graph::InRustGraphHandle;
use skg::metadata_canon::without_viewnode_ids;
use skg::reset_then_run_subtest;
use skg::serve::handlers::save_buffer::{
  SaveApprovals, update_from_and_rerender_buffer_with_approvals_or_preview};
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::types::env::SkgEnv;
use skg::types::views_state::Perspective;
use skg::test_utils::{
  empty_views_state, graph_handle_from_config, mk_test_tcp_stream_pair, run_with_shared_test_stores,
  save_with_baseline_ignoring_streamed_messages, skg_env_from_parts};
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, SkgrepoName, TantivyIndex};
use skg::types::views_state::ViewforestId;

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-mirrored-content-deletions",
    |s| Box::pin ( async move {
      for with_viewnode_ids in [false, true] {
        reset_then_run_subtest! (s . reset (FIXTURES),
          a_member_deleted_is_hidden (&s . config, &mut s . tantivy, with_viewnode_ids) . await); }
      reset_then_run_subtest! (s . reset (FIXTURES),
        deletions_with_other_edits_in_one_save (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_an_owned_note_keeps_after_the_save_is_not_hidden (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_hide_stands_as_privately_as_the_mirrors_that_showed_it (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_that_is_a_mirror_of_x_deleted_is_hidden (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        deletions_under_an_x_whose_content_is_not_saved_are_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_deletion_that_moves_another_headline_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        an_editable_members_line_deleted_alone_gives_its_body_away_and_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_still_standing_deeper_is_not_deleted (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        deletions_that_hide_nothing_write_nothing (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        stale_views (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        undos_past_a_redraw (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_cut_here_and_pasted_into_another_view (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_hide_report_says_how_to_undo_it_and_that_works (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_preview_lists_the_hide_and_writes_nothing (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        attacks (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_hide_tied_to_x_only_by_a_private_follow_stands_privately (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_follows_folders_own_gestures_tied_to_x_only_by_a_private_follow_stand_privately (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_restricted_view_hides_where_the_follows_folder_would (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_deletion_hidden_already_out_of_sight_says_so (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        deleting_xs_own_followee_hides_it_as_the_follows_folder_does (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_hidden_mirror_of_x_is_reported_as_one (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_x_contains_out_of_sight_is_not_hidden (&s . config, &mut s . tantivy) . await);
      Ok (( )) } )) }

//
// Helpers
//

/// Save 'buf', carrying 'baseline': it saves, writing exactly 'written'.
/// The view it draws, without viewnode IDs, and the hide report.
async fn saves_reporting (
  buf      : &str,
  baseline : &str,
  root     : &str,
  config   : &SkgConfig,
  tantivy  : &mut TantivyIndex,
  written  : &[&str],
) -> Result<(String, Vec<String>), Box<dyn Error>> {
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_with_baseline (buf, baseline, root, config, tantivy) . await ?;
  assert! ( response . errors . is_empty () && response . follow_confirmation . is_none (),
            "the save must save: {:?}\n{}", response . errors, buf );
  assert_eq! ( files_changed (&before, &skg_files (config) ?), written,
               "what the save wrote:\n{}", buf );
  Ok (( without_viewnode_ids (&response . saved_view), response . hides )) }

/// What the hide report says of a hide deleting 'y' from x's folder
/// wrote, after its "Hides" sentence.
fn how_to_undo (
  y : &str,
) -> String {
  format! ( " If you moved '{}' into another view rather than deleting it, unhide it: open a mirror holding it in the followed-and-followers folder of 'x' for editing, and move '{}' out of the folder of what 'x' hides in that mirror.",
            y, y ) }

/// x's hides on disk, each with its relRepo.
fn hide_records_of_x (
  config : &SkgConfig,
) -> Result<Vec<(ID, SkgrepoName)>, Box<dyn Error>> {
  Ok ( node (config, "x") ? . hides . or_default () . iter ()
       . map ( |hide| ( hide . member . clone (), hide . relRepo . clone () ))
       . collect () ) }

/// x's followers on disk, each with its relRepo.
fn follow_records_of_x (
  config : &SkgConfig,
) -> Result<Vec<(ID, SkgrepoName)>, Box<dyn Error>> {
  Ok ( node (config, "x") ? . follows . or_default () . iter ()
       . map ( |follow| ( follow . member . clone (), follow . relRepo . clone () ))
       . collect () ) }

/// Write 'text' as the file of 'pid' in the skgrepo 'skgrepo' of the
/// test's copy of the fixture.
fn write_node (
  config  : &SkgConfig,
  skgrepo : &str,
  pid     : &str,
  text    : &str,
) -> Result<(), Box<dyn Error>> {
  fs::write ( skgrepo_dir (config, skgrepo) . join ( format! ("{}.skg", pid) ), text ) ?;
  Ok (( )) }

/// The folder of mirrored content x hides, its members.
fn hidden_in (
  view : &str,
) -> Vec<String> {
  members_of (view, HIDDEN_MIRRORED) }

/// Save 'buf', carrying 'baseline', as a content view of x under
/// 'restriction'.
async fn save_under (
  buf         : &str,
  baseline    : &str,
  config      : &SkgConfig,
  tantivy     : &mut TantivyIndex,
  restriction : &SkgrepoRestriction,
) -> Result<SaveResponse, Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let (mut stream, _read_end) = mk_test_tcp_stream_pair ();
  let mut env : SkgEnv = skg_env_from_parts (config, tantivy, &graph);
  update_from_and_rerender_buffer_with_approvals_or_preview (
    &mut stream, buf, baseline, &mut env,
    &Ok ( ViewforestId::ContentView ("view of x" . to_string ()) ),
    &mut empty_views_state (), restriction,
    &SaveApprovals { approved_follows : true, .. SaveApprovals::default () },
    &[], None, Perspective::RootHomes, false ) . await }

//
// Gesture 1
//

/// z, which T and U show, deleted with everything under it (C-k C-k on
/// its folded line, 'dd' in Neovim): x hides z, only x's file is
/// written, and the report says so, with how to undo it. Redrawn, z
/// stands in the folder of what x hides, after w, and no more among
/// the novel members; saved unchanged, that view writes nothing.
async fn a_member_deleted_is_hidden (
  config            : &SkgConfig,
  tantivy           : &mut TantivyIndex,
  with_viewnode_ids : bool,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let base : String = if with_viewnode_ids { drawn (&view, "x", config, tantivy) . await ?
                      } else { view };
  let (saved, hides) : (String, Vec<String>) = saves_reporting (
    &without_subtree (&base, &g ("z")), &base, "x", config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "z"]) );
  assert_eq! ( hides, vec! [ format! ( "Hides 'z' from 'x', as content of 'T' and 'U'.{}",
                                       how_to_undo ("z") ) ] );
  assert_eq! ( hidden_in (&saved), vec! ["w", "z"], "{}", saved );
  assert_eq! ( members_of (&saved, MIRRORED), vec! ["F", "y2", "y"], "{}", saved );
  assert_eq! ( contains_of (config, "x") ?, ids (&["a"]), "x's content is as it was" );
  is_a_fixpoint_with_its_baseline (&saved, "x", config, tantivy) . await ?;
  Ok (( )) }

/// Two members deleted in one save: both hidden, in the folder's
/// order. A deletion with an edit of x's body: both written, in x's
/// one file. A deletion with T deleted from x's followed-and-followers folder (where T
/// stands bare): x hides T, as that folder's own gesture does, and z,
/// nothing more, the folder's members read from the graph before the
/// save (D14). The folder's last member, y, deleted with a retitled
/// second root x2: y hidden, x2 retitled.
async fn deletions_with_other_edits_in_one_save (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  let view : String = x_view (config) ?;
  let (_, hides) = saves_reporting (
    &without_subtree (&without_subtree (&view, &g ("z")), &g ("y")), &view, "x",
    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "z", "y"]) );
  assert_eq! ( hides . len (), 2, "{:?}", hides );
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  saves_reporting ( &with_x_body (&without_subtree (&view, &g ("y2"))), &view, "x",
                    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "y2"]) );
  assert! ( node (config, "x") ? . body . is_some_and ( |body| body . contains ("A body for x.") ),
            "x's body is saved too" );
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  saves_reporting ( &without_subtree (&without_subtree (&view, &g ("T")), &g ("z")), &view, "x",
                    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "T", "z"]) );
  restore (config, &originals) ?;
  let view : String = x_view_with_x2 (config, tantivy) . await ?;
  saves_reporting ( &with_x2_retitled (&without_subtree (&view, &g ("y"))), &view, "x",
                    config, tantivy, &["main/x.skg", "main/x2.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "y"]) );
  Ok (( )) }

/// p, an owned note, kept y, so the view drew y under p, a second
/// root, and in the folder of what the user keeps elsewhere. y
/// detached under p (C-c s t) and saved: p no longer contains y, which
/// still stands under p, claiming nothing, and is now novel. Then y
/// attached again (C-c s a) and deleted from the folder in one save: p
/// contains y after the save, so x hides nothing, and the report says
/// why. This is the one way the buffer can make an owned note keep a
/// novel member in the save that deletes it: rule B refuses any new
/// standing of it outside the folders ('docs/follows.org', F5).
async fn a_member_an_owned_note_keeps_after_the_save_is_not_hidden (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  write_node (config, "private", "p", "pid: p\ntitle: p\ncontains:\n- v\n- y\n") ?;
  let view : String = drawn ( &format! ( "{}* (skg node (gnid p) (skgRepos (nodeRepo private))) p\n",
                                         x_view (config) ? ),
                              "x", config, tantivy ) . await ?;
  let p_root : &str = view . lines ()
    . find ( |line| line . starts_with ("* ") && line . contains (&g ("p")) ) . unwrap ();
  let y_under_p : String = lines_under (&view, p_root)
    . into_iter () . find ( |line| line . contains (&g ("y")) ) . unwrap () . to_string ();
  let detached : String = saves_writing (
    &view . replacen ( &y_under_p, &y_under_p . replacen ("(gnid y)", "(gnid y) noClaim", 1), 1 ),
    &view, "x", config, tantivy, &["private/p.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "p") ?, ids (&["v"]) );
  assert! ( members_of (&without_viewnode_ids (&detached), MIRRORED) . contains (&"y" . to_string ()),
            "y is novel now:\n{}", detached );
  let y_detached : String = detached . lines ()
    . find ( |line| line . contains (&g ("y")) && line . contains ("noClaim") )
    . unwrap_or_else ( || panic! ( "y stands under p, detached:\n{}", detached )) . to_string ();
  let attached : String = detached . replacen ( &y_detached, &y_detached . replacen (" noClaim", "", 1), 1 );
  let (saved, hides) = saves_reporting (
    &without_subtree (&attached, member_line (&attached, MIRRORED, "y")), &detached, "x",
    config, tantivy, &["private/p.skg"] ) . await ?;
  assert_eq! ( contains_of (config, "p") ?, ids (&["v", "y"]) );
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]), "x hides nothing new" );
  assert_eq! ( hides, vec! [ "Hides nothing: 'y' left the mirrored-content folder of 'x', but 'p' keeps it." . to_string () ] );
  assert! ( members_of (&saved, KEPT_ELSEWHERE) . contains (&"y" . to_string ()), "{}", saved );
  Ok (( )) }

/// D15. P, in 'private', follows N and contains q (in 'theirs'), which
/// nothing else names: x's followed-and-followers folder shows P, an indirect member,
/// and the folder shows q. q deleted: x hides q by a record in
/// 'private' (a section of x there), where P's home and its record of
/// following N, which join P to x, stand, not in 'main', where 'hide_skgrepo' alone would put it (no
/// partner of x on record contains q). With P in 'main' instead: in
/// 'main'. z, which T and U (foreign) show, hides in 'main', x's home.
async fn the_hide_stands_as_privately_as_the_mirrors_that_showed_it (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  write_node (config, "theirs", "q", "pid: q\ntitle: q\n") ?;
  write_node (config, "private", "P", "pid: P\ntitle: P\ncontains:\n- q\nfollows:\n- N\n") ?;
  let view : String = x_view (config) ?;
  assert! ( members_of (&view, " followsFolder)") . contains (&"P" . to_string ())
            && members_of (&view, MIRRORED) . contains (&"q" . to_string ()),
            "P is a mirror of x, q in the folder:\n{}", view );
  let (_, hides) = saves_reporting ( &without_subtree (&view, &g ("q")), &view, "x",
                                     config, tantivy, &["main/x.skg", "private/x.skg"] ) . await ?;
  assert_eq! ( file_of (config, "private", "x") ?, "pid: x\nhides:\n- q\n" );
  assert_eq! ( hide_records_of_x (config) ?,
               vec! [ ( ID::from ("w"), SkgrepoName::from ("main") ),
                      ( ID::from ("q"), SkgrepoName::from ("private") ) ] );
  assert_eq! ( hides, vec! [ format! ("Hides 'q' from 'x', as content of 'P'.{}", how_to_undo ("q")) ] );
  let saved : String = x_view (config) ?;
  assert_eq! ( hidden_in (&saved), vec! ["w", "q"], "P, the user's, the most urgent author: {}", saved );
  restore (config, &originals) ?;
  write_node (config, "theirs", "q", "pid: q\ntitle: q\n") ?;
  write_node (config, "main", "P", "pid: P\ntitle: P\ncontains:\n- q\nfollows:\n- N\n") ?;
  let view : String = x_view (config) ?;
  saves_reporting ( &without_subtree (&view, &g ("q")), &view, "x",
                    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hide_records_of_x (config) ?,
               vec! [ ( ID::from ("w"), SkgrepoName::from ("main") ),
                      ( ID::from ("q"), SkgrepoName::from ("main") ) ] );
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  saves_reporting ( &without_subtree (&view, &g ("z")), &view, "x",
                    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hide_records_of_x (config) ?,
               vec! [ ( ID::from ("w"), SkgrepoName::from ("main") ),
                      ( ID::from ("z"), SkgrepoName::from ("main") ) ] );
  Ok (( )) }

/// L5. N contains x2, itself a mirror of x (it follows N): x2 stands in
/// the followed-and-followers folder and among the novel members. Deleted from the
/// novel members, x hides x2, as cutting x2 from N in the followed-and-followers folder
/// does, and the report says x2 leaves the followed-and-followers folder, x2b with it. At the redraw x2 is no member of the followed-and-followers folder any more,
/// and stands among what x hides; what only x2 contains (x2b, in the
/// test's copy) has left the folder.
async fn a_member_that_is_a_mirror_of_x_deleted_is_hidden (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  write_node (config, "theirs", "N", "pid: N\ntitle: N\ncontains:\n- a\n- y\n- x2\n") ?;
  write_node (config, "main", "x2", "pid: x2\ntitle: x2\ncontains:\n- x2b\nfollows:\n- N\n") ?;
  write_node (config, "theirs", "x2b", "pid: x2b\ntitle: x2b\n") ?;
  let view : String = x_view (config) ?;
  assert! ( members_of (&view, " followsFolder)") . contains (&"x2" . to_string ())
            && members_of (&view, MIRRORED) . contains (&"x2" . to_string ())
            && members_of (&view, MIRRORED) . contains (&"x2b" . to_string ()),
            "x2 stands in both folders, x2b among the novel members:\n{}", view );
  let (saved, hides) = saves_reporting (
    &without_subtree (&view, member_line (&view, MIRRORED, "x2")), &view, "x",
    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "x2"]) );
  assert_eq! ( hides, vec! [ format! ("Hides 'x2' from 'x', as content of 'N'. 'x2' is a mirror of 'x': it leaves the followed-and-followers folder of 'x', and with it 'x2b' leaves the mirrored-content folder.{}",
                                      how_to_undo ("x2")) ] );
  assert! ( ! members_of (&saved, " followsFolder)") . contains (&"x2" . to_string ()),
            "x2 is no member of the followed-and-followers folder:\n{}", saved );
  assert! ( ! members_of (&saved, MIRRORED) . contains (&"x2b" . to_string ())
            && ! members_of (&saved, MIRRORED) . contains (&"x2" . to_string ()),
            "what only x2 contains left the folder:\n{}", saved );
  assert! ( hidden_in (&saved) . contains (&"x2" . to_string ()), "{}", saved );
  Ok (( )) }

//
// Refused, nothing written
//

/// Under N's own view (N foreign, followed by x): z deleted is refused,
/// sending the user to x. Under T (foreign, followed by no note of the
/// user's): nothing can hide it. The folder under a write-protected x
/// (a search hit's, or here in N's followed-and-followers folder): with no editable x in
/// the buffer, sent to x's view; with one, sent to it. Under an x
/// carrying a delete request (C-c s d): nothing is hidden from it.
async fn deletions_under_an_x_whose_content_is_not_saved_are_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let n_view : String = refreshed (config, "\
* (skg node (gnid N) (skgRepos (nodeRepo theirs))) N
** (skg followsFolder)
** (skg mirroredContentFolder)
") ?;
  refused ( &without_subtree (&n_view, &g ("z")), &n_view, "N", config, tantivy,
            &[ "'z' left the mirrored-content folder of 'N'. 'N' is not yours, and your note 'x' follows it, so nothing here can integrate 'z' or hide it: open 'x' and do it there. To dismiss the folder, delete its headline with everything under it." ] ) . await ?;
  let t_view : String = refreshed (config, "\
* (skg node (gnid T) (skgRepos (nodeRepo other))) T
** (skg followsFolder)
** (skg mirroredContentFolder)
") ?;
  refused ( &without_subtree (&t_view, &g ("y2")), &t_view, "T", config, tantivy,
            &[ "'y2' left the mirrored-content folder of 'T'. To integrate 'y2', move it directly under 'T'.",
               "Since 'T' is not yours, nothing can hide 'y2' from it." ] ) . await ?;
  let with_an_editable_x : String = the_folder_under_a_write_protected_x (config, tantivy) . await ?;
  refused ( &without_subtree (&with_an_editable_x, &g ("y")), &with_an_editable_x, "N", config, tantivy,
            &[ "'y' left the mirrored-content folder of 'x'.",
               "To hide 'y', delete it from the mirrored-content folder under the editable occurrence of 'x' in this buffer (if it has none, ask for one there with C-c l f)." ] ) . await ?;
  let x_root : &str = with_an_editable_x . lines ()
    . find ( |line| line . starts_with ("* ") && line . contains (&g ("x")) ) . unwrap ();
  let only_protected : String = saves_writing (
    &with_view_request_on_line (&with_an_editable_x, x_root, "writeProtectedView"),
    &with_an_editable_x, "N", config, tantivy, &[] ) . await ?;
  refused ( &without_subtree (&only_protected, &g ("y")), &only_protected, "N", config, tantivy,
            &[ "To hide 'y', open the view of 'x' with its mirrored-content folder (C-c g r on it, then C-c l f; in skg-for-ai, 'forest mirroredContent') and delete 'y' there." ] ) . await ?;
  let view : String = x_view (config) ?;
  let x_line : &str = view . lines () . next () . unwrap ();
  let x_deleted : String = view . replacen (
    x_line, &x_line . replacen ("(skgRepos (nodeRepo main))", "(skgRepos (nodeRepo main)) (editRequest delete)", 1), 1 );
  refused ( &without_subtree (&x_deleted, &g ("z")), &view, "x", config, tantivy,
            &[ "'z' left the mirrored-content folder of 'x'. 'x' is marked for deletion; nothing is filed in it or hidden from it." ] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) );
  Ok (( )) }

/// Deletions that move another headline: T1, an editable member's line
/// deleted alone, its child falling under the member above; T2, a
/// member demoted under another; T3, a member outdented, those after it
/// falling under it; T5, the folder's line deleted alone. And a
/// member's line deleted alone where, write-protected after C-c s e
/// and C-c s w, it still has children. Each refused, nothing hidden.
async fn a_deletion_that_moves_another_headline_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let editable : String = x_view_every_member_editable (config, tantivy) . await ?;
  let refusal : String = refused (
    &without_line (&editable, &g ("z")), &editable, "x", config, tantivy,
    &[ "'zc' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  assert! ( ! refusal . contains ("'z' left"), "the deletion is no error, but no gesture either:\n{}", refusal );
  refused ( &shifted_in_place (&view, &g ("z"), 1), &view, "x", config, tantivy,
            &[ "'z' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  refused ( &line_outdented (&view, &g ("z")), &view, "x", config, tantivy,
            &[ "'y' came from the mirrored-content folder of 'x' and now stands under 'z'" ] ) . await ?;
  refused ( &without_line (&view, MIRRORED), &view, "x", config, tantivy,
            &[ "no longer stands in the mirrored-content folder" ] ) . await ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "y", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let y_protected : String = saves_writing (
    &with_view_request_on_line (&y_editable, member_line (&y_editable, MIRRORED, "y"), "writeProtectedView"),
    &y_editable, "x", config, tantivy, &[] ) . await ?;
  refused ( &without_line (&y_protected, member_line (&y_protected, MIRRORED, "y")),
            &y_protected, "x", config, tantivy,
            &[ "was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) );
  Ok (( )) }

/// H1, before slice 6: z, given a body and no children in the test's
/// copy, made editable (C-c s e, saved), so drawn with its body; its
/// line deleted alone leaves its body to the line above. Where that is
/// y2, write-protected, the check of write-protected occurrences
/// refuses it first; where every member is editable, the end of y2's
/// subtree is y in y2's followed-and-followers folder, write-protected there (y being
/// editable as a member), and the same check refuses it. Either way z
/// is not hidden and nothing is written. With z write-protected, drawn without its body, its
/// line deleted alone is the gesture alone.
async fn an_editable_members_line_deleted_alone_gives_its_body_away_and_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  write_node (config, "other", "z", "pid: z\ntitle: z\nbody: |2-\n  The body of z.\n") ?;
  let view : String = x_view (config) ?;
  let z_editable : String = saves_writing (
    &with_view_request (&view, "z", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( z_editable . contains ("The body of z."), "{}", z_editable );
  refused ( &without_line (&z_editable, member_line (&z_editable, MIRRORED, "z")),
            &z_editable, "x", config, tantivy,
            &[ "Write-protected occurrence differs from the graph:\n- ID: y2\n- Title: y2\n- Differences: added body text" ] ) . await ?;
  let every_member_editable : String = x_view_every_member_editable (config, tantivy) . await ?;
  assert! ( every_member_editable . contains ("The body of z."), "{}", every_member_editable );
  let refusal : String = refused (
    &without_line (&every_member_editable, member_line (&every_member_editable, MIRRORED, "z")),
    &every_member_editable, "x", config, tantivy,
    &[ "Write-protected occurrence differs from the graph:\n- ID: y\n- Title: y\n- Differences: added body text" ] ) . await ?;
  assert! ( ! refusal . contains ("'z'"), "z is named nowhere, being no gesture:\n{}", refusal );
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) );
  let view : String = x_view (config) ?;
  assert! ( ! view . contains ("The body of z."), "{}", view );
  saves_reporting ( &without_line (&view, member_line (&view, MIRRORED, "z")), &view, "x",
                    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "z"]) );
  Ok (( )) }

/// R4. T contains yc too, so yc is a novel member, and C-c s e on y
/// draws yc under y as well. yc's own line deleted: it still stands
/// under y, so it is not hidden, and the refusal says how to hide it.
/// That advice followed: the folder dismissed and asked for again, its
/// members bare, yc deleted: hidden. The same where y2, made editable,
/// draws y in its own followed-and-followers folder above, and y is deleted from the
/// novel members: refused, y not hidden. A novel member also listed in
/// the containers folder of what the user keeps elsewhere (y contains
/// v there, in the test's copy) is deleted all the same: that folder
/// names who contains v, not a member.
async fn a_member_still_standing_deeper_is_not_deleted (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  write_node (config, "other", "T", "pid: T\ntitle: T\ncontains:\n- y\n- z\n- w\n- yc\nfollows:\n- N\n") ?;
  let view : String = x_view (config) ?;
  let y_editable : String = saves_writing (
    &with_view_request (&view, "y", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let direct_yc : &str = member_line (&y_editable, MIRRORED, "yc");
  let deleted : String = y_editable . lines () . filter ( |line| *line != direct_yc )
    . map ( |line| format! ("{}\n", line) ) . collect ();
  refused ( &deleted, &y_editable, "x", config, tantivy,
            &[ "'yc' left the members of the mirrored-content folder of 'x' but still stands under 'y' there, so it was not hidden: deleting a member hides it only where it then stands nowhere in the folder. To hide it, undo; then delete the mirrored-content folder's headline with everything under it, save, ask for the folder again (C-c l f; in skg-for-ai, 'forest mirroredContent'), which draws every member write-protected with nothing under it, and delete 'yc' there." ] ) . await ?;
  let dismissed : String = saves_writing (
    &without_subtree (&y_editable, MIRRORED), &y_editable, "x", config, tantivy, &[] ) . await ?;
  let asked_again : String = saves_writing (
    &with_view_request (&dismissed, "x", "(folder mirroredContent)"), &dismissed, "x",
    config, tantivy, &[] ) . await ?;
  saves_reporting ( &without_subtree (&asked_again, member_line (&asked_again, MIRRORED, "yc")),
                    &asked_again, "x", config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "yc"]) );
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  let y2_editable : String = saves_writing (
    &with_view_request (&view, "y2", "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  assert! ( lines_under (&y2_editable, member_line (&y2_editable, MIRRORED, "y2")) . iter ()
              . any ( |line| line . contains (&g ("y")) ),
            "y stands under y2, in its followed-and-followers folder:\n{}", y2_editable );
  refused ( &without_subtree (&y2_editable, member_line (&y2_editable, MIRRORED, "y")),
            &y2_editable, "x", config, tantivy,
            &[ "'y' left the members of the mirrored-content folder of 'x' but still stands under 'y2' there" ] ) . await ?;
  restore (config, &originals) ?;
  write_node (config, "theirs", "y", "pid: y\ntitle: y\nbody: |2-\n  The body of y.\ncontains:\n- yc\n- v\n") ?;
  let view : String = x_view (config) ?;
  assert! ( lines_under (&view, member_line (&view, KEPT_ELSEWHERE, "v")) . iter ()
              . any ( |line| line . contains (&g ("y")) ),
            "y stands in v's containers folder:\n{}", view );
  saves_reporting ( &without_subtree (&view, member_line (&view, MIRRORED, "y")), &view, "x",
                    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "y"]) );
  Ok (( )) }

/// Passed, nothing written: a restricted viewnode deleted (its line
/// edits no relationship), and drawn again; a member whose note left
/// the graph since the draw deleted, which the redraw draws as an
/// unknown node, since N still names it, and that unknown node deleted
/// in turn; the
/// folder dismissed whole, which hides nothing; a member no mirror
/// shows any more (T dropped z since the draw, U too) deleted.
async fn deletions_that_hide_nothing_write_nothing (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  let view : String = with_text_after_subtree (
    &x_view (config) ?, &g ("F"), "*** (skg restricted (gnid G))\n" );
  let (saved, hides) = saves_reporting ( &without_subtree (&view, &g ("G")), &view, "x",
                                         config, tantivy, &[] ) . await ?;
  assert! ( hides . is_empty (), "{:?}", hides );
  assert! ( ! saved . contains ("(gnid G)") || saved . contains ("restricted (gnid G)"), "{}", saved );
  let view : String = x_view (config) ?;
  fs::remove_file ( skgrepo_dir (config, "theirs") . join ("y.skg") ) ?;
  let (saved, hides) = saves_reporting ( &without_subtree (&view, &g ("y")), &view, "x",
                                         config, tantivy, &[] ) . await ?;
  assert! ( hides . is_empty (), "{:?}", hides );
  assert_eq! ( members_of (&saved, MIRRORED), vec! ["F", "y2", "z", "y"], "{}", saved );
  assert! ( member_line (&saved, MIRRORED, "y") . contains ("(skg unknown (gnid y))"),
            "N still names y, now an unknown node:\n{}", saved );
  saves_reporting ( &without_subtree (&saved, member_line (&saved, MIRRORED, "y")), &saved, "x",
                    config, tantivy, &[] ) . await ?;
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  saves_reporting ( &without_subtree (&view, MIRRORED), &view, "x", config, tantivy, &[] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) );
  let view : String = x_view (config) ?;
  write_node (config, "other", "T", "pid: T\ntitle: T\ncontains:\n- y\n- w\nfollows:\n- N\n") ?;
  write_node (config, "theirs", "U", "pid: U\ntitle: U\ncontains:\n- v\n- y2\n- F\nfollows:\n- T\n") ?;
  saves_reporting ( &without_subtree (&view, &g ("z")), &view, "x", config, tantivy, &[] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) );
  Ok (( )) }

/// L8. Each view drawn, then the graph changed under it, then a member
/// deleted. Another view integrated y into x: this view's x, whose
/// content lacks y, would hide y; but the baseline, read against the
/// same graph, lacks y in x's content too, which hides y there as well
/// (a removal from x's content, N being x's followee), so this buffer's
/// x is the baseline's: unedited, it is left as the graph has it, with
/// the warning, nothing is written, and the report says x keeps y. Another view put y in
/// p: x did not change, and p keeps y, so nothing is hidden, and
/// nothing is written. Another view hid z: deleting z here writes
/// nothing more. T gained q: deleting z hides z, q unread.
async fn stale_views (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  write_node (config, "main", "x", "pid: x\ntitle: x\ncontains:\n- a\n- y\nfollows:\n- N\nhides:\n- w\n") ?;
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_with_baseline (
    &without_subtree (&view, member_line (&view, MIRRORED, "y")), &view, "x", config, tantivy ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert_eq! ( skg_files (config) ?, before, "nothing is written" );
  assert! ( response . warnings . iter () . any ( |warning| warning . contains ("Left as the graph has it: x (x)") ),
            "{:?}", response . warnings );
  assert_eq! ( response . hides, vec! [ "Hides nothing: 'y' left the mirrored-content folder of 'x', but 'x' keeps it." . to_string () ] );
  restore (config, &originals) ?;
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  write_node (config, "private", "p", "pid: p\ntitle: p\ncontains:\n- v\n- y\n") ?;
  let (_, hides) = saves_reporting (
    &without_subtree (&view, member_line (&view, MIRRORED, "y")), &view, "x",
    config, tantivy, &[] ) . await ?;
  assert_eq! ( hides, vec! [ "Hides nothing: 'y' left the mirrored-content folder of 'x', but 'p' keeps it." . to_string () ] );
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) );
  restore (config, &originals) ?;
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  write_node (config, "main", "x", "pid: x\ntitle: x\ncontains:\n- a\nfollows:\n- N\nhides:\n- w\n- z\n") ?;
  let (saved, hides) = saves_reporting (
    &without_subtree (&view, member_line (&view, MIRRORED, "z")), &view, "x",
    config, tantivy, &[] ) . await ?;
  assert! ( hides . is_empty (), "another view hid z already: {:?}", hides );
  assert_eq! ( hidden_in (&saved), vec! ["w", "z"], "{}", saved );
  restore (config, &originals) ?;
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  write_node (config, "other", "q", "pid: q\ntitle: q\n") ?;
  write_node (config, "other", "T", "pid: T\ntitle: T\ncontains:\n- y\n- z\n- w\n- q\nfollows:\n- N\n") ?;
  let (saved, _) = saves_reporting (
    &without_subtree (&view, member_line (&view, MIRRORED, "z")), &view, "x",
    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "z"]) );
  assert! ( members_of (&saved, MIRRORED) . contains (&"q" . to_string ()), "{}", saved );
  Ok (( )) }

/// Q10, as its default builds it, each case pinned (M1), the buffer
/// the older drawing and the baseline the newer, as an undo past a
/// redraw leaves them. Case 1: a redraw added q (T gained it), the
/// undone buffer lacks it: q is hidden, and the report says so. Case
/// 2 (until slice 4): another view hid y, this view redrawn, then
/// undone: y back among the novel members, the subfolder lacking it:
/// refused, as y typed among the novel members. Case 4: this view's own deletion of z saved, then undone
/// once (the text it saved, z gone, the subfolder holding w alone, the
/// baseline holding w and z): refused, as a member of the subfolder
/// deleted (until slice 4); where x hid nothing before, the undone
/// buffer lacks the subfolder: refused as it dismissed alone. Case 5:
/// the folder dismissed and saved, then undone: refused (A0).
async fn undos_past_a_redraw (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  let older : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  write_node (config, "other", "q", "pid: q\ntitle: q\n") ?;
  write_node (config, "other", "T", "pid: T\ntitle: T\ncontains:\n- y\n- z\n- w\n- q\nfollows:\n- N\n") ?;
  let newer : String = drawn (&older, "x", config, tantivy) . await ?;
  assert! ( members_of (&newer, MIRRORED) . contains (&"q" . to_string ()), "{}", newer );
  let (_, hides) = saves_reporting (&older, &newer, "x", config, tantivy, &["main/x.skg"]) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "q"]), "case 1: the undo hides q" );
  assert_eq! ( hides, vec! [ format! ("Hides 'q' from 'x', as content of 'T'.{}", how_to_undo ("q")) ] );
  restore (config, &originals) ?;
  let older : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  write_node (config, "main", "x", "pid: x\ntitle: x\ncontains:\n- a\nfollows:\n- N\nhides:\n- w\n- y\n") ?;
  let newer : String = drawn (&older, "x", config, tantivy) . await ?;
  assert_eq! ( members_of (&without_viewnode_ids (&newer), HIDDEN_MIRRORED), vec! ["w", "y"], "{}", newer );
  refused ( &older, &newer, "x", config, tantivy,
            &[ "'y' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  restore (config, &originals) ?;
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  let deleted : String = without_subtree (&view, member_line (&view, MIRRORED, "z"));
  let after : String = saves_writing (&deleted, &view, "x", config, tantivy, &["main/x.skg"]) . await ?;
  refused ( &deleted, &after, "x", config, tantivy,
            &[ "'z' left the folder of mirrored content 'x' hides" ] ) . await ?;
  restore (config, &originals) ?;
  write_node (config, "main", "x", "pid: x\ntitle: x\ncontains:\n- a\nfollows:\n- N\n") ?;
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  assert! ( ! view . contains ("hiddenMirroredContentFolder"), "{}", view );
  let deleted : String = without_subtree (&view, member_line (&view, MIRRORED, "z"));
  let after : String = saves_writing (&deleted, &view, "x", config, tantivy, &["main/x.skg"]) . await ?;
  refused ( &deleted, &after, "x", config, tantivy,
            &[ "The folder of mirrored content 'x' hides is drawn again at every save; it cannot be dismissed apart from the mirrored-content folder" ] ) . await ?;
  restore (config, &originals) ?;
  let view : String = drawn (&x_view (config) ?, "x", config, tantivy) . await ?;
  let dismissed : String = saves_writing (
    &without_subtree (&view, MIRRORED), &view, "x", config, tantivy, &[] ) . await ?;
  refused ( &view, &dismissed, "x", config, tantivy,
            &[ "A mirrored-content folder under 'x' that this view did not draw there" ] ) . await ?;
  Ok (( )) }

/// M11, pinned. y cut here and pasted under p in p's own view. Saved
/// here first: x hides y, the report saying how to undo it; then p's
/// view saved: p contains y too. In the other order, nothing is
/// hidden: p keeps y when this view is saved.
async fn a_member_cut_here_and_pasted_into_another_view (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  let p_view_text = |config : &SkgConfig| -> Result<String, Box<dyn Error>> {
    refreshed (config, "* (skg node (gnid p) (skgRepos (nodeRepo private))) p\n") };
  for x_first in [true, false] {
    restore (config, &originals) ?;
    let view : String = x_view (config) ?;
    let p_view : String = p_view_text (config) ?;
    let y_line : String = member_line (&view, MIRRORED, "y") . to_string ();
    let cut : String = without_subtree (&view, &y_line);
    let pasted : String = format! ( "{}** {}\n", p_view,
      y_line . trim_start_matches ('*') . trim_start () );
    if x_first {
      let (_, hides) = saves_reporting (&cut, &view, "x", config, tantivy, &["main/x.skg"]) . await ?;
      assert_eq! ( hides, vec! [ format! ("Hides 'y' from 'x', as content of 'N' and 'T'.{}", how_to_undo ("y")) ] );
      saves_writing (&pasted, &p_view, "p", config, tantivy, &["private/p.skg"]) . await ?;
      assert_eq! ( hides_of (config, "x") ?, ids (&["w", "y"]) );
    } else {
      saves_writing (&pasted, &p_view, "p", config, tantivy, &["private/p.skg"]) . await ?;
      let (_, hides) = saves_reporting (&cut, &view, "x", config, tantivy, &[]) . await ?;
      assert_eq! ( hides, vec! [ "Hides nothing: 'y' left the mirrored-content folder of 'x', but 'p' keeps it." . to_string () ] );
      assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) ); }
    assert_eq! ( contains_of (config, "p") ?, ids (&["v", "y"]) ); }
  Ok (( )) }

/// The hide report's advice, followed: after y's deletion hid it, C-c
/// s e on N in x's followed-and-followers folder draws N editable with what x hides in
/// it, y among them; y moved out of that folder, under N: x stops
/// hiding y.
async fn the_hide_report_says_how_to_undo_it_and_that_works (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let (saved, _) = saves_reporting (
    &without_subtree (&view, member_line (&view, MIRRORED, "y")), &view, "x",
    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "y"]) );
  let n_editable : String = saves_writing (
    &with_view_request_on_line (&saved, member_line (&saved, " followsFolder)", "N"), "editableView"),
    &saved, "x", config, tantivy, &[] ) . await ?;
  let n_line : String = member_line (&n_editable, " followsFolder)", "N") . to_string ();
  let hidden_in_n : String = lines_under (&n_editable, &n_line) . into_iter ()
    . find ( |line| line . contains ("hiddenInFollowPartnerFolder") )
    . unwrap_or_else ( || panic! ( "N draws what x hides in it:\n{}", n_editable )) . to_string ();
  let y_there : String = lines_under (&n_editable, &hidden_in_n) . into_iter ()
    . find ( |line| line . contains (&g ("y")) )
    . unwrap_or_else ( || panic! ( "y stands in what x hides in N:\n{}", n_editable )) . to_string ();
  saves_writing ( &moved_under (&n_editable, &y_there, &n_line), &n_editable, "x",
                  config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]), "x stops hiding y" );
  Ok (( )) }

/// skg-for-ai's 'save' without '--yes': the preview of a deletion
/// lists the hide it would write, and writes nothing.
async fn a_preview_lists_the_hide_and_writes_nothing (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = x_view (config) ?;
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let response : SaveResponse = save_with_baseline_ignoring_streamed_messages (
    &without_subtree (&view, &g ("z")), &view, config, tantivy, &graph,
    &Ok ( ViewforestId::ContentView ("view of x" . to_string ()) ),
    &mut empty_views_state (), false, true ) . await ?;
  assert! ( response . preview && response . errors . is_empty (), "{:?}", response . errors );
  assert_eq! ( response . hides, vec! [ format! ( "Hides 'z' from 'x', as content of 'T' and 'U'.{}",
                                                  how_to_undo ("z") ) ] );
  assert_eq! ( skg_files (config) ?, before, "a preview writes nothing" );
  Ok (( )) }

//
// Buffers built to break it
//

/// Each a buffer one might fear the gesture misreads; each outcome
/// pinned. See the slice's record ('TODO/flat-follow-view/progress.org',
/// Plan 2, slice 3, "Buffers I attacked it with").
async fn attacks (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  // A member that also stands in x's content: a (foreign, x's child)
  // contains z. z deleted from the folder: hidden there; it still
  // stands under a, which x's hide does not reach.
  write_node (config, "theirs", "a", "pid: a\ntitle: a\ncontains:\n- z\n") ?;
  let view : String = x_view (config) ?;
  let (saved, _) = saves_reporting (
    &without_subtree (&view, member_line (&view, MIRRORED, "z")), &view, "x",
    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "z"]) );
  assert! ( lines_under (&saved, "(gnid a)") . iter () . any ( |line| line . contains (&g ("z")) ),
            "z still stands under a:\n{}", saved );
  // Every novel member deleted at once: all hidden; the folder stands,
  // its subfolders alone in it.
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  let mut all_gone : String = view . clone ();
  for member in ["F", "y2", "z", "y"] {
    all_gone = without_subtree (&all_gone, member_line (&all_gone, MIRRORED, member)); }
  let (saved, _) = saves_reporting (&all_gone, &view, "x", config, tantivy, &["main/x.skg"]) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "F", "y2", "z", "y"]) );
  assert_eq! ( members_of (&saved, MIRRORED), Vec::<String>::new (), "{}", saved );
  is_a_fixpoint_with_its_baseline (&saved, "x", config, tantivy) . await ?;
  // A member deleted, and pasted back elsewhere in the folder: a
  // reorder, which hides nothing.
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  saves_reporting ( &moved_under (&view, member_line (&view, MIRRORED, "F"), MIRRORED), &view, "x",
                    config, tantivy, &[] ) . await ?;
  // A member deleted and the same title typed back as a new headline:
  // refused, a headline typed in the folder.
  let retyped : String = with_text_after_subtree (
    &without_subtree (&view, member_line (&view, MIRRORED, "z")), member_line (&view, MIRRORED, "y2"),
    "*** z\n" );
  refused ( &retyped, &view, "x", config, tantivy,
            &[ "'z' was not drawn in the mirrored-content folder of 'x'" ] ) . await ?;
  // A member deleted and copied directly under x: plan 1's gesture,
  // which integrates it; nothing is hidden.
  saves_reporting ( &moved_under (&view, member_line (&view, MIRRORED, "z"), &g ("x")), &view, "x",
                    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]) );
  assert_eq! ( contains_of (config, "x") ?, ids (&["a", "z"]) );
  // A member deleted and pasted under a (foreign): refused by rule B,
  // nothing hidden.
  restore (config, &originals) ?;
  let view : String = x_view (config) ?;
  refused ( &moved_under (&view, member_line (&view, MIRRORED, "z"), &g ("a")), &view, "x", config, tantivy,
            &[ "'z' came from the mirrored-content folder of 'x' and now stands under 'a'" ] ) . await ?;
  // x twice: its folder under a write-protected x (in N's followed-and-followers
  // folder) and under the editable root x. y deleted from the editable
  // x's folder only: hidden, the other folder unchanged.
  let both : String = the_folder_under_a_write_protected_x (config, tantivy) . await ?;
  let x_root_at : usize = both . find ("\n* (skg") . unwrap () + 1;
  let x_root_folder : String = format! ( "{}{}", &both [.. x_root_at],
    both [x_root_at ..] . replacen ( "\n", "\n** (skg mirroredContentFolder)\n", 1 ));
  let both : String = drawn (&x_root_folder, "N", config, tantivy) . await ?;
  let editable_xs : &str = &both [ both . find ("\n* (skg") . unwrap () + 1 .. ];
  let y_in_the_editable_x : String = member_line (editable_xs, MIRRORED, "y") . to_string ();
  let (saved, _) = saves_reporting ( &both . replacen ( &format! ("{}\n", y_in_the_editable_x), "", 1 ),
                                     &both, "N", config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "y"]) );
  assert! ( saved . matches ("hiddenMirroredContentFolder") . count () == 2, "{}", saved );
  // A restricted view, 'private' kept out: p is out of sight, so v,
  // which p keeps, stands novel. Deleted: x hides v, by a record in
  // 'main', as the followed-and-followers folder's own rule does under a restriction;
  // unrestricted, v then stands among what x hides.
  restore (config, &originals) ?;
  let main : SkgrepoRestriction = SkgrepoRestriction::named (config, SkgrepoName::from ("main")) ?;
  let view : String = refreshed_from (config, X_WITH_THE_FOLDER, &main, Perspective::RootHomes) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"v" . to_string ()), "{}", view );
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_under (
    &without_subtree (&view, member_line (&view, MIRRORED, "v")), &view, config, tantivy, &main ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert_eq! ( files_changed (&before, &skg_files (config) ?), vec! ["main/x.skg"] );
  assert_eq! ( hide_records_of_x (config) ?,
               vec! [ ( ID::from ("w"), SkgrepoName::from ("main") ),
                      ( ID::from ("v"), SkgrepoName::from ("main") ) ] );
  assert! ( hidden_in (&x_view (config) ?) . contains (&"v" . to_string ()) );
  // x in its own folder: U, an indirect member, contains x. Deleted
  // there, x would hide itself, which the graph's own check refuses;
  // nothing is written.
  restore (config, &originals) ?;
  write_node (config, "theirs", "U", "pid: U\ntitle: U\ncontains:\n- z\n- v\n- y2\n- F\n- x\nfollows:\n- T\n") ?;
  let view : String = x_view (config) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"x" . to_string ()), "x stands in its own folder:\n{}", view );
  let before : BTreeMap<String, String> = skg_files (config) ?;
  match save_with_baseline (
    &without_subtree (&view, member_line (&view, MIRRORED, "x")), &view, "x", config, tantivy ) . await {
    Ok (response) => assert! ( ! response . errors . is_empty (), "it saved:\n{}", response . saved_view ),
    Err (error) => assert! ( format! ("{:?}", error) . contains ("node x hides itself; a note may not hide itself"),
                             "{:?}", error ), }
  assert_eq! ( skg_files (config) ?, before, "nothing is written" );
  Ok (( )) }

//
// The review of slice 3 ('TODO/flat-follow-view/9_review_of_plan_2_slice_3.org')
//

/// H1. x follows K by a record in 'private' alone (a section of x
/// there); J, a teammate's, followers K and contains q, which nothing else
/// names. J is an indirect member of x only through that private
/// record, and q stands in the folder. q deleted: the hide must not
/// name q in 'main', which would tell main's readers that x is tied to
/// J's family, a tie only 'private' records (D15's reason; 2_review.org
/// HIGH 2).
async fn a_hide_tied_to_x_only_by_a_private_follow_stands_privately (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  write_node (config, "private", "x", "pid: x\nfollows:\n- K\n") ?;
  write_node (config, "theirs", "K", "pid: K\ntitle: K\n") ?;
  write_node (config, "other", "J", "pid: J\ntitle: J\ncontains:\n- q\nfollows:\n- K\n") ?;
  write_node (config, "other", "q", "pid: q\ntitle: q\n") ?;
  let view : String = x_view (config) ?;
  assert! ( members_of (&view, " followsFolder)") . contains (&"J" . to_string ())
            && members_of (&view, MIRRORED) . contains (&"q" . to_string ()), "{}", view );
  let response : SaveResponse = save_with_baseline (
    &without_subtree (&view, member_line (&view, MIRRORED, "q")), &view, "x", config, tantivy ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert! ( hide_records_of_x (config) ?
              . contains (&( ID::from ("q"), SkgrepoName::from ("private") )),
            "q's hide stands in 'private': {:?}", hide_records_of_x (config) ? );
  assert! ( ! skg_files (config) ? . get ("main/x.skg") . unwrap () . contains ("- q"),
            "main/x.skg names q:\n{}", skg_files (config) ? . get ("main/x.skg") . unwrap () );
  Ok (( )) }

/// H1, the followed-and-followers folder's own gestures, on H1's graph (J tied to x
/// only by x's follower of K in 'private'). q cut from under J in the
/// followed-and-followers folder (C-c s e on J, q's line deleted there): x follows J and
/// hides q, both by records in 'private'; 'main/x.skg' names neither.
/// J deleted from the followed-and-followers folder: x hides J in 'private' (in 'main'
/// where N, x's followee by its record there, contains J too). And where
/// J follows N instead (x's follower of N standing in 'main'), the same cut
/// writes both in 'main', as it always has.
async fn the_follows_folders_own_gestures_tied_to_x_only_by_a_private_follow_stand_privately (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  let privately_tied = |config : &SkgConfig, followee : &str| -> Result<(), Box<dyn Error>> {
    write_node (config, "private", "x", "pid: x\nfollows:\n- K\n") ?;
    write_node (config, "theirs", "K", "pid: K\ntitle: K\n") ?;
    write_node (config, "other", "J", & format! ( "pid: J\ntitle: J\ncontains:\n- q\nfollows:\n- {}\n", followee )) ?;
    write_node (config, "other", "q", "pid: q\ntitle: q\n") ?;
    Ok (( )) };
  privately_tied (config, "K") ?;
  let view : String = x_view (config) ?;
  let j_editable : String = saves_writing (
    &with_view_request_on_line (&view, member_line (&view, " followsFolder)", "J"), "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let q_under_j : String = lines_under (&j_editable, member_line (&j_editable, " followsFolder)", "J")) . into_iter ()
    . find ( |line| line . contains (&g ("q")) ) . unwrap () . to_string ();
  saves_writing ( &without_subtree (&j_editable, &q_under_j), &j_editable, "x", config, tantivy,
                  &["main/x.skg", "private/x.skg"] ) . await ?;
  assert! ( follow_records_of_x (config) ? . contains (&( ID::from ("J"), SkgrepoName::from ("private") ))
            && hide_records_of_x (config) ? . contains (&( ID::from ("q"), SkgrepoName::from ("private") )),
            "follows {:?}, hides {:?}", follow_records_of_x (config) ?, hide_records_of_x (config) ? );
  let main_x : String = file_of (config, "main", "x") ?;
  assert! ( ! main_x . contains ("- J") && ! main_x . contains ("- q"), "main/x.skg names J or q:\n{}", main_x );
  restore (config, &originals) ?;
  privately_tied (config, "K") ?;
  let view : String = x_view (config) ?;
  saves_writing ( &without_subtree (&view, member_line (&view, " followsFolder)", "J")), &view, "x",
                  config, tantivy, &["main/x.skg", "private/x.skg"] ) . await ?;
  assert! ( hide_records_of_x (config) ? . contains (&( ID::from ("J"), SkgrepoName::from ("private") )),
            "{:?}", hide_records_of_x (config) ? );
  assert! ( ! file_of (config, "main", "x") ? . contains ("- J"), "{}", file_of (config, "main", "x") ? );
  // The same deletion where N, which x follows by its record in 'main',
  // contains J too: that explains the hide publicly, so it stands in
  // 'main', as it always has.
  restore (config, &originals) ?;
  privately_tied (config, "K") ?;
  write_node (config, "theirs", "N", "pid: N\ntitle: N\ncontains:\n- a\n- y\n- J\n") ?;
  let view : String = x_view (config) ?;
  saves_writing ( &without_subtree (&view, member_line (&view, " followsFolder)", "J")), &view, "x",
                  config, tantivy, &["main/x.skg"] ) . await ?;
  assert! ( hide_records_of_x (config) ? . contains (&( ID::from ("J"), SkgrepoName::from ("main") )),
            "{:?}", hide_records_of_x (config) ? );
  restore (config, &originals) ?;
  privately_tied (config, "N") ?;
  let view : String = x_view (config) ?;
  let j_editable : String = saves_writing (
    &with_view_request_on_line (&view, member_line (&view, " followsFolder)", "J"), "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let q_under_j : String = lines_under (&j_editable, member_line (&j_editable, " followsFolder)", "J")) . into_iter ()
    . find ( |line| line . contains (&g ("q")) ) . unwrap () . to_string ();
  saves_writing ( &without_subtree (&j_editable, &q_under_j), &j_editable, "x", config, tantivy,
                  &["main/x.skg"] ) . await ?;
  assert! ( follows_of (config, "x") ? . contains (&ID::from ("J")), "x follows J" );
  assert! ( file_of (config, "main", "x") ? . contains ("- J"), "{}", file_of (config, "main", "x") ? );
  assert! ( hide_records_of_x (config) ? . contains (&( ID::from ("q"), SkgrepoName::from ("main") )),
            "{:?}", hide_records_of_x (config) ? );
  Ok (( )) }

/// M1. M, the user's, in 'private', follows x and contains z, which T and
/// U (foreign, reached through x's public follower of N) show too. In a
/// view restricted to 'main', M is out of sight and z stands novel,
/// shown by T and U alone. Deleting z hides it in 'main', as the followed-and-followers
/// folder's own way does in the same view (C-c s e on T, z cut: x follows
/// T and hides z in 'main'): T and U explain the hide as M does, and
/// the most public explanation stands, so the unseen M does not take
/// the hide out of the view's sight.
async fn a_restricted_view_hides_where_the_follows_folder_would (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  write_node (config, "private", "M", "pid: M\ntitle: M\ncontains:\n- z\nfollows:\n- x\n") ?;
  let main : SkgrepoRestriction = SkgrepoRestriction::named (config, SkgrepoName::from ("main")) ?;
  let view : String = refreshed_from (config, X_WITH_THE_FOLDER, &main, Perspective::RootHomes) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"z" . to_string ()), "{}", view );
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_under (
    &without_subtree (&view, member_line (&view, MIRRORED, "z")), &view, config, tantivy, &main ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert_eq! ( files_changed (&before, &skg_files (config) ?), vec! ["main/x.skg"] );
  assert! ( hide_records_of_x (config) ? . contains (&( ID::from ("z"), SkgrepoName::from ("main") )),
            "{:?}", hide_records_of_x (config) ? );
  // The followed-and-followers folder's own cut, in the same restricted view: C-c s e on
  // T, z cut from under it: x follows T and hides z, in 'main' too.
  restore (config, &originals) ?;
  write_node (config, "private", "M", "pid: M\ntitle: M\ncontains:\n- z\nfollows:\n- x\n") ?;
  let view : String = refreshed_from (config, X_WITH_THE_FOLDER, &main, Perspective::RootHomes) ?;
  let response : SaveResponse = save_under (
    &with_view_request_on_line (&view, member_line (&view, " followsFolder)", "T"), "editableView"), &view, config, tantivy, &main ) . await ?;
  let t_editable : String = response . saved_view;
  let z_under_t : String = lines_under (&t_editable, member_line (&t_editable, " followsFolder)", "T")) . into_iter ()
    . find ( |line| line . contains (&g ("z")) ) . unwrap () . to_string ();
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_under (
    &without_subtree (&t_editable, &z_under_t), &t_editable, config, tantivy, &main ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert_eq! ( files_changed (&before, &skg_files (config) ?), vec! ["main/x.skg"] );
  assert! ( hide_records_of_x (config) ? . contains (&( ID::from ("z"), SkgrepoName::from ("main") ))
            && follow_records_of_x (config) ? . contains (&( ID::from ("T"), SkgrepoName::from ("main") )),
            "follows {:?}, hides {:?}", follow_records_of_x (config) ?, hide_records_of_x (config) ? );
  Ok (( )) }

/// L1. x hides y by a record in 'private'. Restricted to 'main', that
/// hide is out of sight, so y stands novel. y deleted: the save
/// passes and writes nothing, and the redraw shows y novel again. It says why ("Hides nothing: ..."), and writes nothing.
async fn a_deletion_hidden_already_out_of_sight_says_so (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  write_node (config, "private", "x", "pid: x\nhides:\n- y\n") ?;
  let main : SkgrepoRestriction = SkgrepoRestriction::named (config, SkgrepoName::from ("main")) ?;
  let view : String = refreshed_from (config, X_WITH_THE_FOLDER, &main, Perspective::RootHomes) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"y" . to_string ()), "{}", view );
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_under (
    &without_subtree (&view, member_line (&view, MIRRORED, "y")), &view, config, tantivy, &main ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert! ( response . hides . iter () . any ( |line| line . contains ("'y'") ),
            "the save says nothing of y, which the redraw shows novel again: {:?}", response . hides );
  assert_eq! ( response . hides, vec! [
    "Hides nothing: 'y' left the mirrored-content folder of 'x', which hides it already by a record in 'private', a skgrepo this view leaves out." . to_string () ] );
  assert_eq! ( skg_files (config) ?, before, "nothing is written" );
  Ok (( )) }

/// L2. U (an indirect member) contains N, which x follows: N stands
/// among the novel members. Deleted there, x hides N, beside its follower
/// of N, as the followed-and-followers folder's own cut of N from U does (C-c s e on U,
/// N's line deleted under it, where x stands in N's place): N, a note x follows, stays in the followed-and-followers
/// folder, and what it contains in the mirrored-content folder. The
/// report says so, and how to stop following it.
async fn deleting_xs_own_followee_hides_it_as_the_follows_folder_does (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let originals : BTreeMap<String, String> = skg_files (config) ?;
  write_node (config, "theirs", "U", "pid: U\ntitle: U\ncontains:\n- z\n- v\n- y2\n- F\n- N\nfollows:\n- T\n") ?;
  let view : String = x_view (config) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"N" . to_string ()), "{}", view );
  let (saved, hides) = saves_reporting (
    &without_subtree (&view, member_line (&view, MIRRORED, "N")), &view, "x",
    config, tantivy, &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "N"]) );
  assert! ( follows_of (config, "x") ? . contains (&ID::from ("N")), "x still follows N" );
  assert_eq! ( hides, vec! [ format! (
    "Hides 'N' from 'x', as content of 'U'. 'N' is a note 'x' follows: it stays in the followed-and-followers folder of 'x', and what it contains stays in the mirrored-content folder. To stop following it, delete it from the followed-and-followers folder.{}",
    how_to_undo ("N") ) ] );
  assert! ( members_of (&saved, " followsFolder)") . contains (&"N" . to_string ())
            && members_of (&saved, MIRRORED) . contains (&"y" . to_string ())
            && hidden_in (&saved) . contains (&"N" . to_string ()), "{}", saved );
  let by_the_gesture : BTreeMap<String, String> = skg_files (config) ?;
  restore (config, &originals) ?;
  write_node (config, "theirs", "U", "pid: U\ntitle: U\ncontains:\n- z\n- v\n- y2\n- F\n- N\nfollows:\n- T\n") ?;
  let view : String = x_view (config) ?;
  let u_editable : String = saves_writing (
    &with_view_request_on_line (&view, member_line (&view, " followsFolder)", "U"), "editableView"), &view, "x", config, tantivy, &[] ) . await ?;
  let n_under_u : String = // drawn as x, a mirror of N, in N's place
    lines_under (&u_editable, member_line (&u_editable, " followsFolder)", "U")) . into_iter ()
    . find ( |line| line . contains ("(inPlaceOf N)") ) . unwrap () . to_string ();
  saves_writing ( &without_subtree (&u_editable, &n_under_u), &u_editable, "x", config, tantivy,
                  &["main/x.skg"] ) . await ?;
  assert_eq! ( hides_of (config, "x") ?, ids (&["w", "N"]) );
  assert! ( follows_of (config, "x") ? . contains (&ID::from ("N")) && follows_of (config, "x") ? . contains (&ID::from ("U")),
            "the followed-and-followers folder's cut follows U too, and keeps the follower of N" );
  assert! ( members_of (&x_view (config) ?, " followsFolder)") . contains (&"N" . to_string ()) );
  assert_eq! ( by_the_gesture . get ("main/x.skg") . map ( |text| text . contains ("- N") ), Some (true) );
  Ok (( )) }

/// L3 (L5). x2, a follower of N, which N contains, deleted from the novel
/// members: the save hides x2, which takes x2 out of the followed-and-followers folder
/// and everything only x2 contains (x2b) out of the folder; the report
/// says that x2 is a mirror of x and leaves the followed-and-followers folder.
async fn a_hidden_mirror_of_x_is_reported_as_one (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  write_node (config, "theirs", "N", "pid: N\ntitle: N\ncontains:\n- a\n- y\n- x2\n") ?;
  write_node (config, "main", "x2", "pid: x2\ntitle: x2\ncontains:\n- x2b\nfollows:\n- N\n") ?;
  write_node (config, "theirs", "x2b", "pid: x2b\ntitle: x2b\n") ?;
  let view : String = x_view (config) ?;
  let response : SaveResponse = save_with_baseline (
    &without_subtree (&view, member_line (&view, MIRRORED, "x2")), &view, "x", config, tantivy ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert! ( response . hides . iter () . any ( |line| line . contains ("'x2'") && line . contains ("mirror of 'x'") ),
            "the report does not say x2 is a mirror of x, now gone from its followed-and-followers folder: {:?}", response . hides );
  Ok (( )) }

/// L4. x contains y by a record in 'private'; restricted to 'main',
/// that record is out of sight and y stands novel (N shows it). y
/// deleted: the plan says nothing is hidden where x contains y after
/// the save, and it does (the supplement keeps the private record), so
/// nothing is hidden, and the report says why.
async fn a_member_x_contains_out_of_sight_is_not_hidden (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  write_node (config, "private", "x", "pid: x\ncontains:\n- y\n") ?;
  let main : SkgrepoRestriction = SkgrepoRestriction::named (config, SkgrepoName::from ("main")) ?;
  let view : String = refreshed_from (config, X_WITH_THE_FOLDER, &main, Perspective::RootHomes) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"y" . to_string ()), "{}", view );
  let response : SaveResponse = save_under (
    &without_subtree (&view, member_line (&view, MIRRORED, "y")), &view, config, tantivy, &main ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert! ( contains_of (config, "x") ? . contains (&ID::from ("y")) );
  assert_eq! ( hides_of (config, "x") ?, ids (&["w"]), "x hides y while containing it" );
  assert_eq! ( response . hides, vec! [
    "Hides nothing: 'y' left the mirrored-content folder of 'x', which contains it by a record in 'private', a skgrepo this view leaves out." . to_string () ] );
  Ok (( )) }
