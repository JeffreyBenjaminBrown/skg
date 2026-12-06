// cargo nextest run --test grouped_saves -E 'test(write_protected_made_editable::)'
//
// An occurrence the view drew write-protected, which the saved buffer
// holds editable, is refused in every save, and nothing is written
// ('error_for_occurrences_made_editable_by_their_lines' in
// 'server/from_text/write_protected_edits.rs'): read from its line
// alone it would erase an owned note's body and content, or follow a
// foreign note empty. Asked for (C-c s e), it is drawn editable with
// its content, and then edited. Each buffer is saved as a client saves
// it, carrying the view the server drew as its baseline.
//
// Fixture: r contains n, m and f. n (owned, with a body) contains nc; m
// contains n, so r's view draws n twice, the second a repeat,
// write-protected. f (foreign, with a body) contains fc.

use std::error::Error;
use std::iter;

use crate::view_and_save_helpers::{
  drawn, line_of, node_from_disk, refused, save_with_baseline, saves_writing, under,
  view_of, with_view_request, with_view_request_on_line, without_subtree_of};
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::in_rust_graph::InRustGraphHandle;
use skg::metadata_canon::without_viewnode_ids;
use skg::reset_then_run_subtest;
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::test_utils::{
  empty_views_state, graph_handle_from_config, run_with_shared_test_stores,
  save_with_baseline_ignoring_streamed_messages};
use skg::types::config::SkgConfig;
use skg::types::errors::{SaveError, format_save_error_as_org};
use skg::types::misc::{ID, TantivyIndex, members_of};
use skg::types::nodes::complete::Graphnode;
use skg::types::views_state::ViewforestId;

const FIXTURES : &str = "tests/write_protected_made_editable/fixtures";

/// What every such refusal says once, however many headlines it names.
const ADVICE : &str = "If you undid past a save or a redraw, this buffer is older than the view the server last drew: redo, or reopen the view";

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-write-protected-made-editable",
    |s| Box::pin ( async move {
      for with_viewnode_ids in [false, true] {
        reset_then_run_subtest! (s . reset (FIXTURES),
          a_mark_removed_by_hand_is_refused (&s . config, &mut s . tantivy, with_viewnode_ids) . await); }
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_preview_is_refused_as_the_save_is (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        asked_editable_an_owned_note_is_drawn_with_its_content_and_edited (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        asked_editable_a_foreign_note_follows_with_its_content (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_editable_occurrence_deleted_and_a_repeat_unmarked_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        an_undo_past_a_redraw_is_refused_and_says_so (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        lines_the_view_did_not_draw_are_not_refused_by_this_rule (&s . config, &mut s . tantivy) . await);
      Ok (( )) } )) }

//
// Helpers
//

/// What the refusal names of a single headline.
fn made_editable (
  title : &str,
) -> String {
  format! ( "'{}' was drawn write-protected and is editable here", title ) }

/// 'buf' with the 'writeProtected' mark removed from 'line'.
fn unmarked (
  buf  : &str,
  line : &str,
) -> String {
  assert! ( line . contains (" writeProtected"), "{} is write-protected:\n{}", line, buf );
  buf . replacen ( line, &line . replacen (" writeProtected", "", 1), 1 ) }

/// The line of 'buf' showing 'gnid' at 'depth' stars.
fn line_at_depth<'a> (
  buf   : &'a str,
  gnid  : &str,
  depth : usize,
) -> &'a str {
  let stars : String = format! ( "{} ", "*" . repeat (depth) );
  buf . lines ()
    . find ( |line| line . starts_with (&stars) && line . contains (&format! ("(gnid {})", gnid)) )
    . unwrap_or_else ( || panic! ( "no line shows {} at depth {}:\n{}", gnid, depth, buf )) }

/// r's view as the server draws it, with viewnode IDs: n editable
/// under r, with its body and nc, and write-protected under m, a
/// repeat.
async fn r_view (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<String, Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "r") ?;
  let view : String = drawn (&view, "r", config, tantivy) . await ?;
  assert! ( ! line_at_depth (&view, "n", 2) . contains ("writeProtected")
            && line_at_depth (&view, "n", 3) . contains ("writeProtected"),
            "n is editable under r, write-protected under m:\n{}", view );
  Ok (view) }

/// r's view after C-c s w on n and on f, then a save: both drawn
/// write-protected, showing none of their content. With viewnode IDs
/// or without.
async fn n_and_f_write_protected (
  config            : &SkgConfig,
  tantivy           : &mut TantivyIndex,
  with_viewnode_ids : bool,
) -> Result<String, Box<dyn Error>> {
  let view : String = r_view (config, tantivy) . await ?;
  let asked : String = with_view_request (
    &with_view_request (&view, "n", "writeProtectedView"), "f", "writeProtectedView" );
  let redrawn : String = saves_writing (&asked, &view, "r", config, tantivy, &[]) . await ?;
  for gnid in ["n", "f"] {
    assert! ( line_at_depth (&redrawn, gnid, 2) . contains ("writeProtected"),
              "{} is drawn write-protected:\n{}", gnid, redrawn ); }
  Ok ( if with_viewnode_ids { redrawn } else { without_viewnode_ids (&redrawn) } ) }

/// The note 'pid' on disk keeps its body and its content.
fn keeps_its_body_and_content (
  config  : &SkgConfig,
  pid     : &str,
  body    : &str,
  content : &[&str],
) -> Result<(), Box<dyn Error>> {
  let node : Graphnode = node_from_disk (config, pid) ?;
  assert_eq! ( node . body . as_deref (), Some (body), "{:?}", node );
  assert_eq! ( members_of (&node . contains),
               content . iter () . map ( |pid| ID::from (*pid) ) . collect::<Vec<ID>> () );
  Ok (( )) }

//
// The sub-tests
//

/// n (owned) and f (foreign), drawn write-protected, each with its
/// mark removed: refused, nothing written. Both at once: one refusal
/// naming both, its advice said once.
async fn a_mark_removed_by_hand_is_refused (
  config            : &SkgConfig,
  tantivy           : &mut TantivyIndex,
  with_viewnode_ids : bool,
) -> Result<(), Box<dyn Error>> {
  let view : String = n_and_f_write_protected (config, tantivy, with_viewnode_ids) . await ?;
  for gnid in ["n", "f"] {
    refused ( &unmarked (&view, line_at_depth (&view, gnid, 2)), &view, "r", config, tantivy,
              &[ &made_editable (gnid), ADVICE,
                 "restore it and ask for an editable view instead (C-c s e; in skg-for-ai, the word 'editable')" ]
    ) . await ?; }
  let both : String = unmarked (
    &unmarked (&view, line_at_depth (&view, "n", 2)),
    line_at_depth (&unmarked (&view, line_at_depth (&view, "n", 2)), "f", 2) );
  let refusal : String = refused (
    &both, &view, "r", config, tantivy,
    &[ "'n' and 'f' were drawn write-protected and are editable here" ] ) . await ?;
  assert_eq! ( refusal . matches (ADVICE) . count (), 1, "{}", refusal );
  keeps_its_body_and_content (config, "n", "The body of n.", &["nc"]) ?;
  keeps_its_body_and_content (config, "f", "The body of f.", &["fc"]) ?;
  Ok (( )) }

/// A preview (skg-for-ai's 'save' without '--yes') is refused alike.
async fn a_preview_is_refused_as_the_save_is (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = n_and_f_write_protected (config, tantivy, true) . await ?;
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let refusal : String = match save_with_baseline_ignoring_streamed_messages (
    &unmarked (&view, line_at_depth (&view, "n", 2)), &view, config, tantivy, &graph,
    &Ok ( ViewforestId::ContentView ("view of r" . to_string ()) ),
    &mut empty_views_state (), false, true ) . await
  { Ok (response) => format! ("{:?}", response . errors),
    Err (error) => match error . downcast_ref::<SaveError> () {
      Some (save_error) => format_save_error_as_org (save_error),
      None => error . to_string (), }, };
  assert! ( refusal . contains (&made_editable ("n")), "{}", refusal );
  Ok (( )) }

/// C-c s e on n, drawn write-protected: the request keeps the mark, so
/// the save is not refused; the redraw shows n editable with its body
/// and nc. n retitled there and saved: n keeps its body and content.
async fn asked_editable_an_owned_note_is_drawn_with_its_content_and_edited (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = n_and_f_write_protected (config, tantivy, true) . await ?;
  let asked : String = with_view_request (&view, "n", "editableView");
  assert! ( line_of (&asked, "n") . contains ("writeProtected"), "{}", asked );
  let n_editable : String = saves_writing (&asked, &view, "r", config, tantivy, &[]) . await ?;
  let n_line : &str = line_at_depth (&n_editable, "n", 2);
  assert! ( ! n_line . contains ("writeProtected"), "{}", n_editable );
  assert! ( n_editable . contains (&format! ("{}\nThe body of n.\n", n_line))
            && line_at_depth (&n_editable, "nc", 3) . len () > 0,
            "n is drawn with its body and nc:\n{}", n_editable );
  let retitled : String = n_editable . replacen ( n_line, &format! ("{} retitled", n_line), 1 );
  saves_writing (&retitled, &n_editable, "r", config, tantivy, &["main/n.skg"]) . await ?;
  assert_eq! ( node_from_disk (config, "n") ? . title, "n retitled" );
  keeps_its_body_and_content (config, "n", "The body of n.", &["nc"]) ?;
  Ok (( )) }

/// C-c s e on f, foreign, drawn write-protected; f retitled in the
/// redraw and saved (the follower approved): the clone takes f's body and
/// its content fc.
async fn asked_editable_a_foreign_note_follows_with_its_content (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = n_and_f_write_protected (config, tantivy, true) . await ?;
  let f_editable : String = saves_writing (
    &with_view_request (&view, "f", "editableView"), &view, "r", config, tantivy, &[] ) . await ?;
  let f_line : &str = line_at_depth (&f_editable, "f", 2);
  assert! ( ! f_line . contains ("writeProtected"), "{}", f_editable );
  let retitled : String = f_editable . replacen ( f_line, &format! ("{} retitled", f_line), 1 );
  let response : SaveResponse = save_with_baseline (&retitled, &f_editable, "r", config, tantivy) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  let clone : Graphnode = read_all_skg_files_from_skgrepos (config) ? . into_iter ()
    . find ( |node| node . title == "f retitled" )
    . ok_or ("no clone of f was written") ?;
  keeps_its_body_and_content (config, clone . pid . as_str (), "The body of f.", &["fc"]) ?;
  Ok (( )) }

/// n's editable occurrence under r deleted, and its repeat under m
/// (write-protected) unmarked, in one save: the viewnode ID names the
/// occurrence the view drew write-protected. Refused.
async fn the_editable_occurrence_deleted_and_a_repeat_unmarked_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = r_view (config, tantivy) . await ?;
  let without_editable_n : String = without_subtree_of (&view, "n");
  let changed : String = unmarked ( &without_editable_n, line_of (&without_editable_n, "n") );
  refused ( &changed, &view, "r", config, tantivy, &[ &made_editable ("n") ] ) . await ?;
  Ok (( )) }

/// An undo past a redraw that moved which occurrence is
/// write-protected brings back text the view no longer draws. After
/// C-c s e on n's repeat (editability moves there, n under r becomes
/// write-protected), the undone text is refused, and the refusal says
/// that an undo causes it and reopening mends it. After C-c s w on n
/// and f, undone: one refusal names both, the advice once.
async fn an_undo_past_a_redraw_is_refused_and_says_so (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = r_view (config, tantivy) . await ?;
  let asked : String = with_view_request_on_line (
    &view, line_at_depth (&view, "n", 3), "editableView" );
  let moved : String = saves_writing (&asked, &view, "r", config, tantivy, &[]) . await ?;
  assert! ( line_at_depth (&moved, "n", 2) . contains ("writeProtected")
            && ! line_at_depth (&moved, "n", 3) . contains ("writeProtected"),
            "editability moved to n's repeat:\n{}", moved );
  for undone in [ &asked, &view ] {
    refused ( undone, &moved, "r", config, tantivy, &[ &made_editable ("n"), ADVICE ] ) . await ?; }
  let asked_protected : String = with_view_request (
    &with_view_request (&view, "n", "writeProtectedView"), "f", "writeProtectedView" );
  let protected : String = saves_writing (&asked_protected, &view, "r", config, tantivy, &[]) . await ?;
  let refusal : String = refused (
    &asked_protected, &protected, "r", config, tantivy,
    &[ "'n' and 'f' were drawn write-protected and are editable here", ADVICE ] ) . await ?;
  assert_eq! ( refusal . matches (ADVICE) . count (), 1, "{}", refusal );
  Ok (( )) }

/// Where r's view draws n write-protected only, an editable copy of n
/// with its body and nc pasted from another view in place of its
/// subtree (its
/// viewnode ID one this view never drew), or typed without one, is new
/// here: saved, writing nothing, as it shows what n holds.
async fn lines_the_view_did_not_draw_are_not_refused_by_this_rule (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = n_and_f_write_protected (config, tantivy, true) . await ?;
  for pasted in [
    "** (skg (vnid zz1) node (gnid n) (skgRepos (nodeRepo main))) n\nThe body of n.\n*** (skg (vnid zz2) node (gnid nc) (skgRepos (nodeRepo main))) nc\n",
    "** (skg node (gnid n) (skgRepos (nodeRepo main))) n\nThe body of n.\n*** (skg node (gnid nc) (skgRepos (nodeRepo main))) nc\n", ]
  { assert! ( ! view . contains ("(vnid zz1)") && ! view . contains ("(vnid zz2)"), "{}", view );
    let subtree : String =
      // n under r, and what C-c s w left under it
      iter::once ( line_at_depth (&view, "n", 2) ) . chain ( under (&view, "n") )
      . map ( |line| format! ("{}\n", line) ) . collect ();
    let replaced : String = view . replacen ( &subtree, pasted, 1 );
    saves_writing (&replaced, &view, "r", config, tantivy, &[]) . await ?; }
  keeps_its_body_and_content (config, "n", "The body of n.", &["nc"]) ?;
  Ok (( )) }
