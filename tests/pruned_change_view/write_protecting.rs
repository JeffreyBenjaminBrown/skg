// A save judges a write-protected occurrence by the graph alone
// ('errors_for_writeProtected_occurrences'), so in a buffer of the
// diff view a save may write-protect the only editable
// occurrence of a node of U. The 'shared' fixture (one skgrepo,
// main): x and y, whose bodies changed, each contain n, which
// contains a, whose body changed, and b, unchanged. So n, a node of
// U, is shown editable under x and write-protected under y.

use skg::skgrepo_sets::SkgrepoRestriction;
use skg::metadata_canon::without_viewnode_ids;
use crate::git_fixture::{Fixture, skg_files};
use crate::pruned_change_view::common::{
  line_start_of, node_lines, open_all_changes_buffer, requesting_editable_at, save,
  with_fixture};

use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::test_utils::save_ignoring_streamed_messages;
use skg::test_utils::multi_root_view;
use skg::types::errors::{BufferValidationError, SaveError};
use skg::types::misc::ID;
use skg::types::views_state::ViewforestId;
use skg::types::viewnode::Viewnode;

use ego_tree::Tree;
use std::collections::BTreeMap;
use futures::executor::block_on;
use std::error::Error;

const N_UNDER_Y : &str = "** (skg node (gnid n) (skgRepos (nodeRepo main)) writeProtected ";

/// 'buffer' with the first line at 'depth' (its leading stars) that
/// shows 'node' editable made write-protected, without its body, and
/// its child vognodes claiming nothing, since a write-protected
/// occurrence holds none.
fn write_protecting_at (
  buffer : &str,
  depth  : &str,
  node   : &str,
) -> String {
  let atom : String = format! ("node (gnid {}) (skgRepos (nodeRepo main)) ", node);
  let child_depth : String = format! ("{}*", depth);
  let mut found : bool = false;
  let mut in_subtree : bool = false;
  let lines : Vec<String> = buffer . split_inclusive ('\n')
    . map ( |line| {
      let stars : &str = line . split (' ') . next () . unwrap_or ("");
      if in_subtree && stars . len () <= depth . len ()
         && line . starts_with ('*')
      { in_subtree = false; }
      if ! found && line . starts_with (&format! ("{} (skg ", depth))
         && without_viewnode_ids (line) . contains (&atom) && ! line . contains ("writeProtected")
      { found = true;
        in_subtree = true;
        line . replacen ( "(skgRepos (nodeRepo main)) ", "(skgRepos (nodeRepo main)) writeProtected ", 1 ) }
      else if in_subtree && stars == child_depth
              && line . contains (" node (gnid ")
      { line . replacen ( "(skgRepos (nodeRepo main)) ", "(skgRepos (nodeRepo main)) noClaim ", 1 ) }
      else { line . to_string () } } )
    . collect ();
  assert! ( found, "no editable {} at depth {:?}:\n{}", node, depth, buffer );
  let mut in_body : bool = false;
  lines . into_iter ()
    . filter ( |line| {
      if line . starts_with ('*') {
        in_body = line . contains ("writeProtected ")
                  && line . contains (&atom . replacen (
                       "(skgRepos (nodeRepo main)) ", "(skgRepos (nodeRepo main)) writeProtected ", 1 ));
        return true; }
      ! in_body } )
    . collect::<Vec<String>> () . concat () }

/// The errors of a save that must be refused.
fn refusal_errors (
  f    : &mut Fixture,
  text : &str,
) -> Vec<BufferValidationError> {
  match save (f, text) {
    Err (error) => match error . downcast::<SaveError> () {
      Ok (save_error) => match *save_error {
        SaveError::BufferValidationErrors { errors, .. } => errors,
        other => panic! ( "expected validation errors, got {:?}", other ), },
      Err (other) => panic! ( "expected a SaveError, got {:?}", other ), },
    Ok (response) => panic! (
      "the save must be refused, got errors {:?}:\n{}",
      response . errors, response . saved_view ), } }

/// c, typed under a and so created, is a node of U whose creation is
/// marked processed. Write-protecting its only editable occurrence saves,
/// c keeps its processed facts, and the save, which would leave c held
/// definitively nowhere, makes it editable again: no change is counted
/// as not editable.
#[test]
fn write_protecting_the_only_editable_occurrence_of_a_node_of_u_saves_and_is_undone (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("shared", &["main"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let b_under_x : usize = line_start_of (&buffer, "*** (skg node (gnid b) ")
      . expect ("b is shown under n under x");
    let created : String = save ( f, &format! (
      "{}**** (skg node (gnid c) (skgRepos (nodeRepo main))) c\n{}",
      &buffer [.. b_under_x], &buffer [b_under_x ..] )) ? . saved_view;
    let c_line : &str = created . lines ()
      . find ( |line| line . contains ("node (gnid c) ") )
      . expect ("c is shown");
    let marked : String = save ( f, &created . replacen (
      c_line, &c_line . replacen (
        "(diff ", "(editRequest (processed node rel)) (diff ", 1 ), 1 )) ?
      . saved_view;
    assert! ( node_lines (&marked, "c") [0] . contains ("(processed "), "{}", marked );
    let response : SaveResponse =
      save ( f, &write_protecting_at (&marked, "****", "c") ) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    assert! ( node_lines (&response . saved_view, "c") . iter ()
                . all ( |line| line . contains ("(processed ") ),
              "{}", response . saved_view );
    assert! ( node_lines (&response . saved_view, "c") . iter ()
                . any ( |line| ! line . contains ("writeProtected") ),
              "c is editable again:\n{}", response . saved_view );
    assert_eq! ( response . processed_summary . unwrap () . changes_not_editable_here, 0 );
    Ok (( )) }) }

/// A child typed under n under y, a write-protected occurrence,
/// claims nothing there: the save takes it, as it takes one marked
/// as not affecting its parent, and the buffer shows it under n
/// again, unwarranted.
#[test]
fn a_child_typed_under_a_writeProtected_occurrence_is_a_note (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("shared", &["main"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let n_under_y_line : &str = buffer . lines ()
      . find ( |line| without_viewnode_ids (line) . starts_with (N_UNDER_Y) )
      . expect ("n is shown write-protected under y");
    let typed : String = buffer . replacen (
      n_under_y_line, &format! ("{}\n*** typed child", n_under_y_line), 1 );
    let response : SaveResponse = save (f, &typed) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    let saved : String = without_viewnode_ids (&response . saved_view);
    let typed_line : &str = saved . lines ()
      . find ( |line| line . ends_with (" typed child") )
      . unwrap_or_else ( || panic! ("the typed child must stay:\n{}", saved) );
    assert! ( typed_line . starts_with ("*** ") && typed_line . contains ("noWarrant"),
              "{}", saved );
    Ok (( )) }) }

/// Write-protecting n under x (its children coming to claim nothing)
/// while requesting n under y moves editability there: n is editable
/// under y and write-protected under x, and a is shown once under each.
#[test]
fn write_protecting_one_occurrence_and_requesting_another_moves_editability (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("shared", &["main"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let edited : String = requesting_editable_at (
      &write_protecting_at (&buffer, "**", "n"), N_UNDER_Y );
    let response : SaveResponse = save (f, &edited) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    let saved : String = response . saved_view;
    let n_lines : Vec<String> = node_lines (&saved, "n");
    assert! ( line_start_of (&saved, "* (skg node (gnid x) ")
              < line_start_of (&saved, "* (skg node (gnid y) ")
              && n_lines . len () == 2,
              "n must be shown under x, then under y:\n{}", saved );
    assert! ( n_lines [0] . contains ("writeProtected"), "{}", saved );
    assert! ( ! n_lines [1] . contains ("writeProtected"), "{}", saved );
    assert_eq! ( node_lines (&saved, "a") . len (), 2, "{}", saved );
    assert! ( ! saved . contains ("viewRequests"), "{}", saved );
    Ok (( )) }) }

/// b is outside U. Once a request on n under y made b editable there
/// (the cascade), write-protecting that occurrence, b's only editable
/// one, saves.
#[test]
fn write_protecting_a_node_outside_u_saves (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("shared", &["main"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let moved : String = save ( f, &requesting_editable_at (&buffer, N_UNDER_Y) ) ?
      . saved_view;
    assert! ( node_lines (&moved, "b") . iter ()
                . any ( |line| ! line . contains ("writeProtected") ),
              "b must be editable under y:\n{}", moved );
    let response : SaveResponse =
      save ( f, &write_protecting_at (&moved, "***", "b") ) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    assert! ( node_lines (&response . saved_view, "b") . iter ()
                . all ( |line| line . contains ("writeProtected") ),
              "{}", response . saved_view );
    Ok (( )) }) }

/// In a content view proper, write-protecting n, its root, whose
/// content a and b are shown, saves: under a write-protected
/// occurrence no child claims membership, so nothing is refused.
#[test]
fn in_a_content_view_write_protecting_an_occurrence_with_content_saves (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("shared", &["main"], |f| {
    let viewforest_id : ViewforestId = ViewforestId::ContentView ("content-view-of-n" . to_string ());
    let (text, pids, tree) : (String, Vec<ID>, Tree<Viewnode>) =
      multi_root_view ( &f . config, Some (&f . tantivy), &[ ID::from ("n") ] ) ?;
    f . views_state . open_views . register_view (
      &f . graph . load_full (), viewforest_id . clone (), tree, &pids, &SkgrepoRestriction::unrestricted (&f . config) );
    assert! ( without_viewnode_ids (&text) . starts_with ("* (skg node (gnid n) (skgRepos (nodeRepo main)) ")
              && ! text . lines () . next () . unwrap () . contains ("writeProtected")
              && node_lines (&text, "a") . len () == 1,
              "n must be the editable root, with a under it:\n{}", text );
    let write_protected : String = text . replacen (
      "(skgRepos (nodeRepo main)) ", "(skgRepos (nodeRepo main)) writeProtected ", 1 );
    let response : SaveResponse = block_on (
      save_ignoring_streamed_messages (
        &write_protected,
        &f . config, &f . tantivy, &f . graph,
        &Ok (viewforest_id), &mut f . views_state )) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    assert! ( response . saved_view . lines () . next () . unwrap () . contains ("writeProtected"),
              "{}", response . saved_view );
    Ok (( )) }) }

/// c, typed under n under x and so created, carries change facts. A
/// write-protect request on n under x and an editable-view request
/// on n under y, in one save, move n's editability; its content keeps
/// its own: a and c (in U) stay editable under x, c keeping its change
/// facts, and are write-protected under y, while b, outside U, becomes
/// editable under y, where the request extends n's content. An
/// editable-view request on n under x moves n's editability back, and
/// a, b and c are shown once under each n, claiming as members under
/// the editable one.
#[test]
fn a_writeProtect_request_and_an_editable_request_move_editability_and_back (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("shared", &["main"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let b_under_x : usize = line_start_of (&buffer, "*** (skg node (gnid b) ")
      . expect ("b is shown under n under x");
    let created : String = save ( f, &format! (
      "{}*** (skg node (gnid c) (skgRepos (nodeRepo main))) c\n{}",
      &buffer [.. b_under_x], &buffer [b_under_x ..] )) ? . saved_view;
    assert! ( node_lines (&created, "c") [0] . contains ("(diff "), "{}", created );
    // c, new, shows its containers, so n and its content recur deeper.
    let at_depth = |buffer : &'_ str, stars : &str, node : &str| -> Vec<String> {
      node_lines (buffer, node) . into_iter ()
        . filter ( |line| line . starts_with (&format! ("{} (skg ", stars)) )
        . map ( |line| line . to_string () ) . collect () };
    let n_under_x : &str = "\n** (skg bodyFolded node (gnid n) (skgRepos (nodeRepo main)) ";
    let edited : String = requesting_editable_at (
      &created . replacen (
        n_under_x,
        &format! ( "{}(viewRequests writeProtectedView) ", n_under_x ), 1 ),
      &format! ("\n{}", N_UNDER_Y) );
    let response : SaveResponse = save (f, &edited) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    let moved : String = response . saved_view;
    let n_lines : Vec<String> = at_depth (&moved, "**", "n");
    assert! ( n_lines . len () == 2
              && n_lines [0] . contains ("writeProtected")
              && ! n_lines [1] . contains ("writeProtected"),
              "n must be write-protected under x and editable under y:\n{}", moved );
    assert! ( ! moved . contains ("viewRequests"), "{}", moved );
    for (child, editable_under_x) in [ ("a", true), ("b", false), ("c", true) ] {
      let lines : Vec<String> = at_depth (&moved, "***", child);
      assert! ( lines . len () == 2 // under a write-protected n, no claim atom
                && ! lines [0] . contains ("noClaim")
                && lines [0] . contains ("writeProtected") != editable_under_x
                && ! lines [1] . contains ("noClaim")
                && lines [1] . contains ("writeProtected") == editable_under_x,
                "{} must be shown once under each n:\n{}", child, moved ); }
    assert! ( at_depth (&moved, "***", "c") [0] . contains ("(diff "),
              "c keeps its change facts under x:\n{}", moved );
    let moved_back : String = save (
      f, &requesting_editable_at (&moved, "\n** (skg bodyFolded node (gnid n) (skgRepos (nodeRepo main)) writeProtected ") ) ?
      . saved_view;
    let n_lines : Vec<String> = at_depth (&moved_back, "**", "n");
    assert! ( n_lines . len () == 2
              && ! n_lines [0] . contains ("writeProtected")
              && n_lines [1] . contains ("writeProtected"),
              "n must be editable under x again:\n{}", moved_back );
    for child in ["a", "b", "c"] {
      let lines : Vec<String> = at_depth (&moved_back, "***", child);
      assert! ( lines . len () == 2
                && ! lines [0] . contains ("noClaim"),
                "{} must be n's member under x again:\n{}", child, moved_back ); }
    Ok (( )) }) }

/// In the 'kinds' fixture the worktree removed sub's follower of s1, so
/// the buffer shows s1's followed-and-followers folder holding sub as a removed member
/// marked '(diff (rel removed))', claiming nothing (it never followed
/// s1's side). Write-protected, s1 saves unchanged: the save does not
/// check a write-protected occurrence's partner folders.
#[test]
fn a_writeProtected_occurrence_showing_a_removed_partner_saves_unchanged (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("kinds", &["public", "private"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let s1_root : &str = buffer . lines ()
      . find ( |line| without_viewnode_ids (line) . starts_with ("* (skg node (gnid s1) (skgRepos (nodeRepo public)) ") )
      . expect ("s1 is a root");
    let text : String = buffer . replacen ( s1_root, &s1_root . replacen (
      "(skgRepos (nodeRepo public)) ", "(skgRepos (nodeRepo public)) writeProtected ", 1 ), 1 );
    let text_without_viewnode_ids : String = without_viewnode_ids (&text);
    let s1_and_folder : Vec<&str> = text_without_viewnode_ids . lines ()
      . skip_while ( |line| ! without_viewnode_ids (line) . starts_with ("* (skg node (gnid s1) ") )
      . take (3) . collect ();
    assert! ( s1_and_folder [0] . contains ("writeProtected")
              && s1_and_folder [1] == "** (skg followsFolder)"
              && without_viewnode_ids (s1_and_folder [2]) . starts_with ("*** (skg node (gnid sub) ")
              && s1_and_folder [2] . ends_with ("(diff (rel removed) (properties changed) (leaves 2 node rel))) sub"),
              "s1 must be write-protected, showing sub as a removed member:\n{}",
              text );
    let files_before : BTreeMap<String, String> = skg_files (f) ?;
    let response : SaveResponse = save (f, &text) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    assert_eq! ( skg_files (f) ?, files_before );
    assert! ( without_viewnode_ids (&response . saved_view) . contains ("(diff (rel removed) (properties changed) (leaves 2 node rel))) sub"),
              "{}", response . saved_view );
    Ok (( )) }) }

/// The kinds buffer's line showing ctx, unchanged and write-protected
/// in ct's content, with 'replace' applied to it.
fn editing_ctx (
  buffer  : &str,
  replace : impl Fn (&str) -> String,
) -> String {
  let ctx : &str = buffer . lines ()
    . find ( |line| without_viewnode_ids (line) . starts_with (
      "** (skg node (gnid ctx) (skgRepos (nodeRepo public)) writeProtected ") )
    . expect ("ctx is shown write-protected in ct's content");
  buffer . replacen ( ctx, &replace (ctx), 1 ) }

/// In the 'kinds' fixture ctx, unchanged, is shown write-protected in
/// ct's content. Shown there with another home skgrepo, it is
/// refused, naming the home skgrepo.
#[test]
fn a_writeProtected_occurrence_with_another_home_skgrepo_is_refused (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("kinds", &["public", "private"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let errors : Vec<BufferValidationError> = refusal_errors ( f, &editing_ctx (
      &buffer, |line| line . replacen ("(skgRepos (nodeRepo public))", "(skgRepos (nodeRepo private))", 1) ));
    assert! ( matches! (
      &errors [..],
      [ BufferValidationError::EditedWriteProtectedOccurrence {
          gnid, changes, .. } ]
      if *gnid == ID::from ("ctx")
         && *changes == vec! [
           "home skgrepo private differs from the graph's public" . to_string () ] ),
      "{:?}", errors );
    Ok (( )) }) }

/// An ID folder and a flags folder under the write-protected ctx
/// (see the previous test) are checked as under any recorder: saying
/// what the graph says, they save, and so does an ID folder holding
/// an ID beyond ctx's, which claims nothing there; an ID folder
/// lacking ctx's ID, and a flags folder saying more, are refused.
#[test]
fn id_and_flags_folders_under_a_writeProtected_occurrence_are_checked (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("kinds", &["public", "private"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let with_folder = |folder : &str| -> String {
      editing_ctx ( &buffer, |line| format! ("{}\n{}", line, folder) ) };
    for agreeing in [ "*** (skg idFolder)\n**** (skg id) ctx",
                      "*** (skg idFolder)\n**** (skg id) ctx\n**** (skg id) ctx-too",
                      "*** (skg flagsFolder)" ] {
      let response : SaveResponse = save ( f, &with_folder (agreeing) ) ?;
      assert! ( response . errors . is_empty (),
                "{:?} must save, got {:?}", agreeing, response . errors ); }
    let errors : Vec<BufferValidationError> = refusal_errors (
      f, &with_folder ("*** (skg idFolder)\n**** (skg id) ctx-too") );
    assert! ( matches! (
      &errors [..],
      [ BufferValidationError::IDFolder_Edited (recorder, _, _, _) ]
      if *recorder == ID::from ("ctx") ),
      "{:?}", errors );
    let errors : Vec<BufferValidationError> = refusal_errors (
      f, &with_folder ("*** (skg flagsFolder)\n**** (skg (flag noSearchMatching))") );
    assert! ( matches! (
      &errors [..],
      [ BufferValidationError::FlagsSurfaceEdited { recorder_gnid, .. } ]
      if *recorder_gnid == ID::from ("ctx") ),
      "{:?}", errors );
    Ok (( )) }) }

/// Typed under n under y, claiming nothing, b (folded) then a are n's
/// content in the wrong order. An editable-view request there makes
/// that occurrence editable; it keeps their viewnodes (b stays
/// folded), still claiming nothing (a claim is the user's to make),
/// and moves them into content order: a, then b.
#[test]
fn an_adopted_child_moves_into_content_order (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("shared", &["main"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    let n_under_y_line : &str = buffer . lines ()
      . find ( |line| without_viewnode_ids (line) . starts_with (N_UNDER_Y) )
      . expect ("n is shown write-protected under y");
    let typed : String = buffer . replacen ( n_under_y_line, &format! (
      "{}\n{}\n{}", n_under_y_line,
      "*** (skg folded node (gnid b) (skgRepos (nodeRepo main)) noClaim writeProtected) b",
      "*** (skg node (gnid a) (skgRepos (nodeRepo main)) noClaim writeProtected) a" ), 1 );
    let response : SaveResponse =
      save ( f, &requesting_editable_at (&typed, N_UNDER_Y) ) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    let saved : String = response . saved_view;
    let under_y : Vec<&str> = saved . lines ()
      . skip_while ( |line| ! without_viewnode_ids (line) . starts_with ("* (skg node (gnid y) ") )
      . filter ( |line| without_viewnode_ids (line) . starts_with ("** (skg ")
                        || without_viewnode_ids (line) . starts_with ("*** (skg ") )
      . filter ( |line| line . contains ("node (gnid ") )
      . collect ();
    assert! ( under_y . len () == 3
              && under_y [0] . contains ("node (gnid n) ")
              && ! under_y [0] . contains ("writeProtected")
              && without_viewnode_ids (under_y [1]) . starts_with ("*** (skg node (gnid a) ")
              && without_viewnode_ids (under_y [2]) . starts_with ("*** (skg folded node (gnid b) ")
              && under_y [1 ..] . iter () . all ( |line| line . contains ("noClaim") ),
              "n under y must be editable, its members a then b, b folded:\n{}",
              saved );
    Ok (( )) }) }
