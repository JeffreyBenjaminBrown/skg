// What the user adds under what the diff view rendered survives every
// rerender ('docs/diff-view.org', "What the refresh keeps").
//
// The 'users_notes' fixture: a (retitled) contains x, which b no
// longer contains and n now does; b holds x as a removed member, x's
// first occurrence, so editable there, and x's container folder holds
// a, with a's member role tree (p contains a), and n as an added
// member, but not b, which stands above it; r held h, which is
// deleted, with m in its old content; acq acquired acqd.

use skg::metadata_canon::without_viewnode_ids;
use crate::pruned_change_view::common::{
  assert_lines_in_order, insert_after_line_starting, note, open_all_changes_buffer,
  parent_line_of, rerendered_view_content, save, saved_and_rerendered,
  send_stage_and_commit_request, with_fixture};

use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::test_utils::skg_env_from_parts;
use skg::types::env::SkgEnv;

use std::error::Error;

const MEMBER_A : &str = "**** (skg node (gnid a) (skgRepos (nodeRepo main)) writeProtected";
const GRAFT_P  : &str =
  "***** (skg node (gnid p) (skgRepos (nodeRepo main)) writeProtected";

/// A note under a member of a changed container folder survives, and
/// the member's role tree is still shown around it, once.
#[test]
fn a_note_under_a_changed_folders_member_survives (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("users_notes", &["main"], |f| {
    let buffer : String = open_all_changes_buffer (f) ?;
    assert_lines_in_order (&buffer, &[ MEMBER_A, GRAFT_P ]);
    let saved : String = saved_and_rerendered ( f,
      &insert_after_line_starting ( &buffer, MEMBER_A, &note (5, "a note under a") )) ?;
    assert! ( parent_line_of (&saved, "a note under a") . starts_with (MEMBER_A), "{}", saved );
    assert_lines_in_order (&saved, &[ MEMBER_A, " a note under a\n", GRAFT_P ]);
    assert_eq! ( without_viewnode_ids (&saved) . matches (GRAFT_P) . count (), 1, "{}", saved );
    Ok (( )) }) }

/// A note under a ghost survives beside its old content,
/// and survives the ghost going stale: once stage-and-commit makes
/// the deletion part of HEAD, the ghost is entombstoned, holding the
/// note but not its old content.
#[test]
fn a_note_under_a_ghost_survives (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("users_notes", &["main"], |f| {
    let ghost : &str = "** (skg ghost (gnid h)";
    let old_member : &str =
      "*** (skg node (gnid m) (skgRepos (nodeRepo main)) (view ghostWarrant) (diff (rel removed)";
    let buffer : String = open_all_changes_buffer (f) ?;
    let saved : String = saved_and_rerendered ( f,
      &insert_after_line_starting ( &buffer, ghost, &note (3, "a note under h") )) ?;
    assert! ( parent_line_of (&saved, "a note under h") . starts_with (ghost), "{}", saved );
    assert_lines_in_order (&saved, &[ ghost, " a note under h\n", old_member ]);
    let env : SkgEnv = skg_env_from_parts (&f . config, &f . tantivy, &f . graph);
    let response : String = send_stage_and_commit_request ( f, &env,
      "((request . \"stage and commit\") (message-lines \"commit\") (confirmed . t))\n" ) ?;
    let committed : String = rerendered_view_content (&response);
    assert_eq! ( parent_line_of (&committed, "a note under h"), "** (skg tombstone)",
                 "{}", committed );
    assert! ( ! without_viewnode_ids (&committed) . contains (old_member), "{}", committed );
    Ok (( )) }) }

/// A note typed under a ghost, whose claims the save does not read,
/// is saved as an orphan, and the save warns of it.
#[test]
fn a_note_under_a_ghost_is_warned_of_as_an_orphan (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("users_notes", &["main"], |f| {
    let ghost : &str = "** (skg ghost (gnid h)";
    let buffer : String = open_all_changes_buffer (f) ?;
    let response : SaveResponse = save ( f,
      &insert_after_line_starting ( &buffer, ghost, &note (3, "a note under h") )) ?;
    assert! ( response . errors . is_empty (), "{:?}", response . errors );
    let orphans : Vec<&String> = response . warnings . iter ()
      . filter ( |warning| warning . starts_with ("Created an orphan") )
      . collect ();
    assert_eq! ( orphans . len (), 1, "{:?}", response . warnings );
    assert! ( orphans [0] . contains ("*** a note under h\n"), "{}", orphans [0] );
    Ok (( )) }) }

/// A note placed in the "it acquired" folder survives beside the
/// acquiree's ghost.
#[test]
fn a_note_in_the_acquired_folder_survives (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("users_notes", &["main"], |f| {
    let folder : &str = "** (skg acquiredFolder)";
    let buffer : String = open_all_changes_buffer (f) ?;
    let saved : String = saved_and_rerendered ( f,
      &insert_after_line_starting ( &buffer, folder, &note (3, "a placed note") )) ?;
    assert! ( parent_line_of (&saved, "a placed note") . starts_with (folder), "{}", saved );
    assert_lines_in_order (&saved, &[
      folder, " a placed note\n", "*** (skg ghost (gnid acqd)" ]);
    Ok (( )) }) }

/// A note under a removed member survives the member going stale:
/// once stage-and-commit makes the removal part of HEAD, the member
/// is a plain occurrence claiming nothing, still holding the note.
#[test]
fn a_note_under_a_removed_member_survives_it_going_stale (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("users_notes", &["main"], |f| {
    let removed : &str = "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim ";
    let buffer : String = open_all_changes_buffer (f) ?;
    let saved : String = saved_and_rerendered ( f,
      &insert_after_line_starting ( &buffer, removed, &note (3, "a note under x") )) ?;
    let parent : String = parent_line_of (&saved, "a note under x");
    assert! ( parent . starts_with (removed) && parent . contains ("(diff (rel removed)"),
              "{}", saved );
    let env : SkgEnv = skg_env_from_parts (&f . config, &f . tantivy, &f . graph);
    let response : String = send_stage_and_commit_request ( f, &env,
      "((request . \"stage and commit\") (message-lines \"commit\") (confirmed . t))\n" ) ?;
    assert! ( response . contains ("(commits ((\"main\" "), "{}", response );
    let committed : String = rerendered_view_content (&response);
    let parent : String = parent_line_of (&committed, "a note under x");
    assert! ( parent . starts_with (removed) && ! parent . contains ("(diff"),
              "the note stands under a plain occurrence of x claiming nothing:\n{}", committed );
    assert_lines_in_order (&committed, &[
      "* (skg node (gnid b)", removed, " a note under x\n" ]);
    Ok (( )) }) }
