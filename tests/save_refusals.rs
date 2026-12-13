// cargo nextest run --test grouped_saves -E 'test(save_refusals::)'
//
// The answer to each refusal of a save, byte for byte as the save
// handler sends it: the refusals 'refusal_with_parse_warnings' makes
// and 'error_and_warnings_of_pipeline_error' formats
// ('server/serve/handlers/save_buffer.rs'), with the parse's warnings
// after them, in order. Each saved buffer but the empty one carries
// text on two folder headlines, whose two warnings ride along; the
// refusal of an unreadable baseline, which comes before the parse,
// carries none. The cases:
// - a baseline that cannot be read;
// - viewnode IDs too large for a buffer the server does not hold;
// - a write of a node another connection changed since the buffer
//   was rendered;
// - a restore request where the straddle cannot be read (no
//   gitrepo);
// - a dirty view the client holds with no clean baseline;
// - a dirty view that shows what the save changes;
// - an empty buffer, an error that is no 'SaveError', which carries
//   no warning.
// The refusals of a restore or processed request under a skgrepo
// restriction are pinned in 'requests_refused_under_a_narrowing.rs'.

use crate::save_handler_helpers::{
  Fixture, fixture_from, new_connection, open_view, save,
  save_with_other_views_entries, sexp_string_body};
use skg::serve::ViewsState;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::types::viewnode::ViewnodeId;

use std::error::Error;

fn fixture (
) -> Result<Fixture, Box<dyn Error>> {
  fixture_from ( "tests/save_stale_buffers/fixtures", "save-refusals",
                 &["main", "theirs", "other"] ) }

/// Two folder headlines with text, which the parse discards, warning
/// of each.
const FOLDERS_WITH_TEXT : &str =
  "** (skg aliasFolder) one\n** (skg flockFolder) two\n";

/// The warnings of 'FOLDERS_WITH_TEXT', as the answer prints them.
const FOLDER_WARNINGS : &str = r#"("Headline text on a aliasFolder is not saved; discarded: \"one\"
*** one
- not yet saved
" "Headline text on a flockFolder is not saved; discarded: \"two\"
*** two
- not yet saved
")"#;

/// The save-result refusing a save: 'error', as printed between its
/// quotes, and 'warnings', the printed list.
fn refusal (
  error    : &str,
  warnings : &str,
) -> String {
  format! ( "((response-type save-result) (content nil) (errors (\"{}\")) (warnings {}))",
            error, warnings ) }

/// A validation error's printed text: the heading every one has, then
/// 'text' as its one error.
fn one_validation_error (
  text : &str,
) -> String {
  format! ( "NOTHING WAS SAVED\n\nValidation errors found in buffer.\n\n** Error 1\n{}\n", text ) }

/// b's view, a line of its body edited, with 'FOLDERS_WITH_TEXT'.
fn with_b_body_edited (
  view : &str,
) -> String {
  format! ( "{}{}",
            view . replace ("b's second line", "b's second line, edited"),
            FOLDERS_WITH_TEXT ) }

#[test]
fn a_baseline_that_cannot_be_read_refuses_the_save_without_warnings (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut connection : ViewsState = new_connection ();
  let b_view : String = open_view (&mut f, &mut connection, "b", "b-view");
  assert_eq! (
    save ( &mut f, &mut connection, "b-view",
           &format! ("{}{}", b_view, FOLDERS_WITH_TEXT), Some ("** orphan\n") ),
    refusal ( &one_validation_error ( r#"The saved buffer's baseline, the text the server last drew for it, could not be read: Node \"orphan\" at level 2 jumps too far between levels (no valid parent at level 1).
*** orphan
- not yet saved
. Nothing was saved. Archive your edits (M-x skg-show-unsaved-changes in Emacs, :SkgShowUnsavedChanges in Neovim), reopen a fresh view, and reapply them there.
"# ),
              "()" ));
  Ok (()) }

#[test]
fn viewnode_ids_too_large_for_an_unheld_buffer_refuse_the_save (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut connection : ViewsState = new_connection ();
  let huge : String = ViewnodeId::from_counter (u64::MAX) . 0;
  assert_eq! (
    save ( &mut f, &mut connection, "unheld",
           &format! ( "* (skg (vnid {}) node (gnid a) (skgRepos (nodeRepo main))) a as first written\n{}",
                      huge, FOLDERS_WITH_TEXT ),
           Some ("") ),
    refusal ( &one_validation_error (
                "Nothing was saved: the viewnode ID(s) '3w5e11264sgsf' are too large. A buffer the server does not hold keeps the viewnode IDs it carries, and each must be at most '1y2p0ij32e8e7'. Remove the '(vnid ...)' of each such headline, and the save gives it a fresh one.\n" ),
              FOLDER_WARNINGS ));
  Ok (()) }

#[test]
fn a_write_of_a_node_changed_since_the_buffer_was_rendered_refuses_the_save (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut first : ViewsState = new_connection ();
  let b_view : String = open_view (&mut f, &mut first, "b", "b-first");
  { let mut elsewhere : ViewsState = new_connection ();
    let b_elsewhere : String = open_view (&mut f, &mut elsewhere, "b", "b-elsewhere");
    save ( &mut f, &mut elsewhere, "b-elsewhere",
           &b_elsewhere . replace ("b as first written", "b retitled"),
           Some (&b_elsewhere) ); }
  assert_eq! (
    save ( &mut f, &mut first, "b-first", &with_b_body_edited (&b_view), Some (&b_view) ),
    refusal ( &one_validation_error ( r#"A node this save would write changed after the buffer was rendered:
- Title: b retitled
- ID: b
- Changed since this buffer was rendered: the title (then \"b as first written\", now \"b retitled\").
- Saving would undo that change. Archive your edits if you need them (M-x skg-show-unsaved-changes in Emacs, :SkgShowUnsavedChanges in Neovim), reopen a fresh view, and reapply them there.
*** b as first written
- graphnode ID: [[id:b][b]]
- viewnode ID: 0a. To find it: C-c g v 0a
"# ),
              FOLDER_WARNINGS ));
  Ok (()) }

#[test]
fn a_restore_request_where_no_gitrepo_holds_the_skgrepo_refuses_the_save (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut connection : ViewsState = new_connection ();
  let s_view : String = open_view (&mut f, &mut connection, "s", "s-view");
  let restoring : String = format! (
    "{}** (skg (editRequest restoreRel) node (gnid a) (skgRepos (nodeRepo main)) noClaim (diff (rel removed))) a as first written\n{}",
    s_view, FOLDERS_WITH_TEXT );
  assert_eq! (
    save ( &mut f, &mut connection, "s-view", &restoring, Some (&s_view) ),
    refusal ( &one_validation_error (
                "The restore requests could not be applied: Cannot read HEAD of skgrepo 'main': it is not in a git repository.\n" ),
              FOLDER_WARNINGS ));
  Ok (()) }

#[test]
fn a_dirty_view_with_no_clean_baseline_refuses_the_save (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut connection : ViewsState = new_connection ();
  let b_view : String = open_view (&mut f, &mut connection, "b", "b-view");
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  let messages : Vec<String> = save_with_other_views_entries (
    &mut f, &mut connection, "b-view", &with_b_body_edited (&b_view), Some (&b_view),
    "((view-id \"b-dirty\") (dirty true) (baseline unavailable) (current \"an edit\"))",
    &unrestricted );
  assert_eq! (
    messages . last () . expect ("a terminal message"),
    &refusal ( &one_validation_error (
                 "Dirty view b-dirty has no verified clean baseline. Run skg-show-unsaved-changes (Emacs) or :SkgShowUnsavedChanges (Neovim), then close or refresh that view before saving.\n" ),
               FOLDER_WARNINGS ));
  Ok (()) }

#[test]
fn a_dirty_view_showing_what_the_save_changes_refuses_the_save (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut first : ViewsState = new_connection ();
  let b_view : String = open_view (&mut f, &mut first, "b", "b-first");
  let mut second : ViewsState = new_connection ();
  let b_second : String = open_view (&mut f, &mut second, "b", "b-second");
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (&f . config);
  let messages : Vec<String> = save_with_other_views_entries (
    &mut f, &mut first, "b-first", &with_b_body_edited (&b_view), Some (&b_view),
    &format! ( "((view-id \"b-second\") (dirty true) (baseline (present \"{}\")) (current \"{}\"))",
               sexp_string_body (&b_second),
               sexp_string_body (&format! ("{}an edit\n", b_second)) ),
    &unrestricted );
  assert_eq! (
    messages . last () . expect ("a terminal message"),
    &refusal ( &one_validation_error (
                 "NOTHING WAS SAVED: this save conflicts with unsaved dependencies in b-second. Archive those edits with skg-show-unsaved-changes (Emacs) or :SkgShowUnsavedChanges (Neovim), close the archived views, and retry. Conflicts: b-second [b]\n" ),
               FOLDER_WARNINGS ));
  Ok (()) }

#[test]
fn an_empty_buffer_is_refused_as_an_error_processing_it (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture () ?;
  let mut connection : ViewsState = new_connection ();
  assert_eq! (
    save (&mut f, &mut connection, "unheld", "", Some ("")),
    refusal ( "Error processing buffer content: Nothing to save found in org_buffer_text",
              "()" ));
  Ok (()) }
