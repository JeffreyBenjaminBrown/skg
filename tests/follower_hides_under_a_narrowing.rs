// cargo nextest run --test grouped_repos -E 'test(follower_hides_under_a_narrowing::)'
//
// A save under a skgrepo narrowing leaves alone what the narrowing
// keeps out of a follower's hides ('docs/api-and-formats.org',
// "Restricted-skgrepo nodes"). Two steps of the save write a
// follower's hides from what the buffer shows: the
// followee-visibility step, for a followee shown editable under
// its follower, and the save of the folder of what the follower
// hides outside its follow partners. Each reads the followee's content
// and the follower's hides by the records the skgrepo restriction
// shows, as the view drew them: a hide recorded in a restricted
// section is neither removed nor moved, and no hide is written of a
// member that only a restricted record explains.
//
// Every fixture has the skgrepos "public" and "private", both owned;
// r, home "public", followers e by a record in its public file,
// and every view is of r, under "public" alone.

use crate::git_fixture::{
  Fixture, edit_line, list_in, open_content_view, save_under, skg_files, under_public};

use skg::metadata_canon::without_viewnode_ids;
use skg::save::delete_propagation::DeleteFrom;
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::skgrepo_sets::SkgrepoRestriction;

use std::collections::BTreeMap;
use std::error::Error;

const VIEW : &str = "view of r";

/// Under "public", e is made editable as r's followee and the view
/// saved unchanged. e contains c by a public record and x and y by
/// private ones, so the view shows c alone under e: the save hides
/// neither x nor y from r, and no file changes.
#[test]
fn an_unchanged_save_hides_nothing_that_only_a_restricted_record_explains (
) -> Result<(), Box<dyn Error>> {
  under_public (
    &[ ("r", "pid: r\ntitle: r\ncontains:\n- y\nfollows:\n- e\n"),
       ("e", "pid: e\ntitle: e\ncontains:\n- c\n"),
       ("c", "pid: c\ntitle: c\n"),
       ("x", "pid: x\ntitle: x\n"),
       ("y", "pid: y\ntitle: y\n") ],
    &[ ("e", "pid: e\ncontains:\n- x\n- y\n") ],
    |f, public| {
      let opened : String = open_content_view (f, "r", VIEW, public) ?;
      let files_before : BTreeMap<String, String> = skg_files (f) ?;
      let editable : String = save (f, &with_e_requested_editable (&opened), public) ?;
      assert! ( has_line (&editable, "**** (skg node (gnid c)"),
                "e, editable, shows c:\n{}", editable );
      assert! ( ! editable . contains ("(gnid x)"),
                "e shows nothing of its private record:\n{}", editable );
      save (f, &editable, public) ?;
      assert_eq! ( list_in (f, "public/r.skg", "hides"), Vec::<String>::new (),
                   "r's public file hides nothing" );
      assert_eq! ( skg_files (f) ?, files_before, "no file changed" );
      Ok (( )) } ) }

/// r hides h by a record in its private section, and e contains h by
/// a public record. Under "public" the hide is out of sight, so h is
/// shown as e's content under r. A save of that view, unchanged,
/// leaves the hide where it was.
#[test]
fn an_unchanged_save_keeps_a_restricted_hide_of_what_the_followee_shows (
) -> Result<(), Box<dyn Error>> {
  under_public (
    &[ ("r", "pid: r\ntitle: r\nfollows:\n- e\n"),
       ("e", "pid: e\ntitle: e\ncontains:\n- c\n- h\n"),
       ("c", "pid: c\ntitle: c\n"),
       ("h", "pid: h\ntitle: h\n") ],
    &[ ("r", "pid: r\nhides:\n- h\n") ],
    |f, public| {
      let files_before : BTreeMap<String, String> = skg_files (f) ?;
      let editable : String = e_editable_under_its_follower (f, public) ?;
      assert! ( has_line (&editable, "**** (skg node (gnid h)"),
                "h stands as e's content:\n{}", editable );
      assert! ( ! editable . contains ("hiddenInFollowPartnerFolder"),
                "no folder shows the restricted hide:\n{}", editable );
      let saved : String = save (f, &editable, public) ?;
      assert_eq! ( without_viewnode_ids (&saved), without_viewnode_ids (&editable),
                   "saved unchanged, the view comes back as it went" );
      assert_eq! ( list_in (f, "private/r.skg", "hides"), vec! ["h"],
                   "r's private section still hides h" );
      assert_eq! ( skg_files (f) ?, files_before, "no file changed" );
      Ok (( )) } ) }

/// As above, but e contains h by a private record too: under
/// "public" h stands nowhere under r, and saves leave every file as it
/// was.
#[test]
fn a_restricted_hide_of_restricted_followee_content_stands_nowhere_and_saves_keep_it (
) -> Result<(), Box<dyn Error>> {
  under_public (
    &[ ("r", "pid: r\ntitle: r\nfollows:\n- e\n"),
       ("e", "pid: e\ntitle: e\ncontains:\n- c\n"),
       ("c", "pid: c\ntitle: c\n"),
       ("h", "pid: h\ntitle: h\n") ],
    &[ ("r", "pid: r\nhides:\n- h\n"),
       ("e", "pid: e\ncontains:\n- h\n") ],
    |f, public| {
      let files_before : BTreeMap<String, String> = skg_files (f) ?;
      let editable : String = e_editable_under_its_follower (f, public) ?;
      assert! ( ! editable . contains ("(gnid h)"), "h stands nowhere:\n{}", editable );
      save (f, &editable, public) ?;
      assert_eq! ( skg_files (f) ?, files_before, "no file changed" );
      Ok (( )) } ) }

/// r hides hpub by a record in its public file and hpriv by one in
/// its private section; e contains neither. Under "public" the folder
/// of what r hides outside its follow partners shows hpub alone. Saved
/// unchanged, then with hpub's line deleted (the folder, emptied,
/// goes from the redraw, as a fresh view draws none), then with a
/// hide of n added (in the folder typed again), the folder's edits
/// reach r's public file alone, and the private section keeps its
/// hide of hpriv.
#[test]
fn edits_of_the_hidden_outside_folder_leave_a_restricted_hide_alone (
) -> Result<(), Box<dyn Error>> {
  under_public (
    &[ ("r",     "pid: r\ntitle: r\nfollows:\n- e\nhides:\n- hpub\n"),
       ("e",     "pid: e\ntitle: e\ncontains:\n- c\n"),
       ("c",     "pid: c\ntitle: c\n"),
       ("hpub",  "pid: hpub\ntitle: hpub\n"),
       ("hpriv", "pid: hpriv\ntitle: hpriv\n"),
       ("n",     "pid: n\ntitle: n\n") ],
    &[ ("r", "pid: r\nhides:\n- hpriv\n") ],
    |f, public| {
      let files_before : BTreeMap<String, String> = skg_files (f) ?;
      let requested : String = follows_folder_requested (f, public) ?;
      assert_eq! ( members_of_the_hidden_outside_folder (&requested), vec! ["hpub"] );
      let unchanged : String = save (f, &requested, public) ?;
      assert_eq! ( skg_files (f) ?, files_before, "saved unchanged, no file changed" );
      let without_hpub : String = save (
        f, &without_member_line (&unchanged, "hpub"), public) ?;
      assert! ( ! without_hpub . contains ("hiddenOutsideOfFollowPartnersFolder"),
                "the emptied folder goes:\n{}", without_hpub );
      assert_eq! ( list_in (f, "public/r.skg", "hides"), Vec::<String>::new (),
                   "hpub's hide goes from r's public file" );
      assert_eq! ( list_in (f, "private/r.skg", "hides"), vec! ["hpriv"],
                   "the private section keeps its hide of hpriv" );
      save (f, &with_member_n (&without_hpub), public) ?;
      assert_eq! ( list_in (f, "public/r.skg", "hides"), vec! ["n"],
                   "n's hide is recorded in r's public file" );
      assert_eq! ( list_in (f, "private/r.skg", "hides"), vec! ["hpriv"],
                   "the private section keeps its hide of hpriv" );
      Ok (( )) } ) }

/// r hides h and o by records in its public file; e contains c by a
/// public record and h by a private one. Under "public" e's content
/// is c alone, so both hides stand outside, in the folder of what r
/// hides outside its follow partners. Saved unchanged, r keeps both;
/// with h's line deleted, r's public file hides o alone.
#[test]
fn a_hide_of_what_the_followee_contains_restrictedly_stands_outside_and_its_edits_save (
) -> Result<(), Box<dyn Error>> {
  under_public (
    &[ ("r", "pid: r\ntitle: r\nfollows:\n- e\nhides:\n- h\n- o\n"),
       ("e", "pid: e\ntitle: e\ncontains:\n- c\n"),
       ("c", "pid: c\ntitle: c\n"),
       ("h", "pid: h\ntitle: h\n"),
       ("o", "pid: o\ntitle: o\n") ],
    &[ ("e", "pid: e\ncontains:\n- h\n") ],
    |f, public| {
      let files_before : BTreeMap<String, String> = skg_files (f) ?;
      let requested : String = follows_folder_requested (f, public) ?;
      assert_eq! ( members_of_the_hidden_outside_folder (&requested), vec! ["h", "o"] );
      let unchanged : String = save (f, &requested, public) ?;
      assert_eq! ( skg_files (f) ?, files_before, "saved unchanged, no file changed" );
      save (f, &without_member_line (&unchanged, "h"), public) ?;
      assert_eq! ( list_in (f, "public/r.skg", "hides"), vec! ["o"],
                   "h's hide goes from r's public file" );
      assert_eq! ( list_in (f, "private/e.skg", "contains"), vec! ["h"],
                   "e's private section still contains h" );
      Ok (( )) } ) }

/// r follows e and b by records in its public file; b, homed in
/// "private", followers r. Under "public" r's followed-and-followers folder shows b as a
/// restricted viewnode. Deleting that line changes no relationship to
/// the note it stands for: r still follows b and hides nothing, b's file
/// is unchanged, and the save's rerender draws the restricted viewnode
/// again.
#[test]
fn deleting_a_restricted_viewnode_from_the_follows_folder_changes_no_relationship (
) -> Result<(), Box<dyn Error>> {
  under_public (
    &[ ("r", "pid: r\ntitle: r\nfollows:\n- e\n- b\n"),
       ("e", "pid: e\ntitle: e\n") ],
    &[ ("b", "pid: b\ntitle: b\nfollows:\n- r\n") ],
    |f, public| {
      let files_before : BTreeMap<String, String> = skg_files (f) ?;
      let requested : String = follows_folder_requested (f, public) ?;
      assert! ( requested . lines () . any ( |line| is_restricted_line_of (line, "b") ),
                "b stands in r's followed-and-followers folder as a restricted viewnode:\n{}", requested );
      let saved : String = save (f, &without_restricted_line (&requested, "b"), public) ?;
      assert_eq! ( skg_files (f) ?, files_before, "no file changed" );
      assert! ( saved . lines () . any ( |line| is_restricted_line_of (line, "b") ),
                "the restricted viewnode is drawn again:\n{}", saved );
      Ok (( )) } ) }

/// r follows e and hides hpriv by records in its public file; hpriv is
/// homed in "private". Under "public" the folder of what r hides
/// outside its followees shows hpriv as a restricted viewnode. Deleting
/// that line unhides nothing: r still hides hpriv, and the save's
/// rerender draws the restricted viewnode again.
#[test]
fn deleting_a_restricted_viewnode_from_the_hidden_outside_folder_unhides_nothing (
) -> Result<(), Box<dyn Error>> {
  under_public (
    &[ ("r", "pid: r\ntitle: r\nfollows:\n- e\nhides:\n- hpriv\n"),
       ("e", "pid: e\ntitle: e\n") ],
    &[ ("hpriv", "pid: hpriv\ntitle: hpriv\n") ],
    |f, public| {
      let files_before : BTreeMap<String, String> = skg_files (f) ?;
      let requested : String = follows_folder_requested (f, public) ?;
      assert_eq! ( members_of_the_hidden_outside_folder (&requested), vec! ["hpriv"] );
      assert! ( requested . lines () . any ( |line| is_restricted_line_of (line, "hpriv") ),
                "hpriv stands there as a restricted viewnode:\n{}", requested );
      let saved : String = save (
        f, &without_restricted_line (&requested, "hpriv"), public) ?;
      assert_eq! ( skg_files (f) ?, files_before, "no file changed" );
      assert_eq! ( members_of_the_hidden_outside_folder (&saved), vec! ["hpriv"],
                   "the restricted viewnode is drawn again" );
      Ok (( )) } ) }

//
// The fixture and the operations
//

/// The view of r with its followed-and-followers folder requested, as saved.
fn follows_folder_requested (
  f      : &mut Fixture,
  public : &SkgrepoRestriction,
) -> Result<String, Box<dyn Error>> {
  let opened : String = open_content_view (f, "r", VIEW, public) ?;
  let requested : String = edit_line ( &opened, "* (skg node (gnid r)", |line|
    line . replacen ( "(skg ", "(skg (viewRequests (folder follows)) ", 1 ));
  save (f, &requested, public) }

/// The view of r with its followed-and-followers folder requested and e made
/// editable in it, as saved.
fn e_editable_under_its_follower (
  f      : &mut Fixture,
  public : &SkgrepoRestriction,
) -> Result<String, Box<dyn Error>> {
  let requested : String = follows_folder_requested (f, public) ?;
  save (f, &with_e_requested_editable (&requested), public) }

/// 'view' with an editable-view request on e, r's followee.
fn with_e_requested_editable (
  view : &str,
) -> String {
  edit_line ( view, "*** (skg node (gnid e)", |line|
    line . replacen ( "writeProtected ", "writeProtected (viewRequests editableView) ", 1 )) }

/// Save 'text' as VIEW under 'restriction'; it must save without
/// errors. Returns the view as saved.
fn save (
  f           : &mut Fixture,
  text        : &str,
  restriction : &SkgrepoRestriction,
) -> Result<String, Box<dyn Error>> {
  let response : SaveResponse = save_under (
    f, VIEW, text, restriction, true, DeleteFrom::NotChosen ) ?;
  assert! ( response . errors . is_empty (),
            "the buffer must save without errors, got {:?}\n\nbuffer:\n{}",
            response . errors, text );
  Ok (response . saved_view) }

/// Whether some line of 'view', without its viewnode ID, starts with
/// 'prefix'.
fn has_line (
  view   : &str,
  prefix : &str,
) -> bool {
  without_viewnode_ids (view) . lines () . any ( |line| line . starts_with (prefix) ) }

/// The gnid of each member of the folder of what r hides outside its
/// followees.
fn members_of_the_hidden_outside_folder (
  view : &str,
) -> Vec<String> {
  let lines : Vec<&str> = view . lines () . collect ();
  let folder : usize = lines . iter ()
    . position ( |line| line . contains ("hiddenOutsideOfFollowPartnersFolder") )
    . unwrap_or_else ( || panic! ( "no hidden-outside folder:\n{}", view ));
  lines [folder + 1 ..] . iter ()
    . take_while ( |line| line . starts_with ("**** ") )
    . filter_map ( |line| line . split ("(gnid ") . nth (1)
                   . and_then ( |rest| rest . split (')') . next () )
                   . map ( |gnid| gnid . to_string () ))
    . collect () }

/// 'view' without the line of the hidden-outside folder's member
/// 'gnid'.
fn without_member_line (
  view : &str,
  gnid : &str,
) -> String {
  edit_line ( view, &format! ("**** (skg folded node (gnid {})", gnid), |_| String::new () )
    . lines () . filter ( |line| ! line . is_empty () )
    . map ( |line| format! ("{}\n", line) ) . collect () }

/// Whether 'line' is the restricted viewnode standing for 'gnid'.
fn is_restricted_line_of (
  line : &str,
  gnid : &str,
) -> bool {
  line . contains ( &format! ("restricted (gnid {})", gnid) ) }

/// 'view' without the line of the restricted viewnode standing for
/// 'gnid'.
fn without_restricted_line (
  view : &str,
  gnid : &str,
) -> String {
  view . lines ()
    . filter ( |line| ! is_restricted_line_of (line, gnid) )
    . map ( |line| format! ("{}\n", line) ) . collect () }

/// 'view' with a new member, n, first in the hidden-outside folder;
/// where 'view' has none (a view drawn when it would hold nothing has
/// none), with that folder typed last in the followed-and-followers folder, which
/// 'view' ends in, holding n.
fn with_member_n (
  view : &str,
) -> String {
  if view . contains ("*** (skg hiddenOutsideOfFollowPartnersFolder)") {
    edit_line ( view, "*** (skg hiddenOutsideOfFollowPartnersFolder)", |line|
      format! ("{}\n**** (skg node (gnid n)) n", line) )
  } else {
    format! ( "{}*** (skg hiddenOutsideOfFollowPartnersFolder)\n**** (skg node (gnid n)) n\n",
              view ) }}
