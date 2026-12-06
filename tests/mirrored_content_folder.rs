// cargo nextest run --test grouped_follows -E 'test(mirrored_content_folder::)'
//
// The mirrored-content folder ('docs/glossary.org', "mirrored
// content") and its two subfolders, of the mirrored content its note
// hides and of what the user keeps elsewhere, as the refresh draws them where a buffer holds the folder under a note x,
// and the followed-and-followers folder beside them. Most buffers here are written with
// its atom under x, then refreshed through the content-view path, as
// a save's rerender refreshes it ('refreshed'); the last sub-tests ask
// for the folder as a client does, with '(folder mirroredContent)'
// among x's view requests, and save. A save of such a buffer reads
// nothing from either folder; saved unchanged, carrying the view as
// its baseline as a client's save does
// ('is_a_fixpoint_with_its_baseline'), it writes nothing. What a save
// accepts there is 'tests/mirrored_content_saves.rs''s.
//
// The fixture: skgrepos "main" (owned, most public), "private"
// (owned), "theirs" and "other" (foreign).
// - x (main) follows N, contains a, hides w.
// - N (theirs) contains a and y; y (theirs) has a body and contains yc.
// - T (other) followers N, contains y, z and w; z contains zc (other).
// - U (theirs) follows T, contains z, v, y2 and F.
// - y2 (other) followers y. F (other) echoes its title, following G
//   (private).
// - p (private) contains v.
// - x2 (main) follows N and contains nothing.
// - a (theirs); z, w and v (other).
// x's followed-and-followers folder is N (its followee), then x2 and T (indirect, two
// follows away, 'main' before 'other'), then U (three away). Its
// mirrored content is y, z, y2 and F: a is x's own, and v the user
// keeps in p, so v stands in the folder of what the user keeps
// elsewhere, second in the folder. w, which x hides and T contains,
// stands in the hidden subfolder, first in the folder. The folder lists its members in
// reverse priority order ('docs/follows.org', "Mirrored content, in
// one folder"): the config declares 'main', 'private', 'theirs',
// 'other', so the authors rank the user (0), the owner of 'theirs'
// (2), the owner of 'other' (3); 'theirs' (N, then U) reads y (N's
// second), z, y2, F (U's), and 'other' (T) only what is placed
// already (y and z, more urgent in N and U). Reversed: F, y2, z, y,
// y next to x's content.

use std::collections::{BTreeMap, HashSet};
use std::error::Error;
use std::fs;
use std::path::PathBuf;

use crate::view_and_save_helpers::{
  children_of, content_of, depth, is_a_fixpoint_with_its_baseline, line_containing, line_of,
  refusal_of, save_with_baseline, skg_files, under, view_of, with_view_request};
use skg::dbs::in_rust_graph::{InRustGraph, InRustGraphHandle};
use skg::from_text::buffer_to_viewnodes::add_missing_info::IdResolution;
use skg::from_text::buffer_to_viewnodes::uninterpreted::org_to_viewforest;
use skg::metadata_canon::without_viewnode_ids;
use skg::org_to_text::viewforest_to_string;
use skg::refresh::{Truth, refresh_content_viewforest};
use skg::reset_then_run_subtest;
use skg::serve::handlers::save_buffer::response::SaveResponse;
use skg::serve::handlers::text_search::{
  MatchGroup, MatchGroups, SearchMatch, TitleOrAlias, build_search_viewforest,
  draw_search_buffer};
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::test_utils::{
  empty_views_state, graph_from_config, graph_handle_from_config, run_with_shared_test_stores,
  save_with_baseline_ignoring_streamed_messages};
use skg::types::config::{SkgConfig, SkgrepoOwner};
use skg::types::errors::{SaveError, format_save_error_as_org};
use skg::types::misc::{ID, SkgrepoName, TantivyIndex};
use skg::types::tree::forest::ViewForest;
use skg::types::views_state::{Perspective, ViewforestId, ViewnodeIdRecord};

pub const FIXTURES : &str = "tests/mirrored_content_folder/fixtures";
pub const FOLLOWS_MEET_FIXTURES : &str = "tests/followers_drawn_editable/fixtures";

pub const MIRRORED : &str = "(skg mirroredContentFolder)";
pub const HIDDEN_MIRRORED : &str = "(skg hiddenMirroredContentFolder)";
pub const KEPT_ELSEWHERE : &str = "(skg integratedMirroredContentFolder)";

/// x, its followed-and-followers folder bare, and the mirrored-content folder after it.
pub const X_WITH_THE_FOLDER : &str = "\
* (skg node (gnid x) (skgRepos (nodeRepo main))) x
** (skg followsFolder)
** (skg mirroredContentFolder)
";

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-mirrored-content-folder",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_folder_lists_the_mirrored_content_once_each (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_follows_folder_beside_it_draws_its_members_bare (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_made_editable_takes_its_content_from_the_folder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_hidden_subfolder_stays_first (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        what_the_user_keeps_elsewhere_stands_second (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        what_the_kept_elsewhere_subfolder_leaves_to_the_others (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_made_editable_takes_what_it_keeps_from_the_subfolder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        two_authors_with_two_mirrors_each_order_the_folder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_folder_stays_last_among_xs_folders (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        members_claim_as_the_graph_says (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        an_editable_view_of_x_extends_no_mirror (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_made_editable_draws_its_body_and_content (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        under_a_restriction_what_is_kept_out_of_sight_shows (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_member_moved_within_the_folder_is_put_back (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_folder_stays_empty_and_the_hidden_subfolder_goes (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_perspective_switch_redraws_the_folder_for_the_new_note (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_misplaced_folder_is_refused (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FOLLOWS_MEET_FIXTURES),
        owned_mirrors_show_their_content_in_the_folder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_request_draws_the_follows_folder_afresh_beside_the_folder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_request_where_x_holds_no_follows_folder_adds_both (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        the_request_on_a_search_hit_draws_both_folders_there (&s . config, &mut s . tantivy) . await);
      Ok (( )) } )) }

//
// Helpers
//

/// 'buffer', parsed over the fixture's graph, refreshed through the
/// content-view path under 'restriction' and 'perspective', rendered
/// without viewnode IDs.
pub fn refreshed_from (
  config      : &SkgConfig,
  buffer      : &str,
  restriction : &SkgrepoRestriction,
  perspective : Perspective,
) -> Result<String, Box<dyn Error>> {
  let graph : InRustGraph = graph_from_config (config) ?;
  let (mut forest, errors, _warnings, _supplied) =
    org_to_viewforest (buffer, IdResolution::ThroughGraph (&graph)) ?;
  assert! ( errors . is_empty (), "the parse refused it: {:?}\n{}", errors, buffer );
  let mut record : ViewnodeIdRecord = ViewnodeIdRecord::of_viewforest (&forest);
  refresh_content_viewforest (
    &mut forest, &mut record,
    &Truth { graph : &graph, config, restriction }, perspective ) ?;
  Ok ( without_viewnode_ids ( &viewforest_to_string (&forest) ? )) }

/// 'buffer' refreshed with no restriction, from its roots' homes;
/// refreshed again, it is the same.
pub fn refreshed (
  config : &SkgConfig,
  buffer : &str,
) -> Result<String, Box<dyn Error>> {
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (config);
  let view : String = refreshed_from (config, buffer, &unrestricted, Perspective::RootHomes) ?;
  assert_eq! ( refreshed_from (config, &view, &unrestricted, Perspective::RootHomes) ?, view,
               "a refresh is a fixpoint" );
  Ok (view) }

/// The gnids of the vognodes directly under the first headline that
/// contains 'folder_atom', in order.
pub fn members_of (
  view        : &str,
  folder_atom : &str,
) -> Vec<String> {
  let lines : Vec<&str> = view . lines () . collect ();
  let at : usize = lines . iter () . position ( |line| line . contains (folder_atom) )
    . unwrap_or_else ( || panic! ( "no {} in:\n{}", folder_atom, view ));
  lines [at + 1 ..] . iter ()
    . take_while ( |line| depth (line) == 0 || depth (line) > depth (lines [at]) )
    . filter ( |line| depth (line) == depth (lines [at]) + 1 )
    . filter_map ( |line| gnid_of (line) )
    . collect () }

/// The gnid a headline shows, if any.
pub fn gnid_of (
  line : &str,
) -> Option<String> {
  line . split ("(gnid ") . nth (1)
    . map ( |rest| rest . split (')') . next () . unwrap () . to_string () ) }

/// The lines under the first headline that contains 'fragment'.
pub fn lines_under<'a> (
  view     : &'a str,
  fragment : &str,
) -> Vec<&'a str> {
  let lines : Vec<&str> = view . lines () . collect ();
  let at : usize = lines . iter () . position ( |line| line . contains (fragment) )
    . unwrap_or_else ( || panic! ( "no {:?} in:\n{}", fragment, view ));
  lines [at + 1 ..] . iter () . copied ()
    . take_while ( |line| depth (line) == 0 || depth (line) > depth (lines [at]) )
    . collect () }

/// The line showing 'gnid' directly in the folder whose atom is
/// 'folder_atom'.
pub fn member_line<'a> (
  view        : &'a str,
  folder_atom : &str,
  gnid        : &str,
) -> &'a str {
  let lines : Vec<&str> = view . lines () . collect ();
  let at : usize = lines . iter () . position ( |line| line . contains (folder_atom) )
    . unwrap_or_else ( || panic! ( "no {} in:\n{}", folder_atom, view ));
  lines [at + 1 ..] . iter () . copied ()
    . take_while ( |line| depth (line) == 0 || depth (line) > depth (lines [at]) )
    . find ( |line| depth (line) == depth (lines [at]) + 1
                    && gnid_of (line) . as_deref () == Some (gnid) )
    . unwrap_or_else ( || panic! ( "{} stands in no {}:\n{}", gnid, folder_atom, view )) }

/// The '(unintegrated N)' count of the member 'gnid' of the first
/// followed-and-followers folder in 'view'.
fn unintegrated_count (
  view : &str,
  gnid : &str,
) -> String {
  let line : &str = member_line (view, "(skg followsFolder)", gnid);
  line . split ("(unintegrated ") . nth (1)
    . map ( |rest| rest . split (')') . next () . unwrap () . to_string () )
    . unwrap_or_else ( || panic! ( "{} counts no unintegrated content:\n{}", gnid, view )) }

//
// The sub-tests
//

/// The fixture's config declares 'main', 'private', 'theirs' and
/// 'other', so the authors rank as the header says. The folder holds
/// F, y2, z and y, in that order (reverse priority), each once,
/// write-protected, claiming, raw (no '(inPlaceOf N)', though the
/// user's perspective would show y in y2's place under U), with no
/// body. Each is marked by its home herald, its author differing from
/// x's: y 'theirs', the rest 'other'. First in it, the hidden
/// subfolder holds w, folded, born of x hiding it three generations
/// up. The folder stands last among x's folders, so its last line, y,
/// meets a, x's first child. Saved unchanged, the view writes nothing
/// and is drawn again as it was.
async fn the_folder_lists_the_mirrored_content_once_each (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  assert_eq! ( config . skgrepos_in_declaration_order (),
               ["main", "private", "theirs", "other"] . map (SkgrepoName::from) . to_vec () );
  for (owner, rank) in [ ( SkgrepoOwner::User, 0 ),
                         ( SkgrepoOwner::Foreign (SkgrepoName::from ("theirs")), 2 ),
                         ( SkgrepoOwner::Foreign (SkgrepoName::from ("other")), 3 ),
                         ( SkgrepoOwner::Foreign (SkgrepoName::from ("nowhere")), 4 ) ]
  { assert_eq! ( config . author_rank (&owner), rank, "{:?}", owner ); }
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  assert_eq! ( members_of (&view, MIRRORED), vec! ["F", "y2", "z", "y"], "{}", view );
  for (gnid, home) in [ ("y", "theirs"), ("z", "other"), ("y2", "other"), ("F", "other") ] {
    let line : &str = member_line (&view, MIRRORED, gnid);
    assert! ( line . contains ("writeProtected") && ! line . contains ("noClaim")
              && ! line . contains ("inPlaceOf") && ! line . contains ("birth"),
              "{} is write-protected, claiming, raw, born of nothing:\n{}", gnid, view );
    assert! ( line . contains (&format! ("(nodeRepo {})", home))
              && line . contains ("repoBoundary"),
              "{} shows its home herald, '⌂:{}':\n{}", gnid, home, view ); }
  assert! ( member_line (&view, MIRRORED, "y") . contains ("omittedBody")
            && ! view . contains ("The body of y."),
            "y shows no body:\n{}", view );
  assert! ( member_line (&view, MIRRORED, "F") . contains ("(echoed title)")
            && member_line (&view, MIRRORED, "F") . ends_with (" G"),
            "F reads as the title it echoes:\n{}", view );
  assert_eq! ( view . matches ("(gnid y)") . count (), 1, "y stands once:\n{}", view );
  assert! ( lines_under (&view, MIRRORED) [0] . contains (HIDDEN_MIRRORED),
            "the hidden subfolder stands first:\n{}", view );
  let lines : Vec<&str> = view . lines () . collect ();
  let a_at : usize = lines . iter () . position ( |line| line . contains ("(gnid a)") ) . unwrap ();
  assert! ( lines [a_at - 1] . contains ("(gnid y)") && lines [a_at - 1] . starts_with ("*** "),
            "the folder's last line, y, meets a:\n{}", view );
  assert_eq! ( members_of (&view, HIDDEN_MIRRORED), vec! ["w"], "{}", view );
  let w : &str = member_line (&view, HIDDEN_MIRRORED, "w");
  assert! ( w . contains ("folded") && w . contains ("(birth (hides in 3))"),
            "w is drawn folded, born of x hiding it:\n{}", view );
  assert! ( ! view . contains ("hiddenOutsideOfFollowPartnersFolder"),
            "a hide some mirror contains stands in no hidden-outside folder:\n{}", view );
  is_a_fixpoint_with_its_baseline (&view, "x", config, tantivy) . await ?;
  Ok (( )) }

/// Beside the folder, x's followed-and-followers folder lists N, x2, T and U, each
/// write-protected, with no content, no folder of what the user keeps
/// elsewhere and no folder of what x hides in it; each counts the
/// unintegrated content it would show, as in a fresh view, which draws
/// no mirrored-content folder.
async fn the_follows_folder_beside_it_draws_its_members_bare (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let fresh : String = view_of (config, tantivy, "x") ?;
  assert! ( ! fresh . contains ("mirroredContentFolder"),
            "a fresh view draws no mirrored-content folder:\n{}", fresh );
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  assert_eq! ( members_of (&view, "(skg followsFolder)"), vec! ["N", "x2", "T", "U"], "{}", view );
  for member in ["N", "x2", "T", "U"] {
    assert! ( line_of (&view, member) . contains ("writeProtected")
              && ! line_of (&view, member) . contains ("viewRequests"),
              "{} is write-protected, carrying no request:\n{}", member, view );
    assert! ( under (&view, member) . is_empty (),
              "{} draws nothing under it:\n{}", member, view );
    assert_eq! ( unintegrated_count (&view, member), unintegrated_count (&fresh, member),
                 "{} counts what it would show", member ); }
  Ok (( )) }

/// C-c s e on T, beside the folder, draws T editable, showing y and z,
/// with w in its folder of what x hides in it; the folder then holds
/// F and y2, and the hidden subfolder goes, so nothing stands twice.
/// C-c s w on T then write-protects T alone: y and z stay under it,
/// unread, and the folder lists F, y2, z and y again, with w in the
/// hidden subfolder. Saved unchanged after that, nothing is written.
async fn a_member_made_editable_takes_its_content_from_the_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let t_editable : String = refreshed (
    config, &with_view_request (&view, "T", "editableView") ) ?;
  assert! ( ! line_of (&t_editable, "T") . contains ("writeProtected"),
            "T is editable:\n{}", t_editable );
  assert_eq! ( content_of (&t_editable, "T") . iter ()
                 . filter_map ( |line| gnid_of (line) ) . collect::<Vec<String>> (),
               vec! ["y", "z"], "T shows y and z:\n{}", t_editable );
  assert! ( under (&t_editable, "T") . iter () . any (
              |line| line . contains ("hiddenInFollowPartnerFolder") )
            && under (&t_editable, "T") . iter () . any (
              |line| line . contains ("(gnid w)") ),
            "w stands in T's folder of what x hides in it:\n{}", t_editable );
  assert_eq! ( members_of (&t_editable, MIRRORED), vec! ["F", "y2"], "{}", t_editable );
  assert! ( ! t_editable . contains ("hiddenMirroredContentFolder"),
            "the hidden subfolder goes:\n{}", t_editable );
  let t_protected : String = refreshed (
    config, &with_view_request (&t_editable, "T", "writeProtectedView") ) ?;
  assert! ( line_of (&t_protected, "T") . contains ("writeProtected"),
            "T is write-protected:\n{}", t_protected );
  assert_eq! ( children_of (&t_protected, "T") . iter ()
                 . filter_map ( |line| gnid_of (line) ) . collect::<Vec<String>> (),
               vec! ["y", "z"], "y and z stay under T:\n{}", t_protected );
  assert_eq! ( members_of (&t_protected, MIRRORED), vec! ["F", "y2", "z", "y"],
               "{}", t_protected );
  assert_eq! ( members_of (&t_protected, HIDDEN_MIRRORED), vec! ["w"], "{}", t_protected );
  is_a_fixpoint_with_its_baseline (&t_protected, "x", config, tantivy) . await ?;
  Ok (( )) }

/// A buffer that put the hidden subfolder last in the folder is
/// redrawn with it first; one that put the folder of what the user
/// keeps elsewhere last, with it second.
async fn the_hidden_subfolder_stays_first (
  config  : &SkgConfig,
  _tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let hidden_line : &str = line_containing (&view, HIDDEN_MIRRORED);
  let w_line : &str = line_of (&view, "w");
  let last_member : &str = member_line (&view, MIRRORED, "y");
  let moved : String = view
    . replacen ( &format! ("{}\n{}\n", hidden_line, w_line), "", 1 )
    . replacen ( last_member,
                 &format! ("{}\n{}\n{}", last_member, hidden_line, w_line), 1 );
  assert! ( lines_under (&moved, MIRRORED) . last () . is_some_and (
              |line| line . contains ("(gnid w)") ),
            "{}", moved );
  assert_eq! ( refreshed (config, &moved) ?, view, "redrawn as before:\n{}", moved );
  let kept : String = std::iter::once ( line_containing (&view, KEPT_ELSEWHERE) )
    . chain ( lines_under (&view, KEPT_ELSEWHERE) )
    . map ( |line| format! ("{}\n", line) ) . collect ();
  let kept_last : String = view
    . replacen ( &kept, "", 1 )
    . replacen ( &format! ("{}\n", last_member), &format! ("{}\n{}", last_member, kept), 1 );
  assert! ( lines_under (&kept_last, MIRRORED) . iter ()
              . filter ( |line| depth (line) == 3 ) . last ()
              . is_some_and ( |line| line . contains (KEPT_ELSEWHERE) ),
            "{}", kept_last );
  assert_eq! ( refreshed (config, &kept_last) ?, view, "redrawn as before:\n{}", kept_last );
  Ok (( )) }

/// The folder of mirrored content the user keeps elsewhere stands
/// second in the folder, right after the hidden subfolder, labelled
/// with ☮: it holds v, which U contains and p, a note of the user's,
/// keeps. v stands there write-protected, folded, raw, born of nothing,
/// and claims nothing (no save reads that folder); under it a folded
/// containers folder names p, where the user keeps it, and U. v stands
/// among the novel members no more, nor anywhere else. a, which x
/// contains (and N too), stands in no part of the folder: only as x's
/// content. Saved unchanged, the view writes nothing.
async fn what_the_user_keeps_elsewhere_stands_second (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let subfolders : Vec<&str> = lines_under (&view, MIRRORED) . into_iter ()
    . filter ( |line| depth (line) == 3 && ! line . contains ("(gnid ") ) . collect ();
  assert! ( subfolders . len () == 2 && subfolders [0] . contains (HIDDEN_MIRRORED)
            && subfolders [1] . contains (KEPT_ELSEWHERE),
            "the hidden subfolder, then the kept-elsewhere subfolder:\n{}", view );
  let children : Vec<&str> = lines_under (&view, MIRRORED) . into_iter ()
    . filter ( |line| depth (line) == 3 ) . collect ();
  assert! ( children [1] . contains (KEPT_ELSEWHERE) && children [2] . contains ("(gnid F)"),
            "the novel members follow the subfolders:\n{}", view );
  assert_eq! ( members_of (&view, KEPT_ELSEWHERE), vec! ["v"], "{}", view );
  assert_eq! ( members_of (&view, MIRRORED), vec! ["F", "y2", "z", "y"], "{}", view );
  assert_eq! ( view . matches ("(gnid v)") . count (), 1, "v stands once:\n{}", view );
  let v : &str = member_line (&view, KEPT_ELSEWHERE, "v");
  assert! ( v . contains ("writeProtected") && v . contains ("folded")
            && ! v . contains ("noClaim") && ! v . contains ("birth")
            && ! v . contains ("inPlaceOf") && v . contains ("(nodeRepo other)"),
            "v is write-protected, folded, raw, born of nothing:\n{}", view );
  let under_v : Vec<&str> = lines_under (&view, "(gnid v)");
  assert! ( under_v . first () . is_some_and ( |line| line . contains ("(skg containerFolder)") )
            && under_v . iter () . any ( |line| line . contains ("(gnid p)") )
            && under_v . iter () . any ( |line| line . contains ("(gnid U)") ),
            "v's containers folder names p and U:\n{}", view );
  assert_eq! ( view . matches ("(gnid a)") . count (), 1, "a stands once, as x's content:\n{}", view );
  is_a_fixpoint_with_its_baseline (&view, "x", config, tantivy) . await ?;
  Ok (( )) }

/// In the test's copy of the fixture, x2, an owned mirror of x,
/// contains q, which U contains too, and p keeps w, which x hides,
/// besides v. x2, the one note of the user's containing q, shows q as
/// novel, while U's q is kept (x2 keeps it): q stands once, among the
/// novel members, a member still offering it. w stands in the hidden
/// subfolder only. v stays in the kept-elsewhere subfolder.
async fn what_the_kept_elsewhere_subfolder_leaves_to_the_others (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let dir = |skgrepo : &str| -> PathBuf {
    config . skgrepos . get (&SkgrepoName::from (skgrepo)) . unwrap () . path . clone () };
  fs::write ( dir ("other") . join ("q.skg"), "pid: q\ntitle: q\n" ) ?;
  fs::write ( dir ("theirs") . join ("U.skg"),
              "pid: U\ntitle: U\ncontains:\n- z\n- v\n- y2\n- F\n- q\nfollows:\n- T\n" ) ?;
  fs::write ( dir ("main") . join ("x2.skg"), "pid: x2\ntitle: x2\ncontains:\n- q\nfollows:\n- N\n" ) ?;
  fs::write ( dir ("private") . join ("p.skg"), "pid: p\ntitle: p\ncontains:\n- v\n- w\n" ) ?;
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  assert! ( members_of (&view, MIRRORED) . contains (&"q" . to_string ())
            && view . matches ("(gnid q)") . count () == 1,
            "q stands once, novel:\n{}", view );
  assert_eq! ( members_of (&view, KEPT_ELSEWHERE), vec! ["v"], "{}", view );
  assert_eq! ( members_of (&view, HIDDEN_MIRRORED), vec! ["w"], "{}", view );
  assert_eq! ( view . matches ("(gnid w)") . count (), 1, "w stands once:\n{}", view );
  is_a_fixpoint_with_its_baseline (&view, "x", config, tantivy) . await ?;
  Ok (( )) }

/// C-c s e on U, in the followed-and-followers folder beside the folder: U is drawn
/// editable, with its content, and v, which it contains and p keeps,
/// in its own folder of what the user keeps elsewhere; the
/// mirrored-content folder's subfolder of it goes, so nothing stands
/// twice.
async fn a_member_made_editable_takes_what_it_keeps_from_the_subfolder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let u_editable : String = refreshed (
    config, &with_view_request (&view, "U", "editableView") ) ?;
  assert! ( ! member_line (&u_editable, "(skg followsFolder)", "U") . contains ("writeProtected"),
            "U is editable:\n{}", u_editable );
  assert_eq! ( members_of (&u_editable, "(skg integratedElsewhereFolder)"), vec! ["v"],
               "v stands in U's folder of what the user keeps elsewhere:\n{}", u_editable );
  assert! ( ! u_editable . contains ("integratedMirroredContentFolder"),
            "the kept-elsewhere subfolder goes:\n{}", u_editable );
  assert_eq! ( u_editable . matches ("(gnid v)") . count (), 1, "v stands once:\n{}", u_editable );
  is_a_fixpoint_with_its_baseline (&u_editable, "x", config, tantivy) . await ?;
  Ok (( )) }

/// Two authors with two mirrors each: T2 ('other') follows N too, and
/// contains q1 and z. x's followed-and-followers folder is N, x2, T, T2, U, so the
/// owner of 'other' has T and T2, and the owner of 'theirs' N and U,
/// whose author is more urgent though U stands last in the followed-and-followers
/// folder. Each author's members keep the followed-and-followers folder's order, each
/// member's list read bottom up: 'other' first, q1 (T2's; T's y and z
/// stand at more urgent places), then 'theirs', U's F, y2, z, then N's
/// y. z, which T, T2 and U all contain, stands once, at U's place, its
/// most urgent.
async fn two_authors_with_two_mirrors_each_order_the_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let other : PathBuf = config . skgrepos . get (&SkgrepoName::from ("other")) . unwrap () . path . clone ();
  fs::write ( other . join ("q1.skg"), "pid: q1\ntitle: q1\n" ) ?;
  fs::write ( other . join ("T2.skg"), "pid: T2\ntitle: T2\ncontains:\n- q1\n- z\nfollows:\n- N\n" ) ?;
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  assert_eq! ( members_of (&view, "(skg followsFolder)"), vec! ["N", "x2", "T", "T2", "U"], "{}", view );
  assert_eq! ( members_of (&view, MIRRORED), vec! ["q1", "F", "y2", "z", "y"], "{}", view );
  assert_eq! ( view . matches ("(gnid z)") . count (), 1, "z stands once:\n{}", view );
  is_a_fixpoint_with_its_baseline (&view, "x", config, tantivy) . await ?;
  Ok (( )) }

/// c, a note of the user's, contains x, so x's containers folder lists
/// it. A buffer that put the containers folder after the
/// mirrored-content folder is redrawn with the folder last among x's
/// folders again, right before a.
async fn the_folder_stays_last_among_xs_folders (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let main : PathBuf = config . skgrepos . get (&SkgrepoName::from ("main")) . unwrap () . path . clone ();
  fs::write ( main . join ("c.skg"), "pid: c\ntitle: c\ncontains:\n- x\n" ) ?;
  let view : String = refreshed (config, "\
* (skg node (gnid x) (skgRepos (nodeRepo main))) x
** (skg followsFolder)
** (skg mirroredContentFolder)
** (skg containerFolder)
") ?;
  let children : Vec<&str> = view . lines ()
    . filter ( |line| line . starts_with ("** ") ) . collect ();
  assert! ( children . len () == 4
            && children [0] . contains ("(skg followsFolder)")
            && children [1] . contains ("(skg containerFolder)")
            && children [2] . contains (MIRRORED)
            && children [3] . contains ("(gnid a)"),
            "follows, containers, the folder, then a:\n{}", view );
  assert! ( view . contains ("(gnid c)"), "the containers folder lists c:\n{}", view );
  is_a_fixpoint_with_its_baseline (&view, "x", config, tantivy) . await ?;
  Ok (( )) }

/// The members the goal names claim, whatever the buffer says, so a
/// member written there claiming nothing is redrawn claiming; a member
/// the goal does not name, claiming nothing (a, which x contains),
/// vanishes, in the folder and in its hidden subfolder.
async fn members_claim_as_the_graph_says (
  config  : &SkgConfig,
  _tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let z_line : &str = member_line (&view, MIRRORED, "z");
  let w_line : &str = member_line (&view, HIDDEN_MIRRORED, "w");
  let claiming_nothing : &dyn Fn (&str) -> String = &|line : &str| -> String {
    line . replacen (" writeProtected", " noClaim writeProtected", 1) };
  let yc : String = claiming_nothing ( &z_line . replace ("(gnid z)", "(gnid yc)")
                                       . replace ("(nodeRepo other)", "(nodeRepo theirs)") );
  let a : String = claiming_nothing ( &w_line . replace ("(gnid w)", "(gnid a)")
                                      . replace ("(nodeRepo other)", "(nodeRepo theirs)") );
  let detached : String = view
    . replacen ( z_line, &format! ("{}\n{}", claiming_nothing (z_line), yc), 1 )
    . replacen ( w_line, &format! ("{}\n{}", w_line, a), 1 );
  assert! ( detached . contains ("(gnid yc)") && detached . matches ("(gnid a)") . count () == 2,
            "{}", detached );
  assert_eq! ( refreshed (config, &detached) ?, view,
               "z claims again, and yc and a vanish:\n{}", detached );
  Ok (( )) }

/// C-c s e on x, which is editable already, extends its content, but
/// passes through no followed-and-followers folder beside a mirrored-content folder:
/// every member stays write-protected and bare.
async fn an_editable_view_of_x_extends_no_mirror (
  config  : &SkgConfig,
  _tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let extended : String = refreshed (config, &with_view_request (&view, "x", "editableView")) ?;
  for member in ["N", "x2", "T", "U"] {
    assert! ( line_of (&extended, member) . contains ("writeProtected")
              && under (&extended, member) . is_empty (),
              "{} stays write-protected and bare:\n{}", member, extended ); }
  assert_eq! ( extended, view, "nothing else changes" );
  Ok (( )) }

/// C-c s e on y, in the folder, draws it editable, its body and its
/// content (yc) drawn, and the followed-and-followers folder of its own that any note
/// with a follow partner draws when made editable; the folder keeps its
/// order.
async fn a_member_made_editable_draws_its_body_and_content (
  config  : &SkgConfig,
  _tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let y_editable : String = refreshed (config, &with_view_request (&view, "y", "editableView")) ?;
  let y : &str = member_line (&y_editable, MIRRORED, "y");
  assert! ( ! y . contains ("writeProtected") && ! y . contains ("omittedBody"),
            "y is editable:\n{}", y_editable );
  assert! ( y_editable . contains ("The body of y."), "y's body is drawn:\n{}", y_editable );
  assert! ( content_of (&y_editable, "y") . iter () . any ( |line| line . contains ("(gnid yc)") ),
            "y's content is drawn:\n{}", y_editable );
  assert_eq! ( members_of (&y_editable, MIRRORED), vec! ["F", "y2", "z", "y"],
               "{}", y_editable );
  Ok (( )) }

/// Under a restriction keeping 'private' out, the user's note p is out
/// of sight, so v, which p keeps, is no longer kept: the folder of
/// what the user keeps elsewhere goes, and v shows, once, at
/// its place in U's list, read bottom up: F, y2, v, z, y. F echoes the title of G, which is private,
/// so it reads as the unreachable-text placeholder, '≡?'.
async fn under_a_restriction_what_is_kept_out_of_sight_shows (
  config  : &SkgConfig,
  _tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let main : SkgrepoRestriction =
    SkgrepoRestriction::named (config, SkgrepoName::from ("main")) ?;
  let view : String = refreshed_from (config, X_WITH_THE_FOLDER, &main, Perspective::RootHomes) ?;
  assert_eq! ( refreshed_from (config, &view, &main, Perspective::RootHomes) ?, view,
               "a refresh is a fixpoint" );
  assert_eq! ( members_of (&view, MIRRORED), vec! ["F", "y2", "v", "z", "y"], "{}", view );
  assert! ( ! view . contains ("integratedMirroredContentFolder"),
            "nothing is kept elsewhere, so no subfolder lists it:\n{}", view );
  let f : &str = member_line (&view, MIRRORED, "F");
  assert! ( f . contains ("(echoed title unreachable)") && ! f . ends_with (" G"),
            "F's text is unreachable:\n{}", view );
  Ok (( )) }

/// A member the user moved within the folder is put back in the
/// folder's order.
async fn a_member_moved_within_the_folder_is_put_back (
  config  : &SkgConfig,
  _tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let y : &str = member_line (&view, MIRRORED, "y");
  let f : &str = member_line (&view, MIRRORED, "F");
  let moved : String = view
    . replacen ( &format! ("{}\n", f), "", 1 )
    . replacen ( &format! ("{}\n", y), &format! ("{}\n{}\n", y, f), 1 );
  assert_eq! ( members_of (&moved, MIRRORED), vec! ["y2", "z", "y", "F"], "{}", moved );
  assert_eq! ( refreshed (config, &moved) ?, view, "F is put back first" );
  Ok (( )) }

/// G's mirrors (F alone) show nothing, so its mirrored-content folder
/// holds nothing, and stays, as the user asked for it; a hidden
/// subfolder written under it, holding nothing, goes.
async fn the_folder_stays_empty_and_the_hidden_subfolder_goes (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let buffer : &str = "\
* (skg node (gnid G) (skgRepos (nodeRepo private))) G
** (skg followsFolder)
** (skg mirroredContentFolder)
*** (skg hiddenMirroredContentFolder)
";
  let view : String = refreshed (config, buffer) ?;
  assert_eq! ( members_of (&view, "(skg followsFolder)"), vec! ["F"], "{}", view );
  assert! ( view . lines () . last () . is_some_and ( |line| line . contains (MIRRORED) ),
            "the folder stays, empty, last:\n{}", view );
  assert! ( ! view . contains ("hiddenMirroredContentFolder"),
            "the empty hidden subfolder goes:\n{}", view );
  is_a_fixpoint_with_its_baseline (&view, "G", config, tantivy) . await ?;
  Ok (( )) }

/// Switched to the perspective of 'other', the root x stands as T, its
/// mirror there, and its folders are drawn afresh for T: its followed-and-followers
/// folder (N, which T follows; U, which follows T; then x and x2), and its
/// mirrored-content folder, which T's mirrors fill: F and y2 (from U,
/// whose author is 'theirs') and, last, a (from x, an owned mirror, the
/// one owned note containing it, whose author, the user, is the most
/// urgent).
/// The root G, switched there, stands as F, whose one mirror, G, shows
/// nothing: F has no mirrored content, and its folder goes. Where G
/// contains k, which p keeps, F's folder holds k in the folder of what
/// the user keeps elsewhere, and nothing else: the folder stays.
async fn a_perspective_switch_redraws_the_folder_for_the_new_note (
  config  : &SkgConfig,
  _tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let unrestricted : SkgrepoRestriction = SkgrepoRestriction::unrestricted (config);
  let other : Perspective = Perspective::Skgrepo (SkgrepoName::from ("other"));
  let x_view : String = refreshed (config, X_WITH_THE_FOLDER) ?;
  let as_t : String = refreshed_from (config, &x_view, &unrestricted, other . clone ()) ?;
  let root : &str = as_t . lines () . next () . unwrap ();
  assert! ( root . contains ("(gnid T)") && root . contains ("(inPlaceOf x)"),
            "the root stands as T:\n{}", as_t );
  assert_eq! ( members_of (&as_t, "(skg followsFolder)"), vec! ["N", "U", "x", "x2"], "{}", as_t );
  assert_eq! ( members_of (&as_t, MIRRORED), vec! ["F", "y2", "a"], "{}", as_t );
  let g_view : String = refreshed (config, "\
* (skg node (gnid G) (skgRepos (nodeRepo private))) G
** (skg followsFolder)
** (skg mirroredContentFolder)
") ?;
  let as_f : String = refreshed_from (config, &g_view, &unrestricted, other) ?;
  assert! ( as_f . lines () . next () . unwrap () . contains ("(gnid F)"),
            "the root stands as F:\n{}", as_f );
  assert! ( ! as_f . contains ("mirroredContentFolder"),
            "F has no mirrored content, and the folder goes:\n{}", as_f );
  let private : PathBuf = config . skgrepos . get (&SkgrepoName::from ("private")) . unwrap () . path . clone ();
  let other_dir : PathBuf = config . skgrepos . get (&SkgrepoName::from ("other")) . unwrap () . path . clone ();
  fs::write ( other_dir . join ("k.skg"), "pid: k\ntitle: k\n" ) ?;
  fs::write ( private . join ("G.skg"), "pid: G\ntitle: G\ncontains:\n- k\n" ) ?;
  fs::write ( private . join ("p.skg"), "pid: p\ntitle: p\ncontains:\n- v\n- k\n" ) ?;
  let g_view : String = refreshed (config, "\
* (skg node (gnid G) (skgRepos (nodeRepo private))) G
** (skg followsFolder)
** (skg mirroredContentFolder)
") ?;
  let as_f : String = refreshed_from (config, &g_view, &unrestricted, Perspective::Skgrepo (SkgrepoName::from ("other"))) ?;
  assert_eq! ( members_of (&as_f, MIRRORED), Vec::<String>::new (), "{}", as_f );
  assert_eq! ( members_of (&as_f, KEPT_ELSEWHERE), vec! ["k"],
               "G's k, which p keeps, is all F's folder holds, and the folder stays:\n{}", as_f );
  Ok (( )) }

/// The save refuses a buffer that puts either folder where it cannot
/// stand: the mirrored-content folder in the followed-and-followers folder, or twice
/// under x; the hidden subfolder directly under x, or in the followed-and-followers
/// folder. Nothing is written.
async fn a_misplaced_folder_is_refused (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let before : BTreeMap<String, String> = skg_files (config) ?;
  for (buffer, expected) in [
    ( "* (skg node (gnid x) (skgRepos (nodeRepo main))) x\n** (skg followsFolder)\n*** (skg mirroredContentFolder)\n",
      "MirroredContentFolder must have an Occurrence parent" ),
    ( "* (skg node (gnid x) (skgRepos (nodeRepo main))) x\n** (skg mirroredContentFolder)\n** (skg mirroredContentFolder)\n",
      "MirroredContentFolder must be unique among its siblings" ),
    ( "* (skg node (gnid x) (skgRepos (nodeRepo main))) x\n** (skg hiddenMirroredContentFolder)\n",
      "no longer stands in the mirrored-content folder" ),
    ( "* (skg node (gnid x) (skgRepos (nodeRepo main))) x\n** (skg followsFolder)\n*** (skg hiddenMirroredContentFolder)\n",
      "no longer stands in the mirrored-content folder" ),
    ( "* (skg node (gnid x) (skgRepos (nodeRepo main))) x\n** (skg mirroredContentFolder)\n*** (skg hiddenMirroredContentFolder)\n*** (skg hiddenMirroredContentFolder)\n",
      "HiddenMirroredContentFolder must be unique among its siblings" ), ]
  { let refusal : String = refusal_of (buffer, "x", config, tantivy) . await ?;
    assert! ( refusal . contains (expected),
              "refused for {:?}:\n{}\n{}", expected, refusal, buffer ); }
  assert_eq! ( skg_files (config) ?, before, "nothing is written" );
  Ok (( )) }

/// In the follows-meet fixture ('tests/follows_meet.rs'), R follows N; its
/// followed-and-followers folder is N, then K, T and FF (indirect, 'main' before
/// 'theirs'). Every mirror but FF is owned, and each is the one owned
/// note containing what it alone contains, so its folder holds, in
/// reverse priority order, f1 (from FF, the foreign author's, least
/// urgent), then the user's: Z and Y (from T), k1 (from K) and X4
/// (from N); R hides nothing, so no hidden subfolder is drawn.
async fn owned_mirrors_show_their_content_in_the_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = refreshed (config, "\
* (skg node (gnid R) (skgRepos (nodeRepo main))) R
** (skg followsFolder)
** (skg mirroredContentFolder)
") ?;
  assert_eq! ( members_of (&view, "(skg followsFolder)"), vec! ["N", "K", "T", "FF"], "{}", view );
  assert_eq! ( members_of (&view, MIRRORED), vec! ["f1", "Z", "Y", "k1", "X4"], "{}", view );
  assert! ( ! view . contains ("hiddenMirroredContentFolder"), "{}", view );
  is_a_fixpoint_with_its_baseline (&view, "R", config, tantivy) . await ?;
  Ok (( )) }

/// The request on x in a view drawn as a fresh view draws it, x's
/// followed-and-followers folder showing N editable, with y under it: after the save,
/// which writes nothing, the followed-and-followers folder stands drawn afresh, N, x2,
/// T and U write-protected and bare, and right after it the
/// mirrored-content folder holds what they show, F, y2, z and y, with
/// w in its hidden subfolder; x's content stays. Saved again unchanged,
/// the view writes nothing.
async fn the_request_draws_the_follows_folder_afresh_beside_the_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let fresh : String = view_of (config, tantivy, "x") ?;
  assert! ( ! line_of (&fresh, "N") . contains ("writeProtected")
            && content_of (&fresh, "N") . iter () . any ( |line| line . contains ("(gnid y)") ),
            "the fresh view draws N editable, showing y:\n{}", fresh );
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let response : SaveResponse = save_with_baseline (
    &with_view_request (&fresh, "x", "(folder mirroredContent)"), &fresh, "x",
    config, tantivy ) . await ?;
  assert! ( response . errors . is_empty () && response . follow_confirmation . is_none (),
            "{:?}", response . errors );
  assert_eq! ( skg_files (config) ?, before, "the request writes nothing" );
  let view : String = without_viewnode_ids (&response . saved_view);
  assert_eq! ( members_of (&view, "(skg followsFolder)"), vec! ["N", "x2", "T", "U"], "{}", view );
  for member in ["N", "x2", "T", "U"] {
    assert! ( member_line (&view, "(skg followsFolder)", member) . contains ("writeProtected")
              && under (&view, member) . is_empty (),
              "{} is write-protected and bare:\n{}", member, view ); }
  assert_eq! ( members_of (&view, MIRRORED), vec! ["F", "y2", "z", "y"], "{}", view );
  assert_eq! ( members_of (&view, HIDDEN_MIRRORED), vec! ["w"], "{}", view );
  let folders_under_x : Vec<&str> = children_of (&view, "x") . into_iter ()
    . filter ( |line| line . contains ("Folder)") ) . collect ();
  let follows_at : usize = folders_under_x . iter ()
    . position ( |line| line . contains ("(skg followsFolder)") ) . unwrap ();
  assert! ( folders_under_x [follows_at + 1] . contains (MIRRORED),
            "the folder stands right after the followed-and-followers folder:\n{}", view );
  assert_eq! ( content_of (&view, "x") . iter () . filter_map ( |line| gnid_of (line) )
                 . collect::<Vec<String>> (),
               vec! ["a"], "x's content stays:\n{}", view );
  assert! ( ! view . contains ("viewRequests"), "the request is dropped:\n{}", view );
  is_a_fixpoint_with_its_baseline (&response . saved_view, "x", config, tantivy) . await ?;
  Ok (( )) }

/// Where x holds no followed-and-followers folder (here the user dismissed it, deleting
/// its headline with everything under it, which writes nothing), the
/// request adds it, then the folder right after it, drawn as above.
async fn the_request_where_x_holds_no_follows_folder_adds_both (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let fresh : String = view_of (config, tantivy, "x") ?;
  let follows_folder : String = std::iter::once ( line_containing (&fresh, "(skg followsFolder)") )
    . chain ( lines_under (&fresh, "(skg followsFolder)") )
    . map ( |line| format! ("{}\n", line) ) . collect ();
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let dismissed : SaveResponse = save_with_baseline (
    &fresh . replacen (&follows_folder, "", 1), &fresh, "x", config, tantivy ) . await ?;
  assert! ( dismissed . errors . is_empty (), "{:?}", dismissed . errors );
  assert_eq! ( skg_files (config) ?, before, "dismissing the followed-and-followers folder writes nothing" );
  assert! ( ! dismissed . saved_view . contains ("followsFolder"),
            "x holds no followed-and-followers folder:\n{}", dismissed . saved_view );
  let requested : SaveResponse = save_with_baseline (
    &with_view_request (&dismissed . saved_view, "x", "(folder mirroredContent)"),
    &dismissed . saved_view, "x", config, tantivy ) . await ?;
  assert! ( requested . errors . is_empty (), "{:?}", requested . errors );
  assert_eq! ( skg_files (config) ?, before, "the request writes nothing" );
  let view : String = without_viewnode_ids (&requested . saved_view);
  assert_eq! ( members_of (&view, "(skg followsFolder)"), vec! ["N", "x2", "T", "U"], "{}", view );
  assert_eq! ( members_of (&view, MIRRORED), vec! ["F", "y2", "z", "y"], "{}", view );
  assert_eq! ( members_of (&view, HIDDEN_MIRRORED), vec! ["w"], "{}", view );
  assert! ( children_of (&view, "x") [0] . contains ("(skg followsFolder)")
            && children_of (&view, "x") [1] . contains (MIRRORED),
            "the followed-and-followers folder first, the folder right after it:\n{}", view );
  is_a_fixpoint_with_its_baseline (&requested . saved_view, "x", config, tantivy) . await ?;
  Ok (( )) }

/// The search buffer for a search that finds x by its title, as the
/// server draws it ('draw_search_buffer'): x a write-protected root,
/// its followed-and-followers folder drawn under it.
fn search_buffer_finding_x (
  config : &SkgConfig,
) -> Result<String, Box<dyn Error>> {
  let graph : InRustGraph = graph_from_config (config) ?;
  let matches : MatchGroups =
    [ ( ID::from ("x"),
        MatchGroup { skgrepo : SkgrepoName::from ("main"),
                     matches : vec! [ SearchMatch {
                       score : 1.0, matched : TitleOrAlias::Title ("x" . to_string ()) } ] } ) ]
    . into_iter () . collect ();
  let (mut viewforest, hits) : (ViewForest, Vec<ID>) =
    build_search_viewforest (std::slice::from_ref (&matches), &HashSet::new ());
  draw_search_buffer (
    &mut viewforest, &mut ViewnodeIdRecord::default (), &graph, config, &hits,
    &SkgrepoRestriction::unrestricted (config), false ) }

/// Save 'buf' as the search buffer it is, carrying 'baseline'.
async fn save_search_buffer (
  buf      : &str,
  baseline : &str,
  config   : &SkgConfig,
  tantivy  : &mut TantivyIndex,
) -> Result<SaveResponse, Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  save_with_baseline_ignoring_streamed_messages (
    buf, baseline, config, tantivy, &graph,
    &Ok ( ViewforestId::SearchView ("x" . to_string ()) ),
    &mut empty_views_state (), true, false ) . await }

/// The request on a search hit, a write-protected occurrence of x,
/// draws both folders there: its followed-and-followers folder afresh (hidden in x, as
/// the search drew the old one), N, x2, T and U write-protected and
/// bare, and the mirrored-content folder, holding
/// F, y2, z and y, with w in its hidden subfolder. Nothing is written.
/// A member deleted there is refused, naming it, and nothing is
/// written.
async fn the_request_on_a_search_hit_draws_both_folders_there (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let search : String = search_buffer_finding_x (config) ?;
  assert! ( line_of (&search, "x") . contains ("writeProtected")
            && search . contains ("followsFolder") && ! search . contains ("mirroredContentFolder"),
            "x is a write-protected hit, with its followed-and-followers folder:\n{}", search );
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let requested : SaveResponse = save_search_buffer (
    &with_view_request (&search, "x", "(folder mirroredContent)"), &search,
    config, tantivy ) . await ?;
  assert! ( requested . errors . is_empty (), "{:?}", requested . errors );
  assert_eq! ( skg_files (config) ?, before, "the request writes nothing" );
  let view : String = without_viewnode_ids (&requested . saved_view);
  assert! ( line_of (&view, "x") . contains ("writeProtected"), "x stays a hit:\n{}", view );
  assert_eq! ( members_of (&view, " followsFolder)"), vec! ["N", "x2", "T", "U"], "{}", view );
  for member in ["N", "x2", "T", "U"] {
    assert! ( member_line (&view, " followsFolder)", member) . contains ("writeProtected")
              && under (&view, member) . is_empty (),
              "{} is write-protected and bare:\n{}", member, view ); }
  assert_eq! ( members_of (&view, MIRRORED), vec! ["F", "y2", "z", "y"], "{}", view );
  assert_eq! ( members_of (&view, HIDDEN_MIRRORED), vec! ["w"], "{}", view );
  let drawn : &str = &requested . saved_view;
  let z_line : &str = drawn . lines ()
    . find ( |line| line . contains ("(gnid z)") ) . unwrap ();
  let refusal : String = match save_search_buffer (
    &drawn . replacen ( &format! ("{}\n", z_line), "", 1 ), drawn, config, tantivy ) . await {
    Ok (response) => {
      assert! ( ! response . errors . is_empty (),
                "the deletion must be refused; it saved:\n{}", response . saved_view );
      format! ("{:?}", response . errors) },
    Err (error) => match error . downcast_ref::<SaveError> () {
      Some (save_error) => format_save_error_as_org (save_error),
      None => error . to_string (), }, };
  assert! ( refusal . contains ("'z' left the mirrored-content folder of 'x'"),
            "a member deleted there is refused, named:\n{}", refusal );
  assert_eq! ( skg_files (config) ?, before, "nothing is written" );
  Ok (( )) }
