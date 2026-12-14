// cargo nextest run --test grouped_follows -E 'test(follows_meet::)'
//
// Followers of one note meet ('docs/follows.org', "Followers of one note
// meet"), end to end: both
// views and every save, each saved view saved again unchanged (the
// fixpoint). The fixture is the one of 'tests/followers_drawn_editable.rs':
// N, owned, contains X1 to X4 and hides Z; R and T, owned, follower N;
// R contains X1, X2, X3; T contains X1, X3, Y, Z and hides X2. Beside
// the doc's picture, N follows K (which contains k1), and FF, foreign,
// follows N and contains X1 and f1; they stand in N's flock folder too.
// - R's view: R's flock folder is flat. N stands editable in it, a
//   followee (its birth '(follows in 2)', herald bK), showing X4, what R
//   neither contains nor hides; then K, T and FF, the other mirrors
//   of N, indirect members, claiming nothing, born of nothing; T
//   editable, showing Y and Z, what R neither contains nor hides, and
//   X2, which it hides of R's content, in its folder of that. No
//   member shows a flock folder. Saved unchanged, it writes nothing
//   and draws itself again.
// - Cutting X4 from N there hides X4 in R, and nothing else changes;
//   the redrawn view shows X4 in N's folder of what R hides in it.
// - In N's view, cutting Y from T and pasting it under N makes N follow
//   T and contain Y, hiding nothing new. The redrawn view shows T
//   among N's followees, a mutual (both births, herald bKb), claiming,
//   editable, showing nothing; its folder of what it hides of N's
//   content stays, as under every flock member; R and FF follow, and Y
//   stands in N's content. It is the fresh view of N, and saved
//   unchanged it writes nothing and draws itself again.

use std::error::Error;
use std::collections::BTreeMap;

use crate::view_and_save_helpers::{
  content_of, depth, ids, is_a_fixpoint, line_of, node, save_cleanly, skg_files,
  under, view_of, with_line_after_subtree_of, without_subtree_of};
use skg::reset_then_run_subtest;
use skg::test_utils::run_with_shared_test_stores;
use skg::types::config::SkgConfig;
use skg::types::misc::{TantivyIndex, members_of};
use skg::types::nodes::complete::Graphnode;

const FIXTURES : &str = "tests/followers_drawn_editable/fixtures";

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-follows-meet",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (FIXTURES),
        rs_view_shows_n_and_its_follows (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        cutting_x4_from_n_in_rs_view_hides_it_in_r (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        moving_y_from_t_into_n_makes_n_follow_t (&s . config, &mut s . tantivy) . await);
      Ok (( )) } )) }

//
// Helpers
//

/// The gnids of the members of the flock folder standing directly
/// under the first line showing 'gnid', in order.
fn flock_folder_members_of (
  buf  : &str,
  gnid : &str,
) -> Vec<String> {
  let note_depth : usize = depth (line_of (buf, gnid));
  let below : Vec<&str> = under (buf, gnid);
  let at : usize = below . iter ()
    . position ( |line| depth (line) == note_depth + 1 && line . contains ("flockFolder") )
    . unwrap_or_else ( || panic! ( "{} has no flock folder in:\n{}", gnid, buf ));
  below [at + 1 ..] . iter ()
    . take_while ( |line| depth (line) > note_depth + 1 )
    . filter ( |line| depth (line) == note_depth + 2 )
    . filter_map ( |line| line . split ("(gnid ") . nth (1) )
    . map ( |rest| rest . split (')') . next () . unwrap () . to_string () )
    . collect () }

/// The members of the folder of kind 'folder_atom' standing directly
/// under the first line showing 'gnid', each line in full.
fn folder_members_under<'a> (
  buf         : &'a str,
  gnid        : &str,
  folder_atom : &str,
) -> Vec<&'a str> {
  let member_depth : usize = depth (line_of (buf, gnid));
  let below : Vec<&str> = under (buf, gnid);
  let Some (at) : Option<usize> = below . iter ()
    . position ( |line| depth (line) == member_depth + 1 && line . contains (folder_atom) )
    else { return Vec::new (); };
  below [at + 1 ..] . iter () . copied ()
    . take_while ( |line| depth (line) > member_depth + 1 )
    . filter ( |line| depth (line) == member_depth + 2 )
    . collect () }

//
// The sub-tests
//

/// R's view. R, the root, is editable. Its flock folder is flat: N,
/// editable, a followee ('(birth (follows in 2))', herald bK), showing X4
/// alone (N's content less what R contains); then K, T and FF, the
/// other mirrors of N, each two followers from R, an indirect member
/// claiming nothing, with no birth fact and no follower toward R, by the
/// declaration order of their homes, then pid. T, editable, shows Y
/// and Z, what R neither contains nor hides, and neither folder of
/// hides: those are N's hides and T's hides of N's content, which do
/// not apply to R. No member shows a flock folder. Saved unchanged,
/// the view writes nothing and draws itself again.
async fn rs_view_shows_n_and_its_follows (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "R") ?;
  assert! ( ! line_of (&view, "R") . contains ("writeProtected"), "{}", view );
  assert_eq! ( flock_folder_members_of (&view, "R"), vec! ["N", "K", "T", "FF"],
               "{}", view );
  assert_eq! ( view . matches ("flockFolder") . count (), 1,
               "one flock folder, nothing nested:\n{}", view );
  let n_line : &str = line_of (&view, "N");
  assert! ( ! n_line . contains ("writeProtected") && ! n_line . contains ("noClaim")
            && n_line . contains ("(birth (follows in 2))"),
            "N stands in R's flock folder, an editable followee:\n{}", view );
  let n_content : Vec<&str> = content_of (&view, "N");
  assert! ( n_content . len () == 1 && n_content [0] . contains ("(gnid X4)")
            && n_content [0] . contains ("writeProtected"),
            "N shows X4 alone, write-protected, each mirror being drawn to \
             a depth of one:\n{}", view );
  let t_line : &str = line_of (&view, "T");
  assert! ( ! t_line . contains ("writeProtected") && t_line . contains ("noClaim")
            && ! t_line . contains ("birth") && ! t_line . contains ("ancestors 2"),
            "T stands in R's flock folder, an editable indirect member:\n{}", view );
  let t_content : Vec<&str> = content_of (&view, "T");
  assert! ( t_content . len () == 2 && t_content [0] . contains ("(gnid Y)")
            && t_content [1] . contains ("(gnid Z)"),
            "T shows Y and Z:\n{}", view );
  assert! ( ! under (&view, "T") . iter () . any ( |line|
              line . contains ("hiddenInFollowPartnerFolder") ),
            "R hides nothing in T:\n{}", view );
  let hidden_by_t : Vec<&str> = folder_members_under (&view, "T", "hiddenByFollowerFolder");
  assert! ( hidden_by_t . len () == 1 && hidden_by_t [0] . contains ("(gnid X2)"),
            "T, an indirect member, shows what it hides of R's content, X2, \
             as every member of the flock does:\n{}", view );
  is_a_fixpoint (&view, "R", config, tantivy) . await ?;
  Ok (( )) }

/// In R's view, X4 cut from N (a followee as such) and the view saved:
/// R hides X4, and no list changes. The redrawn view shows N showing
/// nothing, with X4, folded, in N's folder of what R hides in it.
/// Saved unchanged, it writes nothing and draws itself again.
async fn cutting_x4_from_n_in_rs_view_hides_it_in_r (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "R") ?;
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let cut : String = without_subtree_of (&view, "X4");
  assert_ne! ( cut, view );
  let saved : String = save_cleanly (&cut, "R", config, tantivy) . await ?;
  assert_eq! ( members_of ( node (config, "R") ? . hides . or_default () ),
               ids (&["X4"]), "R hides X4" );
  assert_eq! ( members_of (& node (config, "R") ? . contains),
               ids (&["X1", "X2", "X3"]), "R's content is as it was" );
  let changed : Vec<String> = skg_files (config) ? . into_iter ()
    . filter ( |(file, text)| before . get (file) != Some (text) )
    . map ( |(file, _)| file ) . collect ();
  assert_eq! ( changed, vec! ["main/R.skg"], "only R's file is written" );
  assert! ( content_of (&saved, "N") . is_empty (), "N shows nothing now:\n{}", saved );
  let hidden_in_n : Vec<&str> =
    folder_members_under (&saved, "N", "hiddenInFollowPartnerFolder");
  assert! ( hidden_in_n . len () == 1 && hidden_in_n [0] . contains ("(gnid X4)")
            && hidden_in_n [0] . contains ("folded"),
            "N's folder of what R hides in it holds X4, folded:\n{}", saved );
  is_a_fixpoint (&saved, "R", config, tantivy) . await ?;
  Ok (( )) }

/// In N's view, Y cut from T (a follower as such) and pasted into N's
/// own content, after X4. N comes to follow T, after K, and contains Y;
/// it hides Z alone, as before, since it contains what it cut. T's
/// file is untouched. The redrawn view shows N's flock folder holding
/// K and T, its followees, then R and FF, its followers; T a mutual
/// (births '(follows in 2)' and '(follows out 2)', herald bKb), claiming,
/// editable, showing nothing, with Z in its folder of what N hides in
/// it and X2 in its folder of what it hides of N's content, as under
/// every flock member; and Y last in N's content,
/// write-protected, as T drew it (each mirror is drawn to a depth of
/// one), where a fresh view of N draws it editable. Else it is the
/// fresh view of N, and saved unchanged it writes nothing and draws
/// itself again.
async fn moving_y_from_t_into_n_makes_n_follow_t (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "N") ?;
  assert_eq! ( flock_folder_members_of (&view, "N"), vec! ["K", "R", "T", "FF"],
               "{}", view );
  assert! ( content_of (&view, "R") . is_empty (), "R adds nothing:\n{}", view );
  assert! ( ! folder_members_under (&view, "T", "hiddenByFollowerFolder") . is_empty (),
            "before the cut, T, a follower, shows what it hides of N's content:\n{}", view );
  let t_before : String = skg_files (config) ? ["main/T.skg"] . clone ();
  let y_line : &str = line_of (&view, "Y");
  assert! ( under (&view, "Y") . is_empty (), "{}", view );
  let moved : String = with_line_after_subtree_of (
    &without_subtree_of (&view, "Y"), "X4",
    &format! ( "** {}", y_line . trim_start_matches ('*') . trim_start () ));
  let saved : String = save_cleanly (&moved, "N", config, tantivy) . await ?;
  let n : Graphnode = node (config, "N") ?;
  assert_eq! ( members_of (n . follows . or_default ()), ids (&["K", "T"]),
               "N follows T now" );
  assert_eq! ( members_of (&n . contains), ids (&["X1", "X2", "X3", "X4", "Y"]),
               "N contains Y" );
  assert_eq! ( members_of (n . hides . or_default ()), ids (&["Z"]),
               "N hides nothing new" );
  assert_eq! ( skg_files (config) ? ["main/T.skg"], t_before, "T's file is untouched" );
  assert_eq! ( flock_folder_members_of (&saved, "N"), vec! ["K", "T", "R", "FF"],
               "T stands among the followees:\n{}", saved );
  let t_line : &str = line_of (&saved, "T");
  assert! ( ! t_line . contains ("noClaim") && ! t_line . contains ("writeProtected")
            && t_line . contains ("(birth (follows in 2) (follows out 2))"),
            "T is a mutual, claiming, editable:\n{}", saved );
  assert! ( content_of (&saved, "T") . is_empty (), "T shows nothing new:\n{}", saved );
  let hidden_in_t : Vec<&str> =
    folder_members_under (&saved, "T", "hiddenInFollowPartnerFolder");
  assert! ( hidden_in_t . len () == 1 && hidden_in_t [0] . contains ("(gnid Z)"),
            "T's folder of what N hides in it holds Z:\n{}", saved );
  let hidden_by_t : Vec<&str> = folder_members_under (&saved, "T", "hiddenByFollowerFolder");
  assert! ( hidden_by_t . len () == 1 && hidden_by_t [0] . contains ("(gnid X2)"),
            "T, now a followee, still shows what it hides of N's content, X2:\n{}", saved );
  let n_content : Vec<&str> = content_of (&saved, "N");
  assert! ( n_content . last () . is_some_and ( |line| line . contains ("(gnid Y)") ),
            "Y stands last in N's content:\n{}", saved );
  let y_saved : &str = // Y in N's content, not in a member's folder of what N keeps
    saved . lines () . find ( |line| line . starts_with ("** ") && line . contains ("(gnid Y)") )
    . unwrap_or ("");
  assert! ( y_saved . contains (" writeProtected"),
            "Y, drawn under T write-protected, stays so where it was pasted:\n{}", saved );
  // With no editable Y in the view, the Y in T's folder of what the
  // user keeps elsewhere is no repeat, so it shows where the user keeps
  // it: a containers folder naming N, the view root (T, the note whose
  // folder it stands in, plainly contains it, so is left out). The
  // fresh view, where it is a repeat, draws none.
  let kept_y_containers : String = {
    let lines : Vec<&str> = saved . lines () . collect ();
    let at : usize = lines . iter ()
      . position ( |line| line . starts_with ("****** (skg containerFolder)") )
      . expect ("the Y T keeps elsewhere shows its containers folder");
    assert! ( lines [at - 1] . contains ("(gnid Y)")
              && lines [at + 1] . starts_with ("******* ") && lines [at + 1] . contains ("(gnid N)")
              && ! lines [at + 2] . starts_with ("******* "),
              "that folder names N alone:\n{}", saved );
    format! ( "{}\n{}\n", lines [at], lines [at + 1] ) };
  assert_eq! ( saved . replacen ( y_saved, & y_saved . replacen (" writeProtected", "", 1), 1 )
                 . replacen ( &kept_y_containers, "", 1 ),
               view_of (config, tantivy, "N") ?,
               "the redrawn view is the fresh view of N, but for Y" );
  is_a_fixpoint (&saved, "N", config, tantivy) . await ?;
  { // R's view now shows T, N's mutual, in R's flat flock folder, an
    // indirect member, showing what R neither contains nor hides of
    // its content. Nothing under T was cut: saved unchanged, it writes
    // nothing.
    let rs_view : String = view_of (config, tantivy, "R") ?;
    is_a_fixpoint (&rs_view, "R", config, tantivy) . await ?; }
  Ok (( )) }
