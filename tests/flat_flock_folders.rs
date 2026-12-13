// cargo nextest run --test grouped_follows -E 'test(flat_flock_folders::)'
//
// Flat flock folders ('docs/follows.org', "Every mirror, flat"): a note's
// flock folder lists every mirror of it, each once, its follow
// partners first, then its indirect members ('docs/glossary.org',
// "the flock folder"), which claim nothing; no member
// shows a flock folder unless asked.
// The fixture: "main" (owned) is declared before "theirs" (foreign).
// A, in main, contains a1, follows B and hides d2. B, in main, contains
// b1 and follows C, in theirs, which contains c1. D, in main, follows B,
// contains d1 and d2, and hides a1. AA, in theirs, follows B. So B's
// folder holds C, its followee, then A, D and AA, its followers; and A's
// holds B, its followee, then D, AA and C, its indirect members.
// Each sub-test reads a view, and some edit it and save:
// - B's folder, in the order of 'docs/follows.org': the followee, then
//   the followers by the declaration order of their homes (D before AA,
//   though AA's pid is the lesser);
// - A's folder is flat and saves unchanged, writing nothing;
// - a follows request on a member (C-c l f there) draws its folder;
// - deleting D in A's view hides D in A;
// - cutting d1 from D in A's view makes A follower D and hide d1.

use std::error::Error;
use std::collections::BTreeMap;

use crate::view_and_save_helpers::{
  content_of, first_flock_folders_members, ids, is_a_fixpoint, line_of, node,
  save_cleanly, skg_files, under, view_of, without_subtree_of};
use skg::reset_then_run_subtest;
use skg::test_utils::run_with_shared_test_stores;
use skg::types::config::SkgConfig;
use skg::types::misc::{TantivyIndex, members_of};
use skg::types::nodes::complete::Graphnode;

const FIXTURES : &str = "tests/flat_flock_folders/fixtures";

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-flat-flock-folders",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_flock_folder_takes_the_graphs_and_the_configs_order (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_flock_folder_is_flat_and_saves_unchanged (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_follows_request_on_a_member_draws_its_flock_folder (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        deleting_an_indirect_member_hides_it (&s . config, &mut s . tantivy) . await);
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_cut_from_an_indirect_member_makes_the_note_follow_it (&s . config, &mut s . tantivy) . await);
      Ok (( )) } )) }

//
// Helpers
//

/// Whether the headline 'line' stands for a member claiming nothing,
/// born of nothing, with no follower toward the note two levels up: an
/// indirect member.
fn is_drawn_as_an_indirect_member (
  line : &str,
) -> bool {
  line . contains ("noClaim") && ! line . contains ("birth")
  && ! line . contains ("ancestors 2") }

//
// The sub-tests
//

/// B's flock folder holds C, which B follows, claiming; then A, D and
/// AA, which follow B, claiming nothing, by the declaration order of
/// their homes ("main", then "theirs"), then pid; no indirect member,
/// since every mirror of B is a follow partner of it.
async fn a_flock_folder_takes_the_graphs_and_the_configs_order (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "B") ?;
  assert_eq! ( first_flock_folders_members (&view), vec! ["C", "A", "D", "AA"],
               "{}", view );
  assert! ( ! line_of (&view, "C") . contains ("noClaim"), "{}", view );
  for follower in ["A", "D", "AA"] {
    let line : &str = line_of (&view, follower);
    assert! ( line . contains ("noClaim") && line . contains ("(birth (follows out 2))"),
              "{} is a follower-only member:\n{}", follower, view ); }
  is_a_fixpoint (&view, "B", config, tantivy) . await ?;
  Ok (( )) }

/// A's flock folder holds B, which A followers ('(birth (follows in 2))',
/// herald bK), then D, AA and C, the indirect members, nearest first
/// (all two followers away), then by the declaration order of their homes
/// (D, in "main", before AA and C, in "theirs"), then pid. Each
/// indirect member claims nothing, is born of nothing and shows no
/// follow toward A. The view holds that one flock folder alone. D, drawn
/// editable, shows d1, and d2, which A hides, in its folder of what A
/// hides in it; so d2 is no member of the folder of what A hides
/// outside its follow partners, which is not drawn. D hides a1, which A
/// contains, and its folder of what it hides of A's content, a1, as
/// under every member of the flock, though D does not follow A. Saved
/// unchanged, the view writes nothing.
async fn a_flock_folder_is_flat_and_saves_unchanged (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "A") ?;
  assert_eq! ( first_flock_folders_members (&view), vec! ["B", "D", "AA", "C"],
               "{}", view );
  assert_eq! ( view . matches ("flockFolder") . count (), 1,
               "one flock folder, nothing nested:\n{}", view );
  let b_line : &str = line_of (&view, "B");
  assert! ( ! b_line . contains ("noClaim") && b_line . contains ("(birth (follows in 2))")
            && b_line . contains ("(follows (in 3 (ancestors 2))"),
            "B is A's followee, herald bK:\n{}", view );
  for indirect in ["D", "AA", "C"] {
    assert! ( is_drawn_as_an_indirect_member (line_of (&view, indirect)),
              "{} is an indirect member:\n{}", indirect, view ); }
  assert! ( ! line_of (&view, "D") . contains ("writeProtected"), "{}", view );
  let d_shows : Vec<&str> = content_of (&view, "D");
  assert! ( d_shows . len () == 1 && d_shows [0] . contains ("(gnid d1)"),
            "D shows d1 alone:\n{}", view );
  assert! ( under (&view, "D") . iter () . any ( |line|
              line . contains ("hiddenInFollowPartnerFolder") )
            && under (&view, "D") . iter () . any ( |line|
              line . contains ("(gnid d2)") && line . contains ("folded") ),
            "d2 stands in D's folder of what A hides in it:\n{}", view );
  assert! ( ! view . contains ("hiddenOutsideOfFollowPartnersFolder"),
            "a hide that D's content explains stands under D alone:\n{}", view );
  assert! ( under (&view, "D") . iter () . any ( |line|
              line . contains ("hiddenByFollowerFolder") )
            && under (&view, "D") . iter () . any ( |line|
              line . contains ("(gnid a1)") ),
            "D, an indirect member, shows what it hides of A's content, a1,\n\
             as every member of the flock does:\n{}", view );
  is_a_fixpoint (&view, "A", config, tantivy) . await ?;
  Ok (( )) }

/// In A's view, B asked for its flock folder ('(folder follows)', as
/// C-c l f there asks) draws it: C, which B follows, then A, D and AA,
/// its followers. The save writes nothing, and the redrawn view keeps
/// the folder.
async fn a_follows_request_on_a_member_draws_its_flock_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "A") ?;
  let asked : String = view . replacen (
    "(skg node (gnid B)", "(skg node (viewRequests (folder follows)) (gnid B)", 1 );
  assert_ne! ( asked, view );
  let before : BTreeMap<String, String> = skg_files (config) ?;
  let saved : String = save_cleanly (&asked, "A", config, tantivy) . await ?;
  assert_eq! ( skg_files (config) ?, before, "the request writes nothing" );
  assert_eq! ( saved . matches ("flockFolder") . count (), 2,
               "B shows its flock folder:\n{}", saved );
  let b_folder : Vec<String> = first_flock_folders_members (
    &under (&saved, "B") . join ("\n") );
  assert_eq! ( b_folder, vec! ["C", "A", "D", "AA"], "{}", saved );
  is_a_fixpoint (&saved, "A", config, tantivy) . await ?;
  Ok (( )) }

/// In A's view, D deleted from the flock folder: A hides D, which
/// leaves the folder for the folder of what A hides outside its follow
/// partners; d2, which only D contained among the members, joins it
/// there. D's file is untouched. Saved unchanged, the redrawn view
/// writes nothing.
async fn deleting_an_indirect_member_hides_it (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "A") ?;
  let d_before : String = skg_files (config) ? ["main/D.skg"] . clone ();
  let saved : String =
    save_cleanly (&without_subtree_of (&view, "D"), "A", config, tantivy) . await ?;
  let a : Graphnode = node (config, "A") ?;
  assert_eq! ( members_of ( a . hides . or_default () ), ids (&["d2", "D"]),
               "A hides D" );
  assert_eq! ( members_of ( a . follows . or_default () ), ids (&["B"]),
               "A followers B alone" );
  assert_eq! ( skg_files (config) ? ["main/D.skg"], d_before, "D's file is untouched" );
  assert_eq! ( first_flock_folders_members (&saved), vec! ["B", "AA", "C"],
               "D leaves the folder:\n{}", saved );
  let at : usize = saved . lines ()
    . position ( |line| line . contains ("hiddenOutsideOfFollowPartnersFolder") )
    . unwrap_or_else ( || panic! ( "A has a hidden-outside folder:\n{}", saved ));
  let in_it : Vec<&str> = saved . lines () . skip (at + 1) . take (2) . collect ();
  assert! ( in_it . iter () . any ( |line| line . contains ("(gnid D)") )
            && in_it . iter () . any ( |line| line . contains ("(gnid d2)") ),
            "D and d2 stand in A's folder of what it hides outside its follow partners:\n{}",
            saved );
  is_a_fixpoint (&saved, "A", config, tantivy) . await ?;
  Ok (( )) }

/// In A's view, d1 cut from D, an indirect member: A comes to follow D,
/// after B, and hides d1; D's file is untouched. The redrawn view
/// shows D claiming, a followee as such now ('(birth (follows in 2))'),
/// showing nothing, with d2 and d1 in its folder of what A hides in
/// it. Saved unchanged, it writes nothing.
async fn a_cut_from_an_indirect_member_makes_the_note_follow_it (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let view : String = view_of (config, tantivy, "A") ?;
  let d_before : String = skg_files (config) ? ["main/D.skg"] . clone ();
  let saved : String =
    save_cleanly (&without_subtree_of (&view, "d1"), "A", config, tantivy) . await ?;
  let a : Graphnode = node (config, "A") ?;
  assert_eq! ( members_of ( a . follows . or_default () ), ids (&["B", "D"]),
               "A followers D now" );
  assert_eq! ( members_of ( a . hides . or_default () ), ids (&["d2", "d1"]),
               "A hides d1" );
  assert_eq! ( skg_files (config) ? ["main/D.skg"], d_before, "D's file is untouched" );
  let d_line : &str = line_of (&saved, "D");
  assert! ( ! d_line . contains ("noClaim") && d_line . contains ("(birth (follows in 2))"),
            "D claims, a followee as such:\n{}", saved );
  assert! ( content_of (&saved, "D") . is_empty (), "D shows nothing:\n{}", saved );
  let hidden_in_d : Vec<&str> = under (&saved, "D") . into_iter ()
    . filter ( |line| line . contains ("(gnid d1)") || line . contains ("(gnid d2)") )
    . collect ();
  assert_eq! ( hidden_in_d . len (), 2,
               "d1 and d2 stand in D's folder of what A hides in it:\n{}", saved );
  is_a_fixpoint (&saved, "A", config, tantivy) . await ?;
  Ok (( )) }
