// The "all changes" buffer, rendered from the graph straddle. The 'sets'
// fixture is described in 'sets.rs'. In the 'kinds' fixture (owned
// skgrepos public and private) each root shows one kind of change:
// txt is retitled and its body edited; ali loses alias a1 and gains
// a3, and loses its extra ID ali-old; flg gains a flag; ct drops k1
// (which contains k1c) and gains k2 (ctx, with its content, is unchanged); sub follows s2 instead of s1; mv
// moves from public to private; rr's containment of rm moves to
// private; acq acquired acqd by a nodeMerge; gone, which followed
// orph, is deleted.

use skg::metadata_canon::without_viewnode_ids;
use crate::git_fixture::{Fixture, edit_line, save_cleanly, skg_files};
use crate::git_fixture_helpers::read_graphnode;
use crate::pruned_change_view::common::{
  all_changes_buffer, all_changes_buffer_with_marks, all_changes_view,
  assert_lines_in_order, node_lines, open_all_changes_buffer,
  saves_back_unchanged, with_fixture};

use skg::diff_view::change_leaves::{LeafKey, NodeAspect};
use skg::types::misc::ID;
use skg::types::views_state::DiffViewBufferKind;

use std::collections::BTreeMap;
use std::error::Error;

fn buffer_of (
  f : &Fixture,
) -> Result<String, Box<dyn Error>> {
  Ok ( all_changes_buffer (f) ? . expect ("the fixture has changes") ) }

/// The kinds fixture's buffer.
fn kinds_buffer (
) -> Result<String, Box<dyn Error>> {
  let mut buffer : String = String::new ();
  with_fixture ("kinds", &["public", "private"], |f| {
    buffer = buffer_of (f) ?;
    Ok (( )) }) ?;
  Ok (buffer) }

fn sets_buffer (
) -> Result<String, Box<dyn Error>> {
  let mut buffer : String = String::new ();
  with_fixture ("sets", &["main"], |f| {
    buffer = buffer_of (f) ?;
    Ok (( )) }) ?;
  Ok (buffer) }

#[test]
fn the_roots_are_d_in_id_order (
) -> Result<(), Box<dyn Error>> {
  let roots : Vec<String> =
    sets_buffer () ? . lines ()
    . filter ( |line| line . starts_with ("* ") )
    . map ( |line| line . to_string () )
    . collect ();
  assert_eq! ( roots . len (), 4, "{:?}", roots );
  for (root, id) in roots . iter () . zip ([ "cy2", "ln", "mc", "r" ]) {
    assert! ( root . contains (&format! ("(gnid {})", id)), "{} in {}", id, root ); }
  Ok (( )) }

#[test]
fn context_bodies_are_folded_and_members_outside_u_are_leaves (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = sets_buffer () ?;
  assert! ( without_viewnode_ids (&buffer) . contains (
    "** (skg bodyFolded node (gnid cy1) (skgRepos (nodeRepo main))" ),
    "cy1, in U but not C, is context:\n{}", buffer );
  assert! ( without_viewnode_ids (&buffer) . contains (
    "** (skg node (gnid keep) (skgRepos (nodeRepo main)) writeProtected" ),
    "keep, outside U, is a write-protected member without its content:\n{}", buffer );
  Ok (( )) }

#[test]
fn a_multiply_contained_root_gets_a_folded_container_folder (
) -> Result<(), Box<dyn Error>> {
  assert_lines_in_order ( &sets_buffer () ?, &[
    "* (skg node (gnid mc)",
    "** (skg folded containerFolder)",
    "*** (skg node (gnid ma) (skgRepos (nodeRepo main)) writeProtected",
    "*** (skg node (gnid mb) (skgRepos (nodeRepo main)) writeProtected" ] );
  Ok (( )) }

#[test]
fn a_deleted_subtree_is_shown_where_it_stood (
) -> Result<(), Box<dyn Error>> {
  assert_lines_in_order ( &sets_buffer () ?, &[
    "* (skg node (gnid r)",
    "** (skg (changesetMarker content) (diff (leaves 1 rel)))",
    "** (skg ghost (gnid del) (skgRepos (nodeRepo main)) noClaim (diff (node removed) (rel removed) (leaves 2 node rel))) del",
    "the body del had",
    "*** (skg ghost (gnid delc) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed) (leaves 2 node rel))) delc",
    "** (skg node (gnid keep)" ] );
  Ok (( )) }

/// lo, whose one change is that ln gained it, stands under ln. The
/// view shows that change on lo's headline, and ln above it, so lo
/// has no container folder, though it has another container, lp.
#[test]
fn a_change_whose_only_changed_container_stands_above_it_has_no_container_folder (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = sets_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid ln)",
    "** (skg (changesetMarker content) (diff (leaves 1 rel)))",
    "** (skg node (gnid lo) ", " (diff (rel added) (leaves 1 rel))) lo\n",
    "* (skg node (gnid mc)" ] );
  assert! ( ! without_viewnode_ids (&buffer) . contains ("(skg node (gnid lp)"),
            "lo shows no container folder:\n{}", buffer );
  Ok (( )) }

#[test]
fn a_text_change_shows_the_old_text_and_its_body_diff (
) -> Result<(), Box<dyn Error>> {
  assert_lines_in_order ( &kinds_buffer () ?, &[
    "* (skg node (gnid txt)", "txt, retitled\nline one\nline 2\n",
    "** (skg (oldText titleAndBody) (diff (leaves 1))) txt\nline one\nline two\n",
    "*** (skg bodyDiff)\n line one\n-line two\n+line 2\n" ] );
  Ok (( )) }

#[test]
fn a_content_change_tags_the_members_and_shows_the_removed_one (
) -> Result<(), Box<dyn Error>> {
  assert_lines_in_order ( &kinds_buffer () ?, &[
    "* (skg node (gnid ct)",
    "** (skg (changesetMarker content) (diff (leaves 2 rel)))",
    "** (skg node (gnid k1) (skgRepos (nodeRepo public)) noClaim (view (rels (contains (in 1 (ancestors 1)) (out 1))) ghostWarrant) (diff (rel removed) (leaves 1 rel))) k1",
    "** (skg node (gnid ctx) (skgRepos (nodeRepo public)) writeProtected",
    "** (skg node (gnid k2) (skgRepos (nodeRepo public)) ", " (diff (rel added) (leaves 1 rel))) k2" ] );
  Ok (( )) }

/// k1, whose only container ct dropped it, stands only as ct's
/// removed member. That is its first occurrence, so it is editable
/// there, with its content list (k1c, outside U, a write-protected
/// member without its content). Its container folder, which changed,
/// is not drawn: ct, the one container it lost, stands above it.
#[test]
fn a_node_its_only_container_dropped_is_editable_as_the_removed_member (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = kinds_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid ct)",
    "** (skg node (gnid k1) (skgRepos (nodeRepo public)) noClaim (view (rels",
    ") k1\n*** (skg node (gnid k1c) (skgRepos (nodeRepo public)) writeProtected" ] );
  assert_eq! ( node_lines (&buffer, "k1") . len (), 1, "{}", buffer );
  Ok (( )) }

#[test]
fn alias_id_and_flag_changes_fill_their_folders (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = kinds_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "** (skg aliasFolder)",
    "*** (skg alias noClaim (view ghostWarrant) (diff (rel removed) (leaves 1))) a1",
    "*** (skg alias) a2",
    "*** (skg alias (diff (rel added) (leaves 1))) a3",
    "** (skg idFolder)",
    "*** (skg id) ali",
    "*** (skg id (view ghostWarrant) (diff (rel removed) (leaves 1))) ali-old" ] );
  assert_lines_in_order ( &buffer, &[
    "** (skg idFolder)",
    "*** (skg id) acq",
    "*** (skg id (diff (rel added) (leaves 1))) acqd" ] );
  assert_lines_in_order ( &buffer, &[
    "** (skg flagsFolder)",
    "*** (skg (flag hadId) (diff (rel added) (leaves 1)))" ] );
  Ok (( )) }

#[test]
fn a_follow_change_shows_on_both_sides (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = kinds_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid sub)",
    "** (skg flockFolder)",
    "*** (skg node (gnid s1) (skgRepos (nodeRepo public)) noClaim writeProtected (view ghostWarrant) (diff (rel removed) (leaves 1 rel))) s1",
    "*** (skg node (gnid s2) ", " (diff (rel added) (leaves 1 rel))) s2" ] );
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid s1)",
    "** (skg flockFolder)",
    "*** (skg node (gnid sub) (skgRepos (nodeRepo public)) noClaim writeProtected",
    "(diff (rel removed) (properties changed) (leaves 2 node rel))) sub" ] );
  Ok (( )) }

#[test]
fn home_and_relRepo_moves_are_shown (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = kinds_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid mv) (skgRepos (nodeRepo private))",
    "** (skg (homeSkgrepoMove (old public) (new private)) (diff (leaves 1)))" ] );
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid rr)",
    "** (skg (changesetMarker relRepo) (diff (leaves 1 rel)))",
    "** (skg node (gnid rm)",
    "*** (skg (relRepoMove (old public) (new private)) (diff (leaves 1)))" ] );
  Ok (( )) }

#[test]
fn a_node_merge_shows_both_acquisition_folders (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = kinds_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid acq)",
    "** (skg acquiredFolder)",
    "*** (skg ghost (gnid acqd) (skgRepos (nodeRepo public)) (diff (node removed) (leaves 1 node))) acqd" ] );
  assert_lines_in_order ( &buffer, &[
    "* (skg ghost (gnid acqd) (skgRepos (nodeRepo public)) (diff (node removed) (leaves 1 node))) acqd",
    "** (skg acquiredByFolder)",
    "*** (skg node (gnid acq) (skgRepos (nodeRepo public)) writeProtected" ] );
  Ok (( )) }

#[test]
fn marks_in_the_store_show_as_processed (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("kinds", &["public", "private"], |f| {
    let alias = |text : &str| LeafKey::Node {
      pid : ID::from ("ali"), aspect : NodeAspect::Alias (text . to_string ()) };
    let buffer : String = all_changes_buffer_with_marks ( f, &[
      LeafKey::Node { pid : ID::from ("txt"), aspect : NodeAspect::Text },
      alias ("a1") ] ) ? . unwrap ();
    assert! ( without_viewnode_ids (&buffer) . contains ("** (skg (oldText titleAndBody) (diff (leaves 1) (processed))) txt"),
              "{}", buffer );
    assert_lines_in_order ( &buffer, &[
      "** (skg aliasFolder)", // a3 is not processed, so neither is the folder
      "*** (skg alias noClaim (view ghostWarrant) (diff (rel removed) (leaves 1) (processed))) a1",
      "*** (skg alias (diff (rel added) (leaves 1))) a3" ] );
    let buffer : String = all_changes_buffer_with_marks (
      f, &[ alias ("a1"), alias ("a3") ] ) ? . unwrap ();
    assert! ( without_viewnode_ids (&buffer) . contains ("** (skg aliasFolder)"),
              "{}", buffer );
    Ok (( )) }) }

#[test]
fn a_deleted_follower_is_shown_in_the_changed_flock_folder (
) -> Result<(), Box<dyn Error>> {
  assert_lines_in_order ( &kinds_buffer () ?, &[
    "* (skg node (gnid orph)",
    "** (skg flockFolder)",
    "*** (skg ghost (gnid gone) (skgRepos (nodeRepo public)) noClaim (diff (node removed) (rel removed) (leaves 2 node rel))) gone" ] );
  Ok (( )) }

#[test]
fn the_sets_buffer_saves_back_unchanged (
) -> Result<(), Box<dyn Error>> {
  saves_back_unchanged ("sets", &["main"], DiffViewBufferKind::AllChanges) }

#[test]
fn the_kinds_buffer_saves_back_unchanged (
) -> Result<(), Box<dyn Error>> {
  saves_back_unchanged ("kinds", &["public", "private"], DiffViewBufferKind::AllChanges) }

/// The 'removed_partners' fixture (one skgrepo, main): at HEAD a, b,
/// bb, c and e contain x, which contains xc; d contains c; s
/// follows s1, s2 and s3. Since then b, bb and e stopped
/// containing x, d stopped containing c, and s stopped following
/// s2. So b, bb, d and e are roots, and b's removed member x is x's
/// first occurrence.
fn removed_partners_buffer (
) -> Result<String, Box<dyn Error>> {
  let mut buffer : String = String::new ();
  with_fixture ("removed_partners", &["main"], |f| {
    buffer = buffer_of (f) ?;
    Ok (( )) }) ?;
  Ok (buffer) }

/// x, under b, the container it lost, has a container folder that
/// leaves b out, since the view shows b above it, and shows bb, another
/// container it lost, between the two it kept, as a removed member:
/// noClaim, with '(diff (rel removed))', and, as a content member
/// would, '(properties changed)', since bb's file records the change.
#[test]
fn a_removed_container_not_above_the_node_stands_between_the_kept_ones (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = removed_partners_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid b)",
    "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim (view (rels",
    "*** (skg containerFolder)",
    "**** (skg node (gnid a) (skgRepos (nodeRepo main)) writeProtected",
    "**** (skg node (gnid bb) (skgRepos (nodeRepo main)) writeProtected",
    "(diff (rel removed) (leaves 1 rel))) bb",
    "**** (skg node (gnid c) (skgRepos (nodeRepo main)) writeProtected" ] );
  assert! ( ! without_viewnode_ids (&buffer)
              . contains ("**** (skg node (gnid b)"),
            "b stands in no container folder:\n{}", buffer );
  Ok (( )) }

/// x stands first as b's removed member, so it is editable there,
/// with its content list (xc) and its container folder: e marked '~-'
/// beside its kept containers a and c (b, above it, is left out), each with its
/// containerward chain, under c the chain node d, which contained c
/// at HEAD only. Its member occurrence under c (d's removed member,
/// editable too) is write-protected.
#[test]
fn a_removed_member_first_in_level_order_is_editable_with_its_changes (
) -> Result<(), Box<dyn Error>> {
  let buffer : String = removed_partners_buffer () ?;
  assert_lines_in_order ( &buffer, &[
    "* (skg node (gnid b)",
    "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim (view (rels (contains (in 3 (ancestors 1)) (out 1))) ghostWarrant) (diff (rel removed) (leaves 1 rel))) x",
    "*** (skg containerFolder)",
    "**** (skg node (gnid a) (skgRepos (nodeRepo main)) writeProtected",
    "**** (skg node (gnid c) (skgRepos (nodeRepo main)) writeProtected",
    "***** (skg node (gnid d) (skgRepos (nodeRepo main)) writeProtected",
    "**** (skg node (gnid e) (skgRepos (nodeRepo main)) writeProtected",
    "*** (skg node (gnid xc) (skgRepos (nodeRepo main)) writeProtected",
    "* (skg node (gnid d)",
    "** (skg node (gnid c) (skgRepos (nodeRepo main)) noClaim (view (rels",
    "*** (skg node (gnid x) (skgRepos (nodeRepo main)) writeProtected" ] );
  let editable : Vec<String> = node_lines (&buffer, "x") . into_iter ()
    . filter ( |line| ! line . contains ("writeProtected") ) . collect ();
  assert_eq! ( editable . len (), 1, "{}", buffer );
  Ok (( )) }

/// The 'follower_member' fixture (one skgrepo, main): s1
/// follows s0; since HEAD, sub follows s1; c contains s1 and p contains
/// sub. So the stub roots c and p show s1 and sub, and s1's changed
/// flock folder holds, after s0, sub, its relationship added, with
/// sub's containerward chain under it: p, write-protected, with no
/// claim atom (under a write-protected parent nothing claims), and
/// carrying no change facts. Likewise sub's changed flock folder holds
/// s1, with c under it. The buffer saves back unchanged.
#[test]
fn a_member_of_a_changed_flock_folder_holds_its_chain (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("follower_member", &["main"], |f| {
    let buffer : String = without_viewnode_ids (&buffer_of (f) ?);
    let lines : Vec<&str> = buffer . lines () . collect ();
    for (folder, member, chain_node) in [ ("flockFolder", "sub", "p"),
                                          ("flockFolder", "s1", "c") ] {
      let folder_index : usize = lines . iter ()
        . position ( |line| line . starts_with (
          &format! ( "*** (skg {})", folder )) )
        . unwrap_or_else ( || panic! ( "a changed {}:\n{}", folder, buffer ));
      let member_index : usize = folder_index + 1 + lines [folder_index + 1 ..] . iter ()
        . position ( |line| line . starts_with (
          &format! ( "**** (skg node (gnid {}) ", member )) )
        . unwrap_or_else ( || panic! ( "{} in the changed {}:\n{}", member, folder, buffer ));
      let member_line : &str = lines [member_index];
      assert! ( member_line . contains ("(diff (rel added)"),
                "{} is the folder's added member:\n{}", member, buffer );
      let chain_line : &str = lines . get (member_index + 1) . copied () . unwrap_or ("");
      assert! ( chain_line . starts_with (
                  &format! ( "***** (skg node (gnid {}) ", chain_node ))
                && ! chain_line . contains ("noClaim")
                && chain_line . contains ("writeProtected")
                && ! chain_line . contains ("(diff"),
                "{}'s chain, {}, hangs under it:\n{}", member, chain_node, buffer ); }
    Ok (( )) }) ?;
  saves_back_unchanged (
    "follower_member", &["main"], DiffViewBufferKind::AllChanges ) }

/// x is editable as b's removed member, which stands before e's, so
/// e's removed member x is write-protected, and holds nothing.
#[test]
fn a_removed_member_whose_node_has_an_earlier_occurrence_is_write_protected (
) -> Result<(), Box<dyn Error>> {
  assert_lines_in_order ( &removed_partners_buffer () ?, &[
    "* (skg node (gnid b)",
    "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim (view (rels",
    "* (skg node (gnid e)",
    "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim writeProtected (view (rels (contains (in 3 (ancestors 1)) (out 1))) ghostWarrant) (diff (rel removed) (leaves 1 rel))) x\n* " ] );
  Ok (( )) }

/// The chain node d under c in x's container folder, from a
/// relationship only the before-graph has, keeps its place through
/// a save, and is not shown a second time.
#[test]
fn a_chain_node_under_an_editable_removed_member_keeps_its_place_through_a_save (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("removed_partners", &["main"], |f| {
    let chain_node : &str =
      "***** (skg node (gnid d) (skgRepos (nodeRepo main)) writeProtected";
    let buffer : String = open_all_changes_buffer (f) ?;
    assert_eq! ( without_viewnode_ids (&buffer) . matches (chain_node) . count (), 1, "{}", buffer );
    let saved : String = save_cleanly (f, &all_changes_view (), &buffer) ? . saved_view;
    let again : String = save_cleanly (f, &all_changes_view (), &saved) ? . saved_view;
    for view in [ &saved, &again ] {
      assert_eq! ( without_viewnode_ids (view) . matches (chain_node) . count (), 1, "{}", view );
      assert_lines_in_order ( view, &[
        "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim",
        "**** (skg node (gnid c) (skgRepos (nodeRepo main)) writeProtected",
        chain_node ] ); }
    Ok (( )) }) }

/// x, editable as b's removed member, is retitled there. The save
/// writes the title, and x stays editable where it was, now marked
/// modified, its old title beneath it.
#[test]
fn a_removed_member_editable_before_a_save_stays_editable_after_it (
) -> Result<(), Box<dyn Error>> {
  with_fixture ("removed_partners", &["main"], |f| {
    let x_line : &str =
      "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim (view (rels (contains (in 3 (ancestors 1)) (out 1))) ghostWarrant) (diff (rel removed) (leaves 1 rel))) x\n";
    let buffer : String = open_all_changes_buffer (f) ?;
    assert! ( without_viewnode_ids (&buffer) . contains (x_line), "{}", buffer );
    let retitled : String = edit_line (
      &buffer, x_line . trim_end (),
      |line| line . replacen ( "))) x", "))) x, retitled", 1 ));
    let files_before : BTreeMap<String, String> = skg_files (f) ?;
    let saved : String = save_cleanly (f, &all_changes_view (), &retitled) ? . saved_view;
    assert_ne! ( skg_files (f) ?, files_before );
    assert_eq! ( read_graphnode ( &f . root . path () . join ("main"), "x" ) ? . title,
                 "x, retitled" );
    assert_lines_in_order ( &saved, &[
      "* (skg node (gnid b)",
      "** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim (view (rels (contains (in 3 (ancestors 1)) (out 1))) ghostWarrant) (diff (rel removed) (properties changed)",
      "x, retitled\n",
      "*** (skg (oldText title)" ] );
    let editable : Vec<String> = node_lines (&saved, "x") . into_iter ()
      . filter ( |line| ! line . contains ("writeProtected") ) . collect ();
    assert_eq! ( editable . len (), 1, "{}", saved );
    Ok (( )) }) }

/// s's flock folder shows s2, the followee it lost, where it
/// stood in s's list, not after the followees it kept.
#[test]
fn a_removed_followee_is_shown_where_it_stood (
) -> Result<(), Box<dyn Error>> {
  assert_lines_in_order ( &removed_partners_buffer () ?, &[
    "* (skg node (gnid s)",
    "** (skg flockFolder)",
    "*** (skg node (gnid s1) (skgRepos (nodeRepo main)) writeProtected",
    "*** (skg node (gnid s2) (skgRepos (nodeRepo main)) noClaim writeProtected (view ghostWarrant) (diff (rel removed) (leaves 1 rel))) s2",
    "*** (skg node (gnid s3) (skgRepos (nodeRepo main)) writeProtected" ] );
  Ok (( )) }

#[test]
fn the_removed_partners_buffer_saves_back_unchanged (
) -> Result<(), Box<dyn Error>> {
  saves_back_unchanged ("removed_partners", &["main"], DiffViewBufferKind::AllChanges) }

/// In the 'historical_content' fixture h, which contained m, was
/// deleted: h's ghost holds its old content m as a
/// removed member, noClaim with '(diff (rel removed))', beside
/// '(properties changed)' since m was retitled. It is m's first occurrence, so it is
/// editable, its old title beneath it. A buffer showing it saves back
/// unchanged.
#[test]
fn a_ghosts_old_content_is_shown_as_removed_members (
) -> Result<(), Box<dyn Error>> {
  let mut buffer : String = String::new ();
  with_fixture ("historical_content", &["main"], |f| {
    buffer = buffer_of (f) ?;
    Ok (( )) }) ?;
  assert_lines_in_order ( &buffer, &[
    "** (skg ghost (gnid h) (skgRepos (nodeRepo main)) noClaim (diff (node removed) (rel removed) (leaves 2 node rel))) h",
    "*** (skg node (gnid m) (skgRepos (nodeRepo main)) (view ghostWarrant) (diff (rel removed) (properties changed) (leaves 2 node rel))) m, retitled",
    "**** (skg (oldText title) (diff (leaves 1))) m" ] );
  saves_back_unchanged ("historical_content", &["main"], DiffViewBufferKind::AllChanges) }
