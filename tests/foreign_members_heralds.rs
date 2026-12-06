// cargo nextest run --test grouped_repos -E 'test(foreign_members_heralds::)'
//
// The in-sides of contains and hides count how many of their members
// are foreign, homed in a skgrepo the user does not own
// ('ForeignMembers' in 'server/herald_tokens.rs'; 'docs/heralds.org',
// "Fractions"): '(foreign COUNT (ancestors GEN...))', omitted when none
// is. Every member counts, the note a headline stands under among
// them, and at a root too.
//
// The fixture has the owned skgrepo "mine" and the foreign one
// "theirs". theirs's mailbox contains m1 to m5. mine's follower of the
// mailbox hides m1 and contains m5; mine's filing contains m2. theirs's
// other contains m3 and hides m4.

use crate::git_fixture::{
  Fixture, OwnedSkgrepos, open_content_view, with_git_fixture,
  write_unchanged_skgrepos};

use skg::skgrepo_sets::SkgrepoRestriction;
use skg::metadata_canon::without_viewnode_ids;

use std::error::Error;
use tempfile::TempDir;

fn with_mine_and_theirs (
  body : impl FnOnce (&mut Fixture) -> Result<(), Box<dyn Error>>,
) -> Result<(), Box<dyn Error>> {
  let case : TempDir = TempDir::new () ?;
  write_unchanged_skgrepos ( case . path (), &[
    ("mine", &[
      ("follow", "pid: follow\ntitle: my follower of the mailbox\ncontains:\n- m5\nhides:\n- m1\n"),
      ("filing", "pid: filing\ntitle: filing\ncontains:\n- m2\n") ]),
    ("theirs", &[
      ("mailbox", "pid: mailbox\ntitle: mailbox\ncontains:\n- m1\n- m2\n- m3\n- m4\n- m5\n"),
      ("other", "pid: other\ntitle: other\ncontains:\n- m3\nhides:\n- m4\n"),
      ("m1", "pid: m1\ntitle: m1\n"),
      ("m2", "pid: m2\ntitle: m2\n"),
      ("m3", "pid: m3\ntitle: m3\n"),
      ("m4", "pid: m4\ntitle: m4\n"),
      ("m5", "pid: m5\ntitle: m5\n") ]) ] ) ?;
  with_git_fixture (
    case . path (), OwnedSkgrepos::Named (&["mine"]), &["theirs"], body ) }

/// The line of the view that draws 'gnid', viewnode IDs aside.
fn line_of (
  view : &str,
  gnid : &str,
) -> String {
  view . lines ()
    . find ( |line| line . contains (&format! ("(gnid {})", gnid)) )
    . unwrap_or_else ( || panic! ("no line draws {}:\n{}", gnid, view) )
    . to_string () }

/// Under a foreign mailbox, the mailbox is a foreign container of
/// each message ('a/C'); a message an owned note also contains reads
/// 'a/2C', one another foreign note contains '2a/C'. A message an
/// owned note hides reads '1H'; one a foreign note hides, '1/H'.
#[test]
fn under_a_foreign_root_foreign_containers_and_hiders_are_counted (
) -> Result<(), Box<dyn Error>> {
  with_mine_and_theirs ( |f| {
    let restriction : SkgrepoRestriction =
      SkgrepoRestriction::unrestricted (&f . config);
    let view : String = without_viewnode_ids (
      &open_content_view (f, "mailbox", "mailbox", &restriction) ?);
    for (gnid, rels) in [
      ("m1", "(rels (contains (in 1 (ancestors 1) (foreign 1 (ancestors 1)))) (hides (in 1)))"),
      ("m2", "(rels (contains (in 2 (ancestors 1) (foreign 1 (ancestors 1)))))"),
      ("m3", "(rels (contains (in 2 (ancestors 1) (foreign 2 (ancestors 1)))))"),
      ("m4", "(rels (contains (in 1 (ancestors 1) (foreign 1 (ancestors 1)))) (hides (in 1 (foreign 1))))"),
      ("m5", "(rels (contains (in 2 (ancestors 1) (foreign 1 (ancestors 1)))))") ] {
      assert! ( line_of (&view, gnid) . contains (rels),
                "{} reads {}:\n{}", gnid, rels, view ); }
    Ok (( )) } ) }

/// Under an owned note, the foreign mailbox still counts: m5 under the
/// follow, and m2 under the filing, read '1/2aC'.
#[test]
fn under_an_owned_note_the_foreign_container_elsewhere_counts (
) -> Result<(), Box<dyn Error>> {
  with_mine_and_theirs ( |f| {
    let restriction : SkgrepoRestriction =
      SkgrepoRestriction::unrestricted (&f . config);
    let follow_view : String = without_viewnode_ids (
      &open_content_view (f, "follow", "follow", &restriction) ?);
    assert! ( line_of (&follow_view, "m5")
              . contains ("(rels (contains (in 2 (ancestors 1) (foreign 1))))"),
              "{}", follow_view );
    let filing_view : String = without_viewnode_ids (
      &open_content_view (f, "filing", "filing", &restriction) ?);
    assert! ( line_of (&filing_view, "m2")
              . contains ("(rels (contains (in 2 (ancestors 1) (foreign 1))))"),
              "{}", filing_view );
    Ok (( )) } ) }

/// At a root, with no ancestor, every container counts: m5 reads
/// '1/2C', m3 '2/C'; the owned follower, which nothing contains, no
/// in-side at all.
#[test]
fn at_a_root_every_container_counts (
) -> Result<(), Box<dyn Error>> {
  with_mine_and_theirs ( |f| {
    let restriction : SkgrepoRestriction =
      SkgrepoRestriction::unrestricted (&f . config);
    for (gnid, rels) in [
      ("m5", "(rels (contains (in 2 (foreign 1))))"),
      ("m3", "(rels (contains (in 2 (foreign 2))))"),
      ("follow", "(rels (contains (out 1)) (hides (out 1)))") ] {
      let view : String = without_viewnode_ids (
        &open_content_view (f, gnid, gnid, &restriction) ?);
      assert! ( line_of (&view, gnid) . contains (rels),
                "{} reads {}:\n{}", gnid, rels, view ); }
    Ok (( )) } ) }
