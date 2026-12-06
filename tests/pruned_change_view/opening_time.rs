// How long the diff view takes to open on a made-up graph of about
// 4300 notes, about 520 of them changed: a tree of the user's with 200
// retitled leaves; a mailbox of someone else's, 400 items each followed
// by two other readers, the mailbox followed by 30 of them and by the
// user, and 150 items read by the user (each a new follower of the item
// holding a new read receipt); and 20 retitled followers of the user's of
// notes deep in a tree of someone else's that holds nothing of the
// user's. Ignored: run it, in a release build, with
// cargo test --release --test grouped_repos -- --ignored opening_time --nocapture

use crate::git_fixture::{OwnedSkgrepos, graph_straddle, with_git_fixture};
use crate::pruned_change_view::common::{open_all_changes_buffer, save};

use skg::diff_view::pruned_change_view::prunedChangeView_sets;
use skg::graph_straddle::types::GraphStraddle;
use skg::serve::handlers::save_buffer::response::SaveResponse;

use std::error::Error;
use std::fs;
use std::path::Path;
use std::time::{Duration, Instant};
use tempfile::TempDir;

/// The text of a '.skg' file.
fn skg (
  pid      : &str,
  title    : &str,
  contains : &[String],
  follows    : &[String],
) -> String {
  let mut text : String = format! ("pid: {}\ntitle: {}\n", pid, title);
  for (key, list) in [ ("contains", contains), ("follows", follows) ] {
    if list . is_empty () { continue; }
    text . push_str (&format! ("{}:\n", key));
    for member in list { text . push_str (&format! ("- {}\n", member)); }}
  text }

/// Write the notes of one half ('head' or 'worktree') of each skgrepo.
fn write_made_up_graph (
  case : &Path,
) -> Result<(), Box<dyn Error>> {
  for half in [ "head", "worktree" ] {
    let worktree : bool = half == "worktree";
    let main : std::path::PathBuf = case . join ("main") . join (half);
    let foreign : std::path::PathBuf = case . join ("foreign") . join (half);
    fs::create_dir_all (&main) ?;
    fs::create_dir_all (&foreign) ?;
    let put = |dir : &Path, pid : &str, text : String| -> Result<(), Box<dyn Error>> {
      fs::write ( dir . join ( format! ("{}.skg", pid) ), text ) ?; Ok (( )) };
    for root in 0 .. 10 {
      let children : Vec<String> = (0 .. 20) . map ( |c| format! ("t{}-{}", root, c) ) . collect ();
      put (&main, &format! ("t{}", root), skg (&format! ("t{}", root), "tree", &children, &[])) ?;
      for child in &children {
        let leaves : Vec<String> = (0 .. 10) . map ( |l| format! ("{}-{}", child, l) ) . collect ();
        put (&main, child, skg (child, "branch", &leaves, &[])) ?;
        for (l, leaf) in leaves . iter () . enumerate () {
          let title : &str = if worktree && l == 0 { "leaf, retitled" } else { "leaf" };
          put (&main, leaf, skg (leaf, title, &[], &[])) ?; }}}
    let items : Vec<String> = (0 .. 400) . map ( |k| format! ("i{}", k) ) . collect ();
    put (&foreign, "mailbox", skg ("mailbox", "mailbox", &items, &[])) ?;
    put (&main, "mailbox-mine", skg ("mailbox-mine", "my mailbox", &[], &[ "mailbox" . to_string () ])) ?;
    for j in 0 .. 30 {
      let pid : String = format! ("mailbox-of-{}", j);
      put (&foreign, &pid, skg (&pid, "their mailbox", &[], &[ "mailbox" . to_string () ])) ?; }
    for (k, item) in items . iter () . enumerate () {
      put (&foreign, item, skg (item, "item", &[], &[])) ?;
      for reader in [ "a", "b" ] {
        let pid : String = format! ("{}-read-by-{}", item, reader);
        put (&foreign, &pid, skg (&pid, "their reading", &[], &[ item . clone () ])) ?; }
      if worktree && k < 150 {
        let follow : String = format! ("{}-mine", item);
        let receipt : String = format! ("{}-receipt", item);
        put (&main, &follow, skg (&follow, "item", &[ receipt . clone () ], &[ item . clone () ])) ?;
        put (&main, &receipt, skg (&receipt, "Read.", &[], &[])) ?; }}
    let branches : Vec<String> = (0 .. 50) . map ( |b| format! ("g{}", b) ) . collect ();
    put (&foreign, "g", skg ("g", "their tree", &branches, &[])) ?;
    for (b, branch) in branches . iter () . enumerate () {
      let leaves : Vec<String> = (0 .. 10) . map ( |l| format! ("{}-{}", branch, l) ) . collect ();
      put (&foreign, branch, skg (branch, "their branch", &leaves, &[])) ?;
      for leaf in &leaves { put (&foreign, leaf, skg (leaf, "their leaf", &[], &[])) ?; }
      if b < 20 {
        let follow : String = format! ("{}-0-mine", branch);
        let title : &str = if worktree { "my follower, retitled" } else { "my follower" };
        put (&main, &follow, skg (&follow, title, &[], &[ leaves [0] . clone () ])) ?; }}}
  Ok (( )) }

/// The least of 'runs' timings of 'measure'.
fn fastest (
  runs    : usize,
  measure : &mut dyn FnMut () -> Result<Duration, Box<dyn Error>>,
) -> Result<Duration, Box<dyn Error>> {
  let mut best : Option<Duration> = None;
  for _ in 0 .. runs {
    let took : Duration = measure () ?;
    best = Some ( best . map_or (took, |best| best . min (took)) ); }
  Ok ( best . unwrap () ) }

#[test]
#[ignore]
fn opening_time_of_the_diff_view_on_a_made_up_graph (
) -> Result<(), Box<dyn Error>> {
  let case : TempDir = TempDir::new () ?;
  write_made_up_graph ( case . path () ) ?;
  with_git_fixture ( case . path (), OwnedSkgrepos::Named (&["main"]), &["foreign"], |f| {
    let straddle : GraphStraddle = graph_straddle (f) ?;
    println! ( "changed nodes (C): {}", straddle . changed_pids () . all () . len () );
    let sets_took : Duration = fastest ( 5, &mut || {
      let started : Instant = Instant::now ();
      let sets = prunedChangeView_sets (&straddle);
      std::hint::black_box (&sets);
      Ok ( started . elapsed () ) }) ?;
    let sets = prunedChangeView_sets (&straddle);
    println! ( "roots (D): {}, U: {}", sets . d . len (), sets . u . len () );
    println! ( "C, R, U and D: {:?}", sets_took );
    let mut lines : usize = 0;
    let open_took : Duration = fastest ( 3, &mut || {
      f . views_state . graph_straddle = None;
      let started : Instant = Instant::now ();
      let buffer : String = open_all_changes_buffer (f) ?;
      let took : Duration = started . elapsed ();
      lines = buffer . lines () . count ();
      Ok (took) }) ?;
    println! ( "opening the all-changes buffer, straddle built afresh: {:?} ({} lines)",
               open_took, lines );
    let buffer : String = open_all_changes_buffer (f) ?;
    let mut editable_per_node : std::collections::HashMap<String, usize> =
      std::collections::HashMap::new ();
    for line in buffer . lines () . filter ( |line| line . starts_with ('*')
                                              && line . contains (" node (gnid ")
                                              && ! line . contains ("writeProtected") ) {
      let gnid : String = line . split (" node (gnid ") . nth (1) . unwrap ()
        . split (')') . next () . unwrap () . to_string ();
      *editable_per_node . entry (gnid) . or_default () += 1; }
    println! ( "nodes drawn editable more than once: {}",
               editable_per_node . values () . filter ( |count| **count > 1 ) . count () );
    let response : SaveResponse = save (f, &buffer) ?;
    println! ( "changes not editable in the buffer: {}",
               response . processed_summary . unwrap () . changes_not_editable_here );
    Ok (( )) }) }
