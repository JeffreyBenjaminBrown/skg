// cargo nextest run --test keys_before_december_2026
//
// A server whose skgconfig.toml sets 'keys_before_december_2026'
// ('server/types/nodes/keys_before_december_2026.rs') reads and writes
// '.skg' files in the keys of before December 2026: 'forks' for what
// is now 'follows', and 'follows' for what is now 'echoes'. Its own
// test binary, because the setting is the process's: every test here
// turns it on (by its fixture's config, or itself), and no test of
// another binary sees it.
//
// The fixture holds, in the old keys, an original n; f, which echoes
// n's title and body; g, which echoes n's title and keeps its body; h,
// an ordinary follower of n; and k, containing f.

use std::error::Error;
use std::fs;
use std::path::PathBuf;

use skg::dbs::filesystem::retired_keys::{
  ECHOES, ECHOES_REFUSED, retired_keys_held, what_to_do_about_retired_keys};
use skg::reset_then_run_subtest;
use skg::test_utils::{
  run_with_shared_test_stores, save_from_a_new_connection,
  single_root_view_text};
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, TantivyIndex};
use skg::types::nodes::fs::GraphnodeOnDisk;
use skg::types::nodes::keys_before_december_2026;

const FIXTURES : &str = "tests/keys_before_december_2026/fixtures";

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  run_with_shared_test_stores (
    "skg-test-keys-before-december-2026",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (FIXTURES),
        each_file_reads_and_writes_back_byte_for_byte ( &s . config ));
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_view_reads_what_the_old_keys_say ( &s . config, &s . tantivy ));
      reset_then_run_subtest! (s . reset (FIXTURES),
        a_save_writes_the_old_keys ( &s . config, &mut s . tantivy ) . await);
      Ok (( )) } )) }

#[test]
fn echoes_is_refused_and_the_old_keys_are_not () {
  keys_before_december_2026::set (true);
  assert_eq! ( retired_keys_held ("follows:\n- title\npid: f\nforks:\n- n\n"),
               Vec::<&str>::new () );
  let held : Vec<&str> =
    retired_keys_held ("echoes:\n- title\npid: f\nfollows:\n- n\n");
  assert_eq! ( held, vec! [ ECHOES ] );
  assert_eq! ( what_to_do_about_retired_keys (Some (true), &held),
               ECHOES_REFUSED ); }

fn main_skgrepo (
  config : &SkgConfig,
) -> PathBuf {
  config . data_root . join ("main") }

fn file_text (
  config : &SkgConfig,
  pid    : &str,
) -> String {
  fs::read_to_string ( main_skgrepo (config) . join ( format! ("{}.skg", pid) ))
    . unwrap () }

/// Read in today's keys and written back in the old ones, each file
/// is the bytes it was.
fn each_file_reads_and_writes_back_byte_for_byte (
  config : &SkgConfig,
) -> Result<(), Box<dyn Error>> {
  assert! ( keys_before_december_2026::on (),
            "the fixture's config turns the old keys on" );
  for pid in [ "n", "f", "g", "h", "k" ] {
    let text : String = file_text (config, pid);
    let section : GraphnodeOnDisk = GraphnodeOnDisk::from_yaml (&text) ?;
    assert_eq! ( section . to_yaml () ?, text, "{}.skg", pid ); }
  let f : GraphnodeOnDisk =
    GraphnodeOnDisk::from_yaml ( &file_text (config, "f") ) ?;
  assert_eq! ( f . echoes . len (), 2, "f echoes title and body" );
  assert_eq! ( f . follows . len (), 1, "f follows n" );
  Ok (( )) }

/// f, which holds no text, reads as n; g reads n's title and its own
/// body.
fn a_view_reads_what_the_old_keys_say (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let k : String =
    single_root_view_text ( config, Some (tantivy), &ID::from ("k") ) ?;
  assert! ( k . contains ("(gnid f)") && k . contains ("The original title"),
            "f, under k, echoes n's title:\n{}", k );
  let g : String =
    single_root_view_text ( config, Some (tantivy), &ID::from ("g") ) ?;
  assert! ( g . contains ("The original title") && g . contains ("A body g keeps."),
            "g echoes n's title and keeps its body:\n{}", g );
  Ok (( )) }

/// Retitling h rewrites h.skg in the old keys, and no other file.
async fn a_save_writes_the_old_keys (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let others : Vec<(&str, String)> = [ "n", "f", "g", "k" ] . into_iter ()
    . map ( |pid| (pid, file_text (config, pid)) ) . collect ();
  let response = save_from_a_new_connection (
    "* (skg node (gnid h) (skgRepos (nodeRepo main))) h renamed\n",
    config, tantivy ) . await ?;
  assert! ( response . errors . is_empty (), "{:?}", response . errors );
  assert_eq! ( file_text (config, "h"),
               "title: h renamed\npid: h\nforks:\n- n\n" );
  for (pid, before) in others {
    assert_eq! ( file_text (config, pid), before, "{}.skg changed", pid ); }
  Ok (( )) }
