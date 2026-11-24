//! Unit tests for the "strip body whitespace" request's core: the
//! on-disk pass over every skgrepo. The line transform's test is
//! 'tests/unit/graphnode.rs'.

use super::strip_body_whitespace_on_disk;
use crate::dbs::filesystem::one_node::graphnode_from_pid_and_skgrepo;
use crate::types::config::{SkgConfig, Skgrepo};
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::PathBuf;

#[test]
fn strips_on_disk_only_where_needed () {
  let tmp : tempfile::TempDir =
    tempfile::tempdir () . unwrap ();
  let owned_dir : PathBuf = tmp . path () . join ("owned");
  let foreign_dir : PathBuf = tmp . path () . join ("foreign");
  fs::create_dir_all (&owned_dir) . unwrap ();
  fs::create_dir_all (&foreign_dir) . unwrap ();
  fs::write ( owned_dir . join ("dirty.skg"),
              "title: dirty\npid: dirty\nbody: \"one  \\ntwo\\t\\n\"\n"
            ) . unwrap ();
  fs::write ( owned_dir . join ("clean.skg"),
              "title: clean\npid: clean\nbody: \"ti dy\"\n"
            ) . unwrap ();
  fs::write ( owned_dir . join ("blank.skg"),
              "title: blank\npid: blank\nbody: \"   \"\n"
            ) . unwrap ();
  fs::write ( owned_dir . join ("bodyless.skg"),
              "title: bodyless\npid: bodyless\n"
            ) . unwrap ();
  fs::write ( foreign_dir . join ("theirs.skg"),
              // A foreign skgrepo is write-protected: its trailing
              // whitespace survives the strip.
              "title: theirs\npid: theirs\nbody: \"alpha \\nbeta\"\n"
            ) . unwrap ();
  let clean_bytes_before : Vec<u8> =
    fs::read ( owned_dir . join ("clean.skg") ) . unwrap ();
  let foreign_bytes_before : Vec<u8> =
    fs::read ( foreign_dir . join ("theirs.skg") ) . unwrap ();
  let config : SkgConfig = {
    let mut skgrepos : HashMap<SkgrepoName, Skgrepo> =
      HashMap::new ();
    for (name, dir, owns) in [ ("owned",   &owned_dir,   true),
                               ("foreign", &foreign_dir, false) ] {
      skgrepos . insert (
        SkgrepoName::from (name),
        Skgrepo {
          name         : SkgrepoName::from (name),
          abbreviation : None,
          path         : dir . clone (),
          owned        : owns, } ); }
    SkgConfig::fromSkgreposAndTantivyFolder (
      skgrepos,
      & tmp . path () . join ("tantivy") . to_string_lossy () ) };
  let (all_nodes, changed) : (Vec<Graphnode>, Vec<Graphnode>) =
    strip_body_whitespace_on_disk (&config) . unwrap ();
  assert_eq! ( all_nodes . len (), 5 );
  { let changed_pids : HashSet<&str> =
      changed . iter ()
      . map ( |n| n . pid . as_str () ) . collect ();
    assert_eq! ( changed_pids,
                 HashSet::from ([ "dirty", "blank" ]) ); }
  let from_disk = |pid : &str, skgrepo : &str| -> Graphnode {
    graphnode_from_pid_and_skgrepo (
      &config, ID::from (pid), & SkgrepoName::from (skgrepo)
    ) . unwrap () };
  assert_eq! ( from_disk ("dirty", "owned") . body,
               Some ( "one\ntwo" . to_string () ));
  assert_eq! ( // a body that strips to nothing is dropped
    from_disk ("blank", "owned") . body, None );
  assert_eq! ( // a foreign body keeps its whitespace, untouched
    from_disk ("theirs", "foreign") . body,
    Some ( "alpha \nbeta" . to_string () ));
  assert_eq! ( // ... indeed the whole foreign file is not rewritten
    fs::read ( foreign_dir . join ("theirs.skg") ) . unwrap (),
    foreign_bytes_before );
  for node in &changed {
    assert_eq! ( // the returned nodes match the canonical disk form,
                 // so caches refreshed from them agree with the files
      node . body,
      from_disk ( node . pid . as_str (),
                  node . home_skgrepo . 0 . as_str () ) . body ); }
  assert_eq! ( // an already-clean file is not rewritten
    fs::read ( owned_dir . join ("clean.skg") ) . unwrap (),
    clean_bytes_before );
  { let (_, changed_again) : (Vec<Graphnode>, Vec<Graphnode>) =
      // the pass is idempotent
      strip_body_whitespace_on_disk (&config) . unwrap ();
    assert! ( changed_again . is_empty () ); }}
