// cargo nextest run --test grouped_saves -E 'test(file_io::)'

#[allow (unused_imports)]
use indoc::indoc; // A macro, which acts like an unused import.
use std::fs;
use std::path::{Path, PathBuf};

use skg::dbs::filesystem::one_node::{
  fetch_aliases_from_file,
  graphnode_from_pid_and_skgrepo, write_graphnode_to_skgrepo};
use skg::test_utils::load_config_with_overrides;
use skg::save::update_fs_from_nodeInstructions;
use skg::types::nodes::complete::{Graphnode, empty_graphnode};
use skg::types::nodes::fs::GraphnodeOnDisk;
use skg::types::config::{SkgConfig, Skgrepo};
use skg::types::misc::{ID, MSV, RelPartner, SkgrepoName, rel_partners_at_relRepo_msv};
use skg::types::save::{NodeInstruction, SaveNode};
use skg::test_utils::set_skgrepo_retagging_relRepos;
use skg::test_utils::{run_with_test_stores, graphnode_example};

const CONFIG_PATH: &str = "tests/file_io/fixtures/skgconfig.toml";

#[test]
fn save_filesystem_preparation_writes_normalized_gnids (
) -> Result<(), Box<dyn std::error::Error>> {
  let dir : tempfile::TempDir = tempfile::tempdir () ?;
  let skgrepo : SkgrepoName = SkgrepoName::from ("temp");
  let config  : SkgConfig = SkgConfig::dummyFromSkgrepos (
    std::collections::HashMap::from ([
    (skgrepo . clone (), Skgrepo {
      name         : skgrepo . clone (),
      abbreviation : None,
      path         : dir . path () . to_path_buf (),
      owned        : true, }),
  ]));
  let mut node : Graphnode = empty_graphnode ();
  node . pid = ID::from ("P");
  node . title = "P" . to_string ();
  node . home_skgrepo = skgrepo;
  node . extra_ids = vec![
    ID::from ("B"), ID::from ("P"), ID::from ("A"), ID::from ("B")];

  update_fs_from_nodeInstructions (
    &[NodeInstruction::Save (SaveNode (node))], &[], config ) ?;

  let yaml : String = fs::read_to_string (dir . path () . join ("P.skg")) ?;
  let on_disk : GraphnodeOnDisk = yaml_serde::from_str (&yaml) ?;
  assert_eq! (on_disk . extra_ids, vec![ID::from ("B"), ID::from ("A")]);
  Ok (( ))
}

#[test]
fn test_node_io() {
  // A temporary directory for test output, of this run alone
  let temp_dir : tempfile::TempDir =
    tempfile::tempdir () . unwrap ();
  let test_dir : PathBuf =
    temp_dir . path () . to_path_buf ();

  // Load config, overriding "output" to point to temp dir
  let config: SkgConfig = load_config_with_overrides(
    CONFIG_PATH,
    None,
    &[("output", test_dir . clone())],
  ) . unwrap();

  // Write the example node to a file
  let mut example : Graphnode = graphnode_example();
  set_skgrepo_retagging_relRepos ( &mut example, &SkgrepoName::from ("output") );
  write_graphnode_to_skgrepo ( &example, &config )
    . unwrap ();

  // Read that file, reverse its lists, write to another file
  let read_node : Graphnode = graphnode_from_pid_and_skgrepo (
    &config, example . pid . clone(), &SkgrepoName::from ("output") ) . unwrap ();
  let mut reversed = reverse_some_of_node (&read_node);
  set_skgrepo_retagging_relRepos ( &mut reversed, &SkgrepoName::from ("output") );
  reversed . pid = ID::new ("reversed");

  write_graphnode_to_skgrepo(&reversed, &config) . unwrap();
  let out_filename: PathBuf =
    test_dir . join(&example . pid . 0) . with_extension ("skg");
  let reversed_filename : PathBuf =
    test_dir . join ("reversed.skg");

  let expected_example_path : &str = "tests/file_io/fixtures/golden/example.skg";
  let expected_reversed_path : &str = "tests/file_io/fixtures/golden/reversed.skg";

  let generated_example : String =
    fs::read_to_string (out_filename) . unwrap();
  let expected_example : String =
    fs::read_to_string (expected_example_path) . unwrap();
  let generated_reversed : String =
    fs::read_to_string (reversed_filename) . unwrap();
  let expected_reversed : String =
    fs::read_to_string (expected_reversed_path) . unwrap();

  let parsed_generated_example: yaml_serde::Value =
    yaml_serde::from_str (&generated_example) . unwrap();
  let parsed_expected_example: yaml_serde::Value =
    yaml_serde::from_str (&expected_example) . unwrap();
  let parsed_generated_reversed: yaml_serde::Value =
    yaml_serde::from_str (&generated_reversed) . unwrap();
  let parsed_expected_reversed: yaml_serde::Value =
    yaml_serde::from_str (&expected_reversed) . unwrap();

  assert_eq!(parsed_generated_example, parsed_expected_example,
             "Generated example file doesn't match expected");
  assert_eq!(parsed_generated_reversed, parsed_expected_reversed,
             "Generated reversed file doesn't match expected");

  verify_body_not_needed (&test_dir);
}

fn verify_body_not_needed (
  test_dir : &Path,
) {
  // If a Graphnode's `body` is the empty string,
  // then that field need not be written to disk.

  // Load config, overriding "output" to point to temp dir
  let config: SkgConfig = load_config_with_overrides(
    CONFIG_PATH,
    None,
    &[("output", test_dir . to_path_buf ())],
  ) . unwrap();

  fs::copy ( // seed the output skgrepo with the golden example
    "tests/file_io/fixtures/golden/example.skg",
    test_dir . join ("example.skg") ) . unwrap();
  let mut node = graphnode_from_pid_and_skgrepo (
    &config, ID::new ("example"), &SkgrepoName::from ("output") ) . unwrap();
  set_skgrepo_retagging_relRepos ( &mut node, &SkgrepoName::from ("output") );
  node . body = None; // mutate it
  node . pid = ID::new ("no_unindexed"); // match pid to filename
  write_graphnode_to_skgrepo(
    &node, &config ) . unwrap();
  // Parse both files as YAML for semantic comparison
  let generated_yaml: yaml_serde::Value =
    yaml_serde::from_str (
      &fs::read_to_string (
        test_dir . join ("no_unindexed.skg")
      ) . unwrap () ) . unwrap ();
  let expected_yaml: yaml_serde::Value =
    yaml_serde::from_str (
      &fs::read_to_string (
        "tests/file_io/fixtures/golden/no_unindexed.skg"
      ) . unwrap () ) . unwrap ();
  assert_eq!(
    generated_yaml,
    expected_yaml,
    "Deleting body did not have the intended effect."
  );
}

pub fn reverse_some_of_node(node: &Graphnode) -> Graphnode {
  // Create a new Graphnode reversing two of its lists,
  // `contains` and `follows`.
  // This is only for testing purposes,
  // to show reading from and writing to disk work;
  // there's no other reason anyone would want to do this.
  let reversed_contains = {
    let mut v : Vec<RelPartner<ID>> = node . contains . clone();
    v . reverse();
    v };
  let reversed_follows = match node . follows . clone() {
    MSV::Unspecified => MSV::Unspecified,
    MSV::Specified (mut v) => {
      v . reverse();
      MSV::Specified (v) } };
  Graphnode {
    contains          : reversed_contains,
    follows             : reversed_follows,

    title             : node . title             . clone(),
    echoed_fields   : node . echoed_fields,
    overPrivateText_telescope    : node . overPrivateText_telescope,
    aliases           : node . aliases           . clone(),
    home_skgrepo      : node . home_skgrepo            . clone(),
    pid               : node . pid               . clone(),
    extra_ids         : node . extra_ids         . clone(),
    body              : node . body              . clone(),
    hides             :
      node . hides        . clone(),
    flags             : node . flags              . clone(),
    attribution       : node . attribution        . clone(),
  }}

#[test]
fn test_links_extracted_during_read() -> std::io::Result<()> {
  use std::collections::HashMap;
  use skg::types::config::Skgrepo;
  use tempfile::tempdir;

  // Create a temporary directory
  let dir : tempfile::TempDir = tempdir()?;

  // Create a config with the temp directory as a skgrepo
  let config: SkgConfig = {
    let mut skgrepos: HashMap<SkgrepoName, Skgrepo> = HashMap::new();
    skgrepos . insert(SkgrepoName::from ("temp"), Skgrepo {
      name: SkgrepoName::from ("temp"),
        abbreviation: None,
      path: dir . path() . to_path_buf(),
      owned: true, });
    SkgConfig::dummyFromSkgrepos (skgrepos) };

  let mut test_node : Graphnode = empty_graphnode ();
  { test_node . title = "Title with two links: [[(id link1][First) Link]] and [[(id link2][Second) Link]]"
      . to_string();
    test_node . home_skgrepo = SkgrepoName::from ("temp");
    test_node . aliases = rel_partners_at_relRepo_msv (
      &test_node . home_skgrepo,
      MSV::Specified(vec![ "alias 1" . to_string(),
                           "alias 2" . to_string() ]));
    test_node . pid = ID::new ("test123");
    test_node . body = Some("Some text with a link [[(id link3][Third) Link]] and another [[(id link4][Fourth) Link]]" . to_string()); }

  { // Write to a file and read it back.
    write_graphnode_to_skgrepo(&test_node, &config)?;
    let read_node : Graphnode = graphnode_from_pid_and_skgrepo(
      &config, ID::new ("test123"), &SkgrepoName::from ("temp"))?;
    assert_eq!( test_node, read_node,
                "Nodes should have matched." ); }
  Ok (( ))
}

#[test]
fn test_fetch_aliases_from_file(
) -> Result<(), Box<dyn std::error::Error>> {
  run_with_test_stores(
    "skg-test-fetch-aliases",
    "tests/file_io/fixtures",
    "/tmp/tantivy-test-fetch-aliases",
    |config, _tantivy| Box::pin(async move {
      test_fetch_aliases_from_file_impl(config) . await
    } )) }

async fn test_fetch_aliases_from_file_impl(
  config: &SkgConfig,

) -> Result<(), Box<dyn std::error::Error>> {
  let aliases_result : Vec<String> =
    fetch_aliases_from_file (
      &config, ID::new ("node_with_aliases") );
  assert_eq! ( aliases_result,
               vec![ "first alias" . to_string (),
                     "second alias" . to_string () ],
               "Should return aliases when present" );
  let no_aliases_result =
    fetch_aliases_from_file (
      &config, ID::new ("node_without_aliases") );
  assert_eq! ( no_aliases_result, Vec::<String>::new(),
               "Should return empty Vec when no aliases" );
  Ok (( )) }
