// cargo nextest run --test grouped_unit -E 'test(follows_folder_by_default::)'

use indoc::indoc;
use skg::assert_metadata_eq;
use skg::test_utils::load_config_with_overrides;
use skg::test_utils::remove_test_dir;
use skg::test_utils::single_root_view_text;
use skg::types::config::SkgConfig;
use skg::types::misc::ID;

use futures::executor::block_on;
use std::error::Error;

const CONFIG_PATH: &str = "tests/follows_folder_by_default/fixtures/skgconfig.toml";

/// Helper to set up multi-repo test environment
async fn setup_multi_skgrepo_test(
  test_name: &str,
) -> Result<SkgConfig, Box<dyn Error>> {
  let config: SkgConfig =
    load_config_with_overrides(CONFIG_PATH, Some (test_name), &[])?;
  Ok(config) }

async fn cleanup_test(
  _test_name: &str,
  tantivy_folder: &std::path::Path,
) -> Result<(), Box<dyn Error>> {
  // Clean up tantivy folder
  remove_test_dir (tantivy_folder)
}

#[test]
fn test_follows_folder_appears_for_followers(
) -> Result<(), Box<dyn Error>> {
  block_on(async {
    let test_name = "skg-test-followed-and-followers-folder-by-default";
    let config =
      setup_multi_skgrepo_test (test_name) . await?;
    let result : String =
      single_root_view_text ( &config, None, &ID("1" . to_string())
                      )?;
    println!("followed-and-followers folder test result:\n{}", result);

    // Nodes 11 and 12 follow something, so they get followed-and-followers folder children.
    // Each followed-and-followers folder has followee children showing what the node follows,
    // each drawn editable, a foreign one too (its title and body edits
    // are refused at save), with no followed-and-followers folder of its own: a member as
    // such shows one only when asked.
    // Nodes 13 and 14 follow nothing, so no followed-and-followers folder.
    // The 11/12 -> *-sees relationships run from owned "home" nodes to foreign
    // "away" nodes. Their default is the recorder's home: that is writable
    // and deliberately exposes the foreign ID/relationship there. Since
    // the fixture records both relationships at exactly that default, no
    // (relRepo ...) override appears.
    let expected = indoc! {
      "* (skg node (gnid 1) (skgRepos (nodeRepo home)) (view (rels (contains (out 4))) repoBoundary)) 1
      ** (skg node (gnid 11) (skgRepos (nodeRepo home)) (view (rels (contains (in 1 (ancestors 1)) (out 1)) (follows (out 1))) (birth (contains in 1)))) 11
      *** (skg followsFolder)
      **** (skg node (gnid 11-sees) (skgRepos (nodeRepo away)) contentInPart (view (rels (contains (out 0 (unintegrated 0))) (follows (in 1 (ancestors 2)))) (birth (follows in 2)) repoBoundary)) 11-sees
      *** (skg node (gnid 111) (skgRepos (nodeRepo home)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 111
      ** (skg node (gnid 12) (skgRepos (nodeRepo home)) (view (rels (contains (in 1 (ancestors 1))) (follows (out 1))) (birth (contains in 1)))) 12
      *** (skg followsFolder)
      **** (skg node (gnid 12-sees) (skgRepos (nodeRepo away)) contentInPart (view (rels (contains (out 0 (unintegrated 0))) (follows (in 1 (ancestors 2)))) (birth (follows in 2)) repoBoundary)) 12-sees
      ** (skg node (gnid 13) (skgRepos (nodeRepo home)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 13
      ** (skg node (gnid 14) (skgRepos (nodeRepo home)) (view (rels (contains (in 1 (ancestors 1)) (out 1))) (birth (contains in 1)))) 14
      *** (skg node (gnid 141) (skgRepos (nodeRepo home)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 141
      "};
    assert_metadata_eq!(result, expected,
      "Nodes that follow something should have followed-and-followers folder children");
    cleanup_test(
      test_name,
      &config . tantivy_folder,
    ) . await?;
    Ok (( )) } ) }
