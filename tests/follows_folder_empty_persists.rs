// cargo nextest run --test grouped_views -E 'test(follows_folder_empty_persists::)'
//
// An exception to the prune: an *empty* followed-and-followers folder is preserved, not
// self-deleted. It is the editable interface onto the origin's followers; if
// it vanished when emptied, the user would lose the place to add one
// back.
//
// Fixture: node s follows nothing, and nothing follows it. The input buffer
// nonetheless carries an (skg followsFolder) under s (as it would right
// after the user deleted s's last follower). On rerender the followed-and-followers folder's
// goal list is empty; the folder must survive as an empty `followsFolder`
// headline rather than being detached (the pre-fix behavior).

use indoc::indoc;
use std::error::Error;

use skg::reset_then_run_subtest;
use skg::test_utils::{save_from_a_new_connection, run_with_shared_test_stores};
use skg::types::config::SkgConfig;
use skg::types::misc::TantivyIndex;


#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  let fixtures : &str = "tests/follows_folder_empty_persists/fixtures";
  run_with_shared_test_stores (
    "skg-test-followed-and-followers-folder-empty-persists",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (fixtures),
        test_empty_follows_folder_persists ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        test_empty_hider_folder_is_removed ( &s . config, &mut s . tantivy ) . await);
      Ok (( )) } )) }

async fn test_empty_follows_folder_persists (
  config : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  // s follows nothing (fixture has no followers), but the buffer
  // still shows a followsFolder -- the editable interface the user just emptied.
  let input_org_text : &str = indoc! {"
    * (skg node (gnid s) (skgRepos (nodeRepo main))) s
    ** (skg followsFolder)
  "};

  let response =
    save_from_a_new_connection (input_org_text, config, tantivy) . await ?;

  println!("Rendered buffer:\n{}", response . saved_view);
  if ! response . errors . is_empty () {
    println!("Errors: {:?}", response . errors); }

  assert! ( response . saved_view . contains ("followsFolder"),
    "an empty followed-and-followers folder must be PRESERVED on rerender (the editable \
     interface onto the origin's followers), not self-deleted; got:\n{}",
    response . saved_view );
  assert! ( response . errors . is_empty (),
    "rerender of a node with an empty followed-and-followers folder must not error; got: {:?}",
    response . errors );
  Ok (( )) }

// Contrast: an empty *write-protected* partner folder -- here a
// hiderFolder -- is removed by the postorder prune sweep, because (unlike the
// followed-and-followers folder) it is not an editable interface; an emptied one is just noise.
async fn test_empty_hider_folder_is_removed (
  config : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  // Nobody hides s, but the buffer carries a hiderFolder under it.
  let input_org_text : &str = indoc! {"
    * (skg node (gnid s) (skgRepos (nodeRepo main))) s
    ** (skg hiderFolder)
  "};

  let response =
    save_from_a_new_connection (input_org_text, config, tantivy) . await ?;

  println!("Rendered buffer:\n{}", response . saved_view);
  assert! ( ! response . saved_view . contains ("hiderFolder"),
    "an empty write-protected hiderFolder must be REMOVED by the §3.4 prune sweep; \
     got:\n{}", response . saved_view );
  assert! ( response . errors . is_empty (),
    "rerender must not error; got: {:?}", response . errors );
  Ok (( )) }
