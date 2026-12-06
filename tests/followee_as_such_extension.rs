// cargo nextest run --test grouped_follows -E 'test(followee_as_such_extension::)'
//
// A followee as such, drawn editable, on the R/E/G/H example: R
// follows E, R hides H, E contains G and H.
// Extended with X following G, so substitution below the
// followee as such is observable: E, drawn editable under the
// followsFolder, applies R's hides (no H) and the general
// substitution rule (G is shown as X, marked). The folder member
// itself (E) is shown raw: folders never substitute. R and X are in
// skgrepo "main", E, G and H in "base", so that a view of R, drawn
// from "main", would put R in E's place and X in G's (a note stands
// as itself in its own skgrepo).

use std::error::Error;

use skg::metadata_canon::without_viewnode_ids;
use skg::reset_then_run_subtest;
use skg::test_utils::{run_with_shared_test_stores, graph_handle_from_config};
use skg::test_utils::multi_root_view;
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, TantivyIndex};


#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  let fixtures : &str = "tests/followee_as_such_extension/fixtures";
  run_with_shared_test_stores (
    "skg-test-followee-as-such-extension",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (fixtures),
        followee_as_such_extension_hides_and_substitutes ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        folder_members_never_substitute ( &s . config, &mut s . tantivy ) . await);
      Ok (( )) } )) }

/// The lines of 'buf', each tagged with its nearest enclosing folder
/// (by metadata atom; "" outside any folder). Depth-aware: a folder stops
/// enclosing once a line at its own depth or shallower appears, so
/// a sibling following a nested folder is attributed to the outer folder,
/// not the nested one. Body lines (no stars) inherit the current
/// attribution.
fn lines_by_enclosing_folder (
  buf : &str,
) -> Vec<(&'static str, &str)> {
  let org_depth = |line : &str| -> usize {
    line . chars () . take_while ( |c| *c == '*' ) . count () };
  let mut stack : Vec<(usize, &'static str)> = Vec::new ();
  let mut result : Vec<(&'static str, &str)> = Vec::new ();
  for line in buf . lines () {
    let depth : usize = org_depth (line);
    if depth > 0 {
      while stack . last ()
        . map_or (false, |(folder_depth, _)| *folder_depth >= depth)
      { stack . pop (); }}
    result . push ((
      stack . last () . map ( |(_, c)| *c ) . unwrap_or (""),
      line ));
    if depth > 0 {
      let line_without_viewnode_id : String = without_viewnode_ids (line);
      if line_without_viewnode_id . contains ("(skg followsFolder)")
        { stack . push ((depth, "followsFolder")); }
      else if line_without_viewnode_id . contains ("(skg hiddenInFollowPartnerFolder)")
        { stack . push ((depth, "hiddenInFollowPartnerFolder")); }}}
  result }

/// The de novo view of R, in which E, a followee as such, is drawn
/// editable.
fn view_of_r (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<String, Box<dyn Error>> {
  let (view, _pids, _tree) =
    multi_root_view (
      config, Some (tantivy),
      &[ ID::from ("R") ] ) ?;
  assert! ( view . lines () . any ( |line|
              line . contains ("(gnid E)") && ! line . contains ("writeProtected") ),
    "E, a followee as such, is drawn editable:\n{}", view );
  Ok (view) }

async fn followee_as_such_extension_hides_and_substitutes (
  config : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
      (
        graph_handle_from_config (config) ? );
      let view : String = view_of_r (config, tantivy) ?;
      let tagged : Vec<(&str, &str)> =
        lines_by_enclosing_folder (&view);
      assert! ( tagged . iter () . any ( |(c, l)|
                  *c == "followsFolder"
                  && l . contains ("(inPlaceOf G)")
                  && l . contains ("(gnid X)") ),
        "the general rule applies below a followee-as-such: \
         G is shown as X, marked:\n{}", view );
      assert! ( ! tagged . iter () . any ( |(c, l)|
                  *c == "followsFolder"
                  && l . contains ("(gnid H)") ),
        "R's hides apply to the followee-as-such extension; H \
         appears only under the hiddenInFollowPartnerFolder:\n{}", view );
      assert! ( tagged . iter () . any ( |(c, l)|
                  *c == "hiddenInFollowPartnerFolder"
                  && l . contains ("(gnid H)") ),
        "H shows in the hiddenInFollowPartnerFolder:\n{}", view );
      Ok (( )) }

async fn folder_members_never_substitute (
  config : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
      (
        graph_handle_from_config (config) ? );
      let (view, _pids, _tree) =
        multi_root_view (
          config, Some (tantivy),
          &[ ID::from ("R") ] ) ?;
      // R follows E, yet the folder copy of E is shown raw: the
      // followsFolder shows the graph fact "R follows E";
      // substituting inside it would obscure the fact displayed.
      let e_lines : Vec<&str> =
        view . lines ()
        . filter ( |l| l . contains ("(gnid E)") )
        . collect ();
      assert! ( ! e_lines . is_empty (), // and under H, its chain, in the hidden-in folder
        "E appears under the followed-and-followers folder:\n{}", view );
      assert! ( e_lines . iter () . all (
                  |l| ! l . contains ("inPlaceOf") ),
        "it is not substituted:\n{}", view );
      Ok (( )) }
