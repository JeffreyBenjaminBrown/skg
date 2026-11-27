// cargo nextest run --test grouped_unit -E 'test(serve_text_search_test::)'

use skg::dbs::tantivy::search::{SearchOptions, search_index};
use skg::from_text::buffer_to_viewnodes::uninterpreted::headline_to_triple;
use skg::from_text::buffer_to_viewnodes::viewnode_metadata::MetadataKind;
use skg::org_to_text::viewforest_to_string;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::types::config::SkgConfig;
use skg::types::misc::{
  ID, MSV, RelPartner, SkgrepoName, TantivyIndex, rel_partners_at_relRepo_msv};
use skg::types::nodes::complete::{Graphnode, empty_graphnode};
use skg::dbs::init::wipe_then_init_tantivy_db;
use skg::test_utils::remove_test_dir;
use skg::serve::handlers::text_search::{
  MatchGroup, MatchGroups, SearchMatch, TitleOrAlias,
  group_matches_by_gnid, build_search_viewforest};
use skg::serve::handlers::text_search::long_titles::TitleLengthRule;

use std::collections::{HashMap, HashSet};
use std::path::Path;

/// No skgrepo restriction, for an index built without a config.
fn unrestricted () -> SkgrepoRestriction {
  SkgrepoRestriction::unrestricted (
    &SkgConfig::dummyFromSkgrepos (HashMap::new ())) }
use skg::types::tree::forest::ViewForest;
use skg::types::viewnode::folder::Folder;

/// Hits rank by the best adjusted score among a node's matches, not by
/// its first match's, which stands first in Tantivy's raw order: here
/// "aliased" scores 1 by its title and 5 by an alias, so it ranks above
/// "plain", which scores 2.
#[test]
fn hits_rank_by_their_best_adjusted_match () {
  let group = |scores_and_titles : &[(f32, TitleOrAlias)]| -> MatchGroup {
    MatchGroup {
      skgrepo : SkgrepoName::from ("main"),
      matches : scores_and_titles . iter ()
        . map ( |(score, matched)| SearchMatch {
          score : *score, matched : matched . clone () } )
        . collect () } };
  let matches : MatchGroups = [
    ( ID::from ("plain"),
      group ( &[ (2.0, TitleOrAlias::Title ("plain" . to_string ())) ] )),
    ( ID::from ("aliased"),
      group ( &[ (1.0, TitleOrAlias::Title ("aliased" . to_string ())),
                 (5.0, TitleOrAlias::Alias ("its alias" . to_string ())) ] )),
  ] . into_iter () . collect ();
  let (_viewforest, search_results) : (ViewForest, Vec<ID>) =
    build_search_viewforest (
      std::slice::from_ref (&matches), &HashSet::new () );
  assert_eq! ( search_results,
               vec! [ ID::from ("aliased"), ID::from ("plain") ] ); }

#[test]
fn test_text_search_org_format (
) -> Result < (), Box < dyn std::error::Error >> {
  // This test verifies that the stub of the search buffer holds one
  // root per matching ID, titled by its title, and an alias folder
  // under each root that some alias matched. (The refresh fills the
  // alias folder; 'tests/search_buffer.rs' tests that.)

  /* PITFALL: This is easiest to understand by reading just the definitions of the nodes and the assertions. The logic between those two portions, though necessary for *running* the test, is not particularly helpful for understanding the test. */

  let index_dir : &str =
    "tests/serve_text_search_test/temp_index";

  // Test logic. (Cleanup follows it.)
  let test_result
    : Result < (), Box < dyn std::error::Error >>
    = ( || {

      // Create test nodes with overlapping titles/aliases
      let mut node1 : Graphnode = // the best match
        empty_graphnode ();
      node1 . pid =
        ID::new ("id_1");
      node1 . title =
        "the bear eats cheese" . to_string ();
      node1 . aliases =
        rel_partners_at_relRepo_msv ( & node1 . home_skgrepo, MSV::Specified ( vec! [
          "bear cheese" . to_string (),
          "the cheese" . to_string ()
        ] ) );

      let mut node2 : Graphnode = // matches, but less well
        empty_graphnode ();
      node2 . pid =
        ID::new ("id_2");
      node2 . title =
        "cheese makes me happy" . to_string ();

      let mut node3 : Graphnode = // will not match
        empty_graphnode ();
      node3 . pid =
        ID::new ("id_3");
      node3 . title =
        "aliens evade silently" . to_string ();

      let nodes : Vec < Graphnode > =
        vec! [ node1, node2, node3 ];

      let ( tantivy_index, _ ) : ( TantivyIndex, usize ) =
        wipe_then_init_tantivy_db (
          &nodes,
          Path::new (index_dir) ) ?;
      let search_terms : &str =
        "the bear eats cheese";
      let ( best_matches, searcher ) =
        search_index ( &tantivy_index, search_terms, &SearchOptions::default () ) ?;
      let matches_by_gnid =
        group_matches_by_gnid (
          best_matches, searcher, &tantivy_index,
          search_terms, &SearchOptions::default (),
          &TitleLengthRule::keeping_every_title (), &unrestricted () ) . kept;
      let (viewforest, _search_results) =
        build_search_viewforest (
          std::slice::from_ref (&matches_by_gnid),
          &std::collections::HashSet::new () );
      let result : String =
        viewforest_to_string ( &viewforest )
        . expect ("search viewforest rendering never fails");
      let lines : Vec < &str > =
        result . lines () . collect ();

      // Parse each line with headline_to_triple. Collect the level-1
      // Occurrence headlines, and the gnids of those holding an alias
      // folder.
      let mut level1_headlines : Vec < (String, String) > =
        Vec::new ();
      let mut gnids_with_alias_folder : Vec < String > =
        Vec::new ();
      for line in &lines {
        if let Ok (( level, metadata, title ))
          = headline_to_triple (line)
        { match level {
            1 => {
              if let Some (md) = metadata {
                if let Some (gnid) = md . kind . gnid () {
                  level1_headlines . push (
                    ( gnid . to_string (), title ) ); }} },
            _ => {
              if let Some (md) = metadata {
                if let MetadataKind::Folder (Folder::Alias)
                  = md . kind
                  { gnids_with_alias_folder . push (
                      level1_headlines . last () . unwrap () . 0 . clone () ); }} }, }} }

      // Verify the structure
      assert_eq! ( level1_headlines . len (), 2,
                   "Should have exactly 2 level-1 headlines" );

      // First level-1 should be "the bear eats cheese" with id_1
      assert_eq! ( level1_headlines [ 0 ] . 0, "id_1",
                   "First level-1 should have id_1" );
      assert_eq! ( level1_headlines [ 0 ] . 1, "the bear eats cheese",
                   "First level-1 should be 'the bear eats cheese'" );

      // Second level-1 should be "cheese makes me happy" with id_2
      assert_eq! ( level1_headlines [ 1 ] . 0, "id_2",
                   "Second level-1 should have id_2" );
      assert_eq! ( level1_headlines [ 1 ] . 1, "cheese makes me happy",
                   "Second level-1 should be 'cheese makes me happy'" );

      // Only the first level-1 was found through an alias.
      assert_eq! ( gnids_with_alias_folder, vec! [ "id_1" . to_string () ],
                   "Only id_1, which its aliases matched too, holds an alias folder" );

      println! ("✓ Org-mode format verified successfully");
      Ok ( () )
    }) ();

  // Clean up or preserve based on test result
  match test_result {
    Ok ( () ) => {
      // Test passed, clean up
      remove_test_dir ( Path::new (index_dir) ) ?;
      Ok ( () )
    },
    Err (e) => {
      // Test failed, preserve directory
      println! ( "Test failed. Preserving index directory at {} for debugging.", index_dir );
      Err (e)
    }
  }
}

/// Search results must show the full title text including
/// `[[id:X][label]]` syntax, not the link-stripped version that
/// Tantivy stores in `title_or_alias` for searching purposes.
/// Otherwise a node titled "[[id:X][science]]" (a link whose
/// label is "science") is indistinguishable from a node titled
/// just "science" in the user's results listing.
#[test]
fn test_search_results_preserve_links_in_title (
) -> Result < (), Box < dyn std::error::Error >> {
  let index_dir : &str =
    "tests/serve_text_search_test/temp_index_links";
  let test_result : Result < (), Box < dyn std::error::Error >>
    = ( || {
      // Two nodes; both will match a search for "science".
      // node_link's title is a link with label "science"; its
      // raw title carries the link syntax.
      let mut node_link : Graphnode = empty_graphnode ();
      node_link . pid = ID::new ("link_node");
      node_link . title =
        "[[id:other][science]]" . to_string ();
      let mut node_plain : Graphnode = empty_graphnode ();
      node_plain . pid = ID::new ("plain_node");
      node_plain . title = "science" . to_string ();
      let nodes : Vec < Graphnode > =
        vec! [ node_link, node_plain ];
      let ( tantivy_index, _ ) : ( TantivyIndex, usize ) =
        wipe_then_init_tantivy_db (
          &nodes, Path::new (index_dir) ) ?;
      let ( best_matches, searcher ) =
        search_index ( &tantivy_index, "science",
                       &SearchOptions::default () ) ?;
      let matches_by_gnid = group_matches_by_gnid (
        best_matches, searcher, &tantivy_index,
        "science", &SearchOptions::default (),
        &TitleLengthRule::keeping_every_title (), &unrestricted () ) . kept;
      let (viewforest, _ids) = build_search_viewforest (
        std::slice::from_ref (&matches_by_gnid), &std::collections::HashSet::new () );
      let result : String =
        viewforest_to_string ( &viewforest )
        . expect ("search viewforest rendering never fails");
      println! ("Rendered search results:\n{}", result);

      // Pick out the level-1 result for link_node and confirm the
      // displayed title is the un-reduced form.
      let mut found_link_node_title : Option<String> = None;
      for line in result . lines () {
        if let Ok (( 1, Some (md), title )) = headline_to_triple (line) {
          if md . kind . gnid () . map ( |i| i . as_str () )
                                  == Some ("link_node") {
            found_link_node_title = Some (title); }} }
      let title : String = found_link_node_title
        . expect ("link_node should appear among results");
      assert_eq! (
        title, "[[id:other][science]]",
        "link_node's search-result title should preserve the \
         link syntax; the bug was rendering it as 'science'." );
      Ok (( ))
    }) ();
  match test_result {
    Ok (()) => {
      remove_test_dir ( Path::new (index_dir) ) ?;
      Ok (())
    },
    Err (e) => {
      println! ( "Test failed. Preserving index directory at {} for debugging.", index_dir );
      Err (e) }} }

/// A doc that matches every query term should outrank a doc that
/// matches one term, even when the single-term match would win on
/// raw BM25 alone (e.g. because that term is rare).
///
/// Setup: 30 nodes whose titles each contain the rare token
/// 'fluorgastric' but nothing else. Plus two more:
/// - few:  title "fluorgastric"           (matches 1/3 query terms)
/// - many: title "axiom thesis lemma"     (matches 3/3 query terms,
///                                          but each common alone)
/// The query is "axiom thesis lemma".
/// 'fluorgastric' is irrelevant to the query; the 30 noise docs
/// just inflate the corpus so 'axiom'/'thesis'/'lemma' aren't
/// pathologically rare. Without coverage, BM25 alone would
/// roughly tie the two relevant docs (or even prefer few if its
/// terms happened to be slightly rarer); coverage flips it
/// decisively in favor of many.
#[test]
fn test_coverage_multiplier_rewards_matching_more_terms (
) -> Result < (), Box < dyn std::error::Error >> {
  let index_dir : &str =
    "tests/serve_text_search_test/temp_index_coverage";
  let test_result : Result < (), Box < dyn std::error::Error >>
    = ( || {
      let mut nodes : Vec<Graphnode> = Vec::new ();
      // 30 noise docs to set the IDF baseline for the query terms.
      for i in 0 .. 30 {
        let mut n : Graphnode = empty_graphnode ();
        n . pid   = ID::new (& format! ("noise_{}", i));
        n . title = "fluorgastric" . to_string ();
        nodes . push (n); }
      let mut few : Graphnode = empty_graphnode ();
      few . pid   = ID::new ("few");
      few . title = "axiom" . to_string ();
      nodes . push (few);
      let mut many : Graphnode = empty_graphnode ();
      many . pid   = ID::new ("many");
      many . title = "axiom thesis lemma" . to_string ();
      nodes . push (many);
      let ( tantivy_index, _ ) : ( TantivyIndex, usize ) =
        wipe_then_init_tantivy_db (
          &nodes, Path::new (index_dir) ) ?;
      let ( best_matches, searcher ) =
        search_index ( &tantivy_index, "axiom thesis lemma",
                       &SearchOptions::default () ) ?;
      let matches_by_gnid = group_matches_by_gnid (
        best_matches, searcher, &tantivy_index,
        "axiom thesis lemma",
        &SearchOptions::default (),
        &TitleLengthRule::keeping_every_title (), &unrestricted () ) . kept;
      // Both should be in the result set.
      assert! ( matches_by_gnid . contains_key (&ID::new ("few")),
                "few should appear among results" );
      assert! ( matches_by_gnid . contains_key (&ID::new ("many")),
                "many should appear among results" );
      let score_for = |gnid : &str| -> f32 {
        matches_by_gnid . get (& ID::new (gnid)) . unwrap ()
          . matches . iter () . map ( |m| m . score )
          . fold (f32::NEG_INFINITY, f32::max) };
      let many_score : f32 = score_for ("many");
      let few_score  : f32 = score_for ("few");
      println! ("many score = {}, few score = {}",
                many_score, few_score);
      // many matches 3/3 -> coverage 1.0; few matches 1/3 ->
      // coverage 1/9 ≈ 0.111. With BM25 on roughly comparable
      // terms (none are rare), many should win comfortably.
      assert! ( many_score > few_score * 2.0,
                "doc matching all terms should score >2x the doc \
                 matching one term: many={} few={}",
                many_score, few_score );

      // Same setup with regex mode on. The coverage matcher now
      // compiles each piece as a case-insensitive regex; the
      // factor is computed from how many regexes match the doc's
      // title. Behaviour should be analogous to the literal case.
      let regex_opts : SearchOptions = SearchOptions {
        regex: true, body: false, operators: false,
        exclude_overPrivateText_telescope : false };
      let ( best_matches_re, searcher_re ) =
        search_index ( &tantivy_index, "axiom thesis lemma",
                       &regex_opts ) ?;
      let matches_re = group_matches_by_gnid (
        best_matches_re, searcher_re, &tantivy_index,
        "axiom thesis lemma", &regex_opts,
        &TitleLengthRule::keeping_every_title (), &unrestricted () ) . kept;
      assert! ( matches_re . contains_key (&ID::new ("few")),
                "few should appear among regex results" );
      assert! ( matches_re . contains_key (&ID::new ("many")),
                "many should appear among regex results" );
      let many_score_re : f32 = matches_re . get (& ID::new ("many"))
        . unwrap () . matches . iter () . map ( |m| m . score )
        . fold (f32::NEG_INFINITY, f32::max);
      let few_score_re : f32 = matches_re . get (& ID::new ("few"))
        . unwrap () . matches . iter () . map ( |m| m . score )
        . fold (f32::NEG_INFINITY, f32::max);
      println! ("regex: many score = {}, few score = {}",
                many_score_re, few_score_re);
      assert! ( many_score_re > few_score_re * 2.0,
                "regex mode: many should score >2x few: \
                 many={} few={}", many_score_re, few_score_re );
      Ok (( ))
    }) ();
  match test_result {
    Ok (()) => {
      remove_test_dir ( Path::new (index_dir) ) ?;
      Ok (())
    },
    Err (e) => {
      println! ( "Test failed. Preserving index directory at {} for debugging.", index_dir );
      Err (e) }} }

#[test]
fn private_alias_documents_are_filtered_before_grouping (
) -> Result < (), Box < dyn std::error::Error >> {
  // A node's home is "main" but one alias lives at level
  // "private". A search restricted to "main" must drop the
  // alias document itself (per-document skgrepo filtering, before
  // group_matches_by_id groups by ID) -- not merely drop whole
  // ID-groups whose home is restricted.
  let index_dir : &str =
    "tests/serve_text_search_test/temp_index_alias_levels";
  let test_result
    : Result < (), Box < dyn std::error::Error >>
    = ( || {
      let mut node : Graphnode = empty_graphnode ();
      node . pid = ID::new ("id_leveled");
      node . title = "public title" . to_string ();
      node . aliases = MSV::Specified ( vec! [
        RelPartner::at_relRepo (
          SkgrepoName::from ("private"),
          "secret zanzibar" . to_string () ) ] );
      let nodes : Vec<Graphnode> = vec! [ node ];
      let ( tantivy_index, _ ) : ( TantivyIndex, usize ) =
        wipe_then_init_tantivy_db (
          &nodes, Path::new (index_dir) ) ?;
      let public_only : SkgrepoRestriction =
        SkgrepoRestriction::of_privacy_order_for_test (&["main", "private"], "main");
      { // Restricted search: the private alias doc must not match.
        let ( best_matches, searcher ) =
          search_index ( &tantivy_index, "zanzibar",
                         &SearchOptions::default () ) ?;
        let matches_by_gnid = group_matches_by_gnid (
          best_matches, searcher, &tantivy_index,
          "zanzibar", &SearchOptions::default (),
          &TitleLengthRule::keeping_every_title (), &public_only ) . kept;
        assert! ( ! matches_by_gnid . contains_key (
                    &ID::new ("id_leveled")),
                  "private alias doc leaked into a main-only search" ); }
      { // No skgrepo restriction: the alias matches.
        let ( best_matches, searcher ) =
          search_index ( &tantivy_index, "zanzibar",
                         &SearchOptions::default () ) ?;
        let matches_by_gnid = group_matches_by_gnid (
          best_matches, searcher, &tantivy_index,
          "zanzibar", &SearchOptions::default (),
          &TitleLengthRule::keeping_every_title (), &unrestricted () ) . kept;
        assert! ( matches_by_gnid . contains_key (
                    &ID::new ("id_leveled")) ); }
      { // The title doc still matches under the restricted set.
        let ( best_matches, searcher ) =
          search_index ( &tantivy_index, "public title",
                         &SearchOptions::default () ) ?;
        let matches_by_gnid = group_matches_by_gnid (
          best_matches, searcher, &tantivy_index,
          "public title", &SearchOptions::default (),
          &TitleLengthRule::keeping_every_title (), &public_only ) . kept;
        assert! ( matches_by_gnid . contains_key (
                    &ID::new ("id_leveled")) ); }
      Ok (( )) } ) ();
  remove_test_dir ( Path::new (index_dir) ) ?;
  test_result }
