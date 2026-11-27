// cargo nextest run --test grouped_unit -E 'test(tantivy::)'

use std::path::Path;
use std::collections::{HashMap, HashSet};
use tantivy::schema as schema;
use tantivy::TantivyDocument;
use tantivy::schema::document::Value;
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::filesystem::not_nodes::load_config;
use skg::dbs::init::wipe_then_init_tantivy_db;
use skg::test_utils::IndexFolderForThisProcess;
use skg::dbs::tantivy::title_and_skgrepo_by_gnid;
use skg::dbs::tantivy::escape::{escape_tantivy_intra_word, escape_tantivy_literal};
use skg::dbs::tantivy::prominence_update::update_prominence_sources;
use skg::dbs::tantivy::query_words::words_in_text;
use skg::dbs::tantivy::search::{
  SearchOptions, gnids_of_documents, has_overPrivateText_telescope,
  search_index, search_index_split_by_title_words, text_query};
use skg::dbs::tantivy::write::update_index_with_nodes;
use skg::types::misc::{ID, MSV, SkgrepoName, TantivyIndex, rel_partners_at_relRepo_msv};
use skg::types::nodes::tantivy::GraphnodeInTantivy;
use skg::types::nodes::complete::{Flag, Graphnode, empty_graphnode};

#[test]
fn test_many_tantivy_things (
) -> Result<(), Box<dyn std::error::Error>> {
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-many-things");
  let index_path : &Path = &index_folder . path;

  let config = load_config ("tests/tantivy/fixtures/skgconfig.toml")? . 0;
  let nodes: Vec<Graphnode> =
    read_all_skg_files_from_skgrepos (&config)?;

  let (tantivy_index, indexed_count): (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes,
      index_path )?;
  let id_field: schema::Field =
    tantivy_index . id_field;
  let title_or_alias_field: schema::Field =
    tantivy_index . title_or_alias_field;
  assert!( indexed_count > 0,
           "Expected to index at least one title" );

  let (best_matches, searcher)
    : (Vec<(f32, tantivy::DocAddress)>, tantivy::Searcher)
    = search_index(
      &tantivy_index,
      "test second",
      &SearchOptions::default())?; // the search query
  assert!(!best_matches . is_empty(),
          "Expected to find at least one match");

  print_search_results (
    best_matches . clone(), &searcher, id_field, title_or_alias_field)?;

  if !best_matches . is_empty() {
    let (_top_score, top_doc_address): (f32, tantivy::DocAddress) =
      best_matches[0];
    let top_doc: TantivyDocument =
      searcher . doc (top_doc_address)?;
    let top_id: &str =
      top_doc . get_first (id_field)
      . unwrap() . as_str() . unwrap();
    assert!(
      top_id == "5",
      "Expected primary ID '5' to have highest score, but got: {}",
      top_id ); }

  // Test the new update functionality
  println!("\n--- Testing Update Functionality ---");

  // First search for "This is one big tuna." - should find node 1 as top result
  let (initial_matches, initial_searcher)
    : (Vec<(f32, tantivy::DocAddress)>, tantivy::Searcher)
    = search_index(&tantivy_index, "This is one big tuna.", &SearchOptions::default())?;

  assert!(!initial_matches . is_empty(),
         "Expected to find at least one match for 'This is one big tuna.'");

  let (_initial_score, initial_top_address): (f32, tantivy::DocAddress) =
    initial_matches[0];
  let initial_top_doc: TantivyDocument =
    initial_searcher . doc (initial_top_address)?;
  let initial_top_id: &str =
    initial_top_doc . get_first (id_field)
    . unwrap() . as_str() . unwrap();

  assert_eq!(initial_top_id, "1",
            "Expected node 1 to be top result initially, but got: {}",
            initial_top_id);
  println!("✓ Initial search correctly found node 1 as top result");

  // Create a new Graphnode with ID 6 and title "This is one big tuna."
  let mut new_node : Graphnode =
    empty_graphnode ();
  { new_node . title = "This is one big tuna." . to_string();
    new_node . pid = ID::new ("6"); }

  // Update the search index with the new node
  let update_count: usize =
    update_index_with_nodes (
      &[GraphnodeInTantivy::from (&new_node)],
      &tantivy_index) ?;
  assert_eq!(update_count, 1,
            "Expected to update exactly 1 document, but updated: {}",
            update_count);
  println!("✓ Successfully updated search index with new node 6");

  // Search again - now node 6 should be first, node 1 should be second
  let (final_matches, final_searcher)
    : (Vec<(f32, tantivy::DocAddress)>, tantivy::Searcher)
    = search_index(&tantivy_index, "This is one big tuna.", &SearchOptions::default())?;

  assert!(final_matches . len() >= 2,
         "Expected at least 2 matches after update, but got: {}",
         final_matches . len());

  // Check first result is node 6
  let (_final_score1, final_address1): (f32, tantivy::DocAddress) =
    final_matches[0];
  let final_doc1: TantivyDocument =
    final_searcher . doc (final_address1)?;
  let final_id1: &str =
    final_doc1 . get_first(tantivy_index . id_field)
    . unwrap() . as_str() . unwrap();

  assert_eq!(final_id1, "6",
            "Expected node 6 to be first result after update, but got: {}",
            final_id1);
  println!("✓ After update, node 6 is correctly the top result");

  // Check second result is node 1
  let (_final_score2, final_address2): (f32, tantivy::DocAddress) =
    final_matches[1];
  let final_doc2: TantivyDocument =
    final_searcher . doc (final_address2)?;
  let final_id2: &str =
    final_doc2 . get_first(tantivy_index . id_field)
    . unwrap() . as_str() . unwrap();

  assert_eq!(final_id2, "1",
            "Expected node 1 to be second result after update, but got: {}",
            final_id2);
  println!("✓ After update, node 1 is correctly the second result");

  println!("All update functionality tests passed!");
  Ok (( )) }

pub fn print_search_results(
  best_matches: Vec<(f32, tantivy::DocAddress)>,
  searcher: &tantivy::Searcher,
  id_field: schema::Field,
  title_or_alias_field: schema::Field
) -> Result<(), Box<dyn std::error::Error>> {
  if best_matches . is_empty() {
    println!("No matches found.");
  } else {
    let mut path_to_results: HashMap <String, Vec<(f32, String)>> =
      HashMap::new();
    for (score, doc_address) in best_matches {
      let retrieved_doc: TantivyDocument =
        searcher . doc (doc_address)?;
      let path_value: &str =
        retrieved_doc . get_first (id_field)
        . unwrap() . as_str() . unwrap();
      let title_value: &str =
        retrieved_doc . get_first (title_or_alias_field)
        . unwrap() . as_str() . unwrap();
      path_to_results
        . entry(path_value . to_string())
        . or_insert_with (Vec::new)
        . push((score, title_value . to_string())); }
    for (path, titles) in path_to_results {
      println!("File: {}", path);
      for (score, title) in titles {
        println!("  - Score: {:.2} | Title: {}",
                 score, title); }
      println!(); } }
  Ok (()) }

#[test]
fn test_aliases() -> Result<(), Box<dyn std::error::Error>> {
  let empty_node : Graphnode = empty_graphnode ();
  let mut apple  = empty_node . clone();
  { apple . pid      = ID::new ("apple");
    apple . title    =               "eat apple" . to_string();
    apple . aliases  = rel_partners_at_relRepo_msv ( & apple . home_skgrepo, MSV::Specified(vec![    "munch apple" . to_string(),
                                    "chomp apple" . to_string() ])); }
  let mut banana = empty_node . clone();
  { banana . pid     = ID::new ("banana");
    banana . title   =               "eat banana" . to_string();
    banana . aliases = rel_partners_at_relRepo_msv ( & banana . home_skgrepo, MSV::Specified(vec![    "chomp banana" . to_string(),
                                    "throw banana" . to_string()])); }
  let mut kiwi   = empty_node . clone();
  { kiwi . pid       = ID::new ("kiwi");
    kiwi . title     =               "eat kiwi" . to_string();
    kiwi . aliases   = rel_partners_at_relRepo_msv ( & kiwi . home_skgrepo, MSV::Specified(vec![    "munch kiwi" . to_string()])); }
  let nodes = vec![apple, banana, kiwi];

  // Create Tantivy index - use a separate directory to avoid conflicts with test_many_tantivy_things
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-aliases");
  let index_dir : &Path = &index_folder . path;

  let (tantivy_index, _indexed_count): (TantivyIndex, usize) =
    wipe_then_init_tantivy_db(
      &nodes,
      index_dir )?;

  println!("Indexed {} documents", _indexed_count);

  // Test 1: Search for "eat apple"
  let (matches1, searcher1) =
    search_index(
      &tantivy_index, "eat apple",
      &SearchOptions::default())?;
  let ids1: Vec<String> =
    matches1 . iter()
    . map(|(_score, doc_address)| {
      let doc = searcher1 . doc::<TantivyDocument> (*doc_address) . unwrap();
      doc . get_first(tantivy_index . id_field) . unwrap()
        . as_str() . unwrap() . to_string() })
    . collect();

  // Should return apple as top hit, and also banana and kiwi somewhere
  assert_eq!(ids1[0], "apple",
             "'eat apple' search should return apple as top hit");
  assert!(ids1 . contains(&"banana" . to_string()),
          "'eat apple' search should include banana");
  assert!(ids1 . contains(&"kiwi" . to_string()),
          "'eat apple' search should include kiwi");
  println!("✓ Test 1 passed: 'eat apple' returned {:?}",
           ids1);

  // Test 2: Search for "chomp apple"
  let (matches2, searcher2) =
    search_index(&tantivy_index, "chomp apple", &SearchOptions::default())?;
  let ids2: Vec<String> = matches2 . iter()
    . map(|(_score, doc_address)| {
      let doc = searcher2 . doc::<TantivyDocument> (*doc_address) . unwrap();
      doc . get_first(tantivy_index . id_field) . unwrap() . as_str() . unwrap() . to_string()
    })
    . collect();

  // Should return apple as top hit, banana somewhere, but not kiwi
  assert_eq!(ids2[0], "apple", "chomp apple search should return apple as top hit");
  assert!(ids2 . contains(&"banana" . to_string()), "chomp apple search should include banana");
  assert!(!ids2 . contains(&"kiwi" . to_string()), "chomp apple search should not include kiwi");
  println!("✓ Test 2 passed: 'chomp apple' returned {:?}", ids2);

  // Test 3: Search for "throw banana"
  let (matches3, searcher3) = search_index(&tantivy_index, "throw banana", &SearchOptions::default())?;
  let ids3: Vec<String> = matches3 . iter()
    . map(|(_score, doc_address)| {
      let doc = searcher3 . doc::<TantivyDocument> (*doc_address) . unwrap();
      doc . get_first(tantivy_index . id_field) . unwrap() . as_str() . unwrap() . to_string()
    })
    . collect();

  assert_eq!(ids3 . len(), 3,
             "'throw banana' search should return only three results (the ones for banana)");
  assert_eq!(ids3[0], "banana",
             "'throw banana' search should return banana (via the alias 'throw banana'");
  assert_eq!(ids3[1], "banana",
             "'throw banana' search should return banana (via the title 'eat banana'");
  assert_eq!(ids3[2], "banana",
             "'throw banana' search should return only banana (via the alias 'chomp banana')");
  println!("✓ Test 3 passed: 'throw banana' returned {:?}", ids3);

  println!("All alias tests passed!");
  Ok (())
}

#[test]
fn test_escape_tantivy_literal (
) {
  assert_eq! ( escape_tantivy_literal ("plain words"),
               "plain words",
               "plain text should pass through unchanged" );
  assert_eq! ( escape_tantivy_literal ("C++ tips"),
               "\"C++\" tips",
               "word with specials wrapped as phrase; plain word passes through" );
  assert_eq! ( escape_tantivy_literal ("cat:dog"),
               "\"cat:dog\"",
               "colon forces phrase-wrap" );
  assert_eq! ( escape_tantivy_literal ("[draft] plan"),
               "\"[draft]\" plan",
               "brackets force phrase-wrap of their word" );
  assert_eq! ( escape_tantivy_literal ("up^2"),
               "\"up^2\"",
               "caret forces phrase-wrap" );
  assert_eq! ( escape_tantivy_literal ("cat AND dog"),
               "cat \"AND\" dog",
               "bare AND should be wrapped as a phrase" );
  assert_eq! ( escape_tantivy_literal ("foo OR bar NOT baz"),
               "foo \"OR\" bar \"NOT\" baz",
               "bare OR and NOT should be wrapped" );
  assert_eq! ( escape_tantivy_literal ("sandwich"), // contains "and" but not "AND"
               "sandwich",
               "lowercase 'and' inside a word is untouched" );
  assert_eq! ( escape_tantivy_literal ("say \"hi\""),
               "say \"\\\"hi\\\"\"",
               "quote inside a word escaped, whole word phrase-wrapped" );
  assert_eq! ( escape_tantivy_literal (""),
               "",
               "empty string stays empty" ); }

#[test]
fn test_escape_tantivy_intra_word (
) {
  // Plain text passes through.
  assert_eq! ( escape_tantivy_intra_word ("plain words"),
               "plain words" );
  // Bare boolean keywords are preserved — they're not operator
  // chars, so the escape heuristic doesn't touch them.
  assert_eq! ( escape_tantivy_intra_word ("dog AND cat"),
               "dog AND cat" );
  // Word-initial operator chars (the require/exclude prefix) stay.
  assert_eq! ( escape_tantivy_intra_word ("+dog -puppy"),
               "+dog -puppy" );
  // Phrase quotes at token boundaries stay.
  assert_eq! ( escape_tantivy_intra_word ("\"fox in socks\""),
               "\"fox in socks\"" );
  // Grouping parens at token boundaries stay.
  assert_eq! ( escape_tantivy_intra_word ("(dog OR cat) AND food"),
               "(dog OR cat) AND food" );
  // Intra-word operator: colon with word chars on both sides.
  assert_eq! ( escape_tantivy_intra_word ("foo:bar"),
               "foo\\:bar" );
  // Intra-word operator with a run of ops on one side — not both
  // sides bounded by word, so not escaped. Trailing '+' meets
  // end-of-token on the right.
  assert_eq! ( escape_tantivy_intra_word ("C++"),
               "C++" );
  // Field-qualified query inadvertently gets its ':' escaped —
  // the heuristic can't distinguish field names from words.
  // Documented limitation.
  assert_eq! ( escape_tantivy_intra_word ("title_or_alias:dog"),
               "title_or_alias\\:dog" );
  // Empty stays empty.
  assert_eq! ( escape_tantivy_intra_word (""),
               "" ); }

#[test]
fn test_search_finds_titles_with_special_chars (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty      : Graphnode = empty_graphnode ();
  let mut c_plus : Graphnode = empty . clone ();
  { c_plus . pid   = ID::new ("c_plus");
    c_plus . title = "C++ tips" . to_string (); }
  let mut brackets : Graphnode = empty . clone ();
  { brackets . pid   = ID::new ("brackets");
    brackets . title = "[draft] plan" . to_string (); }
  let mut colons : Graphnode = empty . clone ();
  { colons . pid   = ID::new ("colons");
    colons . title = "cat:dog" . to_string (); }
  let nodes : Vec<Graphnode> =
    vec![c_plus, brackets, colons];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-special-chars");
  let index_dir : &Path = &index_folder . path;
  let (tantivy_index, _indexed_count) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes, index_dir ) ?;
  for (query, expected_id) in &[
    ("C++ tips",     "c_plus"),
    ("[draft] plan", "brackets"),
    ("cat:dog",      "colons"),
  ] { let (matches, searcher) :
        (Vec<(f32, tantivy::DocAddress)>, tantivy::Searcher) =
        search_index (&tantivy_index, query, &SearchOptions::default ()) ?;
      assert! ( !matches . is_empty (),
                "literal '{}' should find a result", query );
      let top_doc : TantivyDocument =
        searcher . doc (matches[0] . 1) ?;
      let top_id : &str =
        top_doc
        . get_first (tantivy_index . id_field) . unwrap ()
        . as_str () . unwrap ();
      assert_eq! ( top_id, *expected_id,
                   "'{}' should find the {} node",
                   query, expected_id ); }
  Ok (( )) }

/// An apostrophe opens a phrase in Tantivy's query syntax, so a word
/// holding one ("Jeff's") made the search a syntax error. Escaped, it
/// finds the title, with operators or without.
#[test]
fn test_search_finds_titles_with_apostrophes (
) -> Result<(), Box<dyn std::error::Error>> {
  assert_eq! ( escape_tantivy_literal ("Jeff's taste"),
               "\"Jeff's\" taste",
               "an apostrophe forces phrase-wrap of its word" );
  assert_eq! ( escape_tantivy_intra_word ("Jeff's taste"),
               "Jeff\\'s taste",
               "an apostrophe inside a word is escaped" );
  let empty     : Graphnode = empty_graphnode ();
  let mut taste : Graphnode = empty . clone ();
  { taste . pid   = ID::new ("taste");
    taste . title = "Jeff's taste" . to_string (); }
  let mut decoy : Graphnode = empty . clone ();
  { decoy . pid   = ID::new ("decoy");
    decoy . title = "a matter of style" . to_string (); }
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-apostrophes");
  let (tantivy_index, _indexed_count) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &vec! [taste, decoy], &index_folder . path ) ?;
  for operators in [ false, true ] {
    for query in [ "Jeff's taste", "Jeff's" ] {
      let opts = SearchOptions { operators, ..SearchOptions::default () };
      let (matches, searcher) :
        (Vec<(f32, tantivy::DocAddress)>, tantivy::Searcher) =
        search_index (&tantivy_index, query, &opts) ?;
      assert! ( !matches . is_empty (),
                "'{}' (operators {}) should find a result", query, operators );
      let top_doc : TantivyDocument =
        searcher . doc (matches[0] . 1) ?;
      let top_id : &str =
        top_doc
        . get_first (tantivy_index . id_field) . unwrap ()
        . as_str () . unwrap ();
      assert_eq! ( top_id, "taste",
                   "'{}' (operators {}) should find the taste node",
                   query, operators ); }}
  Ok (( )) }

/// Body axis: body text is indexed when body=true, invisible when false.
#[test]
fn test_search_body_axis (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty      : Graphnode = empty_graphnode ();
  let mut recipe : Graphnode = empty . clone ();
  { recipe . pid   = ID::new ("recipe");
    recipe . title = "soup recipe" . to_string ();
    recipe . body  = Some ( "add paprika and salt" . to_string () ); }
  let mut decoy : Graphnode = empty . clone ();
  { decoy . pid   = ID::new ("decoy");
    decoy . title = "shopping list" . to_string (); }
  let nodes : Vec<Graphnode> = vec! [recipe, decoy];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-body-axis");
  let (ti, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes, &index_folder . path ) ?;
  { // body=false: body content is not findable
    let (matches, _searcher) =
      search_index (&ti, "paprika", &SearchOptions::default ()) ?;
    assert! ( matches . is_empty (),
              "body word should NOT match when body=false" ); }
  { // body=true: body content is findable
    let opts = SearchOptions { body: true, ..SearchOptions::default () };
    let (matches, searcher) =
      search_index (&ti, "paprika", &opts) ?;
    assert! ( !matches . is_empty (),
              "body word should match when body=true" );
    let top_doc : TantivyDocument =
      searcher . doc (matches[0] . 1) ?;
    let top_id : &str =
      top_doc . get_first (ti . id_field) . unwrap ()
      . as_str () . unwrap ();
    assert_eq! ( top_id, "recipe",
                 "body search should find the recipe node" ); }
  Ok (( )) }

#[test]
fn no_search_matching_excludes_title_alias_and_body_in_every_query_mode (
) -> Result<(), Box<dyn std::error::Error>> {
  let mut excluded : Graphnode = empty_graphnode ();
  excluded . pid = ID::new ("excluded");
  excluded . title = "shaver titletoken" . to_string ();
  excluded . aliases = rel_partners_at_relRepo_msv (
    &excluded . home_skgrepo,
    MSV::Specified (vec!["shaver aliastoken" . to_string ()]) );
  excluded . body = Some ("shaver bodytoken" . to_string ());
  excluded . flags = vec![Flag::NoSearchMatching];

  let mut ordinary : Graphnode = empty_graphnode ();
  ordinary . pid = ID::new ("ordinary");
  ordinary . title = "shaver ordinarytoken" . to_string ();

  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-no-search-matching");
  let (index, _) = wipe_then_init_tantivy_db (
    &[excluded . clone (), ordinary],
    &index_folder . path ) ?;

  let cases : [(&str, SearchOptions); 6] = [
    ("titletoken", SearchOptions::default ()),
    ("aliastoken", SearchOptions::default ()),
    ("bodytoken", SearchOptions {
      body: true, .. SearchOptions::default () }),
    ("title.*", SearchOptions {
      regex: true, .. SearchOptions::default () }),
    ("shaver AND titletoken", SearchOptions {
      operators: true, .. SearchOptions::default () }),
    ("title_or_alias:titletoken", SearchOptions {
      operators: true, .. SearchOptions::default () }),
  ];
  for (terms, opts) in cases {
    let (matches, _searcher) = search_index (&index, terms, &opts) ?;
    assert! (matches . is_empty (),
      "excluded node matched query {:?} with options {:?}", terms, opts); }

  let (matches, searcher) = search_index (
    &index, "ordinarytoken", &SearchOptions::default ()) ?;
  assert_eq! (matches . len (), 1);
  let document : TantivyDocument = searcher . doc (matches [0] . 1) ?;
  assert_eq! (
    document . get_first (index . id_field)
      . and_then (|value| value . as_str ()),
    Some ("ordinary"));
  assert_eq! (
    title_and_skgrepo_by_gnid (&index, &ID::new ("excluded"))
      . map (|(title, _)| title),
    Some ("shaver titletoken" . to_string ()),
    "supporting Tantivy documents remain available to exact-ID lookup");

  excluded . flags . clear ();
  update_index_with_nodes (&[GraphnodeInTantivy::from (&excluded)], &index) ?;
  let (matches, _) = search_index (
    &index, "titletoken", &SearchOptions::default ()) ?;
  assert_eq! (matches . len (), 1,
    "clearing the flag must become searchable without restart");
  excluded . flags . push (Flag::NoSearchMatching);
  update_index_with_nodes (&[GraphnodeInTantivy::from (&excluded)], &index) ?;
  let (matches, _) = search_index (
    &index, "titletoken", &SearchOptions::default ()) ?;
  assert! (matches . is_empty (),
    "setting the flag must stop matching without restart");
  Ok (( ))
}

#[test]
fn no_search_matching_overPrivateText_does_not_trigger_search_preflight (
) -> Result<(), Box<dyn std::error::Error>> {
  let mut node : Graphnode = empty_graphnode ();
  node . pid = ID::new ("excluded-private");
  node . title = "private excluded" . to_string ();
  node . overPrivateText_telescope = true;
  node . flags = vec![Flag::NoSearchMatching];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-no-search-private");
  let (index, _) = wipe_then_init_tantivy_db (
    &[node . clone ()],
    &index_folder . path ) ?;
  assert! (! has_overPrivateText_telescope (&index) ?);

  node . flags . clear ();
  update_index_with_nodes (&[GraphnodeInTantivy::from (&node)], &index) ?;
  assert! (has_overPrivateText_telescope (&index) ?);
  Ok (( ))
}

#[test]
fn overPrivateText_telescope_filter_runs_inside_the_search_query (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty     : Graphnode = empty_graphnode ();
  let mut clean : Graphnode = empty . clone ();
  clean . pid = ID::new ("clean");
  clean . title = "shared privacy term" . to_string ();
  let mut overPrivateText : Graphnode = empty . clone ();
  overPrivateText . pid = ID::new ("overPrivateText");
  overPrivateText . title = "shared privacy term" . to_string ();
  overPrivateText . overPrivateText_telescope = true;
  overPrivateText . aliases = rel_partners_at_relRepo_msv (
    &SkgrepoName::from ("main"),
    MSV::Specified (vec! ["dirty alias secret" . to_string ()]) );
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-overPrivateText-filter");
  let (index, _) = wipe_then_init_tantivy_db (
    &[clean, overPrivateText], &index_folder . path ) ?;
  assert! ( has_overPrivateText_telescope (&index) ? );
  let opts : SearchOptions = SearchOptions {
    exclude_overPrivateText_telescope : true,
    .. SearchOptions::default () };
  for terms in ["shared privacy term", "dirty alias secret"] {
    let (matches, searcher) = search_index (&index, terms, &opts) ?;
    let ids : Vec<String> = matches . iter ()
      . map ( |(_, address)|
        searcher . doc::<TantivyDocument> (*address) . unwrap ()
        . get_first (index . id_field) . unwrap ()
        . as_str () . unwrap () . to_string () )
      . collect ();
    assert! ( ! ids . contains (&"overPrivateText" . to_string ()),
      "overPrivateText title and alias docs are excluded before TopDocs: {:?}", ids );
  }
  Ok (( ))
}

/// Regex axis: patterns match on tokens, bypassing the QueryParser.
#[test]
fn test_search_regex_axis (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty          : Graphnode = empty_graphnode ();
  let mut history    : Graphnode = empty . clone ();
  { history    . pid   = ID::new ("history");
    history    . title = "history" . to_string (); }
  let mut historical : Graphnode = empty . clone ();
  { historical . pid   = ID::new ("historical");
    historical . title = "historical" . to_string (); }
  let mut hello      : Graphnode = empty . clone ();
  { hello      . pid   = ID::new ("hello");
    hello      . title = "hello" . to_string (); }
  let nodes : Vec<Graphnode> = vec! [history, historical, hello];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-regex-axis");
  let (ti, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes, &index_folder . path ) ?;
  { // Prefix via regex: 'histor.*' matches history, historical.
    let opts = SearchOptions { regex: true, ..SearchOptions::default () };
    let (matches, searcher) =
      search_index (&ti, "histor.*", &opts) ?;
    let mut ids : Vec<String> = Vec::new ();
    for (_, addr) in &matches {
      let doc : TantivyDocument = searcher . doc (*addr) ?;
      ids . push (
        doc . get_first (ti . id_field) . unwrap ()
        . as_str () . unwrap () . to_string () ); }
    assert! ( ids . contains (&"history" . to_string ()),
              "regex 'histor.*' should match 'history' (got {:?})", ids );
    assert! ( ids . contains (&"historical" . to_string ()),
              "regex 'histor.*' should match 'historical' (got {:?})", ids );
    assert! ( ! ids . contains (&"hello" . to_string ()),
              "regex 'histor.*' should NOT match 'hello' (got {:?})", ids ); }
  Ok (( )) }

/// Multi-word regex: whitespace splits the pattern; each piece
/// becomes its own RegexQuery, SHOULD-combined. A pattern containing
/// literal whitespace could never match a single token, so splitting
/// is the only way for multi-word regex queries to return anything.
#[test]
fn test_search_regex_multiword (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty : Graphnode = empty_graphnode ();
  let mk = |pid : &str, title : &str| -> Graphnode {
    let mut n : Graphnode = empty . clone ();
    n . pid = ID::new (pid);
    n . title = title . to_string ();
    n };
  let nodes : Vec<Graphnode> = vec! [
    mk ("polsci",   "political science"),
    mk ("polit",    "political"),
    mk ("sci",      "science"),
    mk ("bio",      "biology") ];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-regex-multiword");
  let (ti, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes,
      &index_folder . path ) ?;
  let gather = | pattern : &str | -> Result<Vec<String>, Box<dyn std::error::Error>> {
    let opts : SearchOptions =
      SearchOptions { regex: true, ..SearchOptions::default () };
    let (matches, searcher) = search_index (&ti, pattern, &opts) ?;
    let mut ids : Vec<String> = Vec::new ();
    for (_, addr) in &matches {
      let doc : TantivyDocument = searcher . doc (*addr) ?;
      ids . push (
        doc . get_first (ti . id_field) . unwrap ()
        . as_str () . unwrap () . to_string () ); }
    Ok (ids) };
  { // Literal multi-word: each word OR'd.
    let ids : Vec<String> = gather ("political science") ?;
    assert! ( ids . contains (&"polsci" . to_string ()),
              "should match 'political science' (got {:?})", ids );
    assert! ( ids . contains (&"polit"  . to_string ()),
              "should match 'political' (got {:?})", ids );
    assert! ( ids . contains (&"sci"    . to_string ()),
              "should match 'science' (got {:?})", ids );
    assert! ( ! ids . contains (&"bio" . to_string ()),
              "should NOT match 'biology' (got {:?})", ids ); }
  { // Prefix regex per piece.
    let ids : Vec<String> = gather ("polit.* scien.*") ?;
    assert! ( ids . contains (&"polsci" . to_string ()),
              "prefix regex should match 'political science' (got {:?})", ids );
    assert! ( ids . contains (&"polit"  . to_string ()),
              "prefix regex should match 'political' (got {:?})", ids );
    assert! ( ids . contains (&"sci"    . to_string ()),
              "prefix regex should match 'science' (got {:?})", ids );
    assert! ( ! ids . contains (&"bio" . to_string ()),
              "prefix regex should NOT match 'biology' (got {:?})", ids ); }
  Ok (( )) }

/// Regex + operators: AND / OR / NOT / +foo / -bar combine
/// per-piece RegexQueries at the document level.
#[test]
fn test_search_regex_with_operators (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty : Graphnode = empty_graphnode ();
  let mk = |pid : &str, title : &str| -> Graphnode {
    let mut n : Graphnode = empty . clone ();
    n . pid = ID::new (pid);
    n . title = title . to_string ();
    n };
  let nodes : Vec<Graphnode> = vec! [
    mk ("polsci",   "political science"),
    mk ("polbio",   "political biology"),
    mk ("scibio",   "science biology"),
    mk ("bio",      "biology") ];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-regex-operators");
  let (ti, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes,
      &index_folder . path ) ?;
  let gather = | pattern : &str | -> Result<Vec<String>, Box<dyn std::error::Error>> {
    let opts : SearchOptions =
      SearchOptions { regex: true, operators: true,
                      ..SearchOptions::default () };
    let (matches, searcher) = search_index (&ti, pattern, &opts) ?;
    let mut ids : Vec<String> = Vec::new ();
    for (_, addr) in &matches {
      let doc : TantivyDocument = searcher . doc (*addr) ?;
      ids . push (
        doc . get_first (ti . id_field) . unwrap ()
        . as_str () . unwrap () . to_string () ); }
    Ok (ids) };
  { // AND: docs must contain tokens matching both patterns.
    let ids : Vec<String> = gather ("poli.* AND sci.*") ?;
    assert! ( ids . contains (&"polsci" . to_string ()),
              "AND should match 'political science' (got {:?})", ids );
    assert! ( ! ids . contains (&"polbio" . to_string ()),
              "AND should NOT match 'political biology' (got {:?})", ids );
    assert! ( ! ids . contains (&"scibio" . to_string ()),
              "AND should NOT match 'science biology' (got {:?})", ids );
    assert! ( ! ids . contains (&"bio" . to_string ()),
              "AND should NOT match 'biology' (got {:?})", ids ); }
  { // NOT: second piece becomes MUST_NOT.
    let ids : Vec<String> = gather ("poli.* NOT bio.*") ?;
    assert! ( ids . contains (&"polsci" . to_string ()),
              "NOT should match 'political science' (got {:?})", ids );
    assert! ( ! ids . contains (&"polbio" . to_string ()),
              "NOT should exclude 'political biology' (got {:?})", ids );
    assert! ( ! ids . contains (&"scibio" . to_string ()),
              "NOT should exclude 'science biology' (got {:?})", ids ); }
  { // +/- prefix: same effect without the keyword.
    let ids : Vec<String> = gather ("+poli.* -bio.*") ?;
    assert! ( ids . contains (&"polsci" . to_string ()),
              "+/- should match 'political science' (got {:?})", ids );
    assert! ( ! ids . contains (&"polbio" . to_string ()),
              "+/- should exclude 'political biology' (got {:?})", ids ); }
  { // Explicit OR matches the default SHOULD behavior.
    let ids : Vec<String> = gather ("poli.* OR bio.*") ?;
    assert! ( ids . contains (&"polsci" . to_string ()),
              "OR should match 'political science' (got {:?})", ids );
    assert! ( ids . contains (&"polbio" . to_string ()),
              "OR should match 'political biology' (got {:?})", ids );
    assert! ( ids . contains (&"bio" . to_string ()),
              "OR should match 'biology' (got {:?})", ids ); }
  Ok (( )) }

/// Regex + operators, grouping ('docs/api-and-formats.org', "Text search"):
/// parens that stand alone between whitespace group operator expressions;
/// precedence is conventional (NOT > AND > OR, adjacency = OR); a paren
/// attached to a pattern stays regex syntax; a lone unbalanced paren is a
/// loud error.
#[test]
fn test_search_regex_operator_grouping (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty : Graphnode = empty_graphnode ();
  let mk = |pid : &str, title : &str| -> Graphnode {
    let mut n : Graphnode = empty . clone ();
    n . pid = ID::new (pid);
    n . title = title . to_string ();
    n };
  let nodes : Vec<Graphnode> = vec! [
    mk ("polsci",  "political science"),
    mk ("polbio",  "political biology"),
    mk ("scibio",  "science biology"),
    mk ("bio",     "biology"),
    mk ("fish",    "fishing"),
    mk ("polfish", "political fishing") ];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-regex-grouping");
  let (ti, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes,
      &index_folder . path ) ?;
  let gather = | pattern : &str | -> Result<Vec<String>, Box<dyn std::error::Error>> {
    let opts : SearchOptions =
      SearchOptions { regex: true, operators: true,
                      ..SearchOptions::default () };
    let (matches, searcher) = search_index (&ti, pattern, &opts) ?;
    let mut gnids : Vec<String> = Vec::new ();
    for (_, addr) in &matches {
      let doc : TantivyDocument = searcher . doc (*addr) ?;
      gnids . push (
        doc . get_first (ti . id_field) . unwrap ()
        . as_str () . unwrap () . to_string () ); }
    Ok (gnids) };
  let assert_set = | label : &str, gnids : &[String],
                     inside : &[&str], outside : &[&str] | {
    for gnid in inside {
      assert! ( gnids . contains (&gnid . to_string ()),
                "{}: should match '{}' (got {:?})", label, gnid, gnids ); }
    for gnid in outside {
      assert! ( ! gnids . contains (&gnid . to_string ()),
                "{}: should NOT match '{}' (got {:?})", label, gnid, gnids ); }};
  { let gnids : Vec<String> =
      gather ("( poli.* AND sci.* ) OR fish.*") ?;
    assert_set ( "grouped AND under OR", &gnids,
                 &["polsci", "fish", "polfish"],
                 &["polbio", "scibio", "bio"] ); }
  { // Same expression without parens: AND binds tighter than OR.
    let gnids : Vec<String> =
      gather ("poli.* AND sci.* OR fish.*") ?;
    assert_set ( "precedence AND > OR", &gnids,
                 &["polsci", "fish", "polfish"],
                 &["polbio", "scibio", "bio"] ); }
  { // Parens override precedence.
    let gnids : Vec<String> =
      gather ("poli.* AND ( sci.* OR fish.* )") ?;
    assert_set ( "grouped OR under AND", &gnids,
                 &["polsci", "polfish"],
                 &["fish", "polbio", "scibio", "bio"] ); }
  { // NOT inside a group excludes within it.
    let gnids : Vec<String> =
      gather ("( sci.* NOT bio.* )") ?;
    assert_set ( "NOT inside a group", &gnids,
                 &["polsci"],
                 &["scibio", "bio"] ); }
  { // A paren attached to a pattern is regex syntax, not grouping.
    let gnids : Vec<String> =
      gather ("(poli|fish).*") ?;
    assert_set ( "regex-internal parens", &gnids,
                 &["polsci", "polbio", "fish", "polfish"],
                 &["scibio", "bio"] ); }
  { // A lone unbalanced paren errors loudly.
    let opts : SearchOptions =
      SearchOptions { regex: true, operators: true,
                      ..SearchOptions::default () };
    let err : String =
      search_index (&ti, "( cat.*", &opts)
      . err () . expect ("unclosed lone '(' should error")
      . to_string ();
    assert! ( err . contains ("unclosed '('"),
              "error should explain the unclosed paren (got: {})",
              err ); }
  Ok (( )) }

#[test]
fn test_title_by_gnid_returns_title_not_alias (
) -> Result<(), Box<dyn std::error::Error>> {
  let empty_node : Graphnode = empty_graphnode ();
  let mut node = empty_node . clone ();
  { node . pid     = ID::new ("node-with-aliases");
    node . title   =               "The Real Title" . to_string ();
    node . aliases = rel_partners_at_relRepo_msv ( & node . home_skgrepo, MSV::Specified (vec![   "Alias One" . to_string (),
                                   "Alias Two" . to_string () ])); }
  let nodes : Vec<Graphnode> = vec![node];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-title-by-id");
  let index_dir : &Path = &index_folder . path;
  let (tantivy_index, indexed_count) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db (
      &nodes,
      index_dir )?;
  assert_eq! (indexed_count, 3,
    "Expected 3 documents (1 title + 2 aliases)");
  let result : Option<(String, SkgrepoName)> =
    title_and_skgrepo_by_gnid (
      &tantivy_index,
      &ID::new ("node-with-aliases") );
  assert_eq! (result . as_ref () . map ( |(t, _)| t . as_str () ),
    Some ("The Real Title"),
    "title_and_repo_by_id should return the title, not an alias");
  let missing : Option<(String, SkgrepoName)> =
    title_and_skgrepo_by_gnid (
      &tantivy_index,
      &ID::new ("nonexistent-id") );
  assert_eq! (missing, None,
    "title_and_repo_by_id should return None for missing IDs");
  println! ("title_and_repo_by_id test passed!");
  Ok (( )) }

#[test]
fn overPrivateText_telescope_flag_survives_index_build_and_update (
) -> Result<(), Box<dyn std::error::Error>> {
  let mut node : Graphnode = empty_graphnode ();
  node . pid = ID::new ("overPrivateText-indexed");
  node . title = "uniquely overPrivateText indexed title" . to_string ();
  node . overPrivateText_telescope = true;
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-overPrivateText-flag");
  let (tantivy_index, _) = wipe_then_init_tantivy_db (
    &[node . clone ()], &index_folder . path )?;
  let stored_flag = |index : &TantivyIndex| -> Result<String, Box<dyn std::error::Error>> {
    let (matches, searcher) = search_index (
      index, "uniquely overPrivateText indexed title", &SearchOptions::default ())?;
    let (_, address) = matches . first ()
      .ok_or ("expected the indexed title")?;
    let document : TantivyDocument = searcher . doc (*address)?;
    Ok ( document . get_first (index . overPrivateText_telescope_field)
      .and_then ( |value| value . as_str ())
      .unwrap_or ("") . to_string () ) };
  assert_eq! (stored_flag (&tantivy_index)?, "true");
  node . overPrivateText_telescope = false;
  update_index_with_nodes (
    &[GraphnodeInTantivy::from (&node)], &tantivy_index )?;
  assert_eq! (stored_flag (&tantivy_index)?, "false");
  Ok (( )) }

/// Each search document stores how many words its 'title_or_alias'
/// holds ('title_words', counted by 'words_in_text', a link by its
/// label), as the index is built, as a node is indexed again, and as
/// the prominence update re-adds its documents. The search's split by
/// that count reads it: with 3 words the fewest of a long title, the
/// 6-word title is long and the 2-word alias is not. The ID of a long
/// one is read from the fast fields, under the visibility asked for.
#[test]
fn each_document_stores_the_words_of_its_title_or_alias (
) -> Result<(), Box<dyn std::error::Error>> {
  let mut node : Graphnode = empty_graphnode ();
  { node . pid = ID::new ("counted");
    node . title = "C++ tips for [[id:x][grey heron]] - today" . to_string ();
    node . aliases = rel_partners_at_relRepo_msv (
      &node . home_skgrepo, MSV::Specified (vec! [ "Jeff's tips" . to_string () ])); }
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-title-words");
  let (index, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db ( &[node . clone ()], &index_folder . path ) ?;
  assert_eq! ( stored_title_words (&index) ?,
               vec! [ ( "C++ tips for grey heron - today" . to_string (), 6 ),
                      ( "Jeff's tips" . to_string (), 2 ) ] );
  node . title = "C++ tips" . to_string ();
  update_index_with_nodes ( &[GraphnodeInTantivy::from (&node)], &index ) ?;
  assert_eq! ( stored_title_words (&index) ?,
               vec! [ ( "C++ tips" . to_string (), 2 ),
                      ( "Jeff's tips" . to_string (), 2 ) ] );
  node . title = "C++ tips for [[id:x][grey heron]] - today" . to_string ();
  update_index_with_nodes ( &[GraphnodeInTantivy::from (&node)], &index ) ?;
  update_prominence_sources (
    &index, &HashMap::from ([ ( ID::new ("counted"), "Root" . to_string () ) ])) ?;
  assert_eq! ( stored_title_words (&index) ?,
               vec! [ ( "C++ tips for grey heron - today" . to_string (), 6 ),
                      ( "Jeff's tips" . to_string (), 2 ) ],
               "the prominence update keeps each document's count" );
  let opts : SearchOptions = SearchOptions::default ();
  let (short, long, searcher) = search_index_split_by_title_words (
    &index, "tips", text_query (&index, "tips", &opts) ?, &opts, 3 ) ?;
  let text_of = |address : &tantivy::DocAddress| -> String {
    searcher . doc::<TantivyDocument> (*address) . unwrap ()
      . get_first (index . title_or_alias_field) . unwrap ()
      . as_str () . unwrap () . to_string () };
  assert_eq! ( short . iter () . map ( |(_, a)| text_of (a) ) . collect::<Vec<_>> (),
               vec! [ "Jeff's tips" ] );
  assert_eq! ( long . iter () . map (text_of) . collect::<Vec<_>> (),
               vec! [ "C++ tips for grey heron - today" ] );
  assert_eq! ( gnids_of_documents (&searcher, &long, |_| true) ?,
               HashSet::from ([ ID::new ("counted") ]) );
  assert_eq! ( gnids_of_documents (
                 &searcher, &long, |skgrepo| *skgrepo != node . home_skgrepo ) ?,
               HashSet::new (),
               "a document whose skgrepo is not visible yields no ID" );
  Ok (( )) }

/// Each document of the index, as its 'title_or_alias' and its stored
/// 'title_words', sorted by text.
fn stored_title_words (
  index : &TantivyIndex,
) -> Result<Vec<(String, u64)>, Box<dyn std::error::Error>> {
  index . reader . reload () ?;
  let searcher : tantivy::Searcher = index . reader . searcher ();
  let mut found : Vec<(String, u64)> = Vec::new ();
  for (segment_ord, segment) in searcher . segment_readers () . iter () . enumerate () {
    let words : tantivy::columnar::Column<u64> =
      segment . fast_fields () . u64 ("title_words") ?;
    for doc in segment . doc_ids_alive () {
      let document : TantivyDocument =
        searcher . doc ( tantivy::DocAddress::new (segment_ord as u32, doc) ) ?;
      let text : String =
        document . get_first (index . title_or_alias_field)
        . and_then ( |value| value . as_str () ) . unwrap_or ("") . to_string ();
      assert_eq! ( words . first (doc), Some ( words_in_text (&text) as u64 ),
                   "the count of {:?}", text );
      found . push (( text, words . first (doc) . unwrap () )); }}
  found . sort ();
  Ok (found) }

/// A quoted group is searched as a phrase: the titles holding its
/// words adjacent and in order, tokenized as titles are: case, a comma
/// and an apostrophe are ignored ("jeff's" is the words jeff and s,
/// so "jeff s notes" holds it too), and no character is syntax. One
/// word is a term search; a group with no word finds nothing; with
/// body, a body holding the phrase is found too. So it is in the
/// literal reading with phrases, with operators or without, and in
/// the regex search with operators, where the words outside the
/// quotes are patterns.
#[test]
fn a_quoted_group_finds_its_words_adjacent_and_in_order (
) -> Result<(), Box<dyn std::error::Error>> {
  let titled = |pid : &str, title : &str, body : Option<&str>| -> Graphnode {
    let mut node : Graphnode = empty_graphnode ();
    node . pid = ID::new (pid);
    node . title = title . to_string ();
    node . body = body . map (str::to_string);
    node };
  let nodes : Vec<Graphnode> = vec! [
    titled ("phrase",   "love and happiness",     None),
    titled ("capital",  "Love and Happiness",     None),
    titled ("comma",    "on love, and happiness", None),
    titled ("reversed", "happiness and love",     None),
    titled ("alone",    "love",                   Some ("of love and happiness")),
    titled ("jeffs",    "jeff's notes",           None),
    titled ("jeff-s",   "jeff s notes",           None),
    titled ("cplus",    "C++ AND (tips",          None),
    titled ("sex",      "sex and drugs",          None),
    titled ("diet",     "love and happiness diet", None),
    titled ("or",       "this or that",           None) ];
  let index_folder : IndexFolderForThisProcess =
    IndexFolderForThisProcess::new ("/tmp/tantivy-test-phrase");
  let (index, _) : (TantivyIndex, usize) =
    wipe_then_init_tantivy_db ( &nodes, &index_folder . path ) ?;
  let found = |terms : &str, opts : SearchOptions| -> Result<Vec<String>, Box<dyn std::error::Error>> {
    let (matches, searcher) = search_index (&index, terms, &opts) ?;
    let mut gnids : Vec<String> = Vec::new ();
    for (_, address) in matches {
      let document : TantivyDocument = searcher . doc (address) ?;
      gnids . push ( document . get_first (index . id_field) . unwrap ()
                     . as_str () . unwrap () . to_string () ); }
    gnids . sort ();
    Ok (gnids) };
  let literal = |operators : bool, body : bool| -> SearchOptions {
    SearchOptions { phrases : true, operators, body, .. SearchOptions::default () } };
  let pattern : SearchOptions =
    SearchOptions { regex : true, operators : true, .. SearchOptions::default () };
  for opts in [ literal (false, false), literal (true, false), pattern ] {
    assert_eq! ( found ("\"love and happiness\"", opts) ?,
                 vec! [ "capital", "comma", "diet", "phrase" ], "{:?}", opts );
    assert_eq! ( found ("\"Jeff's notes\"", opts) ?, vec! [ "jeff-s", "jeffs" ] );
    assert_eq! ( found ("\"C++ AND (tips\"", opts) ?, vec! [ "cplus" ] );
    assert_eq! ( found ("\"HAPPINESS\"", opts) ?,
                 vec! [ "capital", "comma", "diet", "phrase", "reversed" ] );
    assert! ( found ("\"--\"", opts) ? . is_empty () ); }
  assert_eq! ( found ("\"love and happiness\"", literal (true, true)) ?,
               vec! [ "alone", "capital", "comma", "diet", "phrase" ] );
  for opts in [ literal (true, false), pattern ] {
    assert_eq! ( found ("(\"love and happiness\" OR \"sex and drugs\")", opts) ?,
                 vec! [ "capital", "comma", "diet", "phrase", "sex" ], "{:?}", opts );
    assert_eq! ( found ("\"love and happiness\" -diet", opts) ?,
                 vec! [ "capital", "comma", "phrase" ], "{:?}", opts );
    assert_eq! ( found ("\"love and happiness\" AND diet", opts) ?,
                 vec! [ "diet" ], "{:?}", opts ); }
  assert_eq! ( found ("\"love and happiness\" OR \"sex and drugs\"", literal (false, false)) ?,
               vec! [ "capital", "comma", "diet", "or", "phrase", "sex" ],
               "without operators, OR is a word" );
  assert_eq! ( found ("\"love and happiness\" di.*", pattern) ?,
               vec! [ "capital", "comma", "diet", "phrase" ],
               "outside the quotes, a pattern" );
  Ok (( )) }
