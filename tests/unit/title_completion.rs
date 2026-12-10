use super::*;

fn entries (
  titles : &[&str],
) -> Vec<TitleEntry> {
  titles . iter () . enumerate ()
    . map ( |(i, title)| TitleEntry {
        gnid    : ID::new ( &format! ("g{}", i) ),
        title   : title . to_string (),
        skgrepo : SkgrepoName::from ("main"),
        overPrivateText_telescope : false, })
    . collect () }

#[test]
fn it_extends_as_far_as_every_offered_title_agrees () {
  let titles = entries (&[ "ax", "axb", "axc", "b" ]);
  let completion = complete_title (&titles, "a", true);
  assert_eq! ( completion . completed, "ax" );
  assert_eq! ( completion . exact_gnids, vec! [ ID::new ("g0") ] );
  assert_eq! ( completion . listed, vec! [ "axb", "axc" ] );
  assert_eq! ( completion . offered_count, 2 ); }

#[test]
fn it_extends_to_text_that_is_no_title () {
  let completion = complete_title (&entries (&[ "axb", "axc" ]), "a", true);
  assert_eq! ( completion . completed, "ax" );
  assert! ( completion . exact_gnids . is_empty () );
  assert_eq! ( completion . listed, vec! [ "axb", "axc" ] ); }

#[test]
fn without_extending_it_judges_the_text_as_typed () {
  let completion = complete_title (&entries (&[ "ax", "axb" ]), "a", false);
  assert_eq! ( completion . completed, "a" );
  assert! ( completion . exact_gnids . is_empty () );
  assert_eq! ( completion . listed, vec! [ "ax", "axb" ] ); }

#[test]
fn it_offers_titles_the_text_stands_later_in_from_a_word_start () {
  let titles = entries (&[ "ax", "axb", "nj ax", "nm ax q", "njax" ]);
  let completion = complete_title (&titles, "ax", true);
  assert_eq! ( completion . completed, "ax" );
  // Those it begins first, then the others, each shortest first;
  // never "njax", where it starts inside a word.
  assert_eq! ( completion . listed, vec! [ "axb", "nj ax", "nm ax q" ] ); }

#[test]
fn rightward_it_completes_within_a_word_and_leftward_only_across_words () {
  let titles = entries (&[ "justice & love", "nmas", "lovely" ]);
  assert_eq! ( complete_title (&titles, "lo", true) . completed, "love" );
  assert_eq! ( complete_title (&titles, "lo", true) . listed,
               vec! [ "lovely", "justice & love" ] );
  assert! ( complete_title (&titles, "as", true) . listed . is_empty () );
  assert_eq! ( complete_title (&titles, "love", true) . listed,
               vec! [ "lovely", "justice & love" ] ); }

#[test]
fn the_extension_counts_every_place_the_text_stands () {
  // "nj ax" continues "a" with "x" as "axb" and "axc" do; "a b" with " b".
  let titles = entries (&[ "axb", "axc", "nj ax" ]);
  assert_eq! ( complete_title (&titles, "a", true) . completed, "ax" );
  let titles = entries (&[ "axb", "a b" ]);
  assert_eq! ( complete_title (&titles, "a", true) . completed, "a" ); }

#[test]
fn case_is_ignored_and_the_extension_spelled_as_a_title_spells_it () {
  let titles = entries (&[ "Love Song", "love songs" ]);
  let completion = complete_title (&titles, "LOVE s", true);
  assert_eq! ( completion . completed, "LOVE song" );
  let completion = complete_title (&titles, "love song", true);
  assert_eq! ( completion . exact_gnids, vec! [ ID::new ("g0") ] );
  assert_eq! ( completion . listed, vec! [ "love songs" ] ); }

#[test]
fn titles_of_more_than_five_words_are_offered_never_but_found_whole () {
  let titles = entries (&[ "one two three four five", "one two three four five six" ]);
  let completion = complete_title (&titles, "one", true);
  assert_eq! ( completion . completed, "one two three four five" );
  assert! ( completion . listed . is_empty () );
  let whole = complete_title (&titles, "one two three four five six", false);
  assert_eq! ( whole . exact_gnids, vec! [ ID::new ("g1") ] ); }

#[test]
fn empty_text_offers_nothing () {
  let completion = complete_title (&entries (&[ "a" ]), "  ", true);
  assert_eq! ( completion . completed, "  " );
  assert! ( completion . listed . is_empty () && completion . exact_gnids . is_empty () ); }

#[test]
fn several_nodes_may_share_a_title () {
  let completion = complete_title (&entries (&[ "x", "X", "xy" ]), "x", false);
  assert_eq! ( completion . exact_gnids, vec! [ ID::new ("g0"), ID::new ("g1") ] );
  assert_eq! ( completion . listed, vec! [ "xy" ] ); }

#[test]
fn it_lists_at_most_a_hundred () {
  let titles : Vec<String> = (0..150) . map ( |i| format! ("t{}", i) ) . collect ();
  let titles : Vec<&str> = titles . iter () . map (String::as_str) . collect ();
  let completion = complete_title (&entries (&titles), "t", true);
  assert_eq! ( completion . listed . len (), MAX_LISTED_TITLES );
  assert_eq! ( completion . offered_count, 150 ); }

#[test]
fn each_typed_word_may_begin_any_word_of_the_title_in_any_order () {
  let titles = entries (&[ "skg-system: the README", "skg docs", "the README" ]);
  // In order, words between; and out of order: the same one title
  // offered, so TAB completes to it whole.
  for typed in [ "skg- re", "re skg-", "readme skg" ] {
    let completion = complete_title (&titles, typed, true);
    assert_eq! ( completion . completed, "skg-system: the README", "typed {:?}", typed );
    assert_eq! ( completion . exact_gnids, vec! [ ID::new ("g0") ], "typed {:?}", typed );
    assert! ( completion . listed . is_empty (), "typed {:?}", typed ); }
  // Out of order with no words between.
  assert_eq! ( complete_title (&entries (&[ "justice & love" ]), "love justice", true) . completed,
               "justice & love" ); }

#[test]
fn each_typed_word_needs_a_title_word_of_its_own () {
  // "love love" needs two words that "love" begins.
  assert_eq! ( complete_title (&entries (&[ "love story" ]), "love lo", true) . offered_count, 0 );
  assert_eq! ( complete_title (&entries (&[ "love lost" ]), "lo love", true) . completed, "love lost" );
  // Giving "a" the first word it begins would leave "ab" nothing.
  assert_eq! ( complete_title (&entries (&[ "ab a" ]), "a ab", true) . completed, "ab a" ); }

#[test]
fn titles_with_words_between_come_after_and_stop_the_extension () {
  let titles = entries (&[ "skg reads", "skg-system: the README" ]);
  let completion = complete_title (&titles, "skg re", true);
  assert_eq! ( completion . completed, "skg re" );
  assert_eq! ( completion . listed, vec! [ "skg reads", "skg-system: the README" ] ); }

#[test]
fn an_alias_names_its_node_as_a_title_does_and_each_node_once () {
  let titles = vec! [
    TitleEntry { gnid : ID::new ("n"), title : "Readme".to_string (),
                 skgrepo : SkgrepoName::from ("main"), overPrivateText_telescope : false },
    TitleEntry { gnid : ID::new ("n"), title : "README".to_string (),
                 skgrepo : SkgrepoName::from ("main"), overPrivateText_telescope : false } ];
  let completion = complete_title (&titles, "readme", false);
  assert_eq! ( completion . exact_gnids, vec! [ ID::new ("n") ] ); }

/// A title two nodes share is listed once, and its nodes once each, by
/// their home skgrepo, so that a menu line goes to one node.
#[test]
fn a_shared_title_is_listed_once_and_each_of_its_nodes_once () {
  let titles = vec! [
    TitleEntry { gnid : ID::new ("b"), title : "notes on x".to_string (),
                 skgrepo : SkgrepoName::from ("theirs"), overPrivateText_telescope : false },
    TitleEntry { gnid : ID::new ("a"), title : "notes on x".to_string (),
                 skgrepo : SkgrepoName::from ("main"), overPrivateText_telescope : false },
    TitleEntry { gnid : ID::new ("c"), title : "notes".to_string (),
                 skgrepo : SkgrepoName::from ("main"), overPrivateText_telescope : false } ];
  let completion = complete_title (&titles, "no", false);
  assert_eq! ( completion . listed, vec! [ "notes", "notes on x" ] );
  assert_eq! ( completion . offered_count, 2 );
  let nodes : Vec<(&str, &str, &str)> = completion . listed_nodes . iter ()
    . map ( |node| ( node . title . as_str (), node . gnid . as_str (), node . skgrepo . 0 . as_str () ))
    . collect ();
  assert_eq! ( nodes, vec! [ ("notes", "c", "main"),
                             ("notes on x", "a", "main"),
                             ("notes on x", "b", "theirs") ] ); }
