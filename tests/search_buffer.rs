// cargo nextest run --test grouped_repos -E 'test(search_buffer::)'
//
// A text search is answered by one 'search-results' message, whose
// content is the search buffer: each hit with what the enrichment
// draws under it ('docs/api-and-formats.org', "Text search").
//
// Fixture (tests/search_buffer/fixtures, one skgrepo): "nest
// of birds" contains "kestrel feather" and "osprey", whose aliases are
// "kestrel cousin" and "fish hawk". A search for "kestrel" finds the
// first by its title and the second through an alias; one for
// "osprey" finds the second by its title. For the title-length
// threshold, three roots: "grey heron" (2 words), "the heron that
// stood all day in the cold mud" (10 words), and "the egret that
// wades in shallow water for most of the day" (12 words), whose
// alias is "little egret". For the default search, titles with
// punctuation: "Jeff's note", "e-mail etiquette", "2026-11-27 log",
// "C++ tips", "Vitamin C", "[draft] plan", "a riddle", "foo fighters"
// and "Foo - Bar". For quoted groups: "love and happiness", "Love
// and Happiness", "on love, and happiness", "happiness and love",
// "love", "love and happiness diet", an 11-word title that begins
// "love and happiness", "sex and drugs", "pros or cons", "soup
// recipes" and '5" screen'.

use indoc::indoc;
use std::collections::HashSet;
use std::error::Error;

use std::io::BufReader;
use std::net::TcpStream;

use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::filesystem::not_nodes::load_config;
use skg::dbs::in_rust_graph::InRustGraph;
use skg::dbs::tantivy::write::update_index_with_nodes;
use skg::metadata_canon::without_viewnode_ids;
use skg::serve::ViewsState;
use skg::serve::handlers::text_search::{
  MatchGroup, MatchGroups, SearchMatch, TitleOrAlias, build_search_viewforest,
  draw_search_buffer,
  handle_text_search_request};
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::reset_then_run_subtest;
use skg::test_utils::{mk_test_tcp_stream_pair, empty_views_state, extract_string_field_from_sexp, graph_handle_from_config,
                      read_all_lp_messages, set_skgrepo_retagging_relRepos,
                      skg_env_from_parts};
use skg::test_utils::run_with_shared_test_stores;
use skg::types::env::SkgEnv;
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, SkgrepoName, TantivyIndex, rel_partners_at_relRepo};
use skg::types::nodes::complete::{Graphnode, empty_graphnode};
use skg::types::nodes::tantivy::GraphnodeInTantivy;
use skg::types::tree::forest::ViewForest;
use skg::types::views_state::{ViewforestId, ViewnodeIdRecord};

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  let fixtures : &str = "tests/search_buffer/fixtures";
  run_with_shared_test_stores (
    "skg-test-search-buffer",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (fixtures),
        a_search_without_hits_answers_in_one_message ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        a_search_answers_with_the_search_buffer_in_one_message ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        a_title_hit_with_aliases_draws_no_alias_folder ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        the_default_search_leaves_out_long_titles_and_says_so ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        a_threshold_in_the_request_redefines_long ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        a_regex_search_ignores_case ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        the_default_search_finds_what_the_literal_search_finds_first ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        the_default_search_adds_the_pattern_hits_after ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        terms_that_are_no_pattern_are_searched_literally_and_say_so ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        the_default_search_counts_the_words_of_the_reading_with_more ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        each_quoted_group_is_a_phrase ( &s . config, &mut s . tantivy ) . await);
      reset_then_run_subtest! (s . reset (fixtures),
        quotes_that_enclose_no_group_are_text ( &s . config, &mut s . tantivy ) . await);
      Ok (( )) } )) }

/// The flags of the default search (C-c f RET): the default, and no
/// threshold, so the server's default 8.
const DEFAULT_SEARCH_FLAGS : &str =
  "(default . \"true\")";

/// The flags of the literal search (C-c f i, no options).
const LITERAL_SEARCH_FLAGS : &str =
  "(regex . \"false\") (body . \"false\") (operators . \"false\")";

/// Search for 'terms' under the skgrepo restriction its most private skgrepo (no restriction), and return every
/// message the server sent, with the views state the search left.
fn search (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
  terms   : &str,
) -> Result<(Vec<String>, ViewsState), Box<dyn Error>> {
  search_with_flags (
    config, tantivy, terms, LITERAL_SEARCH_FLAGS ) }

/// Search as 'search' does, with FLAGS, the request's fields after
/// its terms.
fn search_with_flags (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
  terms   : &str,
  flags   : &str,
) -> Result<(Vec<String>, ViewsState), Box<dyn Error>> {
  let graph = graph_handle_from_config (config)?;
  let env : SkgEnv =
    skg_env_from_parts (config, tantivy, &graph);
  let mut views_state : ViewsState =
    empty_views_state ();
  let all : SkgrepoRestriction =
    SkgrepoRestriction::unrestricted (config);
  let (mut server, client) : (TcpStream, TcpStream) =
    mk_test_tcp_stream_pair ();
  handle_text_search_request (
    &mut server,
    &format! ( "((request . \"text search\") (terms . \"{}\") {})",
               terms . replace ('\\', "\\\\") . replace ('"', "\\\""),
               flags ),
    &env, &mut views_state, &all );
  drop (server);
  Ok (( read_all_lp_messages (&mut BufReader::new (client)),
       views_state )) }

async fn a_search_without_hits_answers_in_one_message (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let (messages, views_state) : (Vec<String>, ViewsState) =
    search (config, tantivy, "zzqxv") ?;
  assert_eq! ( messages . len (), 1, "{:?}", messages );
  assert! ( messages [0] . contains ("search-results")
            && messages [0] . contains ("No matches found."),
            "{}", messages [0] );
  assert! ( views_state . open_views . views . is_empty (),
            "no view is registered for a search without hits" );
  Ok (( )) }

/// The one message holds the search buffer, with what the enrichment
/// draws under each hit. The hit found by its
/// title shows collapsed: its containers folder is folded. The hit
/// found through an alias shows its node's title, not the alias, and
/// its folders: the containers folder collapsed (its member folded),
/// and the alias folder open, holding all of the node's aliases. The
/// search view is registered with every node the buffer shows.
async fn a_search_answers_with_the_search_buffer_in_one_message (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  { // The session's search index starts empty.
    let tantivy_nodes : Vec<GraphnodeInTantivy> =
      read_all_skg_files_from_skgrepos (config)?
      . iter () . map (GraphnodeInTantivy::from) . collect ();
    update_index_with_nodes (&tantivy_nodes, tantivy)?; }
  let (messages, views_state) : (Vec<String>, ViewsState) =
    search (config, tantivy, "kestrel") ?;
  assert_eq! ( messages . len (), 1, "{:?}", messages );
  assert! ( messages [0] . contains ("search-results"), "{}", messages [0] );
  let content : String =
    extract_string_field_from_sexp (&messages [0], "content")
    . expect ("the search results carry content");
  assert_eq! (
    hit_subtrees (&without_viewnode_ids (&content)),
    hit_subtrees ( indoc! {"
      * (skg node (gnid kestrel) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 1))))) kestrel feather
      ** (skg folded containerFolder)
      *** (skg node (gnid nest) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 2 (ancestors 2)))) (birth (contains out 2)))) nest of birds
      * (skg node (gnid osprey) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 1))) (props (aliases 2)))) osprey
      ** (skg containerFolder)
      *** (skg folded node (gnid nest) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 2 (ancestors 2)))) (birth (contains out 2)))) nest of birds
      ** (skg aliasFolder)
      *** (skg alias) kestrel cousin
      *** (skg alias) fish hawk
    "} ),
    "the hits, with what the enrichment draws, in one message:\n{}", content );
  let view_pids : &HashSet<ID> =
    & views_state . open_views . views
      . get (&ViewforestId::SearchView ("kestrel" . to_string ()))
      . expect ("the search view is registered") . pids;
  assert_eq! ( *view_pids,
               [ "kestrel", "osprey", "nest" ] . into_iter ()
               . map (ID::from) . collect::<HashSet<ID>> (),
               "the view knows every node it shows" );
  Ok (( )) }

/// A hit found by its title draws no alias folder, though its node has
/// aliases: osprey, found as "osprey", shows collapsed, as the title
/// hit above does.
async fn a_title_hit_with_aliases_draws_no_alias_folder (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  { // The session's search index starts empty.
    let tantivy_nodes : Vec<GraphnodeInTantivy> =
      read_all_skg_files_from_skgrepos (config)?
      . iter () . map (GraphnodeInTantivy::from) . collect ();
    update_index_with_nodes (&tantivy_nodes, tantivy)?; }
  let (messages, _views_state) : (Vec<String>, ViewsState) =
    search (config, tantivy, "osprey") ?;
  assert_eq! ( messages . len (), 1, "{:?}", messages );
  let content : String =
    extract_string_field_from_sexp (&messages [0], "content")
    . expect ("the search results carry content");
  assert_eq! (
    without_viewnode_ids (&content),
    indoc! {"
      * (skg node (gnid osprey) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 1))) (props (aliases 2)))) osprey
      ** (skg folded containerFolder)
      *** (skg node (gnid nest) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 2 (ancestors 2)))) (birth (contains out 2)))) nest of birds
    "},
    "the title hit, with no alias folder:\n{}", content );
  Ok (( )) }

/// Index the fixture: the session's search index starts empty.
fn index_the_fixture (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let tantivy_nodes : Vec<GraphnodeInTantivy> =
    read_all_skg_files_from_skgrepos (config)?
    . iter () . map (GraphnodeInTantivy::from) . collect ();
  update_index_with_nodes (&tantivy_nodes, tantivy)?;
  Ok (( )) }

/// The gnids of the hits (the top-level headlines) of a search
/// buffer, in order.
fn hit_gnids (
  content : &str,
) -> Vec<String> {
  content . lines ()
    . filter ( |line| line . starts_with ("* ") )
    . filter_map ( |line| line . split ("(gnid ") . nth (1)
                   . and_then ( |rest| rest . split (')') . next () )
                   . map (str::to_string) )
    . collect () }

/// The default search (threshold 8) leaves out each hit whose title
/// has at least 8 words more than the search: "heron" (1 word) leaves
/// out the 10-word title and keeps "grey heron", and the response's
/// notice says so. The operator OR is an operator in both of its
/// searches, never a word: "heron OR stood" counts 2 words, so the
/// 10-word title is long and left out, and the word "or" of "pros or
/// cons" is not found. The egret, whose
/// 12-word title is long, is kept by its short alias, drawn with its
/// alias folder. Where every hit is long, the answer is the notice
/// alone.
async fn the_default_search_leaves_out_long_titles_and_says_so (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! ( messages . len (), 1, "{:?}", messages );
  let content : String =
    extract_string_field_from_sexp (&messages [0], "content")
    . expect ("the search results carry content");
  assert_eq! ( hit_gnids (&content), vec! [ "heron" ], "{}", content );
  assert! ( messages [0] . contains (
              "(notices (\"Left out 1 hit whose title has 9 or more words \
               (8 or more beyond the 1 word searched for); the interactive \
               search's option n changes the 8 (n alone searches literally, \
               rtn by pattern).\"))" ),
            "{}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron OR stood", LITERAL_SEARCH_FLAGS
                       . replace ("operators . \"false", "operators . \"true")
                       . replace ("regex . \"false", "regex . \"true") . as_str ()) ?;
  assert_eq! ( hit_gnids ( &extract_string_field_from_sexp (&messages [0], "content")
                           . unwrap () ),
               vec! [ "heron" ],
               "as a pattern alone, OR is no word: {}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron OR stood", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! ( hit_gnids ( &extract_string_field_from_sexp (&messages [0], "content")
                           . unwrap () ),
               vec! [ "heron" ], "{}", messages [0] );
  assert! ( messages [0] . contains (
              "(notices (\"Left out 1 hit whose title has 10 or more words \
               (8 or more beyond the 2 words searched for)" ),
            "{}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron AND grey", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! ( hit_gnids ( &extract_string_field_from_sexp (&messages [0], "content")
                           . unwrap () ),
               vec! [ "heron" ], "AND joins the words: {}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "egret", DEFAULT_SEARCH_FLAGS) ?;
  let content : String =
    extract_string_field_from_sexp (&messages [0], "content") . unwrap ();
  assert_eq! ( hit_gnids (&content), vec! [ "egret" ], "{}", content );
  assert! ( content . contains ("aliasFolder"), "{}", content );
  assert! ( messages [0] . contains ("(notices ())"), "{}", messages [0] );
  let (messages, views_state) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "mud", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! (
    extract_string_field_from_sexp (&messages [0], "content") . unwrap (),
    "No hit has a short enough title. Left out 1 hit whose title has 9 or \
     more words (8 or more beyond the 1 word searched for); the interactive \
     search's option n changes the 8 (n alone searches literally, rtn by \
     pattern)." );
  assert! ( views_state . open_views . views . is_empty (),
            "no view is registered when every hit was left out" );
  Ok (( )) }

/// The interactive search's option n sends its threshold: 9999999
/// leaves nothing out; 1 leaves out "grey heron" too (2 words, 1 more
/// than "heron"), so every hit; a negative or a word is refused.
async fn a_threshold_in_the_request_redefines_long (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  let with_threshold = |threshold : &str| -> String {
    format! ( "{} (title-length-threshold . \"{}\")",
              DEFAULT_SEARCH_FLAGS, threshold ) };
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron", &with_threshold ("9999999")) ?;
  let mut both : Vec<String> =
    hit_gnids ( &extract_string_field_from_sexp (&messages [0], "content") . unwrap () );
  both . sort ();
  assert_eq! ( both, vec! [ "heron", "heron-long" ], "{}", messages [0] );
  assert! ( messages [0] . contains ("(notices ())"), "{}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron", &with_threshold ("1")) ?;
  assert! ( extract_string_field_from_sexp (&messages [0], "content") . unwrap ()
            . starts_with ("No hit has a short enough title. Left out 2 hits \
                            whose titles have 2 or more words"),
            "{}", messages [0] );
  for bad in [ "-1", "eight" ] {
    let (messages, _) : (Vec<String>, ViewsState) =
      search_with_flags (config, tantivy, "heron", &with_threshold (bad)) ?;
    assert_eq! (
      extract_string_field_from_sexp (&messages [0], "content") . unwrap (),
      format! ( "The title-length threshold must be a whole number, 0 or \
                 more, not '{}'.", bad )); }
  Ok (( )) }

/// The subtree of each hit, as text. (The two hits tie in score, so
/// their order is not fixed.)
fn hit_subtrees (
  buffer : &str,
) -> HashSet<String> {
  let mut subtrees : Vec<String> = Vec::new ();
  for line in buffer . lines () {
    if line . starts_with ("* ") || subtrees . is_empty () {
      subtrees . push (String::new ()); }
    let subtree : &mut String = subtrees . last_mut () . unwrap ();
    subtree . push_str (line);
    subtree . push ('\n'); }
  subtrees . into_iter () . collect () }

/// A search that excludes overPrivateText telescopes excludes them
/// from what the enrichment draws too: the hit's container, an
/// overPrivateText telescope, is entombstoned after the refresh, and
/// the tombstone, childless, is pruned with the containers folder it
/// emptied. A search that includes them shows the container.
#[test]
fn an_excluded_overPrivateText_container_leaves_no_trace (
) -> Result<(), Box<dyn Error>> {
  let config : SkgConfig =
    load_config ("tests/repo_sets/fixtures/skgconfig.toml") ? . 0;
  let restriction : SkgrepoRestriction =
    SkgrepoRestriction::named (&config, SkgrepoName::from ("public")) ?;
  let mut hit : Graphnode = empty_graphnode ();
  hit . pid = ID::from ("hit");
  hit . title = "the hit" . to_string ();
  set_skgrepo_retagging_relRepos (&mut hit, &SkgrepoName::from ("public"));
  let mut container : Graphnode = empty_graphnode ();
  container . pid = ID::from ("container");
  container . title = "container text from below home" . to_string ();
  container . contains = rel_partners_at_relRepo (
    &SkgrepoName::from ("public"), vec! [ ID::from ("hit") ] );
  container . overPrivateText_telescope = true;
  set_skgrepo_retagging_relRepos (&mut container, &SkgrepoName::from ("public"));
  let graph : InRustGraph = InRustGraph::from_graphnodes (&[hit, container]);
  let matches : MatchGroups =
    [ ( ID::from ("hit"),
        MatchGroup {
          skgrepo : SkgrepoName::from ("public"),
          matches : vec! [ SearchMatch {
            score   : 1.0,
            matched : TitleOrAlias::Title ("the hit" . to_string ()) } ] } ) ]
    . into_iter () . collect ();
  let drawn = |include_overPrivateText_telescopes : bool|
    -> Result<String, Box<dyn Error>> {
      let (mut viewforest, search_results) : (ViewForest, Vec<ID>) =
        build_search_viewforest (std::slice::from_ref (&matches), &HashSet::new ());
      draw_search_buffer (
        &mut viewforest, &mut ViewnodeIdRecord::default (), &graph, &config,
        &search_results, &restriction,
        include_overPrivateText_telescopes ) };
  let excluded : String = drawn (false) ?;
  assert_eq! ( without_viewnode_ids (&excluded),
               "* (skg node (gnid hit) (skgRepos (nodeRepo public)) writeProtected (view (rels (contains (in 1))) repoBoundary)) the hit\n",
               "nothing of the container shows, not even a tombstone" );
  let included : String = drawn (true) ?;
  assert! ( included . contains ("container text from below home"),
            "included, the container shows: {}", included );
  Ok (( )) }

/// A regex search ignores case: "Heron" finds the notes "heron" finds,
/// in the default search (regex with Tantivy syntax) and in regex
/// without it, with and without bodies.
async fn a_regex_search_ignores_case (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  for flags in [
    DEFAULT_SEARCH_FLAGS,
    "(regex . \"true\") (body . \"false\") (operators . \"false\")",
    "(regex . \"true\") (body . \"true\") (operators . \"true\")",
    "(regex . \"true\") (body . \"true\") (operators . \"false\")" ] {
    let hits_of = |terms : &str| -> Result<Vec<String>, Box<dyn Error>> {
      let (messages, _) : (Vec<String>, ViewsState) =
        search_with_flags (config, tantivy, terms, flags) ?;
      assert_eq! ( messages . len (), 1, "{:?}", messages );
      let mut gnids : Vec<String> = hit_gnids (
        &extract_string_field_from_sexp (&messages [0], "content")
        . expect ("the search results carry content") );
      gnids . sort ();
      Ok (gnids) };
    let lowercase : Vec<String> = hits_of ("heron") ?;
    assert_eq! ( lowercase, vec! [ "heron" ], "{}", flags );
    for terms in [ "Heron", "HERON", "Her.*" ] {
      assert_eq! ( hits_of (terms) ?, lowercase, "{} {}", terms, flags ); }}
  Ok (( )) }

/// The content of the one message a search answers with.
fn content_of (
  messages : &[String],
) -> String {
  assert_eq! ( messages . len (), 1, "{:?}", messages );
  extract_string_field_from_sexp (&messages [0], "content")
    . expect ("the search results carry content") }

/// For text with punctuation, which a pattern reading does not find
/// (or reads as something else, or cannot read), the default search
/// finds first what its literal search finds, every word required
/// (AND between words), and never answers with an error: "C++ tips"
/// finds "C++ tips", not "Vitamin C", and "Foo - Bar" (no pattern,
/// '-' standing alone) "Foo - Bar", not "foo fighters"; a word with
/// no letter or digit, as that '-', is required of no title. (Hits
/// the literal search scores alike, as both of "(foo" -- its coverage
/// counts the typed "(foo", which no title holds -- may come in either
/// order.)
async fn the_default_search_finds_what_the_literal_search_finds_first (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  for (terms, literal_hits) in [
    ( "Jeff's",           vec! [ "jeffs" ] ),
    ( "e-mail",           vec! [ "email" ] ),
    ( "2026-11-27",       vec! [ "dated" ] ),
    ( "\"grey heron\"",   vec! [ "heron" ] ),
    ( "C++ tips",         vec! [ "cplus" ] ),
    ( "[draft]",          vec! [ "draft" ] ),
    ( "(foo",             vec! [ "fighters", "foobar" ] ),
    ( "Foo - Bar",        vec! [ "foobar" ] ),
    ( "the heron that stood all day in the cold mud",
      vec! [ "heron-long" ] ),
  ] {
    let (messages, _) : (Vec<String>, ViewsState) =
      search_with_flags (config, tantivy, terms, DEFAULT_SEARCH_FLAGS) ?;
    let default : Vec<String> = hit_gnids ( &content_of (&messages) );
    let sorted = |hits : &[String]| -> Vec<String> {
      let mut hits : Vec<String> = hits . to_vec (); hits . sort (); hits };
    let literal : Vec<String> =
      literal_hits . iter () . map ( |s| s . to_string () ) . collect ();
    assert! ( default . len () >= literal . len ()
              && sorted ( &default [ .. literal . len () ] ) == sorted (&literal)
              && ( terms == "(foo" || default . starts_with (&literal) ),
              "the default search of {:?} finds {:?}, not first {:?}",
              terms, default, literal ); }
  Ok (( )) }

/// The pattern search's hits that the literal search did not give come
/// after the literal ones: "[draft]" finds "[draft] plan" literally,
/// and adds, as a pattern, the title holding the one-letter word "a".
/// Both require every word: "fight.* figh.* plan" finds nothing, no
/// title holding all three, though the interactive pattern search,
/// OR between words, finds "foo fighters" and "[draft] plan".
async fn the_default_search_adds_the_pattern_hits_after (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "fight.* figh.* plan", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! ( hit_gnids ( &content_of (&messages) ),
               Vec::<String>::new (), "{}", messages [0] );
  let pattern_alone : Vec<String> = hit_gnids ( &content_of (
    &search_with_flags (
      config, tantivy, "fight.* figh.* plan",
      "(regex . \"true\") (body . \"false\") (operators . \"true\")" ) ? . 0 ));
  assert_eq! ( pattern_alone, vec! [ "fighters", "draft" ],
               "as a pattern alone, the hit covering more ranks first" );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "[draft]", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! ( hit_gnids ( &content_of (&messages) ),
               vec! [ "draft", "riddle" ], "{}", messages [0] );
  Ok (( )) }

/// Terms that cannot be read as a pattern are searched literally, with
/// a notice saying so and why; with no literal hit, the answer says
/// that too. The interactive search, asked for a pattern, refuses them
/// and says how to search literally. A default request naming an axis
/// is refused.
async fn terms_that_are_no_pattern_are_searched_literally_and_say_so (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "Foo - Bar", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! ( hit_gnids ( &content_of (&messages) ),
               vec! [ "foobar" ], "{}", messages [0] );
  assert! ( messages [0] . contains (
              "(notices (\"Searched only literally: the terms cannot be read \
               as a pattern (operator syntax: '-' needs a pattern attached).\"))" ),
            "{}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "(fooo", DEFAULT_SEARCH_FLAGS) ?;
  let content : String = content_of (&messages);
  assert! ( content . starts_with (
              "No matches found. Searched only literally: the terms cannot \
               be read as a pattern (" )
            && content . ends_with ("(unclosed group).") && ! content . contains ('\n'),
            "{}", content );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (
      config, tantivy, "(foo",
      "(regex . \"true\") (body . \"false\") (operators . \"true\")" ) ?;
  let content : String = content_of (&messages);
  assert! ( content . starts_with ("Error querying the search index: ")
            && content . ends_with (
              "\nTo search for the text literally, leave off options r and t." ),
            "{}", content );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (
      config, tantivy, "heron",
      "(default . \"true\") (regex . \"true\")" ) ?;
  assert_eq! ( content_of (&messages),
               "The default search takes no 'regex': it chooses its own way \
                of searching." );
  Ok (( )) }

/// The threshold counts the words searched for as the reading that
/// counts more does. "heron .* .*" is one word literally (".*" holds
/// no letter) and three patterns: so the 10-word title is not long
/// (it would be, at 1 + 8), and the literal search keeps it, first.
async fn the_default_search_counts_the_words_of_the_reading_with_more (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron .* .*", DEFAULT_SEARCH_FLAGS) ?;
  let mut literal_tier : Vec<String> =
    hit_gnids ( &content_of (&messages) ) [ .. 2 ] . to_vec ();
  literal_tier . sort ();
  assert_eq! ( literal_tier, vec! [ "heron", "heron-long" ], "{}", messages [0] );
  Ok (( )) }

/// The sorted gnids of the hits of the one message a search answers
/// with.
fn sorted_hits (
  messages : &[String],
) -> Vec<String> {
  let mut hits : Vec<String> = hit_gnids ( &content_of (messages) );
  hits . sort ();
  hits }

/// The flags of the interactive search with options OPTIONS (of r and
/// t) and a threshold that leaves nothing out.
fn interactive_flags_leaving_nothing_out (
  options : &str,
) -> String {
  format! ( "(regex . \"{}\") (body . \"false\") (operators . \"{}\") \
             (title-length-threshold . \"9999999\")",
            options . contains ('r'), options . contains ('t') ) }

/// In the default search each quoted group is a phrase, its words
/// adjacent and in order, case and punctuation ignored as the literal
/// search ignores them, wherever it stands: alone, between parens,
/// beside a bare word, combined by OR, or with an exclusion. The
/// operators outside the quotes are operators, so "pros or cons" is
/// no hit of an OR and "love and happiness diet" none of '-diet'. The
/// threshold counts each phrase's words; its notice names the
/// interactive options that read quotes as phrases. Words and phrases
/// with no operator between them are all required (AND), so a bare word
/// beside a phrase narrows it. The option t (literal, quotes as
/// phrases) and the options rt (pattern) find what the default finds
/// where the operators say how to join the words. Quotes make "Foo -
/// Bar", which is no pattern, a phrase too, with no notice; a group
/// beside a lone '-' cannot be read by the operators, so each token is
/// required alone, the group still a phrase, the '-' (no word) left
/// out, and a notice says why.
async fn each_quoted_group_is_a_phrase (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  let (quoted, _) : (Vec<String>, ViewsState) =
    search_with_flags (
      config, tantivy, "\"love and happiness\"", DEFAULT_SEARCH_FLAGS ) ?;
  assert_eq! ( sorted_hits (&quoted), vec! [ "capital", "comma", "diet", "phrase" ],
               "{}", quoted [0] );
  assert! ( quoted [0] . contains (
              "(notices (\"Left out 1 hit whose title has 11 or more words \
               (8 or more beyond the 3 words searched for); the interactive \
               search's option n changes the 8 (tn searches literally, \
               reading quotes as phrases; rtn by pattern).\"))" ),
            "{}", quoted [0] );
  for (terms, hits) in [
    ( "  (\"love and happiness\") ",
      vec! [ "capital", "comma", "diet", "phrase" ] ),
    ( "\"love and happiness\" OR \"sex and drugs\"",
      vec! [ "capital", "comma", "diet", "phrase", "phrase-long", "sex" ] ),
    ( "(\"love and happiness\" OR \"sex and drugs\")",
      vec! [ "capital", "comma", "diet", "phrase", "phrase-long", "sex" ] ),
    ( "\"love and happiness\" -diet",
      vec! [ "capital", "comma", "phrase", "phrase-long" ] ),
    ( "recipes \"love and happiness\"", vec! [] ),
    ( "\"love and\" happiness",
      vec! [ "capital", "comma", "diet", "phrase" ] ),
    ( "\"love\"\"drugs\"", vec! [] ),
  ] {
    let (messages, _) : (Vec<String>, ViewsState) =
      search_with_flags (config, tantivy, terms, DEFAULT_SEARCH_FLAGS) ?;
    assert_eq! ( sorted_hits (&messages), hits, "{:?}: {}", terms, messages [0] );
    assert! ( ! messages [0] . contains ("Searched only literally"),
              "{:?}: {}", terms, messages [0] ); }
  for terms in [ "\"love and happiness\"", // the interactive search: OR between words
                 "(\"love and happiness\" OR \"sex and drugs\")",
                 "\"love and happiness\" -diet" ] {
    let default : Vec<String> = sorted_hits ( &search_with_flags (
      config, tantivy, terms,
      "(default . \"true\") (title-length-threshold . \"9999999\")" ) ? . 0 );
    for options in [ "t", "rt" ] {
      assert_eq! ( sorted_hits ( &search_with_flags (
                     config, tantivy, terms,
                     &interactive_flags_leaving_nothing_out (options) ) ? . 0 ),
                   default,
                   "{:?}: the interactive search with options {} finds what \
                    the default finds", terms, options ); }}
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags ( config, tantivy, "\"Foo - Bar\"", DEFAULT_SEARCH_FLAGS ) ?;
  assert_eq! ( hit_gnids ( &content_of (&messages) ), vec! [ "foobar" ],
               "{}", messages [0] );
  assert! ( messages [0] . contains ("(notices ())"), "{}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (
      config, tantivy, "Foo - \"love and happiness\"", DEFAULT_SEARCH_FLAGS ) ?;
  assert_eq! ( sorted_hits (&messages), Vec::<String>::new (), "{}", messages [0] );
  assert! ( messages [0] . contains (
              "Searched only literally: the terms cannot be read as a pattern \
               (operator syntax: '-' needs a pattern attached)." ),
            "{}", messages [0] );
  Ok (( )) }

/// Quotes that enclose no group are text, as in terms without quotes:
/// an unbalanced quote, so that '"love and happiness' finds the
/// titles holding each word (the default search requiring all); a pair around nothing; and a quote after a letter or digit,
/// as in '5" screen'. The interactive search with no option reads
/// every quote as text, so finds each word of a quoted group alone.
async fn quotes_that_enclose_no_group_are_text (
  config  : &SkgConfig,
  tantivy : &mut TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  index_the_fixture (config, tantivy) ?;
  let each_word_alone : Vec<&str> =
    vec! [ "capital", "comma", "diet", "lovealone", "phrase", "reversed", "sex" ];
  let every_word : Vec<&str> = // the default search: AND between words
    vec! [ "capital", "comma", "diet", "phrase", "reversed" ];
  for (terms, flags, hits) in [
    ( "love and happiness",    DEFAULT_SEARCH_FLAGS, every_word . clone () ),
    ( "\"love and happiness",  DEFAULT_SEARCH_FLAGS, every_word . clone () ),
    ( "\"love and happiness\"", LITERAL_SEARCH_FLAGS, each_word_alone . clone () ),
    ( "\"\" happiness",
      DEFAULT_SEARCH_FLAGS, vec! [ "capital", "comma", "diet", "phrase", "reversed" ] ),
    ( "5\" screen",            DEFAULT_SEARCH_FLAGS, vec! [ "inches" ] ),
  ] {
    let (messages, _) : (Vec<String>, ViewsState) =
      search_with_flags (config, tantivy, terms, flags) ?;
    assert_eq! ( sorted_hits (&messages), hits, "{:?}: {}", terms, messages [0] ); }
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags ( config, tantivy, "\"\"", DEFAULT_SEARCH_FLAGS ) ?;
  assert_eq! ( content_of (&messages), "No matches found." );
  Ok (( )) }
