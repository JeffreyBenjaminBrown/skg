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
// alias is "little egret".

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
      Ok (( )) } )) }

/// The flags of the default search (C-c f RET): regex and Tantivy
/// syntax, no body, and no threshold, so the server's default 8.
const DEFAULT_SEARCH_FLAGS : &str =
  "(regex . \"true\") (body . \"false\") (operators . \"true\")";

/// Search for 'terms' under the skgrepo restriction its most private skgrepo (no restriction), and return every
/// message the server sent, with the views state the search left.
fn search (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
  terms   : &str,
) -> Result<(Vec<String>, ViewsState), Box<dyn Error>> {
  search_with_flags (
    config, tantivy, terms,
    "(regex . \"false\") (body . \"false\") (operators . \"false\")" ) }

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
               terms, flags ),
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
      * (skg node (gnid kestrel) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 1 usersGraph))))) kestrel feather
      ** (skg folded containerFolder)
      *** (skg node (gnid nest) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 2 (ancestors 2)))) (birth (contains out 2)))) nest of birds
      * (skg node (gnid osprey) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 1 usersGraph))) (props (aliases 2)))) osprey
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
      * (skg node (gnid osprey) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 1 usersGraph))) (props (aliases 2)))) osprey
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

/// The default search (regex, Tantivy syntax, no body, threshold 8)
/// leaves out each hit whose title has at least 8 words more than the
/// search: "heron" (1 word) leaves out the 10-word title and keeps
/// "grey heron", and the response's notice says so. The operator OR
/// is no word: "heron OR stood" counts 2, so 10 words is still long;
/// with a third pattern it is not. The egret, whose 12-word title is
/// long, is kept by its short alias, drawn with its alias folder.
/// Where every hit is long, the answer is the notice alone.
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
               search's option n changes the 8.\"))" ),
            "{}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron OR stood", DEFAULT_SEARCH_FLAGS) ?;
  assert_eq! ( hit_gnids ( &extract_string_field_from_sexp (&messages [0], "content")
                           . unwrap () ),
               vec! [ "heron" ], "{}", messages [0] );
  let (messages, _) : (Vec<String>, ViewsState) =
    search_with_flags (config, tantivy, "heron OR stood OR grey", DEFAULT_SEARCH_FLAGS) ?;
  let mut both : Vec<String> =
    hit_gnids ( &extract_string_field_from_sexp (&messages [0], "content") . unwrap () );
  both . sort ();
  assert_eq! ( both, vec! [ "heron", "heron-long" ], "{}", messages [0] );
  assert! ( messages [0] . contains ("(notices ())"), "{}", messages [0] );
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
     search's option n changes the 8." );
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
        build_search_viewforest (&matches, &HashSet::new ());
      draw_search_buffer (
        &mut viewforest, &mut ViewnodeIdRecord::default (), &graph, &config,
        &search_results, &restriction,
        include_overPrivateText_telescopes ) };
  let excluded : String = drawn (false) ?;
  assert_eq! ( without_viewnode_ids (&excluded),
               "* (skg node (gnid hit) (skgRepos (nodeRepo public)) writeProtected (view (rels (contains (in 1 usersGraph))) repoBoundary)) the hit\n",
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
