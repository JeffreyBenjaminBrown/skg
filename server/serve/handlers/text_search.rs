//! The "text search" request: search Tantivy ('dbs/tantivy/search.rs'),
//! once with the axes the request names, or, for the default search,
//! literally and then as a pattern ('text_search/default_search.rs');
//! group the hits by node ('group_matches_by_gnid'), leaving out those
//! with long titles ('text_search/long_titles.rs'), rank them (with
//! 'text_search/coverage.rs'), and answer with a search buffer
//! ('draw_search_buffer', 'build_search_viewforest'), or with the
//! overPrivateText challenge when the hits might reveal such text.

mod coverage;
pub mod default_search;
pub mod long_titles;

use coverage::{CoverageMatcher, build_coverage_matcher, coverage_factor};
use default_search::{
  default_searches, quoted_search_options, union_of_searches};
use long_titles::{
  TitleLengthRule, left_out_notice, title_length_threshold_of_request};

/// PITFALL: Uses two layers of truncation.
/// Tantivy truncates its search after (unimaginable) 1e5 results.
/// The server (outside of Tantivy) then sorts those results
/// to surface roots and other high-value gometries,
/// which are truncated for display.

use crate::consts::SEARCH_DISPLAY_LIMIT;
use crate::prominence::ProminenceSource;
use crate::dbs::tantivy::{
  bool_field_eq_true, displayed_title_of_document, string_field};
use crate::dbs::tantivy::background_writer::wait_for_tantivy_writes_idle;
use crate::dbs::tantivy::query_words::words_searched_for;
use crate::dbs::tantivy::search::{
  SearchOptions, gnids_of_documents, has_overPrivateText_telescope,
  quoted_phrase, search_index_split_by_title_words, text_query};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::followed_text::title_of_note_under;
use crate::dbs::in_rust_graph::mirrors::{
  Mirror, Mirrors, first_ranked_mirrors, mirrors_of};
use crate::types::env::SkgEnv;
use crate::org_to_text::viewforest_to_string;
use crate::refresh::{Truth, refresh_content_viewforest};
use crate::types::views_state::Perspective;
use crate::refresh::prune_childless_tombstones;
use crate::serve::ViewsState;
use crate::telescope::text_release::{
  TextReleaseDecision,
  SearchOverPrivateTextChoice,
  canonical_overPrivateText_pids,
  decide as decide_text_release,
  decide_for_overPrivateText_pids,
  exclude_overPrivateText_nodes_from_viewforest,
  with_the_pids_they_read_through,
  search_challenge_response,
  search_choice_from_request};
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{
  format_string_list_sexp, send_response_with_length_prefix, string_entry_sexp,
  tag_text_response};
use crate::types::views_state::{ViewforestId, ViewnodeIdRecord, pids_from_viewforest};
use crate::types::config::SkgConfig;
use crate::types::misc::{TantivyIndex, ID, SkgrepoName};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::sexp::extract_v_from_kv_pair_in_sexp;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::{ Viewnode, ViewnodeKind, mk_writeProtected_viewnode};
use crate::types::viewnode::{ViewRequest, Vognode, viewnode_of};
use crate::types::viewnode::folder::{Folder, FolderRelation};
use crate::refresh::goal::partnerFolder_members_in_graph;

use ego_tree::{NodeId, NodeMut};
use sexp::Sexp;
use std::collections::{HashMap, HashSet};
use std::error::Error;
use std::net::TcpStream;
use tantivy::{TantivyDocument, Searcher};
use tantivy::query::Query;

/// Maps each ID to its search hits ('MatchGroup').
pub type MatchGroups =
  HashMap < ID, MatchGroup >;

/// The hits of one search: those kept, grouped by node
/// ('group_matches_by_gnid'), and the nodes of those the title-length
/// threshold left out, each a document whose title or alias is long
/// ('TitleLengthRule'; 'gnids_of_documents'). A node can be in both,
/// when one of its documents is long and another not.
#[derive(Clone, Debug, PartialEq)]
pub struct GroupedMatches {
  pub kept                      : MatchGroups,
  pub left_out_for_long_titles  : HashSet<ID>,
}

/// Which search a text search request asks for
/// ('docs/api-and-formats.org', "Text search").
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum TextSearchKind {
  /// The default search ('text_search/default_search.rs'): the literal
  /// search, then the other hits of the pattern search.
  Default,
  /// The default search of terms wrapped whole in one pair of double
  /// quotes ('quoted_phrase'): the text between them, as one phrase,
  /// literally ('quoted_search_options').
  QuotedDefault,
  /// The one search the request's axes name (the interactive search's
  /// options r, b and t).
  Chosen { regex : bool, body : bool, operators : bool },
}

/// One node's search hits (plural -- IDs can have aliases,
/// so one ID might get multiple matches), with the skgrepo of the
/// first search document that matched it.
#[derive(Clone, Debug, PartialEq)]
pub struct MatchGroup {
  pub skgrepo : SkgrepoName,
  pub matches : Vec<SearchMatch>,
}

/// One search document that matched, and its score.
/// The score incorporates a context-based multiplier:
/// Each result's BM25 score from Tantivy is multiplied by
/// the multiplier corresponding to its prominence_source.
/// Non-origins keep their raw score (multiplier = 1).
#[derive(Clone, Debug, PartialEq)]
pub struct SearchMatch {
  pub score   : f32, // after multiplier
  pub matched : TitleOrAlias,
}

/// The text a search document matched: the node's title, or one of
/// its aliases. (The search index holds one document per title or
/// alias, its field 'title_or_alias'.)
#[derive(Clone, Debug, PartialEq)]
pub enum TitleOrAlias {
  Title (String),
  Alias (String),
}

impl TitleOrAlias {
  pub fn text (
    &self,
  ) -> &str {
    match self {
      TitleOrAlias::Title (text) | TitleOrAlias::Alias (text) => text, } }

  pub fn is_alias (
    &self,
  ) -> bool {
    matches! ( self, TitleOrAlias::Alias (_) ) }
}

/// Answers a text search with one 'search-results' message, whose
/// content is the search buffer: the hits, and what the enrichment
/// draws under each ('draw_search_buffer'). The exceptions: a search
/// with no hits, or one that fails, answers with a 'search-results'
/// whose content is a message to the user; and a search that might
/// reveal overPrivateText telescopes, before the user has chosen
/// whether to include them, answers with the overPrivateText
/// challenge instead.
pub fn handle_text_search_request (
  stream           : &mut TcpStream,
  request          : &str,
  env              : &SkgEnv,
  views_state      : &mut ViewsState,
  restriction      : &SkgrepoRestriction,
) {
  let response : String =
    text_search_response (request, env, views_state, restriction);
  send_response_with_length_prefix (stream, &response); }

/// The one response 'handle_text_search_request' sends. A search
/// that draws its buffer registers it as a view first, replacing a
/// prior search with the same terms.
fn text_search_response (
  request          : &str,
  env              : &SkgEnv,
  views_state      : &mut ViewsState,
  restriction      : &SkgrepoRestriction,
) -> String {
  let TextSearchRequest {
    kind, search_choice, search_terms, title_length_threshold }
    : TextSearchRequest =
    match text_search_request_else_response (request) {
      Ok (read) => read,
      Err (response) => return response, };
  // Wait for any in-flight background search-index writes to tantivy-commit, so
  // the search reflects every save issued so far (read-your-writes).
  wait_for_tantivy_writes_idle ();
  let runtime = env . runtime_snapshot ();
  let index_has_overPrivateText : bool =
    match has_overPrivateText_telescope (&runtime . tantivy_index) {
      Ok (has_overPrivateText) => has_overPrivateText,
      Err (error) =>
        return search_results_text (
          &format! ("Error checking search privacy: {}", error) ), };
  if ! restriction . is_unrestricted ()
     && index_has_overPrivateText
     && search_choice . is_none () {
    return search_challenge_response (); }
  let include_overPrivateText_telescopes : bool =
    restriction . is_unrestricted ()
    || search_choice == Some (SearchOverPrivateTextChoice::Include);
  let (matches_by_search, notices) : (Vec<MatchGroups>, Vec<String>) =
    match visible_match_groups_else_response (
      &runtime . tantivy_index, &search_terms, kind,
      ! include_overPrivateText_telescopes,
      title_length_threshold, restriction )
    { Ok (found) => found,
      Err (response) => return response, };
  let suppressed : HashSet<ID> =
    suppressed_result_gnids (
      &matches_by_search . iter () . flatten ()
        . map ( |(gnid, group)| (gnid . clone (), group . clone ()) )
        . collect (),
      &runtime . graph,
      &runtime . config,
      restriction );
  let (mut viewforest, search_results) : (ViewForest, Vec<ID>) =
    build_search_viewforest (
      &matches_by_search,
      &suppressed );
  if matches! (
    release_decision_before_the_draw (
      &search_results, restriction, &runtime . graph,
      include_overPrivateText_telescopes ),
    TextReleaseDecision::Challenge { .. } ) {
    return search_challenge_response (); }
  let rendered : String =
    match draw_search_buffer (
      &mut viewforest, &mut ViewnodeIdRecord::default (),
      &runtime . graph, &runtime . config,
      &search_results, restriction,
      include_overPrivateText_telescopes ) {
      Ok (rendered) => rendered,
      Err (error) =>
        return search_results_text (
          & format! ("Error drawing the search buffer: {}", error) ), };
  let drawn_pids : Vec<ID> =
    pids_from_viewforest (&viewforest) . into_iter () . collect ();
  let warnings : Vec<String> =
    match release_decision (
      &drawn_pids, restriction, &runtime . graph,
      include_overPrivateText_telescopes )
    { TextReleaseDecision::AllowWithWarning { warning } =>
        vec! [warning],
      TextReleaseDecision::Challenge { .. } =>
        // The challenge before the query, and the exclusion in
        // 'draw_search_buffer', make this unreachable. Fail
        // closed rather than serialize if a change violates either.
        return search_results_text (
          "The search buffer reached the release boundary without approval." ),
      TextReleaseDecision::Allow => Vec::new (), };
  register_search_view (
    views_state, &runtime . graph, &search_terms, viewforest, &drawn_pids,
    restriction );
  mk_search_results_sexp ( &rendered, &warnings, &notices ) }

/// What a text search request asks: which search, the user's choice
/// about overPrivateText telescopes if it was made, the search terms,
/// and the title-length threshold ('long_titles.rs').
struct TextSearchRequest {
  kind                   : TextSearchKind,
  search_choice          : Option<SearchOverPrivateTextChoice>,
  search_terms           : String,
  title_length_threshold : u64,
}

/// Read a text search request; else the 'search-results' text to
/// answer with, saying what could not be read.
fn text_search_request_else_response (
  request : &str,
) -> Result<TextSearchRequest, String> {
  let sexp : Sexp = match sexp::parse (request) {
    Ok (s) => s,
    Err (e) => {
      let err : String = format! (
        "Failed to parse S-expression: {}", e );
      tracing::error! ( "{}", err );
      return Err ( search_results_text (&err) ); } };
  let search_choice : Option<SearchOverPrivateTextChoice> =
    match search_choice_from_request (&sexp) {
      Ok (choice) => choice,
      Err (error) => return Err ( search_results_text (&error) ), };
  let search_terms : String =
    match extract_v_from_kv_pair_in_sexp ( &sexp, "terms" ) {
      Ok (search_terms) => search_terms,
      Err (err) => {
        let error_msg : String =
          format! (
            "Error extracting search terms: {}", err );
        tracing::error! ( "{}", error_msg ) ;
        return Err ( search_results_text (&error_msg) ); }};
  let title_length_threshold : u64 =
    match title_length_threshold_of_request (&sexp) {
      Ok (threshold) => threshold,
      Err (error) => return Err ( search_results_text (&error) ), };
  let kind : TextSearchKind =
    text_search_kind_of_request (&sexp, &search_terms)
    . map_err ( |error| search_results_text (&error) ) ?;
  Ok ( TextSearchRequest {
    kind, search_choice, search_terms, title_length_threshold } ) }

/// Which search the request asks for: the default one when its
/// 'default' is "true", which then names no axis, and is the quoted one
/// when SEARCH_TERMS are wrapped whole in double quotes; else the one
/// its axes 'regex', 'body' and 'operators' name, each "true" or not.
fn text_search_kind_of_request (
  sexp         : &Sexp,
  search_terms : &str,
) -> Result<TextSearchKind, String> {
  const AXES : [&str; 3] = [ "regex", "body", "operators" ];
  if bool_key (sexp, "default") {
    match AXES . iter () . find (
      |axis| extract_v_from_kv_pair_in_sexp (sexp, axis) . is_ok () ) {
      Some (axis) => Err ( format! (
        "The default search takes no '{}': it chooses its own way \
         of searching.", axis )),
      None if quoted_phrase (search_terms) . is_some () =>
        Ok (TextSearchKind::QuotedDefault),
      None => Ok (TextSearchKind::Default), }
  } else {
    Ok ( TextSearchKind::Chosen {
      regex     : bool_key (sexp, "regex"),
      body      : bool_key (sexp, "body"),
      operators : bool_key (sexp, "operators") } ) }}

/// The search's hits, grouped by node, that 'restriction' lets the
/// user see and the title-length threshold keeps, one group per search
/// run ('text_search_queries'), in the order the hits are shown, each
/// node in the first group that has it ('union_of_searches'); with the
/// notices: how many hits the threshold left out, if any, and what
/// 'text_search_queries' says. Else the 'search-results' text to answer
/// with: the search index's error, or that nothing matched, or that the
/// threshold left out every hit, followed by those notices. Only the
/// hits the user may see are counted. The threshold counts the words
/// searched for as the search that counts the most does, so that it
/// leaves out the fewest hits.
fn visible_match_groups_else_response (
  tantivy_index          : &TantivyIndex,
  search_terms           : &str,
  kind                   : TextSearchKind,
  exclude_overPrivateText_telescope : bool,
  title_length_threshold : u64,
  restriction            : &SkgrepoRestriction,
) -> Result<(Vec<MatchGroups>, Vec<String>), String> {
  let (searches, search_notices)
    : (Vec<(SearchOptions, Box<dyn Query>)>, Vec<String>) =
    text_search_queries (
      tantivy_index, search_terms, kind, exclude_overPrivateText_telescope ) ?;
  let mut words : usize = 0;
  for (opts, _) in &searches {
    words = words . max (
      words_searched_for (search_terms, opts)
      . map_err ( |error| search_results_text (&error) ) ? ); }
  let title_length_rule : TitleLengthRule = TitleLengthRule {
    words_searched_for : words,
    threshold          : title_length_threshold };
  let mut grouped_by_search : Vec<GroupedMatches> = Vec::new ();
  for (opts, query) in searches {
    let (short_matches, long_matches, searcher)
      : (Vec<(f32, tantivy::DocAddress)>, Vec<tantivy::DocAddress>, Searcher) =
      search_index_split_by_title_words (
        tantivy_index, search_terms, query, &opts,
        title_length_rule . fewest_words_of_a_long_title () )
      . map_err ( |e| search_results_text (
        & format! ("Error querying the search index: {}", e) )) ?;
    let kept : MatchGroups =
      group_matches_by_gnid (
        short_matches, &searcher, tantivy_index, search_terms, &opts,
        restriction );
    grouped_by_search . push ( GroupedMatches {
      kept : filter_match_groups_to_unrestricted_skgrepos (kept, restriction),
      left_out_for_long_titles :
        gnids_of_documents (
          &searcher, &long_matches,
          |skgrepo| SkgrepoRestriction::record_is_visible (restriction, skgrepo) )
        . map_err ( |e| search_results_text (
          & format! ("Error querying the search index: {}", e) )) ? } ); }
  let (matches_by_search, left_out) : (Vec<MatchGroups>, usize) =
    union_of_searches (grouped_by_search);
  let any_kept : bool =
    matches_by_search . iter () . any ( |groups| ! groups . is_empty () );
  let notices : Vec<String> =
    ( if left_out == 0 { None }
      else { Some ( left_out_notice (
        &title_length_rule, left_out, any_kept, kind ) ) } )
    . into_iter () . chain (search_notices) . collect ();
  if ! any_kept {
    let outcome : Vec<String> =
      if left_out == 0 {
        std::iter::once ( "No matches found." . to_string () )
          . chain (notices) . collect ()
      } else { notices };
    return Err ( search_results_text ( &outcome . join (" ") )); }
  Ok ((matches_by_search, notices)) }

/// The searches a text search runs, each with its query, in the order
/// their hits are shown, and the notices to show with them: for the
/// default search, those of 'default_searches'; for the quoted one,
/// its one phrase search; for a chosen one, its one search. Else the
/// 'search-results' text to answer with: the error that a query could
/// not be built, which for a chosen search with option r or t says
/// how to search literally.
fn text_search_queries (
  tantivy_index : &TantivyIndex,
  search_terms  : &str,
  kind          : TextSearchKind,
  exclude_overPrivateText_telescope : bool,
) -> Result < ( Vec<(SearchOptions, Box<dyn Query>)>, Vec<String> ),
              String > {
  let query_error = |error : &dyn Error, hint : &str| -> String {
    search_results_text ( & format! (
      "Error querying the search index: {}{}", error, hint )) };
  match kind {
    TextSearchKind::Default =>
      default_searches (
        tantivy_index, search_terms, exclude_overPrivateText_telescope )
      . map_err ( |error| query_error (error . as_ref (), "") ),
    TextSearchKind::QuotedDefault => {
      let opts : SearchOptions =
        quoted_search_options (exclude_overPrivateText_telescope);
      let query : Box<dyn Query> =
        text_query (tantivy_index, search_terms, &opts)
        . map_err ( |error| query_error (error . as_ref (), "") ) ?;
      Ok (( vec! [ (opts, query) ], Vec::new () )) },
    TextSearchKind::Chosen { regex, body, operators } => {
      let opts : SearchOptions = SearchOptions {
        regex, body, operators, phrase : false,
        exclude_overPrivateText_telescope };
      let query : Box<dyn Query> =
        text_query (tantivy_index, search_terms, &opts)
        . map_err ( |error| query_error (
          error . as_ref (), &how_to_search_literally (regex, operators) )) ?;
      Ok (( vec! [ (opts, query) ], Vec::new () )) }, }}

/// What a chosen search whose terms could not be read says about
/// searching them literally: which of the options r (REGEX) and t
/// (OPERATORS) to leave off; nothing when neither was on.
fn how_to_search_literally (
  regex     : bool,
  operators : bool,
) -> String {
  let options : &str = match (regex, operators) {
    (true, true)   => "options r and t",
    (true, false)  => "option r",
    (false, true)  => "option t",
    (false, false) => return String::new (), };
  format! ( "\nTo search for the text literally, leave off {}.", options ) }

/// Register the drawn search buffer as the view of its terms,
/// replacing a prior search with the same terms.
fn register_search_view (
  views_state  : &mut ViewsState,
  graph        : &InRustGraph,
  search_terms : &str,
  viewforest   : ViewForest,
  drawn_pids   : &[ID],
  restriction  : &SkgrepoRestriction,
) {
  let viewforest_id : ViewforestId =
    ViewforestId::SearchView ( search_terms . to_string () );
  if views_state . open_views . views . contains_key (&viewforest_id) {
    // Replace prior search with the same terms.
    views_state . open_views . unregister_view (&viewforest_id); }
  views_state . open_views . register_view (
    graph, viewforest_id, viewforest, drawn_pids, restriction ); }

/// TEXT, a message to the user, as the 'search-results'.
fn search_results_text (
  text   : &str,
) -> String {
  tag_text_response (TcpToClient::SearchResults, text) }

/// Whether the search may release the text of 'pids', each with the
/// pids its fork chains read through ('with_the_pids_they_read_through'):
/// each of those approved when the search includes overPrivateText
/// telescopes, none otherwise.
fn release_decision (
  pids        : &[ID],
  restriction : &SkgrepoRestriction,
  graph       : &InRustGraph,
  include_overPrivateText_telescopes : bool,
) -> TextReleaseDecision {
  let approved : HashSet<ID> =
    if include_overPrivateText_telescopes {
      with_the_pids_they_read_through (pids, graph, restriction)
        . into_iter () . collect ()
    } else { HashSet::new () };
  decide_text_release ("text-search", restriction, pids, graph, &approved) }

/// The release decision on the hits, before the search buffer is
/// drawn. Where the search includes overPrivateText telescopes, as
/// 'release_decision' says. Where it excludes them, by the hits' own
/// flags, which the query's exclusion already left out: a hit whose
/// fork chain reads through an overPrivateText note is not refused
/// here but entombed when the buffer is drawn ('draw_search_buffer'),
/// as every occurrence the exclusion covers is.
fn release_decision_before_the_draw (
  hits        : &[ID],
  restriction : &SkgrepoRestriction,
  graph       : &InRustGraph,
  include_overPrivateText_telescopes : bool,
) -> TextReleaseDecision {
  if include_overPrivateText_telescopes {
    release_decision (hits, restriction, graph, true)
  } else {
    decide_for_overPrivateText_pids (
      "text-search", restriction,
      canonical_overPrivateText_pids (hits, graph), &HashSet::new () ) }}

/// Read a boolean axis flag from the request sexp. Absent, empty, or
/// any non-"true" string is treated as false.
fn bool_key (
  sexp : &Sexp,
  key  : &str,
) -> bool {
  extract_v_from_kv_pair_in_sexp ( sexp, key )
    . unwrap_or_default ()
    == "true" }

fn filter_match_groups_to_unrestricted_skgrepos (
  matches_by_gnid : MatchGroups,
  restriction   : &SkgrepoRestriction,
) -> MatchGroups {
  matches_by_gnid . into_iter ()
    . filter ( |(_, group)|
      ! SkgrepoRestriction::node_is_restricted (restriction, &group . skgrepo) )
    . collect () }

/// Draw the search buffer ('docs/api-and-formats.org', "Text search"):
/// the refresh, in content-view mode under 'restriction', of a stub
/// made of the hits ('build_search_viewforest'), the same code every
/// view is drawn with. Each hit (a root standing for one of
/// 'search_results') is a write-protected occurrence asking for its
/// containers folder, and holds its forks folder (every mirror of it,
/// flat, as every forks folder is: so each hit suppressed in its
/// favor stands there) when that folder would have members
/// ('stub_root_of_hit'), and, when it was found through an alias,
/// its alias folder; the refresh fills the folders, each member of the
/// containers folder with its containerward chain, and titles each hit
/// from the graph. What the refresh drew under each hit is then folded
/// ('fold_what_was_drawn_under_hit'), and,
/// unless the search included them, the occurrences of
/// overPrivateText nodes are entombstoned, after the refresh, so that
/// the members it drew are covered too, and the childless tombstones
/// pruned once more ('prune_childless_tombstones', as the refresh's
/// tail prunes). Returns the buffer's text, rendered after all that.
pub fn draw_search_buffer (
  viewforest         : &mut ViewForest,
  viewnode_id_record : &mut ViewnodeIdRecord,
  graph              : &InRustGraph,
  config             : &SkgConfig,
  search_results     : &[ID],
  restriction        : &SkgrepoRestriction,
  include_overPrivateText_telescopes : bool,
) -> Result<String, Box<dyn Error>> {
  let hits : Vec<NodeId> =
    viewforest . roots ()
    . filter ( |root| matches! ( &root . value () . kind,
                 ViewnodeKind::Vognode (Vognode::Occurrence (occurrence))
                   if search_results . contains (&occurrence . gnid) ))
    . map ( |root| root . id () )
    . collect ();
  for hit in &hits {
    stub_root_of_hit (viewforest, *hit, graph, restriction); }
  refresh_content_viewforest (
    viewforest, viewnode_id_record,
    &Truth { graph, config, restriction },
    Perspective::RootHomes ) ?;
  for hit in &hits {
    fold_what_was_drawn_under_hit (viewforest, *hit); }
  if ! include_overPrivateText_telescopes {
    exclude_overPrivateText_nodes_from_viewforest (
      viewforest . as_internal_tree_mut (), graph, restriction );
    prune_childless_tombstones (viewforest . as_internal_tree_mut ()) ?; }
  viewforest_to_string (viewforest) }

/// Make the hit at 'hit' a root of the search's stub: a
/// write-protected occurrence asking for its containers folder,
/// holding, after any alias folder it has, its forks folder, only
/// when the folder's own goal, the one the refresh fills it from, has
/// members.
fn stub_root_of_hit (
  viewforest  : &mut ViewForest,
  hit         : NodeId,
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
) {
  let gnid : ID = {
    let mut node : NodeMut<Viewnode> = viewforest . get_mut (hit) . unwrap ();
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &mut node . value () . kind
      else { return; };
    occurrence . write_protect ();
    occurrence . view_requests . insert (
      ViewRequest::Folder (FolderRelation::Containers) );
    { // A hit on a note that follows its title shows what it reads as
      // ('text_of_note_under'); every other keeps the title of its
      // best match.
      let follows_its_title : bool =
        graph . pid_of (&occurrence . gnid) . and_then ( |pid| graph . get (&pid) )
        . is_some_and ( |node| node . followed_fields . title );
      if follows_its_title {
        if let Some (title) = title_of_note_under (
             graph, &occurrence . gnid, Some (restriction) ) {
          occurrence . title = title; }}}
    occurrence . gnid . clone () };
  if partnerFolder_members_in_graph (graph, &gnid, &Folder::Forks, restriction)
     . is_some_and ( |members| ! members . is_empty () ) {
    viewforest . get_mut (hit) . unwrap ()
      . append ( viewnode_of ( ViewnodeKind::Folder (Folder::Forks) )); }}

/// Fold what the refresh drew under the hit at 'hit', so that it
/// shows collapsed. (In the clients' encoding, a viewnode marked
/// folded is hidden inside a folded viewparent.) A hit with an alias
/// folder shows its folders instead, the alias folder open, so that
/// the matching alias is seen, and each other folder collapsed.
fn fold_what_was_drawn_under_hit (
  viewforest : &mut ViewForest,
  hit        : NodeId,
) {
  let is_alias_folder : &dyn Fn (&NodeId) -> bool =
    &|treeid : &NodeId| -> bool {
      matches! ( viewforest . get (*treeid) . unwrap () . value () . kind,
                 ViewnodeKind::Folder (Folder::Alias) ) };
  let children : Vec<NodeId> =
    viewforest . get (hit) . unwrap () . children ()
    . map ( |child| child . id () )
    . collect ();
  let to_fold : Vec<NodeId> =
    if children . iter () . any (is_alias_folder) {
      children . iter ()
        . filter ( |child| ! is_alias_folder (child) )
        . flat_map ( |child| viewforest . get (*child) . unwrap () . children ()
                             . map ( |grandchild| grandchild . id () ) )
        . collect ()
    } else { children };
  for treeid in to_fold {
    viewforest . get_mut (treeid) . unwrap () . value () . foldAndFocus . folded = true; }}

/// The search buffer's response: its CONTENT, the WARNINGS, and the
/// NOTICES, which say what the search left out ('long_titles.rs').
fn mk_search_results_sexp (
  content     : &str,
  warnings    : &[String],
  notices     : &[String],
) -> String {
  Sexp::List ( vec! [
    string_entry_sexp ("response-type", TcpToClient::SearchResults . repr_in_client ()),
    string_entry_sexp ("content", content),
    format_string_list_sexp ("warnings", warnings),
    format_string_list_sexp ("notices", notices),
  ] ) . to_string ()
}

/// Groups raw Tantivy results by ID, applying score adjustments in
/// this order:
///
/// - Coverage multiplier: how many of the user's query terms
///   appear in this match-doc's searchable title
///   (title_or_alias_field), as a substring in literal mode or as
///   a case-insensitive regex match in regex mode. Multiplied as
///   (matched/total)^SEARCH_COVERAGE_EXPONENT, so at the default
///   exponent of 2 a hit that covers every term gets 1x and one
///   that covers half gets 0.25x. Skipped (factor=1) in operators
///   mode read by Tantivy's QueryParser, where the user has
///   expressed explicit MUST/MUSTNOT semantics that don't translate
///   cleanly to "fraction matched"; in regex mode with operators,
///   the terms are the patterns not excluded ('coverage.rs').
/// - Context multiplier (Root, CycleMember, Mentioned, HadID,
///   MultiContained, or 1.0 for none).
///
/// adjusted_score = bm25_score * coverage * context_multiplier
pub fn group_matches_by_gnid (
  best_matches  : Vec < (f32, tantivy::DocAddress) >,
  searcher      : &Searcher,
  tantivy_index : &TantivyIndex,
  search_terms  : &str,
  search_opts   : &SearchOptions,
  restriction   : &SkgrepoRestriction,
) -> MatchGroups {
  let matcher : CoverageMatcher = // pre-build once
    build_coverage_matcher (search_terms, search_opts);
  let mut grouped : MatchGroups = HashMap::new ();
  for (score, doc_address) in best_matches {
    match searcher . doc (doc_address) {
      Ok (retrieved_doc) => {
        let retrieved_doc : TantivyDocument = retrieved_doc;
        if let Some ((gnid, skgrepo, search_match)) =
          search_match_of_document (
            &retrieved_doc, score, tantivy_index, &matcher, restriction )
        { grouped
            . entry (gnid)
            . or_insert_with ( || MatchGroup {
              skgrepo,
              matches : Vec::new () } )
            . matches
            . push (search_match); }},
      Err (e) => { tracing::error! (
        "Error retrieving document: {}", e ); }} }
  grouped }

/// One search document's hit, for 'group_matches_by_gnid': the gnid
/// it stands for, its skgrepo, and its match, the score adjusted as
/// that function says. None when 'restriction' keeps the document's
/// skgrepo out, or when it carries no ID or no title to show.
fn search_match_of_document (
  retrieved_doc : &TantivyDocument,
  score         : f32,
  tantivy_index : &TantivyIndex,
  matcher       : &CoverageMatcher,
  restriction   : &SkgrepoRestriction,
) -> Option<(ID, SkgrepoName, SearchMatch)> {
  let gnid_opt : Option < ID > =
    string_field ( retrieved_doc, tantivy_index . id_field )
      . map (ID::from);
  // Prefer raw_title (see 'displayed_title_of_document'), so a
  // link in the title shows as `[[id:X][label]]` in search
  // results; an alias-doc hit shows its alias.
  let title_opt : Option < TitleOrAlias > = {
    let is_title : bool =
      bool_field_eq_true ( retrieved_doc, tantivy_index . is_title_field );
    displayed_title_of_document ( tantivy_index, retrieved_doc )
      . map ( |text| if is_title { TitleOrAlias::Title (text) }
                     else { TitleOrAlias::Alias (text) } ) };
  // Read title_or_alias separately for coverage counting -- it's
  // the field the search index actually matched against, links
  // reduced to their labels.
  let searchable_title : String =
    string_field ( retrieved_doc, tantivy_index . title_or_alias_field )
      . unwrap_or_default ();
  let skgrepo : SkgrepoName =
    SkgrepoName::from (
      string_field ( retrieved_doc, tantivy_index . skgrepo_field )
        . unwrap_or_default () . as_str () );
  { // Per-document skgrepo filtering, before grouping: an
    // alias document carries the alias's relRepo as
    // its skgrepo, so a restricted search must drop it here
    // -- a private alias of a public node must neither match
    // nor shift ranking ('docs/api-and-formats.org', "Text search"). The
    // group-level filter below survives as a backstop.
    if ! SkgrepoRestriction::record_is_visible (restriction, &skgrepo) {
      return None; }}
  let origin_type : Option < ProminenceSource > =
    string_field ( retrieved_doc, tantivy_index . prominence_source_field )
      . and_then ( |label| ProminenceSource::from_label (&label) );
  let multiplier : f32 =
    origin_type . map_or ( 1.0, |t| t . multiplier() );
  let coverage : f32 =
    coverage_factor (matcher, &searchable_title);
  let adjusted_score : f32 = score * coverage * multiplier;
  let (Some (gnid), Some (title)) = (gnid_opt, title_opt)
    else { return None; };
  Some (( gnid, skgrepo,
          SearchMatch { score   : adjusted_score,
                        matched : title } )) }

/// The result ids to drop from the top level because another hit,
/// owned, is a mirror of them ('server/dbs/in_rust_graph/mirrors.rs')
/// that the user's own skgrepo list ranks first. Among the hits that
/// are mirrors of one another, under the skgrepo restriction, the one
/// that list ranks first stands ('hit_standing_among', counting only
/// the hits); if it is owned, every other hit among them is
/// suppressed. So among owned hits the most public stands. A foreign hit
/// never suppresses -- so a pure-foreign mutual pair shows both, and a
/// "boring" foreign fork does not hide the node it forks. A suppressed
/// hit reappears in its suppressor's forks folder, which holds every
/// mirror (the API doc's "Text search").
/// Only search hits ('matches_by_gnid' keys) are ever suppressed. An
/// owned hit that matched the query but ranks past the
/// display limit could suppress another without itself being shown
/// (rare; suppression frees slots, so the anchor usually fits).
pub fn suppressed_result_gnids (
  matches_by_gnid : &MatchGroups,
  graph            : &InRustGraph,
  config           : &SkgConfig,
  restriction      : &SkgrepoRestriction,
) -> HashSet<ID> {
  let mut hits : Vec<ID> =
    matches_by_gnid . keys () . cloned () . collect ();
  hits . sort ();
  let mut grouped : HashSet<ID> = HashSet::new ();
  let mut suppressed : HashSet<ID> = HashSet::new ();
  for hit in &hits {
    if grouped . contains (hit) { continue; }
    let hits_among_mirrors : Mirrors =
      hits_among_mirrors_of (graph, restriction, hit, matches_by_gnid);
    grouped . extend ( hits_among_mirrors . pids () );
    let Some (standing) : Option<ID> = hit_standing_among (config, &hits_among_mirrors)
      else { continue; };
    let standing_is_owned : bool = graph . nodes . get (&standing)
      . is_some_and ( |node| config . skgrepo_is_owned (&node . home_skgrepo) );
    if standing_is_owned {
      suppressed . extend ( hits_among_mirrors . pids () . into_iter ()
                            . filter ( |pid| pid != &standing ) ); }}
  suppressed }

/// The mirrors of 'hit' that are hits.
fn hits_among_mirrors_of (
  graph           : &InRustGraph,
  restriction     : &SkgrepoRestriction,
  hit             : &ID,
  matches_by_gnid : &MatchGroups,
) -> Mirrors {
  let members : Vec<Mirror> = mirrors_of (graph, restriction, hit, None)
    . members . into_iter ()
    . filter ( |mirror| matches_by_gnid . contains_key (&mirror . pid) )
    . collect ();
  Mirrors { members } }

/// Which of 'hits', hits that are mirrors of one another, the user's
/// own skgrepo list ranks first: the perspective of the config's
/// first owned skgrepo in declaration order (the most public;
/// 'SkgConfig::first_owned_else_first_declared_skgrepo'), then the others in
/// declaration order. Several there tie, and the least pid stands.
fn hit_standing_among (
  config : &SkgConfig,
  hits   : &Mirrors,
) -> Option<ID> {
  first_ranked_mirrors (
    config, &config . first_owned_else_first_declared_skgrepo (), hits )
    . into_iter () . map ( |mirror| mirror . pid ) . min () }

/// Builds the stub of the search buffer ('draw_search_buffer'): one
/// root per hit, the hits of each of MATCHES_BY_SEARCH (the searches
/// a text search ran, 'text_search_queries') after those of the one
/// before, and each search's best first, each a write-protected occurrence titled
/// by the best match of its title, or else of an alias (the refresh
/// titles it from the graph). A hit found through an alias holds an
/// empty alias folder, unfolded, which the refresh fills with all of
/// the node's aliases. Returns the viewforest and the ordered list of
/// result IDs.
pub fn build_search_viewforest (
  matches_by_search : &[MatchGroups],
  suppressed        : &HashSet<ID>,
) -> (ViewForest, Vec<ID>) {
  let mut viewforest : ViewForest =
    ViewForest::new ();
  let id_entries : Vec < ( &ID, &MatchGroup ) > =
    matches_by_search . iter ()
    . flat_map ( |matches_by_gnid| {
      let mut entries : Vec < ( &ID, &MatchGroup ) > =
        matches_by_gnid . iter () . collect ();
      entries . sort_by ( |a, b| { // sort by best score (descending)
        best_adjusted_score (b . 1) . partial_cmp (& best_adjusted_score (a . 1))
        . unwrap_or (std::cmp::Ordering::Equal) } );
      entries } )
    . collect ();
  let mut search_results : Vec < ID > = Vec::new ();
  for (gnid, group) in id_entries . iter ()
        // Suppress before truncation, so a dropped result frees a slot
        // for the next-ranked hit (design corner O2).
        . filter ( |entry| ! suppressed . contains (entry . 0) )
        . take (SEARCH_DISPLAY_LIMIT)
    { search_results . push ( (*gnid) . clone () );
      let mut sorted_matches : Vec < &SearchMatch > =
        // We borrow from matches_by_id.
        // Sort matches by score descending.
        group . matches . iter () . collect ();
      sorted_matches . sort_by ( |a, b|
        b . score . partial_cmp (&a . score) . unwrap () );
      let title : &str =
        sorted_matches . iter ()
        . find ( |m| ! m . matched . is_alias () )
        . unwrap_or (&sorted_matches [0])
        . matched . text ();
      let result_treeid : NodeId =
        viewforest . append_root ( mk_writeProtected_viewnode (
          (*gnid) . clone (),
          group . skgrepo . clone (),
          title . to_string (),
          true ) );
      if sorted_matches . iter () . any ( |m| m . matched . is_alias () ) {
        viewforest . get_mut (result_treeid) . unwrap ()
          . append ( viewnode_of ( ViewnodeKind::Folder (Folder::Alias) )); }}
  (viewforest, search_results) }

/// The highest score among GROUP's matches, each adjusted as
/// 'group_matches_by_gnid' says; they stand in Tantivy's order, by
/// raw score, which the adjustments can change. 0 for no match.
fn best_adjusted_score (
  group : &MatchGroup,
) -> f32 {
  group . matches . iter ()
    . map ( |m| m . score )
    . fold ( 0.0_f32, f32::max ) }
