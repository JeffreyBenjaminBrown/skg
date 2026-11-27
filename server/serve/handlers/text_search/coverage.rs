//! Per-hit "coverage multiplier" for the search-result ranker.
//!
//! Tantivy's BM25 score is the sum of per-term contributions: a
//! doc that matches every search term gets only a linear bonus
//! per term, which can lose to a doc that matches one rare term.
//! To bias ranking toward "matched more of what the user asked",
//! we multiply each hit's BM25 score by
//! (matched/total)^SEARCH_COVERAGE_EXPONENT.
//!
//! Skipped (factor=1) in operators-mode queries read by Tantivy's
//! QueryParser, where the user has expressed explicit MUST/MUSTNOT
//! semantics that don't translate cleanly to "fraction matched".
//! Applied in literal mode (lowercased substring) and regex mode
//! (case-insensitive Regex match), where with operators the terms
//! are the patterns a matching title may hold: each pattern of the
//! parsed expression that is not excluded ('positive_terms'). A
//! phrase (a quoted group, 'query_tokens') is one term, held by a
//! title holding its words adjacent and in order ('words_of').
//! (A RegexQuery scores every match alike, so without coverage a
//! regex search ranks by prominence alone.)

use crate::consts::SEARCH_COVERAGE_EXPONENT;
use crate::dbs::tantivy::search::{
  RegexOpExpr, SearchOptions, expression_of_tokens_alone,
  parse_regex_operator_query};

use regex::{Regex, RegexBuilder};

/// Pre-built per-search machinery for computing the coverage
/// multiplier of one match-doc.
pub(super) enum CoverageMatcher {
  None, // Skip coverage -- factor is always 1.0. Used for operator-mode queries read by the QueryParser (where the user has expressed explicit semantics that don't translate cleanly to "fraction of terms matched") and for queries that contain no coverage-relevant tokens at all.
  Terms (Vec<CoverageTerm>), // What a title may hold; the factor counts those it does.
}

/// One term of a coverage matcher.
pub(super) enum CoverageTerm {
  Substring (String), // Literal mode: a lowercased word, held as a substring.
  Regex (Regex), // Regex mode: a case-insensitive pattern, mirroring how 'build_regex_query' splits the input.
  Phrase (Vec<String>), // A quoted group's words ('words_of'), held adjacent and in order.
}

/// Parse a search query the same way the query builders in
/// dbs/tantivy/search.rs split it -- whitespace pieces minus the
/// boolean keywords, with an optional leading +/- stripped.
fn coverage_pieces (
  search_terms : &str,
) -> Vec<&str> {
  search_terms . split_whitespace ()
    . filter_map (coverage_piece)
    . collect () }

/// A word of a query as coverage counts it: none for a boolean
/// keyword, else without a leading +/-, none if that leaves nothing.
fn coverage_piece (
  w : &str,
) -> Option<&str> {
  if matches! (w, "AND" | "OR" | "NOT") { return None; }
  let stripped : &str =
    if let Some (rest) = w . strip_prefix ('+') { rest }
    else if let Some (rest) = w . strip_prefix ('-') { rest }
    else { w };
  if stripped . is_empty () { return None; }
  Some (stripped) }

/// A piece or a phrase of a parsed query, as coverage counts it.
enum CoverageAtom<'a> {
  Piece  (&'a str),
  Phrase (&'a str),
}

/// The pieces and phrases of a parsed operator query that a hit may
/// hold: every one but those excluded ('NOT x', '-x').
fn positive_terms (
  expr : &RegexOpExpr,
) -> Vec<CoverageAtom<'_>> {
  match expr {
    RegexOpExpr::Piece (pattern) => vec! [ CoverageAtom::Piece (pattern) ],
    RegexOpExpr::Phrase (phrase) => vec! [ CoverageAtom::Phrase (phrase) ],
    RegexOpExpr::Not (_) => Vec::new (),
    RegexOpExpr::Must (inner) => positive_terms (inner),
    RegexOpExpr::Or (children) | RegexOpExpr::And (children) =>
      children . iter () . flat_map (positive_terms) . collect (), }}

/// The words of TEXT as the search index's tokenizer makes them: the
/// runs of letters and digits, lowercased.
fn words_of (
  text : &str,
) -> Vec<String> {
  text . split ( |c : char| ! c . is_alphanumeric () )
    . filter ( |word| ! word . is_empty () )
    . map ( |word| word . to_lowercase () )
    . collect () }

pub(super) fn build_coverage_matcher (
  search_terms : &str,
  search_opts  : &SearchOptions,
) -> CoverageMatcher {
  let parsed : Option<RegexOpExpr> =
    if search_opts . operators && ( search_opts . regex || search_opts . phrases ) {
      // skg's operator grammar, not the QueryParser
      match parse_regex_operator_query (search_terms) {
        Ok (expr) => Some (expr),
        Err (_)   => return CoverageMatcher::None, }
    } else if ! search_opts . regex && search_opts . phrases {
      Some ( expression_of_tokens_alone (search_terms) )
    } else if search_opts . operators { return CoverageMatcher::None; }
    else { None };
  let atoms : Vec<CoverageAtom> = match &parsed {
    Some (expr) => positive_terms (expr) . into_iter ()
      . filter_map ( |atom| match atom {
        // Read literally, a piece is a typed word, sign and all.
        CoverageAtom::Piece (piece) if ! search_opts . regex =>
          coverage_piece (piece) . map (CoverageAtom::Piece),
        other => Some (other), } )
      . collect (),
    None => coverage_pieces (search_terms) . into_iter ()
      . map (CoverageAtom::Piece) . collect (), };
  let mut terms : Vec<CoverageTerm> = Vec::with_capacity (atoms . len ());
  for atom in atoms {
    match atom {
      CoverageAtom::Phrase (phrase) => {
        let words : Vec<String> = words_of (phrase);
        // A phrase of no word matches nothing, so no hit holds it.
        if ! words . is_empty () { terms . push ( CoverageTerm::Phrase (words) ); }}
      CoverageAtom::Piece (piece) if search_opts . regex =>
        // If any one fails to compile, fall back to no-coverage
        // rather than partially counting -- a malformed query should
        // still rank by raw BM25 across whatever Tantivy did manage
        // to match.
        match RegexBuilder::new (piece) . case_insensitive (true) . build () {
          Ok (r)  => terms . push ( CoverageTerm::Regex (r) ),
          Err (_) => return CoverageMatcher::None, },
      CoverageAtom::Piece (piece) =>
        terms . push ( CoverageTerm::Substring ( piece . to_lowercase () )), } }
  if terms . is_empty () { CoverageMatcher::None }
  else { CoverageMatcher::Terms (terms) } }

/// Compute the coverage multiplier for one match-doc.
/// SEARCHABLE_TITLE is the doc's title_or_alias text -- the field
/// the search index actually matched against. Returns 1.0 when MATCHER is
/// None.
pub(super) fn coverage_factor (
  matcher          : &CoverageMatcher,
  searchable_title : &str,
) -> f32 {
  let CoverageMatcher::Terms (terms) = matcher
    else { return 1.0; };
  let normalized : String = searchable_title . to_lowercase ();
  let title_words : Vec<String> = words_of (searchable_title);
  let matched : usize = terms . iter ()
    . filter ( |term| match term {
      CoverageTerm::Substring (word) => normalized . contains (word . as_str ()),
      CoverageTerm::Regex (pattern) => pattern . is_match (searchable_title),
      CoverageTerm::Phrase (words) =>
        title_words . windows ( words . len () ) . any ( |window| window == words . as_slice () ), } )
    . count ();
  let coverage : f32 = matched as f32 / terms . len () as f32;
  coverage . powf (SEARCH_COVERAGE_EXPONENT) }
