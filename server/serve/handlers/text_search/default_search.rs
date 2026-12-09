//! The default search (C-c f RET; 'docs/api-and-formats.org', "Text
//! search"): the literal search of the terms, then the hits of the
//! pattern search of the same terms (regex with Tantivy syntax,
//! ignoring case) that the literal one did not give. Both search
//! titles and aliases, never bodies. Which searches run
//! ('default_searches'): the literal one always; the pattern one only
//! when reading the terms as a pattern could find something else
//! ('literal_reading_of'), and when they can be read as one; else
//! a notice says the search was literal only
//! ('literal_only_notice'). Terms that use the operators (AND, OR,
//! NOT, a '+' or '-' prefix: 'holds_an_operator') are read by them in
//! both searches. How the searches' hits are joined is
//! 'union_of_searches'. In both, each quoted group ('query_tokens')
//! is a phrase, searched literally, its words adjacent and in order:
//! so terms that hold one are read literally by skg's operator
//! grammar, as the pattern search reads them, each word outside the
//! quotes as the literal search reads it ('quoted_search_options').
//! '"love and happiness" OR "sex and drugs"' finds the titles holding
//! either phrase.

use crate::dbs::tantivy::query_tokens::has_quoted_group;
use crate::dbs::tantivy::search::{
  RegexOpExpr, SearchOptions, parse_regex_operator_query, text_query};
use crate::types::misc::{ID, TantivyIndex};

use super::{GroupedMatches, MatchGroups};

use std::collections::HashSet;
use std::error::Error;
use tantivy::query::Query;

/// The literal search: each typed word as text, AND between words,
/// titles and aliases only. Terms that use the operators, or hold a
/// quoted group, are read by 'quoted_search_options' instead.
pub fn literal_search_options (
  exclude_overPrivateText_telescope : bool,
) -> SearchOptions {
  SearchOptions { regex : false, body : false, operators : false,
                  phrases : false, exclude_overPrivateText_telescope,
                  and_between_words : true } }

/// The pattern search: each word a regex ignoring case, combined by
/// Tantivy syntax, AND between words without an operator, titles and
/// aliases only.
pub fn pattern_search_options (
  exclude_overPrivateText_telescope : bool,
) -> SearchOptions {
  SearchOptions { regex : true, body : false, operators : true,
                  phrases : false, exclude_overPrivateText_telescope,
                  and_between_words : true } }

/// The literal search of terms holding a quoted group: each group a
/// phrase and every other word as the literal search reads it,
/// titles and aliases only; with OPERATORS combined by skg's operator
/// grammar, else each alone; AND between words without an operator.
pub fn quoted_search_options (
  operators : bool,
  exclude_overPrivateText_telescope : bool,
) -> SearchOptions {
  SearchOptions { regex : false, body : false, operators,
                  phrases : true, exclude_overPrivateText_telescope,
                  and_between_words : true } }

/// What the pattern search of some terms adds to their literal search.
#[derive (Clone, Debug, PartialEq)]
pub enum PatternReading {
  Same,               // nothing: both read every word alike
  MayDiffer,          // maybe hits of its own
  Unreadable (String), // the terms are no pattern, for the reason given
}

/// How the default search reads TERMS literally, and what reading
/// them as a pattern could add. Terms without a quoted group are read
/// by the literal search, and the pattern reading may differ when
/// 'pattern_reading_differs'. Terms with one are read by skg's
/// operator grammar ('quoted_search_options'), as the pattern search
/// reads them, and the readings may differ only when a piece outside
/// the quotes holds a character other than a letter or digit
/// ('a_piece_is_more_than_letters_and_digits'); when the grammar
/// cannot read them, the literal reading takes each token alone, and
/// the pattern reading is unreadable.
pub fn literal_reading_of (
  terms : &str,
  exclude_overPrivateText_telescope : bool,
) -> ( SearchOptions, PatternReading ) {
  let may_differ = |differs : bool| -> PatternReading {
    if differs { PatternReading::MayDiffer } else { PatternReading::Same } };
  let quoted : bool = has_quoted_group (terms);
  if ! quoted && ! holds_an_operator (terms) {
    ( literal_search_options (exclude_overPrivateText_telescope),
      may_differ ( pattern_reading_differs (terms) ))
  } else { match parse_regex_operator_query (terms) {
    Ok (expr) =>
      ( quoted_search_options (true, exclude_overPrivateText_telescope),
        may_differ ( a_piece_is_more_than_letters_and_digits (&expr) )),
    Err (error) if quoted =>
      ( quoted_search_options (false, exclude_overPrivateText_telescope),
        PatternReading::Unreadable (error) ),
    Err (error) =>
      ( literal_search_options (exclude_overPrivateText_telescope),
        PatternReading::Unreadable (error) ), }} }

/// Whether TERMS use the operators of the pattern search, so that the
/// literal search must read them as operators too: a word AND, OR or
/// NOT, or a word that '+' or '-' starts, a letter or digit after it.
/// Read as words, the literal search would join every word by OR, and
/// "heron AND egret" would find every heron.
pub fn holds_an_operator (
  terms : &str,
) -> bool {
  terms . split_whitespace () . any ( |word|
    matches! (word, "AND" | "OR" | "NOT")
    || ( ( word . starts_with ('+') || word . starts_with ('-') )
         && word [1 ..] . chars () . next () . is_some_and (char::is_alphanumeric) )) }

/// Whether a piece of EXPR (a word outside quotes, its sign and the
/// operators aside) holds a character other than a letter or digit,
/// so that reading it as a regex could differ from reading it
/// literally.
fn a_piece_is_more_than_letters_and_digits (
  expr : &RegexOpExpr,
) -> bool {
  match expr {
    RegexOpExpr::Piece (piece) =>
      piece . chars () . any ( |c| ! c . is_alphanumeric () ),
    RegexOpExpr::Phrase (_) => false,
    RegexOpExpr::Not (inner) | RegexOpExpr::Must (inner) =>
      a_piece_is_more_than_letters_and_digits (inner),
    RegexOpExpr::Or (children) | RegexOpExpr::And (children) =>
      children . iter () . any (a_piece_is_more_than_letters_and_digits), }}

/// Whether reading TERMS as a pattern could find hits that reading
/// them literally does not: when a character is neither a letter, a
/// digit nor whitespace, or a word is AND, OR or NOT. Otherwise each
/// word is one token of the index in either reading, case ignored by
/// both, and the hits are the same.
pub fn pattern_reading_differs (
  terms : &str,
) -> bool {
  terms . chars () . any ( |c| ! c . is_alphanumeric () && ! c . is_whitespace () )
  || terms . split_whitespace ()
     . any ( |word| matches! (word, "AND" | "OR" | "NOT") ) }

/// The searches of the default search, each with its query, in the
/// order their hits are shown, and the notices to show with them: the
/// literal search ('literal_reading_of'); then, when the pattern
/// reading may differ, the pattern search, or, when the terms cannot
/// be read as a pattern, the notice saying why
/// ('literal_only_notice'). An error only when the literal search
/// itself cannot be built.
pub fn default_searches (
  tantivy_index : &TantivyIndex,
  terms         : &str,
  exclude_overPrivateText_telescope : bool,
) -> Result < ( Vec<(SearchOptions, Box<dyn Query>)>, Vec<String> ),
              Box<dyn Error> > {
  let (literal, pattern_reading) : (SearchOptions, PatternReading) =
    literal_reading_of (terms, exclude_overPrivateText_telescope);
  let mut searches : Vec<(SearchOptions, Box<dyn Query>)> =
    vec! [ ( literal, text_query (tantivy_index, terms, &literal) ? ) ];
  let mut notices : Vec<String> = Vec::new ();
  match pattern_reading {
    PatternReading::Same => {},
    PatternReading::Unreadable (error) =>
      notices . push ( literal_only_notice (&error) ),
    PatternReading::MayDiffer => {
      let pattern : SearchOptions =
        pattern_search_options (exclude_overPrivateText_telescope);
      match text_query (tantivy_index, terms, &pattern) {
        Ok (query) => searches . push ( (pattern, query) ),
        Err (error) =>
          notices . push ( literal_only_notice (&error . to_string ()) ), }}}
  Ok ((searches, notices)) }

/// The notice of a default search that searched only literally,
/// because its terms could not be read as a pattern for the reason
/// ERROR (a parser's message, shortened by 'brief_reason').
pub fn literal_only_notice (
  error : &str,
) -> String {
  format! ( "Searched only literally: the terms cannot be read as a \
             pattern ({}).",
            brief_reason (error) ) }

/// The gist of a parser's ERROR, on one line: the regex parser's
/// "error: ..." line when it has one (without the quote Tantivy
/// closes its message with), else the first line; either cut after
/// its first sentence, without its trailing period.
pub fn brief_reason (
  error : &str,
) -> String {
  let line : &str =
    error . lines ()
    . find_map ( |line| line . trim () . strip_prefix ("error: ")
                        . map ( |rest| rest . trim_end_matches ('\'') ) )
    . or_else ( || error . lines () . map (str::trim)
                   . find ( |line| ! line . is_empty () ) )
    . unwrap_or ("");
  let sentence : &str =
    line . split_once (". ") . map_or (line, |(first, _)| first);
  sentence . trim_end_matches ('.') . to_string () }

/// The hits of several searches joined, each search's MATCHES in the
/// order the searches ran: each node in the first search that kept
/// it, and in no later one. Returns the kept hits of each search, in
/// that order, and the number of nodes the title-length threshold
/// left out of every search (left out of one and kept by none).
pub fn union_of_searches (
  matches : Vec<GroupedMatches>,
) -> ( Vec<MatchGroups>, usize ) {
  let mut shown : HashSet<ID> = HashSet::new ();
  let mut left_out : HashSet<ID> = HashSet::new ();
  let mut kept_by_search : Vec<MatchGroups> = Vec::new ();
  for GroupedMatches { kept, left_out_for_long_titles } in matches {
    let new : MatchGroups =
      kept . into_iter ()
      . filter ( |(gnid, _)| ! shown . contains (gnid) )
      . collect ();
    shown . extend ( new . keys () . cloned () );
    left_out . extend (left_out_for_long_titles);
    kept_by_search . push (new); }
  let left_out_count : usize =
    left_out . iter () . filter ( |gnid| ! shown . contains (*gnid) ) . count ();
  (kept_by_search, left_out_count) }

#[cfg(test)]
#[path = "../../../../tests/unit/default_search.rs"]
mod tests;
