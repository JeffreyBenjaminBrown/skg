//! The default search (C-c f RET; 'docs/api-and-formats.org', "Text
//! search"): the literal search of the terms, then the hits of the
//! pattern search of the same terms (regex with Tantivy syntax,
//! ignoring case) that the literal one did not give. Both search
//! titles and aliases, never bodies. Which searches run
//! ('default_searches'): the literal one always; the pattern one only
//! when reading the terms as a pattern could find something else
//! ('pattern_reading_differs'), and when they can be read as one; else
//! a notice says the search was literal only
//! ('literal_only_notice'). How the searches' hits are joined is
//! 'union_of_searches'. Terms wrapped whole in one pair of double
//! quotes ('quoted_phrase') are instead searched once, as one phrase,
//! literally ('quoted_search_options'): "love and happiness" finds the
//! titles holding those words, adjacent and in that order.

use crate::dbs::tantivy::search::{SearchOptions, text_query};
use crate::types::misc::{ID, TantivyIndex};

use super::{GroupedMatches, MatchGroups};

use std::collections::HashSet;
use std::error::Error;
use tantivy::query::Query;

/// The literal search: each typed word as text, OR between words,
/// titles and aliases only.
pub fn literal_search_options (
  exclude_overPrivateText_telescope : bool,
) -> SearchOptions {
  SearchOptions { regex : false, body : false, operators : false,
                  phrase : false, exclude_overPrivateText_telescope } }

/// The pattern search: each word a regex ignoring case, combined by
/// Tantivy syntax, titles and aliases only.
pub fn pattern_search_options (
  exclude_overPrivateText_telescope : bool,
) -> SearchOptions {
  SearchOptions { regex : true, body : false, operators : true,
                  phrase : false, exclude_overPrivateText_telescope } }

/// The search of quoted terms ('quoted_phrase'): the text between the
/// quotes as one phrase, literally, titles and aliases only.
pub fn quoted_search_options (
  exclude_overPrivateText_telescope : bool,
) -> SearchOptions {
  SearchOptions { regex : false, body : false, operators : false,
                  phrase : true, exclude_overPrivateText_telescope } }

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
/// literal search; then, when 'pattern_reading_differs', the pattern
/// search, or, when the terms cannot be read as a pattern, the notice
/// saying why ('literal_only_notice'). An error only when the literal
/// search itself cannot be built.
pub fn default_searches (
  tantivy_index : &TantivyIndex,
  terms         : &str,
  exclude_overPrivateText_telescope : bool,
) -> Result < ( Vec<(SearchOptions, Box<dyn Query>)>, Vec<String> ),
              Box<dyn Error> > {
  let literal : SearchOptions =
    literal_search_options (exclude_overPrivateText_telescope);
  let mut searches : Vec<(SearchOptions, Box<dyn Query>)> =
    vec! [ ( literal, text_query (tantivy_index, terms, &literal) ? ) ];
  let mut notices : Vec<String> = Vec::new ();
  if pattern_reading_differs (terms) {
    let pattern : SearchOptions =
      pattern_search_options (exclude_overPrivateText_telescope);
    match text_query (tantivy_index, terms, &pattern) {
      Ok (query) => searches . push ( (pattern, query) ),
      Err (error) =>
        notices . push ( literal_only_notice (&error . to_string ()) ), }}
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
