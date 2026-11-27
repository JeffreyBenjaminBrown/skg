//! The search's title-length threshold: a search leaves out each
//! search document (a title, or an alias) whose text holds at least
//! as many words as the search terms do plus the threshold
//! ('TitleLengthRule'). The words are counted by
//! 'dbs/tantivy/query_words.rs': a document's when it is indexed (its
//! field 'title_words'), so that the search reads the count instead
//! of counting, and the search's when it runs. The threshold is the
//! request's 'title-length-threshold', a whole number, else
//! 'SEARCH_TITLE_LENGTH_THRESHOLD' ('title_length_threshold_of_request').
//! What was left out is said in a notice ('left_out_notice'), which
//! says how to rerun the search with another threshold.

use crate::consts::SEARCH_TITLE_LENGTH_THRESHOLD;
use crate::types::sexp::extract_v_from_kv_pair_in_sexp;

use super::TextSearchKind;

use sexp::Sexp;

/// Which search documents are long: those whose text holds at least
/// 'words_searched_for' plus 'threshold' words. A threshold too big
/// to reach leaves nothing out: the sum saturates at the largest u64,
/// which no document's word count reaches.
#[derive (Clone, Copy, Debug, PartialEq)]
pub struct TitleLengthRule {
  pub words_searched_for : usize,
  pub threshold          : u64,
}

impl TitleLengthRule {
  /// The fewest words a long text holds. The search compares it with
  /// each document's word count as the index stores it
  /// ('title_words', 'search_index_split_by_title_words').
  pub fn fewest_words_of_a_long_title (
    &self,
  ) -> u64 {
    ( self . words_searched_for as u64 ) . saturating_add ( self . threshold ) }
}

/// The request's title-length threshold: absent, the default
/// ('SEARCH_TITLE_LENGTH_THRESHOLD'); else its digits, one too big
/// for a u64 meaning no threshold. Anything else (a sign, a fraction,
/// a word, an empty string) is an error, a message to the user.
pub fn title_length_threshold_of_request (
  sexp : &Sexp,
) -> Result<u64, String> {
  let Ok (text) : Result<String, String> =
    extract_v_from_kv_pair_in_sexp (sexp, "title-length-threshold")
    else { return Ok (SEARCH_TITLE_LENGTH_THRESHOLD); };
  if text . is_empty () || ! text . chars () . all ( |c| c . is_ascii_digit () ) {
    return Err ( format! (
      "The title-length threshold must be a whole number, 0 or more, \
       not '{}'.", text )); }
  Ok ( text . parse::<u64> () . unwrap_or (u64::MAX) ) }

/// What the user is told when the search left out LEFT_OUT hits, each
/// a node every matching document of which was long. ANY_KEPT says
/// whether other hits remain to be shown. The notice ends by saying
/// how the interactive search reruns the search of KIND with another
/// threshold ('how_to_change_the_threshold').
pub fn left_out_notice (
  rule     : &TitleLengthRule,
  left_out : usize,
  any_kept : bool,
  kind     : TextSearchKind,
) -> String {
  let hits : String =
    if left_out == 1 { "1 hit whose title has" . to_string () }
    else { format! ("{} hits whose titles have", left_out) };
  let searched : String =
    if rule . words_searched_for == 1 { "the 1 word" . to_string () }
    else { format! ("the {} words", rule . words_searched_for) };
  format! (
    "{}{} {} or more words ({} or more beyond {} searched for); {}.",
    if any_kept { "Left out " } else { "No hit has a short enough title. Left out " },
    hits,
    rule . fewest_words_of_a_long_title (),
    rule . threshold,
    searched,
    how_to_change_the_threshold (rule . threshold, kind) ) }

/// How the interactive search reruns a search of KIND with a threshold
/// other than THRESHOLD: with the options that search used plus n. The
/// interactive search runs one search at a time, so for the default
/// search it names both of the default's, the literal one, for terms
/// holding a quoted group, the one that reads quotes as phrases (t).
fn how_to_change_the_threshold (
  threshold : u64,
  kind      : TextSearchKind,
) -> String {
  match kind {
    TextSearchKind::Default => format! (
      "the interactive search's option n changes the {} (n alone \
       searches literally, rtn by pattern)", threshold ),
    TextSearchKind::QuotedDefault => format! (
      "the interactive search's option n changes the {} (tn searches \
       literally, reading quotes as phrases; rtn by pattern)", threshold ),
    TextSearchKind::Chosen { regex, body, operators } => {
      let options : String =
        [ (regex, 'r'), (body, 'b'), (operators, 't'), (true, 'n') ]
        . iter () . filter ( |(on, _)| *on ) . map ( |(_, letter)| *letter )
        . collect ();
      format! ( "the interactive search with option{} {} changes the {}",
                if options . len () == 1 { "" } else { "s" },
                options, threshold ) }, }}

#[cfg(test)]
#[path = "../../../../tests/unit/long_titles.rs"]
mod tests;
