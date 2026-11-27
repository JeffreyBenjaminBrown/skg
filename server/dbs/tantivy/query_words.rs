//! Counting words, for the search's title-length threshold
//! ('serve/handlers/text_search/long_titles.rs'): how many words a
//! text holds ('words_in_text'), and how many a query searches for
//! ('words_searched_for'), read from the query as its search mode
//! parses it, so that operators (AND, OR, NOT, a lone paren, a '+' or
//! '-' prefix, phrase quotes) are never counted as words.

use crate::dbs::tantivy::escape::{escape_tantivy_intra_word, escape_tantivy_literal};
use crate::dbs::tantivy::search::{
  RegexOpExpr, SearchOptions, parse_regex_operator_query, phrase_of_text};

use tantivy::query_grammar::{UserInputAst, UserInputLeaf, parse_query};

/// The words of TEXT: its whitespace-separated runs that hold at
/// least one letter or digit. So "C++", "Jeff's", "2026-11-27" and
/// "[draft]" are one word each, and a lone "-", "&" or "—" is none.
/// A title's text here is the search index's 'title_or_alias', where
/// a link is reduced to its label, so a link counts its label's words.
pub fn words_in_text (
  text : &str,
) -> usize {
  text . split_whitespace ()
    . filter ( |run| run . chars () . any ( char::is_alphanumeric ) )
    . count () }

/// How many words QUERY_TEXT searches for, under OPTS, as the query
/// builders of 'dbs/tantivy/search.rs' read it:
/// - a phrase: the words ('words_in_text') of the phrase, its
///   enclosing quotes aside ('phrase_of_text').
/// - regex with operators: each pattern of the parsed boolean
///   expression, an excluded one ('NOT x', '-x') included; the
///   keywords and grouping parens are not words.
/// - regex without operators: each whitespace-separated pattern.
/// - otherwise: the words ('words_in_text') of each literal of the
///   query that Tantivy's query grammar parses, after the same
///   escaping the search applies. Without operators every typed word
///   is a literal (OR among them); with operators a quoted phrase
///   counts its words, and the operators are not literals.
/// An error when the query does not parse, as the search's own
/// error would say.
pub fn words_searched_for (
  query_text : &str,
  opts       : &SearchOptions,
) -> Result<usize, String> {
  if opts . phrase {
    Ok ( words_in_text ( phrase_of_text (query_text) ) )
  } else if opts . regex {
    if opts . operators {
      let expr : RegexOpExpr = parse_regex_operator_query (query_text) ?;
      Ok ( patterns_in_regex_expression (&expr) )
    } else {
      Ok ( query_text . split_whitespace () . count () ) }
  } else {
    let preprocessed : String =
      if opts . operators { escape_tantivy_intra_word (query_text) }
      else                { escape_tantivy_literal    (query_text) };
    let ast : UserInputAst =
      parse_query (&preprocessed)
      . map_err ( |_| format! (
        "The search terms do not parse as a query: {}", query_text )) ?;
    Ok ( words_in_query_ast (&ast) ) }}

fn patterns_in_regex_expression (
  expr : &RegexOpExpr,
) -> usize {
  match expr {
    RegexOpExpr::Piece (_) => 1,
    RegexOpExpr::Not (inner) | RegexOpExpr::Must (inner) =>
      patterns_in_regex_expression (inner),
    RegexOpExpr::Or (children) | RegexOpExpr::And (children) =>
      children . iter () . map (patterns_in_regex_expression) . sum (), }}

/// The words of the literals of a parsed QueryParser query. A set
/// ('IN [a b]') counts the words of its elements, a regex leaf one,
/// and a range, '*' or an existence test none: none names words a
/// title holds.
fn words_in_query_ast (
  ast : &UserInputAst,
) -> usize {
  match ast {
    UserInputAst::Clause (clauses) =>
      clauses . iter () . map ( |(_, sub)| words_in_query_ast (sub) ) . sum (),
    UserInputAst::Boost (inner, _) => words_in_query_ast (inner),
    UserInputAst::Leaf (leaf) => match leaf . as_ref () {
      UserInputLeaf::Literal (literal) => words_in_text (&literal . phrase),
      UserInputLeaf::Set { elements, .. } =>
        elements . iter () . map ( |element| words_in_text (element) ) . sum (),
      UserInputLeaf::Regex { .. } => 1,
      UserInputLeaf::Range { .. }
        | UserInputLeaf::All
        | UserInputLeaf::Exists { .. } => 0, }, }}

#[cfg(test)]
#[path = "../../../tests/unit/query_words.rs"]
mod tests;
