// cargo nextest run --lib -E 'test(query_words::)'

use super::*;

fn opts (
  regex     : bool,
  operators : bool,
) -> SearchOptions {
  SearchOptions { regex, operators, .. SearchOptions::default () } }

/// A word is a whitespace-separated run holding a letter or digit:
/// punctuation inside a word does not split it, and a run of
/// punctuation alone is no word.
#[test]
fn words_in_text_counts_runs_that_hold_a_letter_or_digit () {
  assert_eq! ( words_in_text ("C++ tips"), 2 );
  assert_eq! ( words_in_text ("Jeff's notes"), 2 );
  assert_eq! ( words_in_text ("2026-11-27 log"), 2 );
  assert_eq! ( words_in_text ("[draft] plan, e.g. this"), 4 );
  assert_eq! ( words_in_text ("cats - dogs & — birds"), 3 );
  assert_eq! ( words_in_text ("  spaced   out  "), 2 );
  assert_eq! ( words_in_text ("café über"), 2 );
  assert_eq! ( words_in_text ("— & ..."), 0 );
  assert_eq! ( words_in_text (""), 0 ); }

/// The default mode, regex with operators: each pattern of the parsed
/// expression is a word, excluded ones too; the keywords, lone parens
/// and '+'/'-' prefixes are not; regex metacharacters inside a pattern
/// leave it one word.
#[test]
fn regex_operator_queries_count_their_patterns () {
  let default_mode : SearchOptions = opts (true, true);
  for (query, words) in [
    ("skg", 1),
    ("poli.* AND sci.*", 2),
    ("( poli.* AND sci.* ) OR fish.*", 3),
    ("+poli.* -bio.*", 2),
    ("poli.* NOT NOT bio.*", 2),
    ("(cat|dog).* fish", 2),
    ("a.b\\.c [xy]+", 2),
  ] {
    assert_eq! ( words_searched_for (query, &default_mode), Ok (words),
                 "query: {}", query ); }
  assert! ( words_searched_for ("cat AND", &default_mode) . is_err () ); }

/// Regex without operators splits on whitespace only: AND is a
/// pattern there, and so a word.
#[test]
fn regex_queries_without_operators_count_every_piece () {
  assert_eq! ( words_searched_for ("cat AND dog.*", &opts (true, false)),
               Ok (3) ); }

/// Without operators every typed word is searched literally, AND and
/// punctuated words included; a run of punctuation alone is no word.
#[test]
fn literal_queries_count_every_typed_word () {
  let literal : SearchOptions = opts (false, false);
  for (query, words) in [
    ("cat AND dog", 3),
    ("C++ tips", 2),
    ("foo:bar", 1),
    ("Jeff's \"quoted words\"", 3),
    ("-", 0),
  ] {
    assert_eq! ( words_searched_for (query, &literal), Ok (words),
                 "query: {}", query ); }}

/// Tantivy syntax without regex: the operators are not words, and a
/// quoted phrase counts its words.
#[test]
fn parser_operator_queries_count_their_literals () {
  let operators : SearchOptions = opts (false, true);
  for (query, words) in [
    ("\"fox in socks\" OR dog", 4),
    ("+cat -dog", 2),
    ("cat AND dog", 2),
    ("(dog OR cat) AND fish", 3),
    ("foo:bar", 1),
  ] {
    assert_eq! ( words_searched_for (query, &operators), Ok (words),
                 "query: {}", query ); }}

/// A quoted group counts the words of its phrase, punctuation as
/// 'words_in_text' counts it, its quotes and its sign aside, in every
/// mode that reads it as a phrase: regex with operators, and the
/// literal reading with phrases, with or without operators. A word
/// outside the quotes counts as its mode counts it: a pattern one
/// word, a literal word as 'words_in_text' says ('--' none); and
/// without operators, the keywords are words.
#[test]
fn quoted_groups_count_the_words_of_their_phrases () {
  let phrases = |operators : bool| -> SearchOptions {
    SearchOptions { phrases : true, operators, .. SearchOptions::default () } };
  for (query, words) in [ ( "\"love and happiness\"", 3 ),
                          ( " \"Foo - Bar\" ", 2 ),
                          ( "\"C++ AND (tips\"", 3 ),
                          ( "(\"love and happiness\" OR \"sex and drugs\")", 6 ),
                          ( "\"love and happiness\" -diet", 4 ),
                          ( "-\"love and happiness\" recipes", 4 ) ] {
    for opts in [ opts (true, true), phrases (true) ] {
      assert_eq! ( words_searched_for (query, &opts), Ok (words),
                   "{:?} under {:?}", query, opts ); }}
  assert_eq! ( words_searched_for ("\"love\" .*", &opts (true, true)), Ok (2) );
  assert_eq! ( words_searched_for ("\"love\" --", &phrases (true)), Ok (1) );
  assert_eq! ( words_searched_for ("\"love\" OR \"x\"", &phrases (false)), Ok (3),
               "without operators OR is a word" );
  assert! ( words_searched_for ("\"love\" AND", &phrases (true)) . is_err () ); }
