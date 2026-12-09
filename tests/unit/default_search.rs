// cargo nextest run --lib -E 'test(default_search::)'

use super::*;
use crate::serve::handlers::text_search::{MatchGroup, SearchMatch, TitleOrAlias};
use crate::types::misc::SkgrepoName;

/// Reading the terms as a pattern can differ from reading them
/// literally only when they hold a character other than letters,
/// digits and whitespace, or an operator keyword.
#[test]
fn which_terms_a_pattern_reading_could_change () {
  for same in [ "heron", "grey heron", "Héron 2026", "and or not", "", "  " ] {
    assert! ( ! pattern_reading_differs (same), "{:?}", same ); }
  for different in [ "Jeff's", "e-mail", "foo:bar", "2026-11-27", "C++",
                     "[draft]", "(foo", "Foo - Bar", "\"grey heron\"",
                     "heron AND grey", "NOT egret", "her.*", "a|b" ] {
    assert! ( pattern_reading_differs (different), "{:?}", different ); }}

/// Terms without a quoted group are read by the literal search, as
/// 'pattern_reading_differs' says. Terms with one are read literally
/// by skg's operator grammar, each group a phrase, and the pattern
/// reading may differ only through a word outside the quotes that
/// holds more than letters and digits; when the grammar cannot read
/// them, the literal reading takes each token alone and the pattern
/// reading is unreadable, saying why. Unbalanced quotes, and a pair
/// around nothing, enclose no group.
#[test]
fn how_the_default_search_reads_terms_with_and_without_quoted_groups () {
  let reading = |terms : &str| literal_reading_of (terms, false);
  for (terms, pattern) in [ ("heron", PatternReading::Same),
                            ("e-mail", PatternReading::MayDiffer),
                            ("\"love and", PatternReading::MayDiffer),
                            ("\"\" heron", PatternReading::MayDiffer) ] {
    assert_eq! ( reading (terms),
                 ( literal_search_options (false), pattern ), "{:?}", terms ); }
  for terms in [ "\"love and happiness\"",
                 "(\"love and happiness\" OR \"sex and drugs\")",
                 "\"love and happiness\" -diet",
                 "recipes AND \"C++ (tips\"" ] {
    assert_eq! ( reading (terms),
                 ( quoted_search_options (true, false), PatternReading::Same ),
                 "{:?}", terms ); }
  assert_eq! ( reading ("histor.* \"love and happiness\""),
               ( quoted_search_options (true, false), PatternReading::MayDiffer ));
  assert_eq! ( reading ("Foo - \"love and happiness\""),
               ( quoted_search_options (false, false),
                 PatternReading::Unreadable (
                   "operator syntax: '-' needs a pattern attached." . to_string () ))); }

/// Terms that use the operators -- AND, OR or NOT, or a word '+' or
/// '-' starts -- are read by them in the literal search too, so that
/// "heron AND egret" does not find every heron; words that merely
/// hold a '+' or '-' are no operators. When the operators cannot be
/// read, the literal search reads the words as words, and the pattern
/// reading is unreadable.
#[test]
fn terms_that_use_the_operators_are_read_by_them_in_both_searches () {
  for operator in [ "heron AND egret", "heron OR egret", "NOT egret",
                    "heron -egret", "+heron egret", "-2026 heron" ] {
    assert! ( holds_an_operator (operator), "{:?}", operator ); }
  for words in [ "heron and egret", "e-mail", "C++ tips", "Foo - Bar",
                 "2026-11-27", "- heron", "ORegon" ] {
    assert! ( ! holds_an_operator (words), "{:?}", words ); }
  let reading = |terms : &str| literal_reading_of (terms, false);
  assert_eq! ( reading ("heron AND egret"),
               ( quoted_search_options (true, false), PatternReading::Same ));
  assert_eq! ( reading ("histor.* -diet"),
               ( quoted_search_options (true, false), PatternReading::MayDiffer ));
  assert_eq! ( reading ("heron AND"),
               ( literal_search_options (false),
                 PatternReading::Unreadable (
                   match parse_regex_operator_query ("heron AND") {
                     Err (e) => e, Ok (_) => unreachable! (), } ))); }

/// The reason quoted is one sentence on one line: the regex parser's
/// "error:" line, else the first line.
#[test]
fn the_reason_a_pattern_was_refused_is_brief () {
  assert_eq! (
    brief_reason ( "operator syntax: unclosed '('. A paren alone between \
                    spaces groups operators; to use '(' inside a regex, \
                    attach it to its pattern." ),
    "operator syntax: unclosed '('" );
  assert_eq! (
    brief_reason ( "operator syntax: '-' needs a pattern attached." ),
    "operator syntax: '-' needs a pattern attached" );
  assert_eq! (
    brief_reason ( "An invalid argument was passed: 'regex parse error:\n    \
                    (foo\n    ^\nerror: unclosed group'" ),
    "unclosed group" );
  assert_eq! (
    brief_reason ( "operator syntax: expected a pattern, found ')'." ),
    "operator syntax: expected a pattern, found ')'" );
  assert_eq! (
    literal_only_notice ("operator syntax: '+' needs a pattern attached."),
    "Searched only literally: the terms cannot be read as a pattern \
     (operator syntax: '+' needs a pattern attached)." ); }

fn groups (
  gnids : &[&str],
) -> MatchGroups {
  gnids . iter ()
    . map ( |gnid| ( ID::from (*gnid), MatchGroup {
      skgrepo : SkgrepoName::from ("main"),
      matches : vec! [ SearchMatch {
        score   : 1.0,
        matched : TitleOrAlias::Title ( gnid . to_string () ) } ] } ))
    . collect () }

fn gnids (
  gnids : &[&str],
) -> HashSet<ID> {
  gnids . iter () . map ( |gnid| ID::from (*gnid) ) . collect () }

fn gnids_of (
  groups : &MatchGroups,
) -> Vec<String> {
  let mut gnids : Vec<String> =
    groups . keys () . map ( |gnid| gnid . 0 . clone () ) . collect ();
  gnids . sort ();
  gnids }

/// Each node stays in the first search that kept it: the second
/// search adds only what the first did not give. A node left out by
/// one search counts as left out only when no search kept it.
#[test]
fn the_union_keeps_the_first_search_first_and_each_node_once () {
  let (kept, left_out) : (Vec<MatchGroups>, usize) =
    union_of_searches ( vec! [
      GroupedMatches { kept : groups (&[ "a", "b" ]),
                       left_out_for_long_titles : gnids (&[ "long", "c" ]) },
      GroupedMatches { kept : groups (&[ "b", "c", "d" ]),
                       left_out_for_long_titles : gnids (&[ "long", "a", "longer" ]) },
    ] );
  assert_eq! ( kept . len (), 2 );
  assert_eq! ( gnids_of (&kept [0]), vec! [ "a", "b" ] );
  assert_eq! ( gnids_of (&kept [1]), vec! [ "c", "d" ],
               "the second search adds only what the first did not keep" );
  assert_eq! ( left_out, 2, "'long' and 'longer'; 'a' and 'c' are kept" );
  let (kept, left_out) : (Vec<MatchGroups>, usize) =
    union_of_searches ( vec! [
      GroupedMatches { kept : groups (&[]),
                       left_out_for_long_titles : gnids (&[ "x" ]) } ] );
  assert! ( kept [0] . is_empty () );
  assert_eq! ( left_out, 1 ); }
