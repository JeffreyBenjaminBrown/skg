// cargo nextest run --lib -E 'test(tantivy::search::tests::)'

use super::*;

use tantivy::{Index, IndexWriter, TantivyDocument, doc};
use tantivy::collector::Count;

/// An index in RAM with one field tokenized as titles are ('TEXT':
/// split at every character not a letter or digit, then lowercased),
/// holding one document per title.
fn index_of_titles (
  titles : &[&str],
) -> (Index, schema::Field) {
  let mut builder = schema::Schema::builder ();
  let title : schema::Field =
    builder . add_text_field ("title", schema::TEXT);
  let index : Index = Index::create_in_ram ( builder . build () );
  let mut writer : IndexWriter<TantivyDocument> =
    index . writer (15_000_000) . unwrap ();
  for t in titles {
    writer . add_document ( doc! ( title => *t ) ) . unwrap (); }
  writer . commit () . unwrap ();
  (index, title) }

/// How many of the documents PATTERN finds.
fn hits (
  index   : &Index,
  field   : schema::Field,
  pattern : &str,
) -> usize {
  let query : RegexQuery =
    case_insensitive_regex_query (pattern, field)
    . unwrap_or_else ( |e| panic! ("{}: {}", pattern, e) );
  index . reader () . unwrap () . searcher ()
    . search (&query, &Count) . unwrap () }

fn fixture () -> (Index, schema::Field) {
  index_of_titles ( &[ "Grey Heron", "Little Egret", "Room 123" ] ) }

/// Capitals and mixed case find what the lowercase pattern finds.
#[test]
fn capitals_and_mixed_case_match_as_lowercase () {
  let (index, field) = fixture ();
  for pattern in [ "heron", "Heron", "HERON", "hErOn", "Her.*", "(Heron|EGRET)" ] {
    assert_eq! ( hits (&index, field, &pattern . to_lowercase ()),
                 hits (&index, field, pattern), "{}", pattern ); }
  assert_eq! ( hits (&index, field, "Heron"), 1 );
  assert_eq! ( hits (&index, field, "(Heron|EGRET)"), 2 ); }

/// Escapes and classes keep their meaning: an uppercase escape is not
/// read as its lowercase one ('\S' is not '\s', '\D' not '\d', '\W'
/// not '\w'), and a code point or Unicode class is case-folded as
/// what it names.
#[test]
fn escapes_and_classes_keep_their_meaning () {
  let (index, field) = fixture ();
  assert_eq! ( hits (&index, field, r"gre\S"), 1 );
  assert_eq! ( hits (&index, field, r"gre\s"), 0 );
  assert_eq! ( hits (&index, field, r"1\d3"), 1 );
  assert_eq! ( hits (&index, field, r"1\D3"), 0 );
  assert_eq! ( hits (&index, field, r"gre\w"), 1 );
  assert_eq! ( hits (&index, field, r"gre\W"), 0 );
  assert_eq! ( hits (&index, field, r"\x48eron"), 1 ); // \x48 is 'H'
  assert_eq! ( hits (&index, field, r"\p{Lu}eron"), 1 );
  assert_eq! ( hits (&index, field, r"\P{Lu}eron"), 0 ); }

/// A class that names capitals matches the lowercase tokens it would
/// match ignoring case; '(?-i)' opts out, and then capitals can never
/// match the lowercased index.
#[test]
fn a_class_of_capitals_matches_ignoring_case () {
  let (index, field) = fixture ();
  assert_eq! ( hits (&index, field, "[A-Z]+"), 3 ); // grey, little, room
  assert_eq! ( hits (&index, field, "[A-Z]+[0-9]*"), 3 );
  assert_eq! ( hits (&index, field, "(?-i)[A-Z]+"), 0 );
  assert_eq! ( hits (&index, field, "(?-i)heron"), 1 ); }

/// A refused pattern's error quotes the pattern as typed, not with
/// the '(?i)' the search adds.
#[test]
fn a_refused_pattern_is_quoted_as_typed () {
  let (_index, field) = fixture ();
  for pattern in [ "Heron(", "[z-a]", r"\p{Nonsense}" ] {
    let error : String =
      case_insensitive_regex_query (pattern, field)
      . err () . unwrap_or_else ( || panic! ("{} was accepted", pattern) )
      . to_string ();
    assert! ( error . contains (pattern)
              && ! error . contains ("(?i)"), "{}: {}", pattern, error ); }}

/// The index splits "C++ tips" into "c" and "tips". 'C++' parses as
/// '(C+)+', so ignoring case it finds the "c"; a pattern spelling out
/// the pluses can match no token, and finds nothing. (The default
/// search finds "C++ tips" literally first, before this reading's
/// other hits: 'tests/search_buffer.rs'.)
#[test]
fn c_plus_plus_finds_the_c_the_index_keeps () {
  let (index, field) = index_of_titles ( &[ "C++ tips", "Grey Heron" ] );
  assert_eq! ( hits (&index, field, "C++"), 1 );
  assert_eq! ( hits (&index, field, r"C\+\+"), 0 ); }

/// Quoted groups are phrases among the operators: alone, between
/// grouping parens attached to their quotes, combined by OR, AND and
/// NOT, and signed. Nothing inside the quotes is syntax.
#[test]
fn the_operator_grammar_reads_quoted_groups_as_phrases () {
  let phrase = |text : &str| RegexOpExpr::Phrase ( text . to_string () );
  let piece = |text : &str| RegexOpExpr::Piece ( text . to_string () );
  assert_eq! ( parse_regex_operator_query ("\"love and happiness\""),
               Ok ( phrase ("love and happiness") ));
  assert_eq! ( parse_regex_operator_query ("(\"love and happiness\")"),
               Ok ( phrase ("love and happiness") ));
  assert_eq! (
    parse_regex_operator_query ("(\"love and happiness\" OR \"sex and drugs\")"),
    Ok ( RegexOpExpr::Or ( vec! [ phrase ("love and happiness"),
                                  phrase ("sex and drugs") ] )));
  assert_eq! (
    parse_regex_operator_query ("\"love and happiness\" -diet"),
    Ok ( RegexOpExpr::Or ( vec! [
      phrase ("love and happiness"),
      RegexOpExpr::Not ( Box::new ( piece ("diet") )) ] )));
  assert_eq! (
    parse_regex_operator_query ("recipes AND -\"love and happiness\""),
    Ok ( RegexOpExpr::And ( vec! [
      piece ("recipes"),
      RegexOpExpr::Not ( Box::new ( phrase ("love and happiness") )) ] )));
  assert_eq! (
    parse_regex_operator_query ("NOT \"(a\" +\"b OR\""),
    Ok ( RegexOpExpr::Or ( vec! [
      RegexOpExpr::Not ( Box::new ( phrase ("(a") )),
      RegexOpExpr::Must ( Box::new ( phrase ("b OR") )) ] )));
  assert! ( parse_regex_operator_query ("\"a\" AND") . is_err () );
  assert! ( parse_regex_operator_query ("( \"a\"") . is_err () ); }

/// With AND between words, words and phrases with no operator between
/// them are joined by AND, binding as AND does, so OR still separates
/// groups; without it, by OR.
#[test]
fn bare_adjacency_is_and_when_asked () {
  let piece = |s : &str| RegexOpExpr::Piece ( s . to_string () );
  assert_eq! ( parse_operator_query ("heron egret", true),
               Ok ( RegexOpExpr::And ( vec! [ piece ("heron"), piece ("egret") ] )));
  assert_eq! ( parse_operator_query ("heron egret", false),
               Ok ( RegexOpExpr::Or ( vec! [ piece ("heron"), piece ("egret") ] )));
  assert_eq! ( parse_operator_query ("heron egret OR stork", true),
               Ok ( RegexOpExpr::Or ( vec! [
                 RegexOpExpr::And ( vec! [ piece ("heron"), piece ("egret") ] ),
                 piece ("stork") ] )));
  assert_eq! ( parse_operator_query ("heron -egret \"grey heron\"", true),
               Ok ( RegexOpExpr::And ( vec! [
                 piece ("heron"),
                 RegexOpExpr::Not ( Box::new ( piece ("egret") )),
                 RegexOpExpr::Phrase ( "grey heron" . to_string () ) ] )));
  assert_eq! ( parse_operator_query ("( heron egret ) OR stork", true),
               Ok ( RegexOpExpr::Or ( vec! [
                 RegexOpExpr::And ( vec! [ piece ("heron"), piece ("egret") ] ),
                 piece ("stork") ] ))); }
