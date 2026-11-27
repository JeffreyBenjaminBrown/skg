// cargo nextest run --lib -E 'test(long_titles::)'

use super::*;

fn request (
  threshold_field : &str,
) -> Sexp {
  sexp::parse ( &format! (
    "((request . \"text search\") (terms . \"x\"){})", threshold_field ))
    . unwrap () }

/// Long means at least (words searched for) + threshold words: with
/// 2 words searched for and the threshold 8, a title of 10 words is
/// long and one of 9 is not. Punctuation alone is no word.
#[test]
fn a_title_is_long_from_the_words_searched_for_plus_the_threshold () {
  let rule : TitleLengthRule =
    TitleLengthRule { words_searched_for : 2, threshold : 8 };
  assert! ( rule . is_long ("one two three four five six seven eight nine ten") );
  assert! ( ! rule . is_long ("one two three four five six seven eight nine") );
  assert! ( ! rule . is_long ("one two three four five six seven eight nine - & —") );
  let zero : TitleLengthRule =
    TitleLengthRule { words_searched_for : 2, threshold : 0 };
  assert! ( zero . is_long ("two words") );
  assert! ( ! zero . is_long ("one") ); }

/// A huge threshold, or the rule that keeps every title, leaves
/// nothing out, without overflowing.
#[test]
fn a_huge_threshold_leaves_nothing_out () {
  let long_title : String = vec! ["word"; 500] . join (" ");
  assert! ( ! TitleLengthRule { words_searched_for : 3, threshold : 9_999_999 }
              . is_long (&long_title) );
  assert! ( ! TitleLengthRule { words_searched_for : 3, threshold : u64::MAX }
              . is_long (&long_title) );
  assert! ( ! TitleLengthRule::keeping_every_title () . is_long (&long_title) ); }

/// Absent, the threshold is the default 8; digits are read, too many
/// for a u64 meaning no threshold; a sign, a fraction, a word or an
/// empty string is refused.
#[test]
fn the_threshold_of_a_request () {
  assert_eq! ( title_length_threshold_of_request (&request ("")), Ok (8) );
  assert_eq! ( title_length_threshold_of_request (
                 &request (" (title-length-threshold . \"12\")")), Ok (12) );
  assert_eq! ( title_length_threshold_of_request (
                 &request (" (title-length-threshold . \"0\")")), Ok (0) );
  assert_eq! ( title_length_threshold_of_request (
                 &request (" (title-length-threshold . \"99999999999999999999999\")")),
               Ok (u64::MAX) );
  for bad in [ "-1", "+3", "2.5", "eight", "" ] {
    let refusal : String =
      title_length_threshold_of_request ( &request ( &format! (
        " (title-length-threshold . \"{}\")", bad )))
      . expect_err (bad);
    assert! ( refusal . contains ("whole number, 0 or more"), "{}", refusal ); }}

/// The notice says how many hits were left out and by what rule, in
/// the singular or the plural, and whether any hit remains; and how
/// the interactive search reruns the search with another threshold:
/// for the default search, either of its readings; for a chosen one,
/// its own options plus n.
#[test]
fn the_notice_of_what_was_left_out () {
  let rule : TitleLengthRule =
    TitleLengthRule { words_searched_for : 2, threshold : 8 };
  assert_eq! (
    left_out_notice (&rule, 3, true, TextSearchKind::Default),
    "Left out 3 hits whose titles have 10 or more words (8 or more beyond \
     the 2 words searched for); the interactive search's option n changes \
     the 8 (n alone searches literally, rtn by pattern)." );
  assert_eq! (
    left_out_notice (
      &TitleLengthRule { words_searched_for : 1, threshold : 8 }, 1, false,
      TextSearchKind::Chosen { regex : true, body : false, operators : true } ),
    "No hit has a short enough title. Left out 1 hit whose title has 9 or \
     more words (8 or more beyond the 1 word searched for); the interactive \
     search with options rtn changes the 8." );
  assert! ( left_out_notice (
              &rule, 1, true,
              TextSearchKind::Chosen { regex : false, body : false, operators : false } )
            . ends_with ("the interactive search with option n changes the 8.") ); }
