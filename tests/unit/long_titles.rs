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
/// long and one of 9 is not; with the threshold 0, one of 2.
#[test]
fn a_title_is_long_from_the_words_searched_for_plus_the_threshold () {
  assert_eq! ( TitleLengthRule { words_searched_for : 2, threshold : 8 }
               . fewest_words_of_a_long_title (), 10 );
  assert_eq! ( TitleLengthRule { words_searched_for : 2, threshold : 0 }
               . fewest_words_of_a_long_title (), 2 ); }

/// A huge threshold leaves nothing out, without overflowing: the
/// fewest words of a long title saturate at the largest u64.
#[test]
fn a_huge_threshold_leaves_nothing_out () {
  assert_eq! ( TitleLengthRule { words_searched_for : 3, threshold : 9_999_999 }
               . fewest_words_of_a_long_title (), 10_000_002 );
  assert_eq! ( TitleLengthRule { words_searched_for : 3, threshold : u64::MAX }
               . fewest_words_of_a_long_title (), u64::MAX ); }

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
/// for the default search, either of its readings, the literal one,
/// for terms holding a quoted group, the one that reads quotes as
/// phrases; for a chosen one, its own options plus n.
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
            . ends_with ("the interactive search with option n changes the 8.") );
  assert! ( left_out_notice (&rule, 1, true, TextSearchKind::QuotedDefault)
            . ends_with ("the interactive search's option n changes the 8 (tn \
                          searches literally, reading quotes as phrases; rtn \
                          by pattern).") ); }
