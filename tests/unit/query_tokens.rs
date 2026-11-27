// cargo nextest run --lib -E 'test(query_tokens::)'

use super::*;

use QueryToken::{Phrase, Word};

fn phrase (
  text : &str,
) -> QueryToken<'_> {
  Phrase { prefix : None, text } }

/// Each balanced pair of double quotes is a phrase, whether it is the
/// whole text or a part; parens, operators and words around it are
/// tokens of their own.
#[test]
fn quoted_groups_are_phrases_wherever_they_stand () {
  assert_eq! ( query_tokens ("\"love and happiness\""),
               vec! [ phrase ("love and happiness") ] );
  assert_eq! ( query_tokens ("  \"love and happiness\" "),
               vec! [ phrase ("love and happiness") ] );
  assert_eq! ( query_tokens ("\"love and happiness\" OR \"sex and drugs\""),
               vec! [ phrase ("love and happiness"), Word ("OR"),
                      phrase ("sex and drugs") ] );
  assert_eq! ( query_tokens ("(\"love and happiness\" OR \"sex and drugs\")"),
               vec! [ Word ("("), phrase ("love and happiness"), Word ("OR"),
                      phrase ("sex and drugs"), Word (")") ] );
  assert_eq! ( query_tokens ("recipes \"love and happiness\" -diet"),
               vec! [ Word ("recipes"), phrase ("love and happiness"),
                      Word ("-diet") ] );
  assert_eq! ( query_tokens ("\"C++ AND (tips\""),
               vec! [ phrase ("C++ AND (tips") ],
               "nothing inside the quotes is syntax" ); }

/// A '+' or '-' typed alone right before the opening quote is the
/// phrase's prefix; with a space between, it is a word.
#[test]
fn a_sign_before_the_quote_is_the_phrases_prefix () {
  assert_eq! ( query_tokens ("love -\"and happiness\" +\"x y\""),
               vec! [ Word ("love"),
                      Phrase { prefix : Some ('-'), text : "and happiness" },
                      Phrase { prefix : Some ('+'), text : "x y" } ] );
  assert_eq! ( query_tokens ("- \"x y\""),
               vec! [ Word ("-"), phrase ("x y") ] ); }

/// Quotes that enclose no group are text: an unbalanced one, a quote
/// with a letter or digit before it (opening) or after it (closing),
/// and a pair around nothing but whitespace. Groups do not nest, and
/// adjacent pairs are two groups.
#[test]
fn quotes_that_enclose_no_group_are_text () {
  assert_eq! ( query_tokens ("\"love and"),
               vec! [ Word ("\"love"), Word ("and") ] );
  assert_eq! ( query_tokens ("a 5\" screen"),
               vec! [ Word ("a"), Word ("5\""), Word ("screen") ] );
  assert_eq! ( query_tokens ("don\"t \"stop\""),
               vec! [ Word ("don\"t"), phrase ("stop") ] );
  assert_eq! ( query_tokens ("\"love\"s"),
               vec! [ Word ("\"love\"s") ] );
  assert_eq! ( query_tokens ("\"\" foo \" \""),
               vec! [ Word ("\"\""), Word ("foo"), Word ("\""), Word ("\"") ] );
  assert_eq! ( query_tokens ("\"a\" \"b"),
               vec! [ phrase ("a"), Word ("\"b") ] );
  assert_eq! ( query_tokens ("\"he said \"hi\" there\""),
               vec! [ phrase ("he said \"hi"), Word ("there\"") ] );
  assert_eq! ( query_tokens ("\"a\"\"b\""),
               vec! [ phrase ("a"), phrase ("b") ] );
  assert_eq! ( query_tokens ("\"x\")."),
               vec! [ phrase ("x"), Word (").") ] );
  assert! ( ! has_quoted_group ("\"love and") );
  assert! ( ! has_quoted_group ("\"\"") );
  assert! ( has_quoted_group ("x \"love\"") ); }
