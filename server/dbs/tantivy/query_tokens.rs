//! Splitting search text into the tokens skg's operator grammar reads
//! ('parse_regex_operator_query'): words, and the phrases that double
//! quotes enclose ('query_tokens'). What makes a pair of quotes a
//! phrase is 'docs/api-and-formats.org', "Text search" (quoted groups).

/// One token of search text.
#[derive (Clone, Copy, Debug, PartialEq)]
pub enum QueryToken<'a> {
  /// A run of text between whitespace and quoted groups. Quotes that
  /// enclose no group are part of it.
  Word (&'a str),
  /// The text a quoted group encloses, without its quotes; PREFIX is
  /// a '+' or '-' typed alone right before the opening quote.
  Phrase { prefix : Option<char>, text : &'a str },
}

/// The tokens of TEXT. A double quote opens a group when no letter or
/// digit comes right before it, and the group runs to the first later
/// double quote that no letter or digit comes right after. So
/// '"love and happiness" OR "sex and drugs"' holds two groups,
/// '("love")' one between grouping parens, '"a""b"' two, and the
/// quotes of '5" screen' and 'don"t' none. A quote that opens no
/// group, because nothing closes it, is text, and so are the two
/// quotes of a pair that encloses only whitespace ('""'). Groups do
/// not nest: '"he said "hi" there"' is the group 'he said "hi' and
/// the word 'there"'. Text right before an opening quote, back to
/// whitespace or a group, is a word, unless it is a lone '+' or '-',
/// which is the group's prefix; text right after a closing quote is a
/// word.
pub fn query_tokens (
  text : &str,
) -> Vec<QueryToken<'_>> {
  let chars : Vec<(usize, char)> = text . char_indices () . collect ();
  let mut tokens : Vec<QueryToken> = Vec::new ();
  let mut word_start : Option<usize> = None;
  let mut quote_of_an_empty_pair : Option<usize> = None; // text, opening nothing
  let mut i : usize = 0;
  while i < chars . len () {
    let (at, c) : (usize, char) = chars [i];
    if c . is_whitespace () {
      if let Some (start) = word_start . take () {
        tokens . push ( QueryToken::Word (&text [start .. at]) ); }
      i += 1;
      continue; }
    if let Some (close) = closing_quote_of_group_opened_at (&chars, i)
                          . filter ( |_| quote_of_an_empty_pair != Some (i) ) {
      let inside : &str = &text [ at + 1 .. chars [close] . 0 ];
      if inside . trim () . is_empty () {
        // a pair enclosing nothing: text, its whitespace still a separator
        word_start . get_or_insert (at);
        quote_of_an_empty_pair = Some (close);
        i += 1;
        continue; }
      let prefix : Option<char> =
        match word_start . take () . map ( |start| &text [start .. at] ) {
          Some ("+") => Some ('+'),
          Some ("-") => Some ('-'),
          Some (before) => { tokens . push ( QueryToken::Word (before) );
                             None },
          None => None, };
      tokens . push ( QueryToken::Phrase { prefix, text : inside } );
      i = close + 1;
      continue; }
    word_start . get_or_insert (at);
    i += 1; }
  if let Some (start) = word_start {
    tokens . push ( QueryToken::Word (&text [start ..]) ); }
  tokens }

/// Whether TEXT holds a quoted group ('query_tokens').
pub fn has_quoted_group (
  text : &str,
) -> bool {
  query_tokens (text) . iter ()
    . any ( |token| matches! (token, QueryToken::Phrase { .. }) ) }

/// When the character at OPEN of CHARS is a double quote that opens a
/// group ('query_tokens'), the index of the quote that closes it.
fn closing_quote_of_group_opened_at (
  chars : &[(usize, char)],
  open  : usize,
) -> Option<usize> {
  let is_letter_or_digit_at = |i : usize| -> bool {
    chars . get (i) . is_some_and ( |(_, c)| c . is_alphanumeric () ) };
  if chars [open] . 1 != '"'
     || ( open > 0 && is_letter_or_digit_at (open - 1) ) {
    return None; }
  ( open + 1 .. chars . len () )
    . find ( |&i| chars [i] . 1 == '"' && ! is_letter_or_digit_at (i + 1) ) }

#[cfg(test)]
#[path = "../../../tests/unit/query_tokens.rs"]
mod tests;
