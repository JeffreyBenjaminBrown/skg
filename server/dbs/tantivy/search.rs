//! Running a text query against the search index ('search_index'):
//! through Tantivy's QueryParser, with or without operator syntax, as
//! a per-word regex that ignores case ('SearchOptions',
//! 'case_insensitive_regex_query'), or with its quoted groups read as
//! phrases and its other words literally ('build_literal_query_with_phrases'),
//! over titles and aliases and optionally bodies. The query can be built alone ('text_query'),
//! to learn whether the text can be read in a mode, and then run
//! ('search_index_with_query'), or run with its hits split by the
//! length of their titles ('search_index_split_by_title_words', for
//! the title-length threshold). Returns every match with its Tantivy score;
//! reranking by context, truncation and the response are
//! 'serve/handlers/text_search.rs'.

use crate::consts::TANTIVY_SEARCH_LIMIT;
use crate::dbs::tantivy::escape::{escape_tantivy_intra_word, escape_tantivy_literal};
use crate::dbs::tantivy::query_tokens::{QueryToken, query_tokens};
use crate::types::misc::{ID, SkgrepoName, TantivyIndex};

use tantivy::Searcher;
use std::collections::{BTreeMap, HashSet};
use std::ops::Bound;
use tantivy::DocId;
use tantivy::collector::{DocSetCollector, TopDocs};
use tantivy::columnar::StrColumn;
use tantivy::fastfield::FastFieldReaders;
use tantivy::query::{
  BooleanQuery, EmptyQuery, Occur, PhraseQuery, Query, QueryParser, RangeQuery,
  RegexQuery, TermQuery};
use tantivy::tokenizer::TextAnalyzer;
use tantivy::schema;
use tantivy::Term;

/// Options for `search_index`. Defaults: all false — literal search
/// across titles+aliases only, OR between words, operator chars
/// treated as text.
#[derive (Clone, Copy, Debug, Default, PartialEq)]
pub struct SearchOptions {
  pub regex     : bool, // Interpret the query as a per-token regex, ignoring case. Bypasses QueryParser and builds RegexQuery directly.
  pub body      : bool, // Also search node bodies (titles always searched).
  pub operators : bool, // Honor AND/OR/NOT/+/- operators between words. In non-regex mode these pass through Tantivy's QueryParser, unless 'phrases'; in regex mode they combine per-piece RegexQueries at the document level ('parse_regex_operator_query'), each quoted group a phrase.
  pub phrases   : bool, // Without regex: read each quoted group ('query_tokens') as a phrase and every other word literally, built by skg rather than the QueryParser ('build_literal_query_with_phrases'). Ignored with regex.
  pub exclude_overPrivateText_telescope : bool, // Apply telescope-coarse exclusion in the query, before TopDocs and ranking.
  pub and_between_words : bool, // Words with no operator between them must all match (AND), not any (OR). The default search sets it ('default_search.rs'); a word with no letter or digit, which no token holds, is then left out of the literal reading rather than matching nothing.
}

/// Returns all matching Tantivy "Documents" (see glossary).
/// No limit: context-based reranking (multipliers up to 100x)
/// can reorder results arbitrarily, so the caller must see
/// every match. The caller truncates after reranking.
pub fn search_index (
  tantivy_index : &TantivyIndex,
  query_text    : &str,
  opts          : &SearchOptions,
) -> Result <
    ( Vec< ( f32, // relevance score
             tantivy::DocAddress )>, // ID for a tantivy Document. (Not a filepath.)
      Searcher ),
    Box <dyn std::error::Error> > {
  let text_query : Box < dyn Query > =
    text_query ( tantivy_index, query_text, opts ) ?;
  search_index_with_query ( tantivy_index, query_text, text_query, opts ) }

/// The query QUERY_TEXT means under OPTS, before the exclusions
/// 'search_index_with_query' adds; an error when QUERY_TEXT cannot be
/// read in that mode (a regex that does not parse, malformed operator
/// syntax). Building it searches nothing.
pub fn text_query (
  tantivy_index : &TantivyIndex,
  query_text    : &str,
  opts          : &SearchOptions,
) -> Result < Box < dyn Query >, Box < dyn std::error::Error >> {
  if opts . regex {
    build_regex_query (
      tantivy_index, query_text, opts . body, opts . operators,
      opts . and_between_words )
  } else if opts . phrases {
    build_literal_query_with_phrases (
      tantivy_index, query_text, opts . body, opts . operators,
      opts . and_between_words )
  } else {
    build_parser_query (
      tantivy_index, query_text, opts . operators, opts . body,
      opts . and_between_words ) }}

/// 'search_index', given the query 'text_query' built from QUERY_TEXT
/// under OPTS.
pub fn search_index_with_query (
  tantivy_index : &TantivyIndex,
  query_text    : &str,
  text_query    : Box < dyn Query >,
  opts          : &SearchOptions,
) -> Result <
    ( Vec< ( f32, tantivy::DocAddress )>, Searcher ),
    Box <dyn std::error::Error> > {
  log_search (query_text, opts);
  let searcher : Searcher = reloaded_searcher (tantivy_index) ?;
  let best_matches : Vec < ( f32, tantivy::DocAddress ) > =
    searcher . search (
      &query_with_exclusions (
        tantivy_index, opts, vec! [ (Occur::Must, text_query) ] ),
      &TopDocs::with_limit (TANTIVY_SEARCH_LIMIT) . order_by_score () ) ?;
  Ok (( best_matches, searcher )) }

/// 'search_index_with_query', its hits split by how many words the
/// title or alias each matched holds, read from the index
/// ('title_words', counted when the document was indexed): those with
/// fewer than FEWEST_WORDS_OF_A_LONG_TITLE, scored and ordered as
/// 'search_index_with_query' returns them; and the others, unscored and
/// in no order. Each is a range condition in its query, so no hit's
/// words are counted at search time. Both are read through the one
/// searcher returned.
pub fn search_index_split_by_title_words (
  tantivy_index : &TantivyIndex,
  query_text    : &str,
  text_query    : Box < dyn Query >,
  opts          : &SearchOptions,
  fewest_words_of_a_long_title : u64,
) -> Result <
    ( Vec< ( f32, tantivy::DocAddress )>,
      Vec< tantivy::DocAddress >,
      Searcher ),
    Box <dyn std::error::Error> > {
  log_search (query_text, opts);
  let searcher : Searcher = reloaded_searcher (tantivy_index) ?;
  let long : Box<dyn Query> = // the documents whose title or alias is long
    Box::new ( RangeQuery::new (
      Bound::Included ( Term::from_field_u64 (
        tantivy_index . title_words_field, fewest_words_of_a_long_title )),
      Bound::Unbounded ));
  let short_matches : Vec < ( f32, tantivy::DocAddress ) > =
    searcher . search (
      &query_with_exclusions ( tantivy_index, opts, vec! [
        (Occur::Must, text_query . box_clone ()),
        (Occur::MustNot, long . box_clone ()) ] ),
      &TopDocs::with_limit (TANTIVY_SEARCH_LIMIT) . order_by_score () ) ?;
  let long_matches : Vec < tantivy::DocAddress > =
    searcher . search (
      &query_with_exclusions ( tantivy_index, opts, vec! [
        (Occur::Must, text_query),
        (Occur::Must, long) ] ),
      &DocSetCollector ) ?
    . into_iter () . collect ();
  Ok (( short_matches, long_matches, searcher )) }

/// The IDs of the documents at DOC_ADDRESSES whose skgrepo
/// SKGREPO_IS_VISIBLE accepts, read from the fast fields 'id' and
/// 'repo' rather than from the stored documents: a search can leave
/// out many more documents than it shows (the title-length threshold),
/// and loading each of them would cost more than the rest of the
/// search. A document without a 'repo' value is judged as of the
/// skgrepo "".
pub fn gnids_of_documents (
  searcher           : &Searcher,
  doc_addresses      : &[tantivy::DocAddress],
  skgrepo_is_visible : impl Fn (&SkgrepoName) -> bool,
) -> Result < HashSet<ID>, Box <dyn std::error::Error> > {
  let mut docs_by_segment : BTreeMap < u32, Vec<DocId> > = BTreeMap::new ();
  for address in doc_addresses {
    docs_by_segment . entry (address . segment_ord) . or_default ()
      . push (address . doc_id); }
  let mut gnids : HashSet<ID> = HashSet::new ();
  for (segment_ord, docs) in docs_by_segment {
    let fast_fields : &FastFieldReaders =
      searcher . segment_reader (segment_ord) . fast_fields ();
    let (Some (ids), Some (skgrepos)) : (Option<StrColumn>, Option<StrColumn>) =
      ( fast_fields . str ("id") ?, fast_fields . str ("repo") ? )
      else { return Err ( "The search index has no fast field 'id' or \
                           'repo'." . into () ); };
    let visible_skgrepo_ords : HashSet<u64> =
      visible_term_ords (&skgrepos, &skgrepo_is_visible) ?;
    let docs_without_skgrepo_are_visible : bool =
      skgrepo_is_visible ( &SkgrepoName::from ("") );
    let mut id_ords : Vec<u64> =
      docs . iter ()
      . filter ( |doc| match skgrepos . term_ords (**doc) . next () {
        Some (ord) => visible_skgrepo_ords . contains (&ord),
        None       => docs_without_skgrepo_are_visible, } )
      . filter_map ( |doc| ids . term_ords (*doc) . next () )
      . collect ();
    id_ords . sort_unstable ();
    id_ords . dedup ();
    ids . dictionary () . sorted_ords_to_term_cb (
      &id_ords,
      |bytes| { gnids . insert ( ID::from (
                  String::from_utf8_lossy (bytes) . into_owned () )); } ) ?; }
  Ok (gnids) }

/// The term ordinals of COLUMN whose terms, read as skgrepo names,
/// SKGREPO_IS_VISIBLE accepts. A column of skgrepos holds few terms,
/// so every one is read.
fn visible_term_ords (
  column             : &StrColumn,
  skgrepo_is_visible : &impl Fn (&SkgrepoName) -> bool,
) -> Result < HashSet<u64>, Box <dyn std::error::Error> > {
  let every_ord : Vec<u64> = ( 0 .. column . num_terms () as u64 ) . collect ();
  let mut visible : HashSet<u64> = HashSet::new ();
  let mut ord : u64 = 0;
  column . dictionary () . sorted_ords_to_term_cb (
    &every_ord,
    |bytes| {
      if skgrepo_is_visible ( &SkgrepoName::from (
           String::from_utf8_lossy (bytes) . as_ref () )) {
        visible . insert (ord); }
      ord += 1; } ) ?;
  Ok (visible) }

fn log_search (
  query_text : &str,
  opts       : &SearchOptions,
) {
  tracing::info! (
    query = query_text,
    regex = opts . regex,
    body = opts . body,
    operators = opts . operators,
    phrases = opts . phrases,
    "Finding matches." ); }

/// A searcher of the index as of its latest tantivy-commit.
fn reloaded_searcher (
  tantivy_index : &TantivyIndex,
) -> Result < Searcher, Box <dyn std::error::Error> > {
  // Tantivy index writes are tantivy-committed on a background worker (see
  // server/dbs/tantivy/background_writer.rs). The worker reloads the
  // shared reader after each tantivy-commit, but reloading again here, on the
  // reading thread immediately before we take a searcher, is what makes
  // read-your-writes deterministic: a caller that has
  // 'wait_for_tantivy_writes_idle'd first is then guaranteed to see every
  // tantivy-committed write. Without this, a search right after a save could
  // occasionally observe a stale reader.
  tantivy_index . reader . reload () ?;
  Ok ( tantivy_index . reader . searcher () ) }

/// CLAUSES, less every document no search may match, and, when OPTS
/// say so, the overPrivateText telescopes.
fn query_with_exclusions (
  tantivy_index : &TantivyIndex,
  opts          : &SearchOptions,
  clauses       : Vec<(Occur, Box<dyn Query>)>,
) -> Box<dyn Query> {
  let mut clauses : Vec<(Occur, Box<dyn Query>)> = clauses;
  clauses . push ((
    Occur::MustNot, no_search_matching_query (tantivy_index) ));
  if opts . exclude_overPrivateText_telescope {
    clauses . push ((
      Occur::MustNot, overPrivateText_telescope_query (tantivy_index) )); }
  Box::new ( BooleanQuery::new (clauses) ) }

/// Whether the current search index contains any telescope-coarse overPrivateText document.
/// This is used only for search preflight; it returns no matching IDs.
pub fn has_overPrivateText_telescope (
  tantivy_index : &TantivyIndex,
) -> Result<bool, Box<dyn std::error::Error>> {
  tantivy_index . reader . reload () ?;
  let searcher : Searcher = tantivy_index . reader . searcher ();
  let query : BooleanQuery = BooleanQuery::new (vec! [
    (Occur::Must, overPrivateText_telescope_query (tantivy_index)),
    (Occur::MustNot, no_search_matching_query (tantivy_index)),
  ]);
  let matches = searcher . search (
    &query,
    &TopDocs::with_limit (1) . order_by_score () ) ?;
  Ok (! matches . is_empty ())
}

fn overPrivateText_telescope_query (
  tantivy_index : &TantivyIndex,
) -> Box<dyn Query> {
  Box::new ( TermQuery::new (
    Term::from_field_text (
      tantivy_index . overPrivateText_telescope_field, "true" ),
    schema::IndexRecordOption::Basic ) )
}

fn no_search_matching_query (
  tantivy_index : &TantivyIndex,
) -> Box<dyn Query> {
  Box::new ( TermQuery::new (
    Term::from_field_text (
      tantivy_index . no_search_matching_field, "true" ),
    schema::IndexRecordOption::Basic ) )
}

fn build_parser_query (
  tantivy_index : &TantivyIndex,
  query_text    : &str,
  operators     : bool,
  body          : bool,
  and_between_words : bool,
) -> Result < Box < dyn Query >, Box < dyn std::error::Error >> {
  let preprocessed : String =
    if operators { escape_tantivy_intra_word ( query_text ) }
    else         { escape_tantivy_literal    ( query_text ) };
  let fields : Vec<schema::Field> =
    searched_fields (tantivy_index, body);
  let mut query_parser : QueryParser =
    QueryParser::for_index ( &tantivy_index . index, fields );
  if and_between_words { query_parser . set_conjunction_by_default (); }
  Ok ( query_parser . parse_query ( &preprocessed ) ? ) }

/// The fields a search reads: titles and aliases, and with BODY,
/// bodies.
fn searched_fields (
  tantivy_index : &TantivyIndex,
  body          : bool,
) -> Vec<schema::Field> {
  if body {
    vec! [ tantivy_index . title_or_alias_field,
           tantivy_index . body_field ]
  } else {
    vec! [ tantivy_index . title_or_alias_field ] }}

/// The query of QUERY_TEXT with each quoted group ('query_tokens') a
/// phrase and every other word read as the literal search reads it
/// ('PieceReading', 'Literal'): with OPERATORS, combined by skg's
/// operator grammar ('parse_regex_operator_query'), an error when
/// that cannot read it; else each token alone, OR between them, the
/// operators words like any other ('expression_of_tokens_alone').
fn build_literal_query_with_phrases (
  tantivy_index : &TantivyIndex,
  query_text    : &str,
  body          : bool,
  operators     : bool,
  and_between_words : bool,
) -> Result < Box < dyn Query >, Box < dyn std::error::Error >> {
  let expr : RegexOpExpr =
    if operators { parse_operator_query (query_text, and_between_words) ? }
    else if and_between_words { RegexOpExpr::And (
      match expression_of_tokens_alone (query_text) {
        RegexOpExpr::Or (tokens) => tokens, other => vec! [other], } ) }
    else { expression_of_tokens_alone (query_text) };
  regex_op_expr_to_query (
    &expr, &tantivy_index . index, &searched_fields (tantivy_index, body),
    PieceReading::Literal ) }

/// QUERY_TEXT's tokens ('query_tokens') each alone, OR between them:
/// a word is a piece, operator or not, and a quoted group a phrase,
/// its prefix ignored, as the literal search ignores a sign.
pub(crate) fn expression_of_tokens_alone (
  query_text : &str,
) -> RegexOpExpr {
  RegexOpExpr::Or (
    query_tokens (query_text) . into_iter ()
      . map ( |token| match token {
        QueryToken::Word (word) => RegexOpExpr::Piece ( word . to_string () ),
        QueryToken::Phrase { text, .. } =>
          RegexOpExpr::Phrase ( text . to_string () ), } )
      . collect () ) }

/// The query of PHRASE as one phrase, literally: the tokens each
/// field's tokenizer makes of it (so case, and every character not a
/// letter or digit, count as they do in the literal search), adjacent
/// and in order, in any of FIELDS. One token is a term query; none, a
/// query that matches nothing. Built here, not by the QueryParser, so
/// that no character of PHRASE is syntax.
fn phrase_query (
  index  : &tantivy::Index,
  phrase : &str,
  fields : &[schema::Field],
) -> Result < Box < dyn Query >, Box < dyn std::error::Error >> {
  let mut per_field : Vec<(Occur, Box<dyn Query>)> = Vec::new ();
  for field in fields {
    let mut tokenizer : TextAnalyzer =
      index . tokenizer_for_field (*field) ?;
    let mut terms : Vec<(usize, Term)> = Vec::new ();
    tokenizer . token_stream (phrase) . process ( &mut |token| {
      terms . push (( token . position,
                      Term::from_field_text (*field, &token . text) )); } );
    let query : Box<dyn Query> = match terms . len () {
      0 => Box::new (EmptyQuery),
      1 => Box::new ( TermQuery::new (
             terms . pop () . unwrap () . 1,
             schema::IndexRecordOption::WithFreqs )),
      _ => Box::new ( PhraseQuery::new_with_offset (terms) ), };
    per_field . push (( Occur::Should, query )); }
  Ok ( if per_field . len () == 1 { per_field . pop () . unwrap () . 1 }
       else { Box::new ( BooleanQuery::new (per_field) ) } ) }

/// Tantivy's default tokenizer, which titles and bodies use, splits
/// at every character that is not a letter or digit and lowercases
/// what is left, so no stored token contains a space. A regex pattern
/// spanning spaces could therefore never match. We split on whitespace
/// and treat each piece as its own RegexQuery, which ignores case
/// ('case_insensitive_regex_query').
///
/// With operators=false, pieces are SHOULD-combined (OR) — mirroring
/// the OR-between-words default of the parser path.
///
/// With operators=true, the pattern is parsed as a boolean
/// expression over the pieces ('parse_regex_operator_query'):
/// AND / OR / NOT with conventional precedence, +foo / -foo
/// prefixes, and grouping via parens that stand alone between
/// whitespace (the API doc's "Text search"), each quoted group a
/// phrase ('query_tokens').
fn build_regex_query (
  tantivy_index : &TantivyIndex,
  pattern       : &str,
  body          : bool,
  operators     : bool,
  and_between_words : bool,
) -> Result < Box < dyn Query >, Box < dyn std::error::Error >> {
  let fields : Vec<schema::Field> =
    searched_fields (tantivy_index, body);
  if operators {
    let expr : RegexOpExpr =
      parse_operator_query (pattern, and_between_words) ?;
    return regex_op_expr_to_query (
      &expr, &tantivy_index . index, &fields, PieceReading::Regex ); }
  let pieces : Vec<String> =
    pattern . split_whitespace ()
    . map (str::to_string)
    . collect ();
  // Fall back to the raw pattern if splitting yielded nothing (an
  // all-whitespace pattern). Tantivy will then surface whatever
  // error it emits for that input.
  let effective : Vec<String> =
    if pieces . is_empty () { vec! [ pattern . to_string () ] }
    else { pieces };
  let mut clauses : Vec<(Occur, Box<dyn Query>)> =
    Vec::with_capacity ( effective . len () );
  for piece in &effective {
    clauses . push (
      ( if and_between_words { Occur::Must } else { Occur::Should },
        regex_piece_query (piece, &fields) ? )); }
  if clauses . len () == 1 {
    let (_, q) : (Occur, Box<dyn Query>) =
      clauses . pop () . unwrap ();
    return Ok (q); }
  Ok ( Box::new ( BooleanQuery::new (clauses) ) ) }

/// How a piece of an operator expression ('RegexOpExpr') is searched:
/// as a regex ignoring case ('regex_piece_query'), or as the literal
/// search reads a word ('phrase_query': its tokens, adjacent).
#[derive (Clone, Copy, Debug, PartialEq)]
pub(crate) enum PieceReading { Regex, Literal }

/// Whether EXPR is a piece or phrase in which no field's tokenizer
/// finds a token ("&", "-", ".*" read literally): it would match
/// nothing, so an And group leaves it out rather than match nothing.
fn holds_no_token (
  index  : &tantivy::Index,
  expr   : &RegexOpExpr,
  fields : &[schema::Field],
) -> Result < bool, Box < dyn std::error::Error >> {
  let text : &str = match expr {
    RegexOpExpr::Piece (text) | RegexOpExpr::Phrase (text) => text,
    _ => return Ok (false), };
  for field in fields {
    let mut tokenizer : TextAnalyzer = index . tokenizer_for_field (*field) ?;
    let mut found : bool = false;
    tokenizer . token_stream (text) . process ( &mut |_| { found = true; } );
    if found { return Ok (false); } }
  Ok (true) }

/// Turn a parsed operator expression into a Tantivy query, each piece
/// read as READING says, each phrase a phrase ('phrase_query').
/// - An Or group SHOULD-combines its positive children; an And group
///   MUST-combines them. In either group, a Not child contributes a
///   MUST_NOT clause and a Must child ('+piece') a MUST clause.
/// - A group holding only exclusions matches nothing (Tantivy needs
///   a positive clause), same as the pre-grouping behavior of a
///   lone 'NOT x'.
fn regex_op_expr_to_query (
  expr    : &RegexOpExpr,
  index   : &tantivy::Index,
  fields  : &[schema::Field],
  reading : PieceReading,
) -> Result < Box < dyn Query >, Box < dyn std::error::Error >> {
  let group_clauses =
    | children : &[RegexOpExpr], positive : Occur |
    -> Result < Vec<(Occur, Box<dyn Query>)>,
                Box < dyn std::error::Error >> {
      let mut clauses : Vec<(Occur, Box<dyn Query>)> =
        Vec::with_capacity ( children . len () );
      for child in children {
        if positive == Occur::Must && reading == PieceReading::Literal
          && holds_no_token (index, child, fields) ? { continue; }
        clauses . push ( match child {
          RegexOpExpr::Not (inner) =>
            ( Occur::MustNot,
              regex_op_expr_to_query (inner, index, fields, reading) ? ),
          RegexOpExpr::Must (inner) =>
            ( Occur::Must,
              regex_op_expr_to_query (inner, index, fields, reading) ? ),
          other =>
            ( positive,
              regex_op_expr_to_query (other, index, fields, reading) ? ), } ); }
      Ok (clauses) };
  match expr {
    RegexOpExpr::Piece (pat) => match reading {
      PieceReading::Regex   => regex_piece_query (pat, fields),
      PieceReading::Literal => phrase_query (index, pat, fields), },
    RegexOpExpr::Phrase (phrase) =>
      phrase_query (index, phrase, fields),
    RegexOpExpr::Or (children) =>
      Ok ( Box::new ( BooleanQuery::new (
        group_clauses (children, Occur::Should) ? ))),
    RegexOpExpr::And (children) =>
      Ok ( Box::new ( BooleanQuery::new (
        group_clauses (children, Occur::Must) ? ))),
    RegexOpExpr::Not (inner) =>
      // Reachable only as the whole query (groups intercept their
      // Not children above): a bare exclusion matches nothing.
      Ok ( Box::new ( BooleanQuery::new ( vec! [
        ( Occur::MustNot,
          regex_op_expr_to_query (inner, index, fields, reading) ? ) ] ))),
    RegexOpExpr::Must (inner) =>
      regex_op_expr_to_query (inner, index, fields, reading), } }

/// One whitespace-delimited regex piece, matched against every
/// searched field (SHOULD across fields: a hit in any field counts).
fn regex_piece_query (
  piece  : &str,
  fields : &[schema::Field],
) -> Result < Box < dyn Query >, Box < dyn std::error::Error >> {
  let mut per_field : Vec<(Occur, Box<dyn Query>)> =
    Vec::with_capacity ( fields . len () );
  for field in fields {
    let rq : RegexQuery =
      case_insensitive_regex_query (piece, *field) ?;
    per_field . push (
      ( Occur::Should,
        Box::new (rq) as Box<dyn Query> )); }
  Ok ( if per_field . len () == 1 {
         per_field . pop () . unwrap () . 1
       } else {
         Box::new ( BooleanQuery::new (per_field) ) } ) }

/// A RegexQuery for PATTERN on FIELD that ignores case, so that a
/// pattern typed with capitals matches the index's lowercased tokens
/// as its lowercase form would. Tantivy's regex engine ('tantivy_fst',
/// parsing with 'regex-syntax') honours the inline flag '(?i)', which
/// case-folds literals and classes alike after parsing, so escapes
/// ('\S', '\x41', '\p{Lu}') keep their meaning: '[A-Z]+' then matches
/// "abc", and '\p{Lu}' any cased letter. A pattern can still opt out
/// with '(?-i)'. When the flagged pattern is refused, the error is
/// the one PATTERN itself gets, so it quotes what the user typed;
/// only if PATTERN alone is accepted (the case-folded automaton grew
/// too big) is the flagged pattern's error returned.
pub(super) fn case_insensitive_regex_query (
  pattern : &str,
  field   : schema::Field,
) -> Result < RegexQuery, Box < dyn std::error::Error >> {
  match RegexQuery::from_pattern ( &format! ("(?i){}", pattern), field ) {
    Ok (query) => Ok (query),
    Err (flagged_error) =>
      Err ( match RegexQuery::from_pattern (pattern, field) {
        Err (own_error) => own_error . into (),
        Ok (_)          => flagged_error . into (), } ), }}

/// The parsed shape of an operator query. Pieces are words between
/// whitespace and quoted groups, read as regex patterns or literally
/// ('PieceReading'); a phrase is what a quoted group encloses
/// ('query_tokens'). 'Must' wraps a '+piece' or '+"phrase"'; 'Not'
/// wraps a NOT operand, a '-piece' or a '-"phrase"'.
#[derive (Clone, Debug, PartialEq)]
pub(crate) enum RegexOpExpr {
  Or     (Vec<RegexOpExpr>),
  And    (Vec<RegexOpExpr>),
  Not    (Box<RegexOpExpr>),
  Must   (Box<RegexOpExpr>),
  Piece  (String),
  Phrase (String),
}

/// Parse an operator query (the API doc's "Text search"). The text is
/// split into words and quoted groups ('query_tokens'); the grammar,
/// in conventional precedence (NOT binds tightest, then AND, then OR;
/// bare adjacency is OR):
///
///   or      := and ( 'OR'? and )*
///   and     := not ( 'AND' not )*
///   not     := 'NOT' not | primary
///   primary := '(' or ')' | piece | phrase
///
/// A paren is a grouping token only when it is a word alone, between
/// whitespace or quoted groups; attached to a pattern it is ordinary
/// (Rust-flavor) regex syntax inside that piece, so '(cat|dog).*'
/// still works, while '("love and happiness")' groups a phrase.
/// '+piece' / '-piece' (and '+"phrase"' / '-"phrase"') force that
/// operand to MUST / MUST_NOT within its group. Nothing inside a
/// phrase is syntax. Double negation cancels. Malformed operator
/// syntax (an unbalanced lone paren, a dangling keyword, an empty
/// query) is a loud error, never silently reinterpreted.
pub(crate) fn parse_regex_operator_query (
  pattern : &str,
) -> Result < RegexOpExpr, String > {
  parse_operator_query (pattern, false) }

/// 'parse_regex_operator_query', bare adjacency read as AND when
/// AND_BETWEEN_WORDS ('SearchOptions'), binding as AND does:
/// "heron egret OR stork" is (heron AND egret) OR stork.
pub(crate) fn parse_operator_query (
  pattern           : &str,
  and_between_words : bool,
) -> Result < RegexOpExpr, String > {
  let tokens : Vec<QueryToken> =
    query_tokens (pattern);
  let mut pos : usize = 0;
  let expr : RegexOpExpr =
    parse_or_expr (&tokens, &mut pos, and_between_words) ?;
  if pos < tokens . len () {
    // parse_or_expr only stops early at a ')' it did not open.
    return Err ( "operator syntax: unmatched ')'. A paren alone \
                  between spaces groups operators; to use ')' inside \
                  a regex, attach it to its pattern." . to_string () ); }
  Ok (expr) }

/// The word at POS of TOKENS, if a word is there.
fn word_at<'a> (
  tokens : &[QueryToken<'a>],
  pos    : usize,
) -> Option<&'a str> {
  match tokens . get (pos) {
    Some (QueryToken::Word (word)) => Some (word),
    _ => None, }}

fn parse_or_expr (
  tokens : &[QueryToken],
  pos    : &mut usize,
  and_between_words : bool,
) -> Result < RegexOpExpr, String > {
  let mut operands : Vec<RegexOpExpr> =
    vec! [ parse_and_expr (tokens, pos, and_between_words) ? ];
  loop {
    if *pos >= tokens . len () { break; }
    match word_at (tokens, *pos) {
      Some (")") => break, // the enclosing parse_primary consumes it
      Some ("OR") => {
        *pos += 1;
        operands . push ( parse_and_expr (tokens, pos, and_between_words) ? ); }
      _ => {
        // bare adjacency is OR (as AND, 'parse_and_expr' took it)
        operands . push ( parse_and_expr (tokens, pos, and_between_words) ? ); }} }
  Ok ( if operands . len () == 1 { operands . pop () . unwrap () }
       else { RegexOpExpr::Or (operands) } ) }

fn parse_and_expr (
  tokens : &[QueryToken],
  pos    : &mut usize,
  and_between_words : bool,
) -> Result < RegexOpExpr, String > {
  let mut operands : Vec<RegexOpExpr> =
    vec! [ parse_not_expr (tokens, pos, and_between_words) ? ];
  loop {
    match word_at (tokens, *pos) {
      Some ("AND") => {
        *pos += 1;
        operands . push ( parse_not_expr (tokens, pos, and_between_words) ? ); }
      Some ("OR") | Some (")") => break,
      _ if and_between_words && *pos < tokens . len () =>
        operands . push ( parse_not_expr (tokens, pos, and_between_words) ? ),
      _ => break, }}
  Ok ( if operands . len () == 1 { operands . pop () . unwrap () }
       else { RegexOpExpr::And (operands) } ) }

fn parse_not_expr (
  tokens : &[QueryToken],
  pos    : &mut usize,
  and_between_words : bool,
) -> Result < RegexOpExpr, String > {
  if word_at (tokens, *pos) == Some ("NOT") {
    *pos += 1;
    let inner : RegexOpExpr =
      parse_not_expr (tokens, pos, and_between_words) ?;
    Ok ( match inner {
      RegexOpExpr::Not (x) => *x, // double negation cancels
      other => RegexOpExpr::Not ( Box::new (other) ), } )
  } else {
    parse_primary_expr (tokens, pos, and_between_words) }}

fn parse_primary_expr (
  tokens : &[QueryToken],
  pos    : &mut usize,
  and_between_words : bool,
) -> Result < RegexOpExpr, String > {
  let Some (token) : Option<QueryToken> = tokens . get (*pos) . copied ()
    else { return Err ( "operator syntax: expected a pattern, found the \
                         end of the query." . to_string () ); };
  let tok : &str = match token {
    QueryToken::Phrase { prefix, text } => {
      *pos += 1;
      let phrase : RegexOpExpr = RegexOpExpr::Phrase ( text . to_string () );
      return Ok ( match prefix {
        Some ('+') => RegexOpExpr::Must ( Box::new (phrase) ),
        Some ('-') => RegexOpExpr::Not ( Box::new (phrase) ),
        _          => phrase, } ); },
    QueryToken::Word (word) => word, };
  match tok {
    "(" => {
      *pos += 1;
      let inner : RegexOpExpr =
        parse_or_expr (tokens, pos, and_between_words) ?;
      if word_at (tokens, *pos) == Some (")") {
        *pos += 1;
        Ok (inner)
      } else {
        Err ( "operator syntax: unclosed '('. A paren alone between \
               spaces groups operators; to use '(' inside a regex, \
               attach it to its pattern." . to_string () ) }}
    ")" =>
      Err ( "operator syntax: expected a pattern, found ')'."
            . to_string () ),
    "AND" | "OR" =>
      Err ( format! (
        "operator syntax: '{}' needs a pattern on each side.", tok )),
    _ => {
      *pos += 1;
      if let Some (rest) = tok . strip_prefix ('+') {
        if rest . is_empty () {
          Err ( "operator syntax: '+' needs a pattern attached."
                . to_string () )
        } else {
          Ok ( RegexOpExpr::Must ( Box::new (
            RegexOpExpr::Piece ( rest . to_string () )))) }
      } else if let Some (rest) = tok . strip_prefix ('-') {
        if rest . is_empty () {
          Err ( "operator syntax: '-' needs a pattern attached."
                . to_string () )
        } else {
          Ok ( RegexOpExpr::Not ( Box::new (
            RegexOpExpr::Piece ( rest . to_string () )))) }
      } else {
        Ok ( RegexOpExpr::Piece ( tok . to_string () )) }} }}

#[cfg(test)]
#[path = "../../../tests/unit/regex_case.rs"]
mod tests;
