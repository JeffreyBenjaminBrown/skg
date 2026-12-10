//! Completing a node's title as it is typed ('docs/COMMANDS.org',
//! "C-c f RET"). An alias counts as a title everywhere here: it is
//! offered, completed and matched exactly as a title is, and names
//! its node. A title is offered for the typed text when the text
//! stands in it starting where one of its words starts: so the text
//! extends rightward within a word ("lo" offers "love") and in both
//! directions across words ("love" offers "justice & love"), never
//! leftward within a word ("as" does not offer "nmas"). It is offered
//! too when each typed word begins a different word of the title, in
//! any order, other words between or not ("skg- re" and "re skg-"
//! both offer "skg-system: the README"). Case is ignored. Titles of more than
//! 'MAX_COMPLETED_TITLE_WORDS' whitespace-separated words are never
//! offered, though typing one whole still finds its node.
//!
//! The completion ('complete_title') extends the text by what every
//! offered title continues it with, the mandatory extension, when the
//! text stands whole in each; when its words stand apart or out of
//! order, it extends only to the one title offered, if just one is. It lists the titles
//! offered, other than the completed text itself, and names the nodes
//! whose title the completed text is.
//!
//! The titles come from the search index ('title_entries'), each
//! node's primary title and aliases with links reduced to their labels,
//! leaving out nodes that must not match a search, and those the
//! skgrepo restriction keeps out, and under a restriction, the
//! overPrivateText telescopes, as a search does before the user lets
//! it reveal them. They are read once per generation of the index.

use crate::dbs::tantivy::{bool_field_eq_true, string_field};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::{ID, SkgrepoName, TantivyIndex};

use std::sync::{Arc, Mutex};
use tantivy::collector::DocSetCollector;
use tantivy::{Searcher, TantivyDocument};

/// Titles longer than this many words are never offered.
pub const MAX_COMPLETED_TITLE_WORDS : usize = 5;

/// At most this many titles are listed.
pub const MAX_LISTED_TITLES : usize = 100;

/// One node's title or alias, as completion reads it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TitleEntry {
  pub gnid                    : ID,
  pub title                   : String,
  pub skgrepo                 : SkgrepoName,
  pub overPrivateText_telescope : bool,
}

/// What a completion found.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TitleCompletion {
  /// The typed text and its mandatory extension.
  pub completed      : String,
  /// The nodes whose title or an alias is 'completed', case ignored,
  /// each once.
  pub exact_gnids    : Vec<ID>,
  /// The first such title or alias, as it is spelled.
  pub exact_title    : Option<String>,
  /// The titles offered other than 'completed', at most
  /// 'MAX_LISTED_TITLES': first those the text begins, then those it
  /// stands later in, then those its words begin apart or out of
  /// order, each group shortest first.
  pub listed         : Vec<String>,
  /// How many titles other than 'completed' are offered, listed or not.
  pub offered_count  : usize,
  /// The nodes behind 'listed', each once, in its order, at most
  /// 'MAX_LISTED_TITLES': a title several nodes have stands once in
  /// 'listed' and once per node here, so that a client choosing from
  /// a menu goes to the node chosen.
  pub listed_nodes   : Vec<ListedNode>,
}

/// A node offered, by the title or alias it was offered by.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ListedNode {
  pub title   : String,
  pub gnid    : ID,
  pub skgrepo : SkgrepoName,
}

/// Complete 'text' over 'entries'. Without 'extend', 'completed' is
/// 'text' itself.
pub fn complete_title (
  entries : &[TitleEntry],
  text    : &str,
  extend  : bool,
) -> TitleCompletion {
  let typed : Vec<char> = text . chars () . collect ();
  let typed_lower : Vec<char> = lowered (&typed);
  // (how the text stands in it, title, its entry); 'Placement' orders the groups.
  let mut offered : Vec<(Placement, Vec<char>, &TitleEntry)> = Vec::new ();
  let mut continuations : Vec<Vec<char>> = Vec::new ();
  if ! text . trim () . is_empty () {
    for entry in entries {
      if entry . title . split_whitespace () . count () > MAX_COMPLETED_TITLE_WORDS {
        continue; }
      let title : Vec<char> = entry . title . chars () . collect ();
      let title_lower : Vec<char> = lowered (&title);
      let starts : Vec<usize> = word_aligned_starts (&title_lower, &typed_lower);
      if starts . is_empty () {
        if words_begin_words (&title_lower, &typed_lower) {
          offered . push ( (Placement::WordsApart, title, entry) ); }
        continue; }
      for start in &starts {
        continuations . push ( title [ start + typed . len () .. ] . to_vec () ); }
      offered . push ( ( if starts [0] == 0 { Placement::Begins }
                         else { Placement::Later },
                         title, entry ) ); }}
  let extension : Vec<char> =
    if ! extend { Vec::new () }
    else if offered . iter () . all ( |(placement, _, _)| *placement != Placement::WordsApart ) {
      common_prefix (&continuations) }
    else { Vec::new () };
  let sole_title : Option<String> = {
    let mut distinct : Vec<Vec<char>> =
      offered . iter () . map ( |(_, title, _)| lowered (title) ) . collect ();
    distinct . sort ();
    distinct . dedup ();
    if extend && distinct . len () == 1
       && offered . iter () . any ( |(placement, _, _)| *placement == Placement::WordsApart )
    { offered . first () . map ( |(_, title, _)| title . iter () . collect () ) }
    else { None } };
  let completed : String = sole_title . unwrap_or_else ( ||
    typed . iter () . chain (extension . iter ()) . collect () );
  let completed_lower : Vec<char> = lowered ( &completed . chars () . collect::<Vec<char>> () );
  let exact : Vec<&TitleEntry> = entries . iter ()
    . filter ( |entry| ! completed . trim () . is_empty ()
               && lowered ( &entry . title . chars () . collect::<Vec<char>> () )
                  == completed_lower )
    . collect ();
  let mut exact_gnids : Vec<ID> = Vec::new ();
  for entry in &exact {
    if ! exact_gnids . contains (&entry . gnid) {
      exact_gnids . push ( entry . gnid . clone () ); }}
  let exact_title : Option<String> = exact . first () . map ( |entry| entry . title . clone () );
  let mut others : Vec<(Placement, Vec<char>, &TitleEntry)> = offered . into_iter ()
    . filter ( |(_, title, _)| lowered (title) != completed_lower )
    . collect ();
  others . sort_by ( |(a_placement, a, a_entry), (b_placement, b, b_entry)|
    a_placement . cmp (b_placement)
      . then ( a . len () . cmp (&b . len ()) )
      . then ( lowered (a) . cmp (&lowered (b)) )
      . then ( a . cmp (b) )
      . then ( a_entry . skgrepo . 0 . cmp (&b_entry . skgrepo . 0) )
      . then ( a_entry . gnid . 0 . cmp (&b_entry . gnid . 0) ));
  let mut listed_nodes : Vec<ListedNode> = Vec::new ();
  for (_, title, entry) in &others {
    if listed_nodes . len () == MAX_LISTED_TITLES { break; }
    if listed_nodes . iter () . any ( |node| node . gnid == entry . gnid ) { continue; }
    listed_nodes . push ( ListedNode { title   : title . iter () . collect (),
                                       gnid    : entry . gnid . clone (),
                                       skgrepo : entry . skgrepo . clone () } ); }
  let mut titles : Vec<Vec<char>> =
    others . into_iter () . map ( |(_, title, _)| title ) . collect ();
  titles . dedup ();
  let offered_count : usize = titles . len ();
  let listed : Vec<String> = titles . into_iter ()
    . take (MAX_LISTED_TITLES)
    . map ( |title| title . into_iter () . collect () )
    . collect ();
  TitleCompletion { completed, exact_gnids, exact_title, listed, offered_count, listed_nodes } }

/// How the typed text stands in an offered title, the order the
/// titles are listed in.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Placement {
  /// The title begins with it.
  Begins,
  /// It stands whole later in the title, from a word's start.
  Later,
  /// Each of its words begins a different word of the title, in any
  /// order, other words between or not.
  WordsApart,
}

/// Whether each word of 'typed' begins a different word of 'title',
/// both lowered, in any order. The first title word a typed word can
/// begin is not always the one to give it ("a ab" in "ab a": "a" must
/// leave "ab" to "ab"), so the pairing is searched for; a title has
/// at most 'MAX_COMPLETED_TITLE_WORDS' words, so the search is small.
fn words_begin_words (
  title : &[char],
  typed : &[char],
) -> bool {
  let title_text : String = title . iter () . collect ();
  let typed_text : String = typed . iter () . collect ();
  let title_words : Vec<&str> = title_text . split_whitespace () . collect ();
  let typed_words : Vec<&str> = typed_text . split_whitespace () . collect ();
  let mut taken : Vec<bool> = vec! [false; title_words . len ()];
  ! typed_words . is_empty ()
    && typed_words . len () <= title_words . len ()
    && pair_words (&typed_words, &title_words, &mut taken) }

/// Whether each of 'typed' can begin a title word not yet 'taken',
/// each a different one.
fn pair_words (
  typed : &[&str],
  title : &[&str],
  taken : &mut Vec<bool>,
) -> bool {
  let Some ((word, rest)) = typed . split_first () else { return true; };
  for i in 0 .. title . len () {
    if ! taken [i] && title [i] . starts_with (word) {
      taken [i] = true;
      if pair_words (rest, title, taken) { return true; }
      taken [i] = false; }}
  false }

/// Where 'typed' stands in 'title', both lowered, starting where a
/// word of 'title' starts.
fn word_aligned_starts (
  title : &[char],
  typed : &[char],
) -> Vec<usize> {
  if typed . is_empty () || typed . len () > title . len () { return Vec::new (); }
  ( 0 ..= title . len () - typed . len () )
    . filter ( |&start| start == 0 || title [start - 1] . is_whitespace () )
    . filter ( |&start| ! title [start] . is_whitespace () )
    . filter ( |&start| title [ start .. start + typed . len () ] == *typed )
    . collect () }

/// The longest prefix every one of 'texts' shares, case ignored,
/// spelled as the first spells it. Empty when 'texts' is.
fn common_prefix (
  texts : &[Vec<char>],
) -> Vec<char> {
  let Some (first) = texts . first () else { return Vec::new (); };
  let mut length : usize = first . len ();
  for text in &texts [1..] {
    length = length . min (
      first . iter () . zip (text . iter ())
        . take_while ( |(a, b)| lower_char (**a) == lower_char (**b) )
        . count () ); }
  first [ .. length ] . to_vec () }

fn lowered (
  chars : &[char],
) -> Vec<char> {
  chars . iter () . map ( |c| lower_char (*c) ) . collect () }

/// One char lowered to one char, so that positions agree.
fn lower_char (
  c : char,
) -> char {
  c . to_lowercase () . next () . unwrap_or (c) }

/// The titles completion offers from, as the skgrepo restriction
/// shows them.
pub fn title_entries (
  tantivy_index : &TantivyIndex,
  restriction   : &SkgrepoRestriction,
) -> Vec<TitleEntry> {
  all_title_entries (tantivy_index) . iter ()
    . filter ( |entry| ! SkgrepoRestriction::node_is_restricted (
                           restriction, &entry . skgrepo ))
    . filter ( |entry| restriction . is_unrestricted ()
                       || ! entry . overPrivateText_telescope )
    . cloned ()
    . collect () }

/// Read the titles again, in a thread of their own, after a commit
/// changed the index ('tantivy_commit_with_status'), so the next TAB
/// finds them read.
pub fn refresh_titles_in_background (
  tantivy_index : &TantivyIndex,
) {
  let tantivy_index : TantivyIndex = tantivy_index . clone ();
  std::thread::spawn ( move || { all_title_entries (&tantivy_index); } ); }

/// Every title and alias the index holds that may match a search, read
/// once per generation of the index. The searcher is taken under the
/// lock, so a refresh that waited for it never replaces newer titles
/// with older ones.
fn all_title_entries (
  tantivy_index : &TantivyIndex,
) -> Arc<Vec<TitleEntry>> {
  static CACHE : Mutex<Option<((usize, u64), Arc<Vec<TitleEntry>>)>> =
    Mutex::new (None);
  let mut cache = CACHE . lock () . unwrap_or_else ( |poisoned| poisoned . into_inner () );
  let searcher : Searcher = tantivy_index . reader . searcher ();
  let key : (usize, u64) = ( Arc::as_ptr (&tantivy_index . index) as usize,
                             searcher . generation () . generation_id () );
  if let Some ((cached_key, entries)) = cache . as_ref () {
    if *cached_key == key { return entries . clone (); }}
  let entries : Arc<Vec<TitleEntry>> =
    Arc::new ( read_title_entries (tantivy_index, &searcher) );
  *cache = Some ((key, entries . clone ()));
  entries }

fn read_title_entries (
  tantivy_index : &TantivyIndex,
  searcher      : &Searcher,
) -> Vec<TitleEntry> {
  // Every document of a title or an alias: each has a 'title_or_alias'.
  let query : tantivy::query::AllQuery = tantivy::query::AllQuery;
  let addresses = match searcher . search (&query, &DocSetCollector) {
    Ok (addresses) => addresses,
    Err (e) => {
      tracing::warn! ("title completion could not read the index: {}", e);
      return Vec::new (); }};
  let mut entries : Vec<TitleEntry> = addresses . into_iter ()
    . filter_map ( |address| searcher . doc::<TantivyDocument> (address) . ok () )
    . filter ( |doc| ! bool_field_eq_true (doc, tantivy_index . no_search_matching_field) )
    . filter_map ( |doc| Some ( TitleEntry {
        gnid    : ID::new ( &string_field (&doc, tantivy_index . id_field) ? ),
        title   : string_field (&doc, tantivy_index . title_or_alias_field)
                  . filter ( |title| ! title . trim () . is_empty () ) ?,
        skgrepo : SkgrepoName::from ( string_field (
                    &doc, tantivy_index . skgrepo_field ) . unwrap_or_default () . as_str () ),
        overPrivateText_telescope : bool_field_eq_true (
          &doc, tantivy_index . overPrivateText_telescope_field ), }))
    . collect ();
  entries . sort_by ( |a, b| a . gnid . 0 . cmp (&b . gnid . 0) );
  entries }

#[cfg(test)]
#[path = "../tests/unit/title_completion.rs"]
mod tests;
