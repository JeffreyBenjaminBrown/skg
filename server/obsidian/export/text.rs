//! A title's or a body's text as Markdown: links as wikilinks,
//! code copied, Org markup converted where it reads back exactly
//! ('render_text_guarded'), and the targets a link points to.

use super::{Addresses, Home, ObsidianExportReport};
use crate::export_org::BROKEN_LINK_SINK_ID;
use crate::obsidian::dialect::*;
use crate::obsidian::org_markup::{self, MarkupTally, Span, WHY_GUARD};
use crate::obsidian::read_text::unrender_text;
use crate::types::links::links_with_ranges_from_text;
use crate::types::misc::ID;

use std::collections::BTreeSet;
use std::ops::Range;

/// How the links of one text were written.
#[derive(Default)]
pub(super) struct LinkCounts {
  links              : usize,
  links_outside      : usize,
  links_left_as_text : usize,
}

impl LinkCounts {
  pub(super) fn add_to (
    &self,
    report : &mut ObsidianExportReport,
  ) {
    report . links              += self . links;
    report . links_outside      += self . links_outside;
    report . links_left_as_text += self . links_left_as_text; }
}

/// 'text' rendered with its Org markup converted, if that reads back
/// exactly, else without; None if neither does.
pub(super) fn render_text_guarded (
  text      : &str,
  is_title  : bool,
  addresses : &Addresses,
) -> Option<(String, LinkCounts, MarkupTally)> {
  let reads_back = |rendered : &str| -> bool {
    unrender_for_check (rendered, addresses) . as_deref () == Some (text) };
  let (rendered, counts, tally) = render_text (text, is_title, true, addresses);
  if reads_back (&rendered) { return Some ((rendered, counts, tally)); }
  let (rendered, counts, mut plain_tally) = render_text (text, is_title, false, addresses);
  if ! reads_back (&rendered) { return None; }
  plain_tally . declined = tally . declined . into_iter ()
    . chain ( (! tally . converted . is_empty ()) . then_some (WHY_GUARD) )
    . collect::<BTreeSet<&'static str>> ();
  Some ((rendered, counts, plain_tally)) }

/// 'text' (a title, or a body) as Markdown: each link the graph counts
/// becomes a wikilink, the text's own code fences and code spans are
/// copied, Org markup becomes Markdown if 'convert'
/// ('org_markup.rs'), and everything else is escaped.
pub(super) fn render_text (
  text      : &str,
  is_title  : bool,
  convert   : bool,
  addresses : &Addresses,
) -> (String, LinkCounts, MarkupTally) {
  let mut counts : LinkCounts = LinkCounts::default ();
  let mut tally : MarkupTally = MarkupTally::default ();
  let mut spans : Vec<(Range<usize>, Span)> =
    if is_title { Vec::new () }
    else { org_markup::block_spans (text, convert, &mut tally) };
  let ranges_of = |spans : &[(Range<usize>, Span)]| -> Vec<Range<usize>> {
    spans . iter () . map ( |(range, _)| range . clone () ) . collect () };
  let blocks : Vec<Range<usize>> = ranges_of (&spans);
  for (range, link) in links_with_ranges_from_text (text) {
    let in_a_block : bool = blocks . iter ()
      . any ( |block| block . start < range . end && range . start < block . end );
    if in_a_block { continue; } // code, not a link
    match wikilink_for (&link . gnid, &link . label, addresses) {
      Some ((wikilink, is_outside)) => {
        counts . links += 1;
        if is_outside { counts . links_outside += 1; }
        spans . push ((range, Span::Written (wikilink))); },
      None => counts . links_left_as_text += 1, }}
  if convert {
    let taken : Vec<Range<usize>> = ranges_of (&spans);
    spans . extend (org_markup::inline_org_spans (text, &taken, &mut tally)); }
  { let taken : Vec<Range<usize>> = ranges_of (&spans);
    spans . extend (org_markup::code_spans (text, &taken)); }
  if convert {
    let taken : Vec<Range<usize>> = ranges_of (&spans);
    spans . extend (org_markup::emphasis_spans (text, &taken, &mut tally)); }
  spans . sort_by_key ( |(range, _)| range . start );
  let mut pieces : Vec<Piece> = Vec::new ();
  let mut copied_to : usize = 0;
  for (range, span) in spans {
    if copied_to < range . start {
      pieces . push (Piece::Text (&text [copied_to .. range . start])); }
    pieces . push ( match span {
      Span::Written (written) => Piece::Produced (written),
      Span::Copied            => Piece::Verbatim (&text [range . clone ()]), } );
    copied_to = range . end; }
  if copied_to < text . len () {
    pieces . push (Piece::Text (&text [copied_to ..])); }
  (escape_pieces (&pieces, is_title), counts, tally) }

/// The wikilink for '[[id:RAW][LABEL]]', and whether its note is
/// outside the vault; None when the label or ID cannot ride in one.
fn wikilink_for (
  raw       : &ID,
  label     : &str,
  addresses : &Addresses,
) -> Option<(String, bool)> {
  let label_fits : bool =
    ! label . contains ("]]") && ! label . contains ("[[") && ! label . contains ('|')
    && ! label . contains ("%%") && ! label . ends_with (']') && ! label . contains ('\n')
    && ! label . contains ('`'); // a code span would take the link apart
  let raw_fits : bool = // so that its comment ends where it should
    ! raw . as_str () . contains ("%%") && ! raw . as_str () . ends_with ('%')
    && ! raw . as_str () . contains ('\n') && ! raw . as_str () . is_empty ();
  if ! label_fits || ! raw_fits { return None; }
  let resolved : Option<ID> = addresses . index . resolve (raw);
  let (target, says_raw_exactly, is_outside) : (String, bool, bool) = match &resolved {
    Some (pid) => (link_target (pid, addresses), pid == raw, false),
    None => (outside_target (addresses), false, true), };
  let comment : String =
    if says_raw_exactly { String::new () }
    else { format! ("{}{}{}", LINK_ID_COMMENT_OPEN, raw . as_str (), COMMENT_CLOSE) };
  Some (( format! ("[[{}|{}]]{}", target, label, comment), is_outside )) }

/// Where a link to a note outside the vault points: the "Some links
/// might be broken" note if the vault has it, else the README's
/// explanation.
pub(super) fn outside_target (
  addresses : &Addresses,
) -> String {
  let sink : ID = ID::from (BROKEN_LINK_SINK_ID);
  if addresses . homes . contains_key (&sink) { link_target (&sink, addresses) }
  else { format! ("{}#{}", README_STEM, OUTSIDE_VAULT_HEADING) }}

/// 'File' for a document's root, 'File#^BLOCKID' for any other note.
fn link_target (
  pid       : &ID,
  addresses : &Addresses,
) -> String {
  let home : &Home = &addresses . homes [pid];
  let stem : &str = &addresses . documents [home . document] . stem;
  if home . is_root { stem . to_string () }
  else { format! ("{}#^{}", stem, block_id_of_pid (pid)) }}

pub(super) fn wikilink_target (
  pid       : &ID,
  addresses : &Addresses,
) -> String {
  format! ("[[{}]]", link_target (pid, addresses)) }

/// The text 'rendered' stands for, read back as the importer reads it;
/// None if it does not parse. A guard: what it cannot give back
/// exactly is written another way.
fn unrender_for_check (
  rendered  : &str,
  addresses : &Addresses,
) -> Option<String> {
  unrender_text (rendered, &|stem : &str| {
    addresses . root_of_stem . get (stem) . map ( |pid| (*pid) . clone () ) } ) }
