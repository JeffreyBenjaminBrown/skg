//! Org links to nodes ('[[id:ID][label]]') in a node's title and body:
//! 'Link', and finding them in text ('links_from_text',
//! 'links_with_ranges_from_text', 'links_from_node') except where Org
//! shows text literally ('org_literal_ranges'), and
//! 'replace_each_link_with_its_label'.

pub mod org_literal_ranges;

use regex::{Captures, Regex, Match};
use std::fmt;
use std::ops::Range;
use std::str::FromStr;
use std::sync::LazyLock;

use crate::types::misc::ID;
use crate::types::errors::LinkParseError;
use crate::types::nodes::complete::Graphnode;
use org_literal_ranges::org_literal_ranges;

// LazyLock<Regex> ensures each regex is compiled exactly once, on first use, rather than per call.
static LINK_PATTERN : LazyLock<Regex> =
  LazyLock::new ( || Regex::new (
    r"\[\[id:(.*?)\]\[(.*?)\]\]") . unwrap () );
/// A label that wraps: each line break in it is followed by a line
/// that is not blank, since a blank line ends Org's paragraph.
static LINK_WITH_WRAPPED_LABEL_PATTERN : LazyLock<Regex> =
  LazyLock::new ( || Regex::new (
    r"\[\[id:(.*?)\]\[((?:.|\n[ \t]*\S)*?)\]\]") . unwrap () );
static LINK_LABEL_PATTERN : LazyLock<Regex> =
  LazyLock::new ( || Regex::new (
    r"\[\[.*?\]\[(.*?)\]\]") . unwrap () );

//
// Type Definitions
//

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Link {
  // Links are represented in, and must be parsed from, the raw text fields `title` and `body`.
  pub gnid: ID,
  pub label: String,
}

//
// Implementations
//

impl Link {
  pub fn new ( gnid : impl Into<String>,
               label  : impl Into<String>)
             -> Self {
    Link { gnid    : ID ( gnid . into () ),
               label : label . into (),
    }} }

impl fmt::Display for Link {
  // Format: [[id:ID][LABEL]], where allcaps terms are variables.
  // This is the same format org-roam uses.
  fn fmt ( &self,
            f : &mut fmt::Formatter <'_> )
            -> fmt::Result {
    write! ( f, "[[id:{}][{}]]", self . gnid, self . label ) }}

impl FromStr for Link {
  type Err = LinkParseError;

  fn from_str ( text: &str )
                -> Result <Self, Self::Err> {
    if ( !text . starts_with ("[[id:") ||
          !text . ends_with ("]]") ) {
      return Err (LinkParseError::InvalidFormat); }

    let interior : &str = &text [5 .. text . len () - 2];

    if let Some (idx) = interior . find ("][") {
      let gnid : &str = &interior [0..idx];
      let label  : &str = &interior [idx+2..];
      Ok ( Link {
        gnid    : ID ( gnid . to_string () ),
        label : label . to_string (),
      } )
    } else {
      Err (LinkParseError::MissingDivider)
    } } }

//
// Functions
//

pub fn links_from_node (
  node : &Graphnode )
  -> Vec<Link> {
  // All links in its title
  // and (if present) its body.
  // Scanned separately, so the body's first line is still a line start.
  let mut links : Vec<Link> = links_from_text (&node . title);
  links . extend (
    links_from_text ( node . body . as_deref () . unwrap_or ("") ));
  links }

pub fn links_from_text (
  text: &str )
  -> Vec <Link> {
  links_with_ranges_from_text (text) . into_iter ()
    . map ( |(_, link)| link )
    . collect () }

/// Each link in 'text' that Org treats as a link, with its byte
/// range. Link syntax in text Org shows literally (see
/// 'org_literal_ranges') is an example, not a link.
pub fn links_with_ranges_from_text (
  text: &str )
  -> Vec <(Range<usize>, Link)> {
  captures_outside_literals (&LINK_PATTERN, text) . into_iter ()
    . map ( |capture| (
      capture . get (0) . unwrap () . range (),
      Link::new ( capture [1] . to_string (),
                      capture [2] . to_string () )) )
    . collect () }

/// Like 'links_with_ranges_from_text', but a link's label may wrap
/// across lines, as Org allows within a paragraph (and as filling a
/// paragraph produces). The Org exporter uses this so that it rewrites
/// every link Org would show. The rest of Skg does not count such a
/// link (see 'TODO/problems.org').
pub fn links_with_wrapped_labels_and_ranges_from_text (
  text: &str )
  -> Vec <(Range<usize>, Link)> {
  captures_outside_literals (&LINK_WITH_WRAPPED_LABEL_PATTERN, text)
    . into_iter ()
    . map ( |capture| (
      capture . get (0) . unwrap () . range (),
      Link::new ( capture [1] . to_string (),
                      capture [2] . to_string () )) )
    . collect () }

fn captures_outside_literals <'t> (
  pattern : &Regex,
  text    : &'t str )
  -> Vec <Captures<'t>> {
  let literal : Vec<Range<usize>> = org_literal_ranges (text);
  pattern . captures_iter (text)
    . filter ( |capture| {
      let whole : Match = capture . get (0) . unwrap ();
      // Only a literal region containing the whole link makes it an
      // example; =verbatim= in a link's label is just its formatting.
      ! literal . iter () . any ( |range|
        range . start <= whole . start () && whole . end () <= range . end ) } )
    . collect () }

/// How a message to the user names a node: an Org link to PID,
/// labelled by TITLE, so the user can follow it from the report buffer
/// ('Skg.Lang.Report', in dsl/). The title's own links become their
/// labels, and its brackets, which would end the label, parentheses.
pub fn node_link (
  pid   : &ID,
  title : &str,
) -> String {
  let label : String = replace_each_link_with_its_label (title)
    . replace ('[', "(") . replace (']', ")");
  Link::new (pid . 0 . clone (), label) . to_string () }

pub fn replace_each_link_with_its_label (
  text : &str )
  -> String {
  // Replaces each link with that link's label,
  // except examples in text Org shows literally.
  // Strips some text from each link while adding nothing.
  let mut result : String = String::from (text);
  let mut input_offset : usize = 0; // offset in the input string
  for cap in captures_outside_literals (&LINK_LABEL_PATTERN, text) {
    let whole_match : Match =
      cap . get (0) . unwrap ();
    let link_label : Match =
      cap . get (1) . unwrap ();
    let start_pos : usize =
      whole_match . start () - input_offset;
    let end_pos : usize =
      whole_match . end ()   - input_offset;
    result . replace_range ( // the replacement
      start_pos .. end_pos,
      link_label . as_str () );
    input_offset += whole_match . len ()
      - link_label . len (); }
  result }
