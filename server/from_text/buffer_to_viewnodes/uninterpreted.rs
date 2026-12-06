//! Parsing a saved buffer's Org text into a viewforest
//! ('org_to_viewforest'): each level-1 headline a root, each
//! headline's '(skg ...)' metadata read ('headline_to_triple',
//! 'parse_metadata_sexp.rs'), and what a headline leaves out
//! supplied as the tree is built ('add_missing_info.rs').
//!
//! DANGER: This was vibe-coded without much oversight.
//! I *believe* the tests constrain its behavior sufficiently.

use crate::types::sexp::find_sexp_end;
use crate::types::errors::{BufferValidationError, HeadlineName, with_org_subheadlines};
use crate::from_text::buffer_to_viewnodes::parse_metadata_sexp::parse_metadata_to_viewnodemd;
use crate::from_text::buffer_to_viewnodes::viewnode_metadata::{default_metadata, viewnode_from_metadata, MetadataKind, ViewnodeMetadata};
use crate::types::misc::ID;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::{Viewnode, ViewnodeId, ViewnodeKind};
use super::add_missing_info::{
  WhatTheParseSupplied,
  IdResolution,
  complete_occurrence_skgrepo,
  make_occurrence_an_alias,
  replace_gnid_with_pid,
  skgrepos_after_save_of_writeProtected_occurrences,
  viewparent_makes_aliases};

use ego_tree::{Tree, NodeId, NodeMut, NodeRef};
use regex::Regex;
use sexp::{Atom, Sexp};
use std::collections::HashSet;
use std::sync::LazyLock;

/// Type alias for headline information: (level, metadata, title)
pub type HeadlineInfo = (usize, Option<ViewnodeMetadata>, String);

/// Result type for headline parsing with specific error messages
type HeadlineResult = Result<HeadlineInfo, String>;

/// Represents a parsed org node with its headline and body lines
#[derive(Debug, Clone)]
struct ViewnodeLineCol {
  headline: HeadlineInfo,
  body: Vec<String>,
}

/// As 'org_to_viewforest', but returning the internal tree,
/// the parsing errors, and nothing else.
pub fn org_to_viewnode_tree (
  input         : &str,
  id_resolution : IdResolution,
) -> Result < ( Tree<Viewnode>,
                Vec<BufferValidationError> ),
              String > {
  let (viewforest, parsing_errors, _warnings, _supplied)
    : (ViewForest, Vec<BufferValidationError>, Vec<String>,
       WhatTheParseSupplied) =
    org_to_viewforest (input, id_resolution)?;
  Ok ( ( viewforest . into_internal_tree (), parsing_errors ) ) }

/// Parse org text into a view forest.
/// Each level-1 headline becomes a forest root.
/// The tree is the buffer's, but complete: as the parse builds it,
/// it supplies what a headline may leave out ('add_missing_info.rs'):
/// an occurrence's gnid becomes its pid (per ID_RESOLUTION), an occurrence
/// without one gets a fresh one, an occurrence without a skgrepo gets
/// one where one can be found, and an occurrence typed under an alias
/// folder becomes an alias.
///
/// Returns (viewforest, parsing_errors, parsing_warnings, supplied).
/// The warnings are nonfatal (e.g. discarded headline text on a
/// folder), destined for 'SaveResponse.warnings'. 'supplied' says
/// what the parse invented ('WhatTheParseSupplied').
///
/// Shares responsibility for error detection
/// with 'find_buffer_errors_for_saving', which runs later.
/// That function detects the majority of possible errors,
/// but it can't detect them all because it uses a tree of Viewnodes,
/// which permit fewer kinds of invalid state than the raw text.
/// (For instance, Alias and aliasFolder cannot have bodies,
/// but they can in the raw text, and that's an error.)
pub fn org_to_viewforest (
  input         : &str,
  id_resolution : IdResolution,
) -> Result < ( ViewForest,
                Vec<BufferValidationError>,
                Vec<String>,
                WhatTheParseSupplied ),
              String > {
  let mut viewforest: ViewForest =
    ViewForest::new();
  let mut parsing_errors: Vec<BufferValidationError> = Vec::new();
  let mut parsing_warnings: Vec<String> = Vec::new();
  // treeid_stack[0] is the internal forest root,
  // treeid_stack[1] is the current view root, etc.
  let mut treeid_stack: Vec<NodeId> = vec![ {
    let viewforest_root_treeid: NodeId =
      viewforest . internal_root_gnid ();
    viewforest_root_treeid } ];
  let mut viewnode_line_cols: Vec<ViewnodeLineCol> =
    divide_into_viewNodeLineCols (input)?;
  drop_repeated_viewnode_ids_and_resolve_gnids (
    &mut viewnode_line_cols, id_resolution );
  let mut supplied : WhatTheParseSupplied =
    WhatTheParseSupplied::new (
      skgrepos_after_save_of_writeProtected_occurrences (
        viewnode_line_cols . iter ()
          . filter_map ( |line_col| line_col . headline . 1 . as_ref () ),
        id_resolution ));
  for viewnode_line_col in &mut viewnode_line_cols {
    let level : usize = viewnode_line_col . headline . 0;
    // Adjust treeid_stack to proper level
    // (the internal forest root is level 0; view roots are level 1).
    while treeid_stack . len() > level {
      treeid_stack . pop(); }
    // Check for an orphan viewnode, a headline deeper than its parent
    // allows (e.g., ** without preceding *)
    // treeid_stack.len() should equal level
    // because the internal forest root is at level 0.
    if treeid_stack . len() < level {
      return Err ( level_jump_error (viewnode_line_col, level) ); }
    let parent_treeid: NodeId = *treeid_stack . last() . unwrap();
    let (viewnode, error_opt, warning_opt)
      : (Viewnode, Option<BufferValidationError>, Option<String>)
      = complete_linecol_to_viewnode (
          viewnode_line_col,
          viewforest . get (parent_treeid) . unwrap (),
          id_resolution, &mut supplied )?;
    if let Some (error) = error_opt {
      parsing_errors . push (error); }
    if let Some (warning) = warning_opt {
      parsing_warnings . push (warning); }
    treeid_stack . push( {
      let new_treeid: NodeId = {
        let mut parent_mut : NodeMut<Viewnode> =
          viewforest . get_mut (parent_treeid) . unwrap();
        parent_mut . append (viewnode) . id() };
      new_treeid } ); }
  Ok ( ( viewforest, parsing_errors, parsing_warnings, supplied ) ) }

/// Give every headline metadata (the default where it has none), take
/// a repeated viewnode ID from each headline but the first that writes
/// it, and resolve each occurrence's gnid ('replace_gnid_with_pid').
fn drop_repeated_viewnode_ids_and_resolve_gnids (
  viewnode_line_cols : &mut [ViewnodeLineCol],
  id_resolution      : IdResolution,
) {
  let mut viewnode_ids_seen: HashSet<ViewnodeId> = HashSet::new();
  for viewnode_line_col in viewnode_line_cols {
    let metadata : &mut ViewnodeMetadata =
      viewnode_line_col . headline . 1 . get_or_insert_with (default_metadata);
    if let Some (viewnode_id) = &metadata . viewnode_id {
      // Of two headlines with one viewnode ID, the first in buffer order
      // keeps it; the second is a copy, and will get a fresh one.
      // (Dropped before the headline becomes a viewnode, so that no
      // message names the copy by the original's viewnode ID.)
      // One the view's record does not know is dropped after the
      // parse ('drop_unknown_viewnode_ids_in_parsed_viewforest').
      if ! viewnode_ids_seen . insert (viewnode_id . clone ()) {
        metadata . viewnode_id = None; }}
    replace_gnid_with_pid (metadata, id_resolution); }}

/// The error for a headline at 'level' with no parent at the level
/// above it (e.g., ** without preceding *), naming the headline by
/// what it writes, not a minted gnid; or the error of reading the
/// headline, if that fails first.
fn level_jump_error (
  viewnode_line_col : &ViewnodeLineCol,
  level             : usize,
) -> String {
  let viewnode : Viewnode = // only to name it
    match linecol_to_viewnode (viewnode_line_col) {
      Ok (parsed) => parsed . 1,
      Err (error) => return error, };
  let headline : HeadlineName = { // by what it writes, not a minted gnid
    let (_level, metadata, title) : &HeadlineInfo =
      &viewnode_line_col . headline;
    metadata . as_ref () . map_or_else (
      || HeadlineName::of ( None, None, title ),
      |metadata| metadata . headline_name (title) ) };
  with_org_subheadlines (
    &format! (
      "Node \"{}\" at level {} jumps too far between levels (no valid parent at level {}).",
      viewnode . error_label(), level, level - 1),
    &[ headline ] ) }

/// The viewnode a headline under VIEWPARENT stands for, with what the
/// headline leaves out supplied ('add_missing_info.rs'), recording in
/// PROVENANCE what was invented.
/// Returns (Viewnode, error, warning), as 'linecol_to_viewnode'.
fn complete_linecol_to_viewnode (
  viewnode_line_col : &mut ViewnodeLineCol,
  viewparent        : NodeRef<Viewnode>,
  id_resolution     : IdResolution,
  supplied        : &mut WhatTheParseSupplied,
) -> Result < ( Viewnode,
                Option<BufferValidationError>,
                Option<String> ),
              String > {
  let metadata : &mut ViewnodeMetadata =
    viewnode_line_col . headline . 1 . get_or_insert_with (default_metadata);
  let (is_alias, skgrepo_inherited, gnid_minted) : (bool, bool, bool) =
    match &mut metadata . kind {
      MetadataKind::Occurrence (occurrence) => {
        let is_alias : bool = viewparent_makes_aliases (viewparent);
        let skgrepo_inherited : bool =
          ! is_alias
          && complete_occurrence_skgrepo (
               occurrence, viewparent, id_resolution,
               & supplied . writeProtected_skgrepos_after_save );
        ( is_alias, skgrepo_inherited, occurrence . gnid . is_none () ) },
      _ => (false, false, false), };
  let (_level, mut viewnode, error_opt, warning_opt)
    : (usize, Viewnode, Option<BufferValidationError>, Option<String>)
    = linecol_to_viewnode (viewnode_line_col)?;
  if is_alias {
    make_occurrence_an_alias (&mut viewnode);
  } else {
    supplied . note (&viewnode, gnid_minted, skgrepo_inherited); }
  Ok (( viewnode, error_opt, warning_opt )) }

/// Parse input text into org node line collections.
/// Each org node consists of a headline and its following body lines.
/// Returns an error if any headline has invalid metadata.
fn divide_into_viewNodeLineCols (
  input: &str
) -> Result<Vec<ViewnodeLineCol>, String> {
  let lines: Vec<&str> = // Trailing whitespace is stripped from every line at save. (Titles are trimmed again downstream; this is what strips body lines.)
    input . lines() . map ( str::trim_end ) . collect();
  let mut result: Vec<ViewnodeLineCol> = Vec::new();
  let mut i: usize = 0;
  while i < lines . len() {
    match headline_to_triple( lines[i] ) {
      Ok (headline_info) => {
        // Found a headline. Now collect its body lines.
        let mut body_lines: Vec<String> = Vec::new();
        i += 1; // Move past the headline
        while i < lines . len() {
          match headline_to_triple( lines[i] ) {
            Ok (_) => break, // Found another headline
            Err (e) if e == "__NOT_A_HEADLINE__" => {
              // Not a headline, it's a body line
              body_lines . push (
                crate::body_view_escape::decode_body_line_from_view (lines[i]));
              i += 1;
            },
            Err (e) => return Err (e), // Invalid metadata
          }
        }
        result . push ( ViewnodeLineCol {
          headline: headline_info,
          body: body_lines, } );
      },
      Err (e) if e == "__NOT_A_HEADLINE__" => {
        // Skip non-headline lines at the beginning of the document
        i += 1;
      },
      Err (e) => return Err (e), // Invalid metadata
    }
  }
  Ok (result) }

#[cfg(test)]
mod imported_body_tests {
  use super::*;

  #[test]
  fn literal_headings_drawers_and_mixed_fences_remain_one_body_on_save () {
    let body : &str = ":PROPERTIES:\n:ID: example-not-a-node\n:END:\n* literal heading\n,* existing comma heading\n```org\n** fenced heading\n```\n#+begin_src org\n* repo heading\n#+end_src";
    let rendered : String = format! ("* File root\n{}\n",
      crate::body_view_escape::encode_body_for_view (body));
    let parsed : Vec<ViewnodeLineCol> =
      divide_into_viewNodeLineCols (&rendered) . unwrap ();
    assert_eq! (parsed . len (), 1);
    assert_eq! (parsed [0] . body . join ("\n"), body);
  }

  #[test]
  fn a_title_that_starts_with_skg_is_a_title () {
    let (level, metadata, title) : HeadlineInfo =
      headline_to_triple ("** (skgrepos are cool) title") . unwrap ();
    assert_eq! (level, 2);
    assert! (metadata . is_none ());
    assert_eq! (title, "(skgrepos are cool) title");
    assert! (opens_metadata ("(skg node)"));
    assert! (opens_metadata ("(skg) bare"));
    assert! (! opens_metadata ("(skgrepos)"));
  }
}

/// Create a Viewnode from a ViewnodeLineCol.
/// This helper extracts the node creation logic from the main parsing function.
/// Returns (level, Viewnode, error, warning).
fn linecol_to_viewnode(
  viewnode_line_col: &ViewnodeLineCol
) -> Result < ( usize, Viewnode,
                Option<BufferValidationError>,
                Option<String> ),
              String > {
  let (level, metadata_option, title): HeadlineInfo =
    viewnode_line_col . headline . clone();
  let body_lines: &[String] = &viewnode_line_col . body;
  let body_text: Option<String> =
    if body_lines . is_empty() { None
    } else { Some(body_lines . join ("\n")) };
  let metadata : ViewnodeMetadata =
    if let Some (parsed_metadata) = metadata_option {
      parsed_metadata
    } else { // No metadata, so use defaults.
      default_metadata () };
  let (writeProtected, gnid) : (bool, Option<ID>) = // an occurrence's
    match &metadata . kind {
      MetadataKind::Occurrence (occurrence) =>
        ( occurrence . writeProtected, occurrence . gnid . clone () ),
      _ => (false, None), };
  let body_on_writeProtected : bool =
    writeProtected
    && body_text . as_ref () . is_some_and (
      |body| ! body . trim () . is_empty () );
  let ( viewnode, error_opt, warning_opt )
    : ( Viewnode, Option<BufferValidationError>, Option<String> )
    = viewnode_from_metadata ( &metadata, title . clone (), body_text );
  if matches! (
    &viewnode . kind,
    ViewnodeKind::BufferRoot)
  { return Err (
      "forestRoot metadata is internal and cannot appear in buffer text"
      . to_string () ); }
  let error_opt : Option<BufferValidationError> =
    error_opt . or_else ( || if body_on_writeProtected {
      Some (match gnid . clone () {
        Some (gnid) => BufferValidationError::EditedWriteProtectedOccurrence {
          gnid    : gnid,
          title    : title . clone (),
          changes  : vec!["added body text" . to_string ()],
          headline : viewnode . headline_name (), },
        None => BufferValidationError::Other ( with_org_subheadlines (
          "A write-protected node has body text, which saving would discard. Add an ID and edit an editable occurrence instead.",
          &[ viewnode . headline_name () ] )), })
    } else { None } );
  Ok ( ( level, viewnode, error_opt, warning_opt ) ) }

/// Check if a line is a valid headline and extract level, metadata, and title.
/// Whether 'text', a headline after its stars, opens with '(skg ...)'
/// metadata: '(skg' then a space or the closing parenthesis, so that a
/// title such as '(skgrepos are cool)' is a title. The clients test the
/// same ('skg--metadata-opening-regexp', 'metadata_opening_pattern').
pub fn opens_metadata (
  text : &str,
) -> bool {
  text . strip_prefix ("(skg")
    . is_some_and ( |rest| rest . starts_with (' ')
                           || rest . starts_with (')') ) }

/// Returns Ok(HeadlineInfo) if it's a valid headline with valid metadata.
/// Returns Ok with None metadata if it's a valid headline without metadata.
/// Returns Err with specific error message if metadata is invalid.
/// Returns Ok for non-headlines (they are valid non-headline lines).
pub fn headline_to_triple (
  headline: &str
) -> HeadlineResult {
  // Simple regex to capture just asterisks and remainder
  static HEADLINE_REGEX
    : LazyLock<Regex>
    = LazyLock::new(|| {
      Regex::new(r"^(\*+)\s+(.+)") . unwrap()
    });
  if let Some (captures) = HEADLINE_REGEX . captures (headline) {
    let asterisks: &str = captures . get (1) . unwrap() . as_str();
    let level: usize = asterisks . len();
    let remainder: &str = captures . get (2) . unwrap() . as_str() . trim();

    // Check if remainder starts with metadata
    if opens_metadata (remainder) {
      // Find the end of the s-expression
      if let Some (sexp_end) = find_sexp_end (remainder) {
        // Extract the s-expression substring
        let sexp_str: &str = &remainder[..sexp_end];

        // The title is everything after the s-expression
        let title: String =
          remainder[sexp_end..] . trim() . to_string();

        // Verify it's valid by attempting to parse it
        let parsed_sexp : Sexp = match sexp::parse (sexp_str) {
          Ok (parsed_sexp) => parsed_sexp,
          Err (e) => return Err ( with_org_subheadlines (
            &format! ("Invalid s-expression syntax: {}", e),
            &[ HeadlineName::of ( None, None, &title ) ] )), };

        // Parse the metadata from the s-expression
        let metadata: Option<ViewnodeMetadata> =
          match parse_metadata_to_viewnodemd (sexp_str) {
            Ok (parsed_metadata) => Some (parsed_metadata),
            Err (e) => // Invalid metadata with specific error
              return Err ( with_org_subheadlines (
                &e,
                &[ HeadlineName::of (
                     viewnode_id_written_in_metadata (&parsed_sexp) . as_ref (),
                     graphnode_id_written_in_metadata (&parsed_sexp) . as_ref (),
                     &title ) ] )),
          };

        return Ok((level, metadata, title));
      } else {
        return Err("Unclosed metadata parentheses" . to_string());
      }
    }

    // No metadata, just title
    let title: String = remainder . to_string();
    Ok((level, None, title))
  } else {
    // Not a headline - this is OK (it's a valid non-headline line)
    // We use a special error to signal "not a headline"
    // This is a bit of a hack, but maintains backward compatibility
    Err("__NOT_A_HEADLINE__" . to_string())
  }}

/// The graphnode ID a headline's '(skg ...)' sexp carries as '(gnid
/// X)', read without parsing the rest of it, so that an error in the
/// rest can name the headline. None if it carries none.
fn graphnode_id_written_in_metadata (
  metadata_sexp : &Sexp,
) -> Option<ID> {
  let Sexp::List (elements) = metadata_sexp else { return None; };
  elements . iter () . find_map ( |element| match element {
    Sexp::List (pair) => match pair . as_slice () {
      [ Sexp::Atom (Atom::S (key)), Sexp::Atom (Atom::S (value)) ]
        if key == "gnid" => Some ( ID::from ( value . as_str () )),
      _ => None },
    _ => None } ) }

/// The viewnode ID a headline's '(skg ...)' sexp carries, read without
/// parsing the rest of it, so that an error in the rest can name the
/// headline. None if it carries none, or one that is malformed.
fn viewnode_id_written_in_metadata (
  metadata_sexp : &Sexp,
) -> Option<ViewnodeId> {
  let Sexp::List (elements) = metadata_sexp else { return None; };
  elements . iter () . find_map ( |element| match element {
    Sexp::List (pair) => match pair . as_slice () {
      [ Sexp::Atom (Atom::S (key)), Sexp::Atom (Atom::S (value)) ]
        if key == "vnid" => ViewnodeId::parse (value) . ok (),
      _ => None },
    _ => None } ) }
