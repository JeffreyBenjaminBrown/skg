//! Rendering a document: its root as the H1 under its properties,
//! every other note a bullet with its block ID, its metadata comment
//! and its body; embeds, anchors and absent members as bullets of
//! their own.

use super::{Addresses, Document, Entry, ObsidianExportReport};
use super::properties::{PropertyValue, note_properties, render_frontmatter};
use super::text::{outside_target, render_text, render_text_guarded, wikilink_target};
use crate::consts::UNREACHABLE_FOLLOWED_TITLE;
use crate::obsidian::dialect::*;
use crate::types::misc::ID;
use crate::types::nodes::complete::{FollowedField, normalize_body};
use crate::types::nodes::fs::GraphnodeOnDisk;

use serde_json::{Map, Value};

pub(super) fn render_document (
  document  : &Document,
  addresses : &Addresses,
  report    : &mut ObsidianExportReport,
) -> String {
  let mut out : String = String::new ();
  for (i, entry) in document . entries . iter () . enumerate () {
    let has_children : bool = document . entries . get (i + 1)
      . is_some_and ( |next| next . depth () == entry . depth () + 1 );
    match entry {
      Entry::Note { pid, depth : 0, .. } =>
        render_root (pid, has_children, addresses, report, &mut out),
      Entry::Note { pid, depth, listed_as } =>
        render_bullet (pid, *depth, listed_as, has_children, addresses, report, &mut out),
      Entry::Embed { pid, depth, listed_as } => {
        report . embeds += 1;
        let mut meta : Map<String, Value> = Map::new ();
        if listed_as != pid {
          meta . insert (KEY_REF . to_string (), Value::from (listed_as . as_str ())); }
        out . push_str ( & format! ("{}- !{}{}\n",
          indent_of_bullet (*depth), wikilink_target (pid, addresses),
          if meta . is_empty () { String::new () }
          else { format! (" {}", meta_comment (&meta)) } )); },
      Entry::Anchor { depth, anchor } => {
        let meta : Map<String, Value> = Map::from_iter ([
          (KEY_ANCHOR . to_string (), Value::from (anchor . as_str ())) ]);
        out . push_str ( & format! ("{}- {}\n", indent_of_bullet (*depth), meta_comment (&meta) )); },
      Entry::Absent { depth, listed_as } => {
        report . absent_members += 1;
        let meta : Map<String, Value> = Map::from_iter ([
          (KEY_ABSENT . to_string (), Value::from (listed_as . as_str ())) ]);
        out . push_str ( & format! ("{}- [[{}|{}]] {}\n",
          indent_of_bullet (*depth), outside_target (addresses),
          ABSENT_MEMBER_TEXT, meta_comment (&meta) )); }, }}
  out }

fn indent_of_bullet (
  depth : usize,
) -> String {
  " " . repeat (2 * (depth - 1)) }

fn render_root (
  pid          : &ID,
  has_children : bool,
  addresses    : &Addresses,
  report       : &mut ObsidianExportReport,
  out          : &mut String,
) {
  let section : &GraphnodeOnDisk = addresses . index . by_pid [pid];
  let (title_text, exact_title) : (String, Option<String>) =
    render_title (section, addresses, report);
  let mut properties : Vec<(String, PropertyValue)> =
    vec! [ (KEY_ID . to_string (), PropertyValue::Text (pid . as_str () . to_string ())) ];
  if let Some (title) = exact_title {
    properties . push ((KEY_TITLE . to_string (), PropertyValue::Text (title))); }
  properties . extend (note_properties (section, addresses, true));
  out . push_str ( &render_frontmatter (&properties) );
  out . push_str ( & format! ("# {}\n", title_text) );
  if let Some (lines) = render_body (section, addresses, report) {
    out . push ('\n');
    push_indented (&lines, 0, out); }
  if has_children { out . push ('\n'); }}

fn render_bullet (
  pid          : &ID,
  depth        : usize,
  listed_as    : &ID,
  has_children : bool,
  addresses    : &Addresses,
  report       : &mut ObsidianExportReport,
  out          : &mut String,
) {
  let section : &GraphnodeOnDisk = addresses . index . by_pid [pid];
  let (title_text, exact_title) : (String, Option<String>) =
    render_title (section, addresses, report);
  let mut meta : Map<String, Value> = Map::new ();
  if let Some (title) = exact_title {
    meta . insert (KEY_TITLE . to_string (), Value::from (title)); }
  for (key, value) in note_properties (section, addresses, false) {
    meta . insert (key, value . to_json ()); }
  if listed_as != pid {
    meta . insert (KEY_REF . to_string (), Value::from (listed_as . as_str ())); }
  let content_column : usize = 2 * depth;
  out . push_str ( & format! ("{}- {} ^{}\n",
    indent_of_bullet (depth), title_text, block_id_of_pid (pid) ));
  let mut wrote_more : bool = false;
  if ! meta . is_empty () {
    out . push ('\n');
    push_indented (&[meta_comment (&meta)], content_column, out);
    wrote_more = true; }
  if let Some (lines) = render_body (section, addresses, report) {
    out . push ('\n');
    push_indented (&lines, content_column, out);
    wrote_more = true; }
  if wrote_more && has_children { out . push ('\n'); }}

/// Each line indented by 'column' spaces, except that an empty line
/// stays empty.
fn push_indented (
  lines  : &[String],
  column : usize,
  out    : &mut String,
) {
  let indent : String = " " . repeat (column);
  for line in lines {
    if ! line . is_empty () { out . push_str (&indent); }
    out . push_str (line);
    out . push ('\n'); }}

/// The title as written (H1 or bullet text), and, when that text
/// cannot give it back exactly, the exact title for 'skg-title'. A
/// section that follows its title and holds none is written as the
/// unreachable-text placeholder, which its 'skg-follows' tells the
/// import to read back as no title; any other titleless section as
/// 'SECTION_TITLE_MARK'.
fn render_title (
  section   : &GraphnodeOnDisk,
  addresses : &Addresses,
  report    : &mut ObsidianExportReport,
) -> (String, Option<String>) {
  let Some (title) = section . title . as_deref ()
    else { return (
      if section . follows . contains (&FollowedField::Title) {
        UNREACHABLE_FOLLOWED_TITLE . to_string () }
      else { SECTION_TITLE_MARK . to_string () },
      None ); };
  let is_plain : bool =
    title . trim () == title && ! title . is_empty ()
    && ! title . chars () . any ( |c| c . is_control () && c != '\t' );
  if is_plain {
    if let Some ((rendered, counts, tally)) = render_text_guarded (title, true, addresses) {
      counts . add_to (report);
      report . titles_markup . add (&tally);
      return (rendered, None); }}
  report . title_fallbacks += 1;
  let shown : String = title . chars ()
    . map ( |c| if c . is_control () { ' ' } else { c } )
    . collect::<String> () . trim () . to_string ();
  let shown : String =
    if shown . is_empty () { "(blank title)" . to_string () }
    else { render_text (&shown, true, false, addresses) . 0 };
  (shown, Some (title . to_string ())) }

/// The body's lines, unindented; None if it has none.
fn render_body (
  section   : &GraphnodeOnDisk,
  addresses : &Addresses,
  report    : &mut ObsidianExportReport,
) -> Option<Vec<String>> {
  let body : &str = section . body . as_deref () ?;
  report . bodies += 1;
  let is_normal : bool =
    normalize_body (Some (body . to_string ())) . as_deref () == Some (body)
    && ! body . chars () . any ( |c| c . is_control () && c != '\n' && c != '\t' );
  if is_normal {
    if let Some ((rendered, counts, tally)) = render_text_guarded (body, false, addresses) {
      counts . add_to (report);
      report . bodies_markup . add (&tally);
      return Some ( rendered . split ('\n') . map (String::from) . collect () ); }}
  report . body_fallbacks += 1;
  let has_awkward_chars : bool = body . chars ()
    . any ( |c| c . is_control () && c != '\n' && c != '\t' );
  Some (
    if has_awkward_chars {
      let json : String = Value::from (body) . to_string ();
      let fence : String = fence_for (&json);
      vec! [ format! ("{}{}", fence, VERBATIM_JSON_FENCE_INFO), json, fence ] }
    else {
      let fence : String = fence_for (body);
      let mut lines : Vec<String> = vec! [ format! ("{}{}", fence, VERBATIM_FENCE_INFO) ];
      lines . extend ( body . split ('\n') . map (String::from) );
      lines . push (fence);
      lines } ) }
