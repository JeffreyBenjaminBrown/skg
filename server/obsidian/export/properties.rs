//! A note's metadata as properties (front matter) or, on a bullet,
//! in its comment ('note_properties'), and the front matter itself
//! ('render_frontmatter').

use super::Addresses;
use super::text::wikilink_target;
use crate::obsidian::dialect::*;
use crate::telescope::types::ListItem;
use crate::types::misc::ID;
use crate::types::nodes::attribution::Attribution;
use crate::types::nodes::complete::{Flag, FollowedField};
use crate::types::nodes::fs::GraphnodeOnDisk;

use serde_json::Value;

pub(super) enum PropertyValue {
  Text (String),
  List (Vec<String>),
  Checkbox (bool),
}

impl PropertyValue {
  pub(super) fn to_json (
    &self,
  ) -> Value {
    match self {
      PropertyValue::Text (t)     => Value::from (t . as_str ()),
      PropertyValue::List (items) => Value::from (items . clone ()),
      PropertyValue::Checkbox (b) => Value::from (*b), }}
}

/// The metadata of 'section' other than its ID and title, as
/// properties in their order. Forks and hides of notes in the vault
/// are links when 'as_links' (in properties, where Obsidian shows
/// them as backlinks); in a comment they stay IDs.
pub(super) fn note_properties (
  section   : &GraphnodeOnDisk,
  addresses : &Addresses,
  as_links  : bool,
) -> Vec<(String, PropertyValue)> {
  let mut out : Vec<(String, PropertyValue)> = Vec::new ();
  if ! section . follows . is_empty () {
    out . push ((KEY_FOLLOWS . to_string (), PropertyValue::List (
      section . follows . iter () . map (followed_field_name) . collect () ))); }
  let id_entry = |raw : &ID| -> String {
    match addresses . index . resolve (raw) {
      Some (pid) if as_links && pid == *raw => wikilink_target (&pid, addresses),
      _ => raw . as_str () . to_string (), }};
  if ! section . aliases . is_empty () {
    out . push ((KEY_ALIASES . to_string (), PropertyValue::List (section . aliases . clone ()))); }
  if ! section . extra_ids . is_empty () {
    out . push ((KEY_EXTRA_IDS . to_string (), PropertyValue::List (
      section . extra_ids . iter () . map ( |id| id . as_str () . to_string () ) . collect () ))); }
  if ! section . forks . is_empty () {
    out . push ((KEY_FORKS . to_string (), PropertyValue::List (
      section . forks . iter () . map ( |item| match item {
        ListItem::Member (raw) => id_entry (raw),
        ListItem::Anchor { anchor } => format! ("{}{}", ANCHOR_ENTRY_PREFIX, anchor . as_str ()), } )
      . collect () ))); }
  if ! section . hides . is_empty () {
    out . push ((KEY_HIDES . to_string (), PropertyValue::List (
      section . hides . iter () . map (id_entry) . collect () ))); }
  if ! section . flags . is_empty () {
    out . push ((KEY_FLAGS . to_string (), PropertyValue::List (
      section . flags . iter () . map (flag_name) . collect () ))); }
  if let Some (attribution) = &section . attribution {
    out . extend (attribution_properties (attribution)); }
  out }

/// A followed field as its '.skg' file names it: "title" or "body".
pub fn followed_field_name (
  field : &FollowedField,
) -> String {
  match serde_json::to_value (field) {
    Ok (Value::String (name)) => name,
    _ => unreachable! ("a FollowedField serializes as its name"), }}

pub fn flag_name (
  flag : &Flag,
) -> String {
  match serde_json::to_value (flag) {
    Ok (Value::String (name)) => name,
    _ => unreachable! ("a Flag serializes as its name"), }}

fn attribution_properties (
  attribution : &Attribution,
) -> Vec<(String, PropertyValue)> {
  let mut out : Vec<(String, PropertyValue)> = vec! [
    (KEY_ATTRIBUTION_ORIGINAL . to_string (),
     PropertyValue::Text (attribution . original . as_str () . to_string ())),
    (KEY_ATTRIBUTION_SKGREPO . to_string (),
     PropertyValue::Text (attribution . skgrepo . as_str () . to_string ())) ];
  if let Some (hash) = &attribution . remote_hash {
    out . push ((KEY_ATTRIBUTION_REMOTE_HASH . to_string (), PropertyValue::Text (hash . clone ()))); }
  if let Some (commit) = &attribution . commit {
    out . push ((KEY_ATTRIBUTION_COMMIT . to_string (), PropertyValue::Text (commit . clone ()))); }
  if attribution . uncommitted {
    out . push ((KEY_ATTRIBUTION_UNCOMMITTED . to_string (), PropertyValue::Checkbox (true))); }
  out }

/// YAML front matter. Each string is a JSON string, which YAML reads
/// as a double-quoted scalar, so no value can be misread.
pub(super) fn render_frontmatter (
  properties : &[(String, PropertyValue)],
) -> String {
  let mut out : String = String::from ("---\n");
  for (key, value) in properties {
    match value {
      PropertyValue::Text (text) =>
        out . push_str ( & format! ("{}: {}\n", key, Value::from (text . as_str ())) ),
      PropertyValue::Checkbox (b) =>
        out . push_str ( & format! ("{}: {}\n", key, b) ),
      PropertyValue::List (items) => {
        out . push_str ( & format! ("{}:\n", key) );
        for item in items {
          out . push_str ( & format! ("  - {}\n", Value::from (item . as_str ())) ); }}, }}
  out . push_str ("---\n");
  out }
