//! GraphnodeOnDisk: the on-disk shape of one telescope section.
//!
//! One node = one ID = one privacy telescope: same-ID .skg files, at
//! most one per skgrepo, each a "telescope section" holding the
//! slice of the node recorded at that privacy level. The most public
//! section (the home) alone carries title and body, and 'echoes', the
//! list of those two fields the node follows and stores no text for. Ordered
//! relations are one flat sequence of 'ListItem's -- members render
//! as bare "- ID" lines in every section and anchors as
//! "- anchor: ID" lines, so a membership moving between sections
//! diffs as a clean one-line delete/add pair. Unordered relations
//! and aliases are plain lists. A field a section omits is a field
//! that section has no opinion about. A node with one section is one
//! file with a title and no anchors.
//!
//! Conversions:
//! - 'GraphnodeOnDisk::into_section_slices' feeds the composition
//!   ('server/telescope/compose.rs'), which is how Graphnode values
//!   are born; 'graphnode_on_disk_from_section' is the decomposition-side inverse.
//! - 'GraphnodeOnDisk::into_complete_as_single_section (repo)' treats one
//!   section as a whole node. Used only where a single file is the
//!   honest unit: historical blobs (the vanished-node search) and
//!   the git fallback of "titles by ids" ('server/git_ops/diff.rs'),
//!   which reads only titles and filters them by the
//!   skgrepo restriction.

use serde::{Serialize, Deserialize};

use crate::telescope::types::{ListItem, SectionSlices};
use crate::types::misc::{ID, MSV, SkgrepoName, rel_partners_at_relRepo, rel_partners_at_relRepo_msv};
use crate::consts::UNREACHABLE_ECHOED_TITLE;
use crate::types::nodes::complete::Graphnode;
use crate::types::nodes::complete::{Flag, EchoedField, EchoedFields};
use crate::types::nodes::attribution::Attribution;
use crate::types::nodes::keys_before_december_2026;

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
pub struct GraphnodeOnDisk {
  // The aliases read the keys used before October 2026, so old files
  // and old git blobs still load; writes use the new keys.
  // tools/migrate-skg-keys-2026-10/ rewrites old files. The keys
  // retired in November 2026 are refused, never read
  // ('RETIRED_SKG_KEYS' in [[../../dbs/filesystem/retired_keys.rs]]).
  // Field order fixes YAML output order. When anything here changes,
  // update 'Graphnode' (see [[./complete.rs][server/types/nodes/complete.rs]]) and vice versa.

  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub title: Option<String>, // Some in the home section only.

  // Home section only. The fields the node follows, title before
  // body; a field listed here has no key of its own.
  #[serde(default, skip_serializing_if = "Vec::is_empty")]
  pub echoes: Vec<EchoedField>,

  #[serde(default, skip_serializing_if = "Vec::is_empty")]
  pub aliases: Vec<String>,

  pub pid: ID,

  #[serde(default, skip_serializing_if = "Vec::is_empty")]
  pub extra_ids: Vec<ID>, // home section only, by convention

  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub body: Option<String>, // home section only, like title

  #[serde(default, skip_serializing_if = "Vec::is_empty")]
  pub contains: Vec<ListItem>,

  #[serde(default, skip_serializing_if = "Vec::is_empty")]
  pub follows: Vec<ListItem>,

  #[serde(default, skip_serializing_if = "Vec::is_empty", alias = "hides_from_its_subscriptions")]
  pub hides: Vec<ID>,

  #[serde(default, skip_serializing_if = "Vec::is_empty", alias = "misc")]
  pub flags: Vec<Flag>,

  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub attribution: Option<Attribution>, // home section only, like flags
}

impl GraphnodeOnDisk {
  /// This section's contribution to the composition.
  pub fn into_section_slices (
    self,
  ) -> SectionSlices {
    let nonempty_items = |v : Vec<ListItem>| -> Option<Vec<ListItem>> {
      if v . is_empty () { None } else { Some (v) }};
    let nonempty_gnids = |v : Vec<ID>| -> Option<Vec<ID>> {
      if v . is_empty () { None } else { Some (v) }};
    SectionSlices {
      title                        : self . title,
      echoes                      :
        EchoedFields::from_list ( &self . echoes ),
      body                         : self . body,
      aliases                      :
        if self . aliases . is_empty () { None }
        else { Some ( self . aliases ) },
      contains                     :
        nonempty_items ( self . contains ),
      follows                        :
        nonempty_items ( self . follows ),
      hides                        :
        nonempty_gnids ( self . hides ), }}

  /// Treat one section as a whole node: exact for single-section
  /// telescopes; the per-file git/diff paths use it as interim
  /// behavior (see the module comment). A titleless section gets an
  /// empty title rather than erroring, since blob-parsers must be
  /// total; the telescope validators, not this conversion, own
  /// missing-title reporting. A section that echoes its title, and
  /// holds none, gets the unreachable-text placeholder; one that
  /// echoes its body, and holds none, gets no body.
  pub fn into_complete_as_single_section (
    self,
    skgrepo : SkgrepoName,
  ) -> Graphnode {
    let members_only = |items : Vec<ListItem>| -> Vec<ID> {
      items . into_iter ()
        . filter_map ( |i| match i {
          ListItem::Member (gnid) => Some (gnid),
          ListItem::Anchor { .. } => None } )
        . collect () };
    let msv_gnids = |gnids : Vec<ID>| -> MSV<ID> {
      if gnids . is_empty () { MSV::Unspecified }
      else { MSV::Specified (gnids) }};
    let listed : EchoedFields =
      EchoedFields::from_list ( &self . echoes );
    let echoed_fields : EchoedFields = EchoedFields {
      // A field held is kept, whatever 'echoes' lists.
      title : listed . title && self . title . is_none (),
      body  : listed . body  && self . body  . is_none (), };
    Graphnode {
      title                        :
        if echoed_fields . title {
          UNREACHABLE_ECHOED_TITLE . to_string () }
        else { self . title . unwrap_or_default () },
      echoed_fields,
      overPrivateText_telescope               : false,
      aliases                      : rel_partners_at_relRepo_msv (
        &skgrepo,
        if self . aliases . is_empty () { MSV::Unspecified }
        else { MSV::Specified ( self . aliases ) } ),
      pid                          : self . pid,
      extra_ids                    : self . extra_ids,
      body                         : self . body,
      contains                     : rel_partners_at_relRepo (
        &skgrepo, members_only ( self . contains ) ),
      follows                        : rel_partners_at_relRepo_msv (
        &skgrepo, msv_gnids ( members_only ( self . follows ) ) ),
      hides                        : rel_partners_at_relRepo_msv (
        &skgrepo,
        msv_gnids ( self . hides ) ),
      flags                         : self . flags,
      attribution                   : self . attribution,
      home_skgrepo: skgrepo,
    }}

  /// Serialize to YAML, emitting the 'body' field as a block literal
  /// (`body: |2-` / `body: |2`) so multi-line bodies are readable in
  /// version control rather than collapsed to a single-line
  /// double-quoted string with `\n` escapes.
  ///
  /// Field order matches the struct declaration, matching what a
  /// plain `yaml_serde::to_string(self)` would produce. Reads
  /// (`yaml_serde::from_str`) already accept every scalar style, so
  /// existing .skg files need no migration.
  ///
  /// Falls back to the default `yaml_serde` rendering for body strings
  /// that cannot be losslessly represented in block form (e.g. ones
  /// containing carriage returns or NUL bytes).
  /// The section 'text' holds, in the keys this process reads
  /// ('keys_before_december_2026'). Every read of a '.skg' file's
  /// text goes through here.
  pub fn from_yaml (
    text : &str,
  ) -> Result<GraphnodeOnDisk, yaml_serde::Error> {
    yaml_serde::from_str ( &keys_before_december_2026::read (text) ) }

  pub fn to_yaml (
    &self,
  ) -> Result<String, yaml_serde::Error> {
    let value : yaml_serde::Value =
      yaml_serde::to_value (self)?;
    let mapping : &yaml_serde::Mapping =
      value . as_mapping ()
      . expect ("GraphnodeOnDisk serializes as a YAML mapping");
    let mut out : String = String::new();
    for (key, val) in mapping . iter () {
      let is_body : bool =
        key . as_str() == Some ("body");
      let block : Option<String> =
        if is_body {
          val . as_str()
            . and_then (block_scalar_for_body) }
        else { None };
      match block {
        Some (rendered) => out . push_str (&rendered),
        None => {
          // Singleton mapping, so 'yaml_serde::to_string'
          // renders just this one key-value pair.
          // The key as this process writes it
          // ('keys_before_december_2026').
          let written : yaml_serde::Value =
            match key . as_str () {
              Some (name) => yaml_serde::Value::String (
                keys_before_december_2026::written_key (name) . to_string () ),
              None => key . clone () };
          let singleton : yaml_serde::Mapping =
            [(written, val . clone ())]
            . into_iter () . collect ();
          out . push_str (
            & yaml_serde::to_string (&singleton)?); } } }
    Ok (out) }
}

/// The unfold-side inverse of 'into_section_slices': one section's
/// on-disk shape. 'pid' names the telescope; 'is_home' decides
/// whether extra_ids and 'echoes' ride along (they live in the home
/// only).
pub fn graphnode_on_disk_from_section (
  pid       : &ID,
  extra_ids : &[ID],
  flags       : &[Flag],
  attribution : Option<&Attribution>,
  is_home     : bool,
  slices      : SectionSlices,
) -> GraphnodeOnDisk {
  GraphnodeOnDisk {
    title                        : slices . title,
    echoes                       :
      if is_home { slices . echoes . to_list () } else { Vec::new () },
    aliases                      :
      slices . aliases . unwrap_or_default (),
    pid                          : pid . clone (),
    extra_ids                    :
      if is_home { extra_ids . to_vec () } else { Vec::new () },
    body                         :
      crate::types::nodes::complete::normalize_body (
        slices . body ),
    contains                     :
      slices . contains . unwrap_or_default (),
    follows                      :
      slices . follows . unwrap_or_default (),
    hides                        :
      slices . hides . unwrap_or_default (),
    flags                        :
      if is_home { flags . to_vec () } else { Vec::new () },
    attribution                  :
      if is_home { attribution . cloned () } else { None }, }}

/// Render BODY as a YAML block-literal key-value of the form
/// `body: |2…\n  line\n  line\n`. Returns Some only when the result
/// round-trips exactly through `yaml_serde::from_str`; otherwise None,
/// signalling the caller to fall back to the default rendering.
fn block_scalar_for_body (
  body : &str,
) -> Option<String> {
  let ends_nl : bool = body . ends_with ('\n');
  let inner : &str =
    // Block form's final newline is implied by `|2`; `|2-` strips it.
    if ends_nl { & body [.. body . len() - 1] }
    else       { body };
  let chomp : &str = if ends_nl { "" } else { "-" };
  // Indentation indicator first, then chomping indicator -- matches
  // yaml_serde's own emitter style (e.g. `|2-`).
  let mut out : String =
    format! ("body: |2{}\n", chomp);
  for line in inner . split ('\n') {
    if line . is_empty () { out . push ('\n'); }
    else {
      out . push_str ("  ");
      out . push_str (line);
      out . push ('\n'); } }
  // Round-trip guard: parse what we emitted and accept only if the
  // decoded body is bit-for-bit identical to the input.
  let parsed : Result<yaml_serde::Value, _> =
    yaml_serde::from_str (&out);
  match parsed {
    Ok (v) => {
      let got : Option<&str> =
        v . get ("body") . and_then (|b| b . as_str ());
      if got == Some (body) { Some (out) }
      else { None } }
    Err (_) => None, } }
