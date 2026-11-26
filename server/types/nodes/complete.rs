//! 'Graphnode': one whole node, its telescope's sections composed:
//! title, body, which of them it follows ('FollowedFields'), aliases,
//! ids, relations, flags, attribution, and 'home_skgrepo', which comes
//! from where its files are, not from any file. It is not Serialize: on disk a node is its sections, each
//! a 'GraphnodeOnDisk' ('fs.rs'), composed by 'telescope/compose.rs'
//! and split by 'telescope/decompose.rs'. The in-Rust graph holds it as
//! a 'GraphnodeInRust' ('rust.rs'). Also 'Flag', 'flag_is_true',
//! 'set_flag', the body's normal forms ('normalize_body',
//! 'strip_trailing_whitespace_from_body') and 'empty_graphnode'.

use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::types::misc::{ID, MSV, RelPartner, SkgrepoName};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::nodes::attribution::Attribution;

use std::collections::HashSet;

/// A field a note can follow ('docs/glossary.org', "follows"): on
/// disk, an entry of its home section's 'follows' list.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum FollowedField {
  Title,
  Body,
}

/// Which of its title and body a note follows. A followed field
/// stores no text: the node holds the unreachable-text placeholder
/// ('UNREACHABLE_FOLLOWED_TITLE') for a followed title and no body for
/// a followed body, and reads the text through its first forkee.
/// The default follows neither, as every note did before 'follows'.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub struct FollowedFields {
  pub title : bool,
  pub body  : bool,
}

impl FollowedFields {
  /// The fields a 'follows' list names; a repeated entry counts once.
  pub fn from_list (
    list : &[FollowedField],
  ) -> FollowedFields {
    FollowedFields {
      title : list . contains (&FollowedField::Title),
      body  : list . contains (&FollowedField::Body), }}

  /// The 'follows' list that says these fields, title before body,
  /// as the writer writes it.
  pub fn to_list (
    &self,
  ) -> Vec<FollowedField> {
    let mut list : Vec<FollowedField> = Vec::new ();
    if self . title { list . push (FollowedField::Title); }
    if self . body  { list . push (FollowedField::Body); }
    list }

  /// True when it follows neither field.
  pub fn is_none (
    &self,
  ) -> bool {
    ! self . title && ! self . body }

  pub fn includes (
    &self,
    field : FollowedField,
  ) -> bool {
    match field {
      FollowedField::Title => self . title,
      FollowedField::Body  => self . body, }}

  /// "title", "body", or "title and body"; "nothing" for neither.
  pub fn in_words (
    &self,
  ) -> &'static str {
    match (self . title, self . body) {
      (true,  true)  => "title and body",
      (true,  false) => "title",
      (false, true)  => "body",
      (false, false) => "nothing", }}
}

/// This could be extended.
/// A .skg file can have any number of associated Flags.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, serde::Serialize, serde::Deserialize)]
pub enum Flag {
  Had_ID_Before_Import, // Node had an :ID: property before import.
  Was_Overloaded, // Multiple org-roam nodes used the same ID (as an ID, not in a link). This guards against a bug in my org-roam data (I can't say it's a bug in org-roam; I don't know.) The importer merges their content into a single node with the ID that was overloaded in org-roam.
  NoSearchMatching, // Title, aliases and body cannot produce a direct text-search match. This is search decluttering, not access control.
}

impl Flag {
  /// Stable display order for the generated flags folder.  Disk order is
  /// deliberately independent: `flags` remains a small, byte-stable vector.
  pub const ALL : [Flag; 3] = [
    Flag::Had_ID_Before_Import,
    Flag::Was_Overloaded,
    Flag::NoSearchMatching,
  ];

  pub fn wire_name (self) -> &'static str {
    match self {
      Flag::Had_ID_Before_Import => "hadId",
      Flag::Was_Overloaded       => "wasOverloaded",
      Flag::NoSearchMatching     => "noSearchMatching",
    } }

  pub fn from_wire_name (name : &str) -> Option<Flag> {
    Self::ALL . into_iter ()
      . find (|flag| flag . wire_name () == name) }

  pub fn herald_text (self) -> &'static str {
    match self {
      Flag::Had_ID_Before_Import =>
        "had ID before import",
      Flag::Was_Overloaded =>
        "was overloaded during org-roam import",
      Flag::NoSearchMatching =>
        "no search matching",
    } }

  pub fn is_mutable (self) -> bool {
    matches! (self, Flag::NoSearchMatching) }
}

pub fn flag_is_true (
  flags : &[Flag],
  flag : Flag,
) -> bool {
  flags . contains (&flag) }

/// Set one flag without perturbing the other entries' relative order.
/// True adds one copy at the end iff absent; false removes every copy so old,
/// hand-edited duplicate vectors are repaired by an explicit clear gesture.
pub fn set_flag (
  flags     : &mut Vec<Flag>,
  flag : Flag,
  value    : bool,
) {
  if value {
    if ! flags . contains (&flag) { flags . push (flag); }
  } else {
    flags . retain (|candidate| *candidate != flag); }}

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct Graphnode {
  // There is a 1-to-1 correspondence between Graphnodes and privacy telescopes (families of same-pid .skg files, one section per skgrepo; see docs/telescopes.org). Reading folds the sections into a Graphnode; writing unfolds it back into sections, byte-stably. The files are the only permanent data. Graphnode initializes the in-memory graph and Tantivy index.
  // The graph indexes this complete record for structural queries. Tantivy
  // receives the searchable subset. The filesystem remains authoritative.
  // PITFALL: 'MSV<T>' (Maybe-Specified Vector; see types/misc.rs) distinguishes 'Unspecified' ("user didn't mention this field") from 'Specified(vec![...])' ("user wants it to be this value, even if empty"). This matters when combining several Graphnodes (e.g. an instructionMerge, 'instructionMerge_fieldIntent', and 'supplement_unspecified_fields_from_disk'). PITFALL: since telescopes, the distinction is meaningful on disk too: a section that omits a field has no opinion about it (Unspecified), while under decompose each section records exactly the relationships recorded there -- so what a given section file shows is not the node's whole list, and an absent field in one section says nothing about the composition.

  pub title: String, // For a followed title, the unreachable-text placeholder ('UNREACHABLE_FOLLOWED_TITLE'): never text read through a fork chain.
  /// Which of title and body the node follows. A followed body is
  /// None. Copied from the home section's 'follows' list.
  pub followed_fields: FollowedFields,
  /// True when the selected title or body came from below the home.
  /// Precise title/body-text skgrepos remain a composition/save-time fact; runtime
  /// release decisions intentionally use this coarse flag.
  pub overPrivateText_telescope: bool,
  pub aliases: MSV<RelPartner<String>>, // A node can be searched for using its title or any of its aliases, and so far using its body text too. (I might later decide not to index bodies, or to give the choice to the user.) Each alias carries its relRepo.
  pub home_skgrepo: SkgrepoName, // skgrepo name, inferred from file location and SkgConfig
  pub pid: ID, // Primary ID. Determines filename, graph identity, Tantivy key, and map key. Never changes.
  pub extra_ids: Vec<ID>, // Extra IDs accumulated through nodeMerges. Usually empty.
  pub body: Option<String>, // Not indexed by the structural graph. The body is all text (if any) between the preceding org headline, to which it belongs, and the next (if there is a next).

  // Each relationship member carries the privacy level of the relationship
  // (see 'RelPartner'). List order is composition order.
  pub contains                     : Vec<RelPartner<ID>>, // See docs/data-model_technical.org.
  pub forks                        : MSV<RelPartner<ID>>, // See docs/data-model_technical.org.
  pub hides                        : MSV<RelPartner<ID>>, // See docs/data-model_technical.org.

  pub flags: Vec<Flag>,

  /// What a fork records of the note it was forked from; see
  /// [[./attribution.rs]].
  pub attribution: Option<Attribution>,
}

impl Graphnode {
  /// Each alias whose record the skgrepo restriction shows, in order.
  pub fn visible_aliases<'a> (
    &'a self,
    restriction : &'a SkgrepoRestriction,
  ) -> impl Iterator<Item = &'a RelPartner<String>> + 'a {
    SkgrepoRestriction::visible_records (restriction, self . aliases . or_default ()) }

  /// The node's list of 'relation', as a slice; None for links,
  /// which a graphnode does not record.
  pub fn rel_partners_for_relation (
    &self,
    relation : NodeRelation,
  ) -> Option<&[RelPartner<ID>]> {
    match relation {
      NodeRelation::Contains => Some ( &self . contains ),
      NodeRelation::Forks    => Some ( self . forks . or_default () ),
      NodeRelation::Hides    => Some ( self . hides . or_default () ),
      NodeRelation::LinksTo  => None, } }

  pub fn all_gnids (&self) -> impl Iterator<Item = &ID> {
    std::iter::once (&self . pid)
      . chain (self . extra_ids . iter()) }

  /// Make this node's ID list a stable set.  The primary ID is logically the
  /// first claim, so it never also appears among the extras; otherwise the
  /// first occurrence wins and the user's meaningful extra-ID order remains
  /// intact.  This is idempotent.
  pub fn normalize_gnids (
    &mut self,
  ) {
    self . extra_ids = self . normalized_extra_ids (); }

  pub fn normalized_extra_ids (
    &self,
  ) -> Vec<ID> {
    let mut seen : HashSet<ID> = HashSet::new ();
    seen . insert (self . pid . clone ());
    self . extra_ids . iter ()
      . filter_map ( |gnid| {
        if seen . insert (gnid . clone ()) { Some (gnid . clone ()) }
        else                             { None } } )
      . collect () }
}

//
// Functions
//

/// Normalize a node body: drop leading and trailing whitespace-only
/// lines (a line is whitespace-only iff it trims to empty); if nothing
/// remains, the body becomes 'None'. After this, "bodyless" is exactly
/// 'body == None' -- the invariant the substantive-mentioner predicate
/// relies on. Idempotent; enforced at every disk write ('GraphnodeOnDisk::from')
/// and on the in-memory save Graphnode ('into_graphnode'), with a
/// one-time migration ('data/bash/trim-node-bodies.org') for old data.
pub fn normalize_body (
  body : Option<String>,
) -> Option<String> {
  let s : String = body ?;
  let lines : Vec<&str> = s . lines () . collect ();
  let first : Option<usize> =
    lines . iter () . position ( |l| ! l . trim () . is_empty () );
  let last : Option<usize> =
    lines . iter () . rposition ( |l| ! l . trim () . is_empty () );
  match (first, last) {
    (Some (a), Some (b)) => Some ( lines [a ..= b] . join ("\n") ),
    _ => None, }}

/// Strips trailing whitespace (spaces, tabs, '\r') from each line,
/// then any trailing newlines from the whole body. Interior empty
/// lines survive; only the body's tail is trimmed. The tail trim
/// matches the canonical on-disk form: the YAML writer emits bodies
/// as strip-chomped block scalars, which cannot carry trailing
/// newlines, so keeping one would make the nodes the "strip body
/// whitespace" request returns ('strip_body_whitespace_on_disk', and
/// hence the refreshed caches) disagree with the files just written.
/// The stale check ('from_text/save_staleness.rs') trims a body with
/// it as a view reads the body back.
pub fn strip_trailing_whitespace_from_body (
  text : &str,
) -> String {
  text . split ('\n')
    . map (str::trim_end)
    . collect::<Vec<&str>> ()
    . join ("\n")
    . trim_end ()
    . to_string () }

/// Useful for making tests more readable.
pub fn empty_graphnode () -> Graphnode {
  Graphnode {
    title                        : String::new (),
    followed_fields              : FollowedFields::default (),
    overPrivateText_telescope               : false,
    aliases                      : MSV::Unspecified,
    home_skgrepo                 : SkgrepoName::from ("main"),
    pid                          : ID::new (""),
    extra_ids                    : Vec::new (),
    body                         : None,
    contains                     : Vec::new(),
    forks                        : MSV::Unspecified,
    hides                        : MSV::Unspecified,
    flags                        : Vec::new (),
    attribution                  : None,
  }}

#[cfg(test)]
#[path = "../../../tests/unit/graphnode.rs"]
mod tests;
