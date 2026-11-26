//! Core values of the privacy telescope (in comments: "telescope" =
//! privacy telescope and "section" = telescope section; recording
//! positions are named by skgrepos, ordered by privacy.
//!
//! One node = one ID = one telescope: a set of same-ID .skg files,
//! at most one per skgrepo ("sections"). Every relationship instance
//! is recorded in exactly one section, whose skgrepo is the relationship's
//! relRepo. On disk each ordered relation is one flat sequence of
//! items -- members and anchors -- whose role (base list vs
//! placement) follows from which section holds it, not from its
//! shape: the most public section mentioning a relation holds its
//! anchor-free base; a more private section's items before the first
//! anchor are its prepend, and each anchor starts a run inserted
//! after that member of the strictly-more-public compose. See
//! 'docs/telescopes.org', "What lives where".

use serde::{Serialize, Deserialize};

use crate::types::config::{SkgConfig, SkgrepoOwner};
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::{Flag, FollowedFields};
use crate::types::nodes::attribution::Attribution;
use crate::types::nodes::fs::GraphnodeOnDisk;

use std::collections::{HashMap, HashSet};
use std::fmt;

/// One node, as it sits on disk: its sections, in fold order
/// ('SkgConfig::ordered_skgrepos'): an owned telescope's most public
/// first, a foreign one's as the foreign manifests order them.
///
/// The point of the type is that "several files, one node" is a
/// value rather than a condition to be discovered. Before it,
/// grouping the same-pid files ended in an anonymous
/// 'Vec<(RepoName, GraphnodeOnDisk)>', and any function tempted to answer a
/// one-file question about a many-file node could do so without
/// anything forcing it to say which section it meant --- which is
/// how 'repo_from_disk' went on answering the pre-telescope
/// question long after telescopes arrived. New code meets a
/// 'Telescope' and has to choose.
///
/// Construction is checked against the config, so a value is always
/// nonempty, contains only same-pid sections at configured unique
/// skgrepos, and is ordered most public first. The home is therefore
/// unambiguously the first section.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Telescope {
  pid      : ID,
  sections : Vec<(SkgrepoName, GraphnodeOnDisk)>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum TelescopeConstructionError {
  Empty {
    pid : ID,
  },
  MixedPid {
    expected : ID,
    actual   : ID,
    skgrepo  : SkgrepoName,
  },
  UnknownSkgrepo {
    skgrepo : SkgrepoName,
  },
  DuplicateSkgrepo {
    skgrepo : SkgrepoName,
  },
  OutOfOrder {
    previous : SkgrepoName,
    next     : SkgrepoName,
  },
}

/// What one illegal section of a node says: a section in a skgrepo
/// of an owner other than the node's home's ('separate_illegal_sections').
/// An owned one is drawn, under the node, as an "ILLEGAL EDIT TO
/// FOREIGN NODE" child; this is what that child shows.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct IllegalEdit {
  pub skgrepo  : SkgrepoName,
  pub title    : Option<String>,
  pub body     : Option<String>,
  pub contains : Vec<ID>,
}

impl IllegalEdit {
  pub fn of_section (
    skgrepo : SkgrepoName,
    section : &GraphnodeOnDisk,
  ) -> IllegalEdit {
    IllegalEdit {
      skgrepo,
      title    : section . title . clone (),
      body     : section . body . clone (),
      contains : section . contains . iter ()
        . filter_map ( |item| match item {
          ListItem::Member (gnid) => Some ( gnid . clone () ),
          ListItem::Anchor { .. } => None } )
        . collect () } }
}

/// The sections of one PID that its home's owner did not write: each
/// a section in a skgrepo of another owner ('SkgrepoOwner'). Sections
/// of one PID in skgrepos of different owners are not one telescope;
/// the ones outside the home's owner's are illegal edits to it. The
/// owned ones are kept, to be drawn as illegal edits; the foreign ones
/// are ignored.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct IllegalSections {
  pub home    : SkgrepoName, // a skgrepo of the node's legitimate sections
  pub owned   : Vec<IllegalEdit>,
  pub foreign : Vec<SkgrepoName>,
}

/// The owner of the legitimate sections of a PID whose sections sit
/// in 'skgrepos': their one owner, if they have one; else the owner of
/// the foreign one declared first. A node with owned and foreign
/// sections is the foreign owner's, since only the user can have
/// written into another's node here: the user's sections are the
/// illegal edits. None for no skgrepos.
pub fn home_owner_of_sections<'a> (
  config   : &SkgConfig,
  skgrepos : impl Iterator<Item = &'a SkgrepoName>,
) -> Option<SkgrepoOwner> {
  let skgrepos : Vec<&SkgrepoName> = skgrepos . collect ();
  let owners : Vec<SkgrepoOwner> = skgrepos . iter ()
    . map ( |skgrepo| config . skgrepo_owner (skgrepo) )
    . collect ();
  let first : &SkgrepoOwner = owners . first () ?;
  if owners . iter () . all ( |owner| owner == first ) {
    return Some ( first . clone () ); }
  config . skgrepos_in_declaration_order () . iter ()
    . find ( |declared| skgrepos . contains (declared)
                        && ! config . skgrepo_is_owned (declared) )
    . map ( |declared| config . skgrepo_owner (declared) ) }

/// The sections of one PID that form its telescope, those of its
/// home's owner ('home_owner_of_sections'), in input order, and the
/// rest, its illegal sections, if any.
pub fn separate_illegal_sections (
  sections : Vec<(SkgrepoName, GraphnodeOnDisk)>,
  config   : &SkgConfig,
) -> ( Vec<(SkgrepoName, GraphnodeOnDisk)>,
       Option<IllegalSections> ) {
  let Some (home_owner) : Option<SkgrepoOwner> =
    home_owner_of_sections (
      config, sections . iter () . map ( |(skgrepo, _)| skgrepo ))
    else { return (sections, None); };
  let mut legitimate : Vec<(SkgrepoName, GraphnodeOnDisk)> = Vec::new ();
  let mut owned : Vec<IllegalEdit> = Vec::new ();
  let mut foreign : Vec<SkgrepoName> = Vec::new ();
  for (skgrepo, node_fs) in sections {
    if config . skgrepo_owner (&skgrepo) == home_owner {
      legitimate . push (( skgrepo, node_fs )); }
    else if config . skgrepo_is_owned (&skgrepo) {
      owned . push ( IllegalEdit::of_section (skgrepo, &node_fs) ); }
    else {
      foreign . push (skgrepo); }}
  let illegal : Option<IllegalSections> =
    if owned . is_empty () && foreign . is_empty () { None }
    else { Some ( IllegalSections {
      home : legitimate . first ()
        . map ( |(skgrepo, _)| skgrepo . clone () )
        . expect ("the home owner has a section"),
      owned, foreign } ) };
  (legitimate, illegal) }

impl fmt::Display for TelescopeConstructionError {
  fn fmt (
    &self,
    f : &mut fmt::Formatter<'_>,
  ) -> fmt::Result {
    match self {
      TelescopeConstructionError::Empty { pid } =>
        write! ( f, "Telescope '{}' has no sections.", pid ),
      TelescopeConstructionError::MixedPid {
        expected, actual, skgrepo } =>
        write! ( f,
          "Telescope '{}' contains a section from repo '{}' whose embedded pid is '{}'.",
          expected, skgrepo, actual ),
      TelescopeConstructionError::UnknownSkgrepo { skgrepo } =>
        write! ( f,
          "Telescope contains a section from unconfigured repo '{}'.",
          skgrepo ),
      TelescopeConstructionError::DuplicateSkgrepo { skgrepo } =>
        write! ( f,
          "Telescope contains more than one section from repo '{}'.",
          skgrepo ),
      TelescopeConstructionError::OutOfOrder { previous, next } =>
        write! ( f,
          "Telescope sections are out of fold order: '{}' precedes '{}'.",
          previous, next ), }} }

impl std::error::Error for TelescopeConstructionError {
}

impl Telescope {
  pub fn try_new (
    pid      : ID,
    sections : Vec<(SkgrepoName, GraphnodeOnDisk)>,
    config   : &SkgConfig,
  ) -> Result<Telescope, TelescopeConstructionError> {
    if sections . is_empty () {
      return Err ( TelescopeConstructionError::Empty { pid } ); }
    let positions : HashMap<SkgrepoName, usize> =
      config . ordered_skgrepos () . into_iter () . enumerate ()
      . map ( |(position, skgrepo)| (skgrepo, position) )
      . collect ();
    let mut seen_skgrepos : HashSet<SkgrepoName> = HashSet::new ();
    let mut previous : Option<(usize, SkgrepoName)> = None;
    for (skgrepo, node_fs) in &sections {
      if node_fs . pid != pid {
        return Err ( TelescopeConstructionError::MixedPid {
          expected : pid,
          actual   : node_fs . pid . clone (),
          skgrepo  : skgrepo . clone (), } ); }
      let position : usize = * positions . get (skgrepo)
        . ok_or_else ( || TelescopeConstructionError::UnknownSkgrepo {
          skgrepo : skgrepo . clone (), } ) ?;
      if ! seen_skgrepos . insert ( skgrepo . clone () ) {
        return Err ( TelescopeConstructionError::DuplicateSkgrepo {
          skgrepo : skgrepo . clone (), } ); }
      if let Some ((previous_position, previous_skgrepo)) = &previous {
        if *previous_position >= position {
          return Err ( TelescopeConstructionError::OutOfOrder {
            previous : previous_skgrepo . clone (),
            next     : skgrepo . clone (), } ); }}
      previous = Some (( position, skgrepo . clone () )); }
    Ok ( Telescope { pid, sections } ) }

  pub fn pid (
    &self,
  ) -> &ID {
    &self . pid }

  /// The most public section's skgrepo.
  pub fn home (
    &self,
  ) -> &SkgrepoName {
    & self . sections . first ()
      . expect ("Telescope construction guarantees a section") . 0 }

  pub fn sections (
    &self,
  ) -> &[(SkgrepoName, GraphnodeOnDisk)] {
    &self . sections }

  /// Every extra id any section claims, first occurrence first.
  /// Unioned across sections rather than read from the home alone:
  /// extra ids are home-section data by convention, and a stray one
  /// elsewhere should still resolve rather than silently dangle.
  pub fn extra_ids (
    &self,
  ) -> Vec<ID> {
    let mut extra_ids : Vec<ID> = Vec::new ();
    for (_, node_fs) in &self . sections {
      for e in &node_fs . extra_ids {
        if ! extra_ids . contains (e) {
          extra_ids . push ( e . clone () ); }} }
    extra_ids }

  /// Every flag any section carries, first
  /// occurrence first. Unioned defensively, like 'extra_ids'.
  pub fn flags (
    &self,
  ) -> Vec<Flag> {
    let mut flags : Vec<Flag> = Vec::new ();
    for (_, node_fs) in &self . sections {
      for m in &node_fs . flags {
        if ! flags . contains (m) {
          flags . push ( m . clone () ); }} }
    flags }

  /// The attribution the first section carrying one holds: the home's,
  /// where it is written, by convention.
  pub fn attribution (
    &self,
  ) -> Option<Attribution> {
    self . sections . iter ()
      . find_map ( |(_, node_fs)| node_fs . attribution . clone () ) }

  /// The sections in the form the composition consumes, order preserved.
  pub fn into_slices (
    self,
  ) -> Vec<(SkgrepoName, SectionSlices)> {
    self . sections . into_iter ()
      . map ( |(skgrepo, node_fs)|
              (skgrepo, node_fs . into_section_slices ()) )
      . collect () }
}

/// One entry of an ordered relation's stored sequence.
///
/// SERIALIZATION ('docs/api-and-formats.org', "The .skg file format"):
/// the sequence is one YAML list, one entry per
/// line -- a member is a bare ID line ("- ID"), an anchor a one-key
/// map line ("- anchor: ID"). Members therefore render identically
/// in every section, so a membership moving between sections diffs
/// as a clean one-line delete/add pair, and anchors look visibly
/// different. Serde: untagged, so a plain string parses as Member
/// and the map as Anchor.
#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize)]
#[serde(untagged)]
pub enum ListItem {
  Member (ID),
  /// Names a member of the strictly-more-public compose; the items
  /// after it (until the next anchor) insert immediately after that
  /// member. Illegal in an unordered relation and in the most public
  /// section mentioning the relation (where it degrades per the
  /// dangling-anchor fallback, with a warning).
  Anchor {
    anchor : ID,
  },
}

impl<'de> Deserialize<'de> for ListItem {
  /// Manual rather than derive(untagged): untagged deserialization
  /// buffers into a self-describing form in which a plain YAML
  /// scalar like `11` is an integer, so `Member(ID)` (a String
  /// newtype) would reject numeric-looking IDs that the old direct
  /// Vec<ID> path accepted. Any scalar is a member; a one-key
  /// {anchor: ...} map is an anchor.
  fn deserialize<D> (
    deserializer : D,
  ) -> Result<ListItem, D::Error>
  where D : serde::Deserializer<'de> {
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Scalar {
      S (String),
      I (i64),
      F (f64),
      B (bool),
    }
    impl Scalar {
      fn into_gnid (self) -> ID {
        match self {
          Scalar::S (s) => ID (s),
          Scalar::I (i) => ID ( i . to_string () ),
          Scalar::F (f) => ID ( f . to_string () ),
          Scalar::B (b) => ID ( b . to_string () ), }}}
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum Raw {
      Anchor { anchor : Scalar },
      Member (Scalar),
    }
    Ok ( match Raw::deserialize (deserializer) ? {
      Raw::Anchor { anchor } =>
        ListItem::Anchor { anchor : anchor . into_gnid () },
      Raw::Member (s) =>
        ListItem::Member ( s . into_gnid () ), } ) }}

/// What one section contributes to its node, in section-local form.
/// This is the parsed shape of a section file's list fields; the
/// serde wiring of GraphnodeOnDisk to this shape lands with the rest of the
/// section format. Ordered relations carry items (anchors legal);
/// unordered relations and aliases carry plain members.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct SectionSlices {
  pub title                        : Option<String>,
  pub follows                      : FollowedFields, // what the section's 'follows' lists; only the home's counts
  pub body                         : Option<String>,
  pub aliases                      : Option<Vec<String>>,
  pub contains                     : Option<Vec<ListItem>>,
  pub forks                        : Option<Vec<ListItem>>,
  pub hides                        : Option<Vec<ID>>,
}

/// Nonfatal compose trouble. The compose is total: junk degrades to one of
/// these, never to an error or a panic, because a dangling anchor
/// can arise from two perfectly correct saves on different machines
/// ('docs/api-and-formats.org', "The .skg file format").
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum CompositionWarning {
  /// An anchor named no member of the strictly-more-public compose.
  /// Its run attached after the preceding run (or the prepend).
  DanglingAnchor { anchor : ID },
  /// An anchor appeared in the most public section that mentions
  /// the relation -- there is no more-public compose to anchor into.
  /// Handled exactly like a dangling anchor.
  AnchorInBase { anchor : ID },
  /// The same member appeared in two skgrepos; the more public
  /// occurrence won.
  DuplicateMember { member : ID },
  /// The home -- the most public section -- carries no title, so
  /// the text sits at 'title_at', where a reader restricted to the
  /// home skgrepo cannot see it. Distinct from 'NonHomeTitle' (a
  /// stray second title) and 'MissingTitle' (no title anywhere).
  TitleBelowHome {
    home     : crate::types::misc::SkgrepoName,
    title_at : crate::types::misc::SkgrepoName,
  },
  /// The selected body is below the home. Title and body select
  /// independently, so this may occur with a title at home.
  BodyBelowHome {
    home    : crate::types::misc::SkgrepoName,
    body_at : crate::types::misc::SkgrepoName,
  },
  /// A section below the one holding the title carried a title too;
  /// the more public one won.
  NonHomeTitle {
    skgrepo      : crate::types::misc::SkgrepoName,
    selected_at : crate::types::misc::SkgrepoName,
  },
  /// A later section carried a body; the more-public selected body won.
  NonHomeBody {
    skgrepo      : crate::types::misc::SkgrepoName,
    selected_at : crate::types::misc::SkgrepoName,
  },
  /// No section carried a title.
  MissingTitle,
  /// The home lists under 'follows' a field it also holds ('fields'):
  /// the held text was kept, and the field is not followed.
  FollowsAndHolds {
    skgrepo : crate::types::misc::SkgrepoName,
    fields  : FollowedFields,
  },
  /// A section below the home lists fields under 'follows', which
  /// only the home may; it was ignored.
  FollowsBelowHome {
    home    : crate::types::misc::SkgrepoName,
    skgrepo : crate::types::misc::SkgrepoName,
  },
}

impl std::fmt::Display for CompositionWarning {
  fn fmt (
    &self,
    f : &mut std::fmt::Formatter<'_>,
  ) -> std::fmt::Result {
    match self {
      CompositionWarning::DanglingAnchor { anchor } =>
        write! ( f,
          "dangling anchor '{}': it named no member of any more public section, so its run attached after the preceding run (or the prepend)",
          anchor ),
      CompositionWarning::AnchorInBase { anchor } =>
        write! ( f,
          "anchor '{}' appeared in the most public section mentioning its relation, where there is no more public fold to anchor into; handled like a dangling anchor",
          anchor ),
      CompositionWarning::DuplicateMember { member } =>
        write! ( f,
          "member '{}' appeared in two repos; the more public occurrence won",
          member ),
      CompositionWarning::TitleBelowHome { home, title_at } =>
        write! ( f,
          "title below the home: the home '{}' carries no title, so this node's text sits at '{}', invisible to anyone reading at '{}'. A node's text belongs in its most public section. A save of this node is refused until the files are repaired by hand: either move the title up to '{}', or delete the '{}' section if it holds nothing else.",
          home, title_at, home, home, home ),
      CompositionWarning::BodyBelowHome { home, body_at } =>
        write! ( f,
          "body below the home: the home is '{}', but the selected body sits at '{}'; restricted readers at '{}' cannot see it",
          home, body_at, home ),
      CompositionWarning::NonHomeTitle { skgrepo, selected_at } =>
        write! ( f,
          "section '{}' carried a later title; the more public title selected from '{}' won",
          skgrepo, selected_at ),
      CompositionWarning::NonHomeBody { skgrepo, selected_at } =>
        write! ( f,
          "section '{}' carried a later body; the more public body selected from '{}' won",
          skgrepo, selected_at ),
      CompositionWarning::MissingTitle =>
        write! ( f, "no section carried a title" ),
      CompositionWarning::FollowsAndHolds { skgrepo, fields } =>
        write! ( f,
          "the home '{}' lists its {} under 'follows' and also holds it, so the held text was kept and nothing was followed for it. Repair the file by hand: delete the held text to follow the original's, or the entry under 'follows' to keep it.",
          skgrepo, fields . in_words () ),
      CompositionWarning::FollowsBelowHome { home, skgrepo } =>
        write! ( f,
          "section '{}' lists fields under 'follows', which only the home '{}' may; it was ignored. Delete the key from that section by hand.",
          skgrepo, home ), }}}

#[cfg(test)]
mod telescope_construction_tests {
  use super::{Telescope, TelescopeConstructionError};
  use crate::types::config::{SkgConfig, Skgrepo};
  use crate::types::misc::{ID, SkgrepoName};
  use crate::types::nodes::fs::GraphnodeOnDisk;

  use std::collections::HashMap;
  use std::path::PathBuf;

  fn skgrepo (
    name : &str,
  ) -> SkgrepoName {
    SkgrepoName::from (name) }

  fn node_fs (
    pid : &str,
  ) -> GraphnodeOnDisk {
    GraphnodeOnDisk {
      title                        : Some ("title" . to_string ()),
      follows                      : Vec::new (),
      aliases                      : Vec::new (),
      pid                          : ID::from (pid),
      extra_ids                    : Vec::new (),
      body                         : None,
      contains                     : Vec::new (),
      forks                        : Vec::new (),
      hides                        : Vec::new (),
      flags                        : Vec::new (),
      attribution                  : None, } }

  fn config () -> SkgConfig {
    let ordered : Vec<SkgrepoName> =
      ["public", "trusted", "private"] . into_iter ()
      . map (skgrepo) . collect ();
    let skgrepos : HashMap<SkgrepoName, Skgrepo> =
      ordered . iter () . cloned ()
      . map ( |name| {
        ( name . clone (),
          Skgrepo {
            path         : PathBuf::from ( &name . 0 ),
            name,
            abbreviation : None,
            owned        : true, } ) } )
      . collect ();
    let mut config : SkgConfig =
      SkgConfig::dummyFromSkgrepos (skgrepos);
    config . skgrepo_order = ordered;
    config }

  #[test]
  fn checked_constructor_accepts_only_the_documented_shape () {
    let config : SkgConfig = config ();
    let valid : Telescope = Telescope::try_new (
      ID::from ("N"),
      vec! [ (skgrepo ("public"), node_fs ("N")),
             (skgrepo ("private"), node_fs ("N")) ],
      &config ) . unwrap ();
    assert_eq! ( valid . pid (), &ID::from ("N") );
    assert_eq! ( valid . home (), &skgrepo ("public") );
    assert_eq! ( valid . sections () . len (), 2 );

    assert! ( matches! (
      Telescope::try_new ( ID::from ("N"), Vec::new (), &config ),
      Err (TelescopeConstructionError::Empty { .. }) ));
    assert! ( matches! (
      Telescope::try_new (
        ID::from ("N"),
        vec! [ (skgrepo ("private"), node_fs ("N")),
               (skgrepo ("public"), node_fs ("N")) ],
        &config ),
      Err (TelescopeConstructionError::OutOfOrder { .. }) ));
    assert! ( matches! (
      Telescope::try_new (
        ID::from ("N"),
        vec! [ (skgrepo ("public"), node_fs ("N")),
               (skgrepo ("public"), node_fs ("N")) ],
        &config ),
      Err (TelescopeConstructionError::DuplicateSkgrepo { .. }) ));
    assert! ( matches! (
      Telescope::try_new (
        ID::from ("N"),
        vec! [ (skgrepo ("unknown"), node_fs ("N")) ],
        &config ),
      Err (TelescopeConstructionError::UnknownSkgrepo { .. }) ));
    assert! ( matches! (
      Telescope::try_new (
        ID::from ("N"),
        vec! [ (skgrepo ("public"), node_fs ("other")) ],
        &config ),
      Err (TelescopeConstructionError::MixedPid { .. }) ));
  }
}
