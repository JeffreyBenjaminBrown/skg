//! The composition: sections (per-repo slices, most public first) -> the
//! node's effective lists of relation partners. Total and deterministic: junk
//! degrades to 'CompositionWarning's, never errors (see types.rs).
//!
//! Semantics, per ordered relation: the composition through skgrepo k is
//! exactly what a repo-k viewer sees. The most public section
//! mentioning the relation contributes the base list; each more
//! private section's prepend lands at the front, and each of its
//! runs lands immediately after its anchor -- an anchor being any
//! member of the strictly-more-public compose, matched through the
//! caller's 'resolve' (extra-ids: 'pid_of'; identity in tests).
//! Runs sharing an anchor concatenate in file order. A dangling run
//! attaches after the run that precedes it in the file, or joins the
//! prepend if it is first ('docs/api-and-formats.org', "The .skg file
//! format").
//!
//! Unordered relations (hides) and aliases: union in
//! Skgrepo order; a member repeated across skgrepos keeps its most
//! public occurrence, with a warning.
//!
//! Title and body: the first section in fold order that holds one
//! selects it, except that a field the home follows and does not hold
//! counts as selected at the home: the node holds the unreachable-text
//! placeholder ('UNREACHABLE_FOLLOWED_TITLE') for a followed title and
//! no body for a followed body ('docs/api-and-formats.org', "The .skg
//! file format").

use crate::consts::UNREACHABLE_FOLLOWED_TITLE;
use crate::telescope::types::{CompositionWarning, ListItem, SectionSlices, Telescope};
use crate::types::misc::{ID, MSV, RelPartner, SkgrepoName};
use crate::types::nodes::complete::{Flag, FollowedFields, Graphnode};
use crate::types::nodes::attribution::Attribution;

use std::collections::{HashMap, HashSet};
use std::io;

/// The compose of one node's sections, as effective lists of relation partners plus
/// title/body text. Field names mirror 'Graphnode'.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ComposedNode {
  pub title                        : Option<String>, // None for a followed title
  pub title_skgrepo                : Option<SkgrepoName>, // the home, for a followed title
  pub followed_fields              : FollowedFields,
  pub body                         : Option<String>,
  pub body_skgrepo                 : Option<SkgrepoName>,
  pub home                         : Option<SkgrepoName>,
  // None = no section mentioned the field (lowers to
  // MSV::Unspecified); contains has no such distinction, like
  // Graphnode's.
  pub aliases                      : Option<Vec<RelPartner<String>>>,
  pub contains                     : Vec<RelPartner<ID>>,
  pub forks                        : Option<Vec<RelPartner<ID>>>,
  pub hides                        : Option<Vec<RelPartner<ID>>>,
}

/// The compose entry point: one telescope on disk -> the effective
/// node, plus whatever the composition complained about. 'resolve' maps
/// extra ids to pids for anchor resolution and must be built from
/// the whole corpus, not just this telescope (else a nodeMerge can
/// dangle an anchor).
///
/// Errors only when no section anywhere carries a title and the home
/// does not follow its title. A title present but below the home
/// composes fine, carrying a 'TitleBelowHome' warning.
pub fn compose_telescope_collecting_warnings (
  telescope : Telescope,
  resolve   : &dyn Fn (&ID) -> ID,
) -> io::Result<(Graphnode, Vec<CompositionWarning>)> {
  let pid       : ID                = telescope . pid () . clone ();
  let extra_ids : Vec<ID>           = telescope . extra_ids ();
  let flags     : Vec<Flag> = telescope . flags ();
  let attribution : Option<Attribution> = telescope . attribution ();
  let (composed, warnings) : (ComposedNode, Vec<CompositionWarning>) =
    compose_sections ( & telescope . into_slices (), resolve );
  let mut node : Graphnode = graphnode_from_composition (
    pid . clone (), extra_ids, flags, attribution, composed )
    . ok_or_else ( || io::Error::new (
      io::ErrorKind::InvalidData,
      format! ("Telescope '{}' has no title in any section.",
               pid ))) ?;
  node . normalize_gnids ();
  Ok (( node, warnings )) }

/// 'compose_telescope_collecting_warnings', with the warnings logged
/// rather than returned -- for callers with no way to report them.
pub fn compose_telescope (
  telescope : Telescope,
  resolve   : &dyn Fn (&ID) -> ID,
) -> io::Result<Graphnode> {
  let pid : ID = telescope . pid () . clone ();
  let (node, warnings) : (Graphnode, Vec<CompositionWarning>) =
    compose_telescope_collecting_warnings ( telescope, resolve ) ?;
  for w in &warnings {
    tracing::warn! ( pid = %pid, warning = %w,
                     "telescope fold warning" ); }
  Ok (node) }

/// The compose as a Graphnode. None iff the telescope has no
/// sections at all, or no section carried a title anywhere and the
/// home does not follow its title -- the caller decides whether that
/// is a hard load error (it is, at init) or a warning. A title present
/// but below the home is not such a case: it composes, carrying a
/// 'TitleBelowHome' warning. A followed title is the unreachable-text
/// placeholder, a followed body none.
pub fn graphnode_from_composition (
  pid       : ID,
  extra_ids : Vec<ID>,
  flags       : Vec<Flag>,
  attribution : Option<Attribution>,
  composed    : ComposedNode,
) -> Option<Graphnode> {
  let home                      : SkgrepoName = composed . home ?;
  let overPrivateText_telescope : bool =
    composed . title_skgrepo . as_ref () != Some (&home)
    || composed . body_skgrepo . as_ref ()
       .map ( |skgrepo| skgrepo != &home )
       .unwrap_or (false);
  let msv = |o : Option<Vec<RelPartner<ID>>>|
  -> MSV<RelPartner<ID>> {
    match o {
      None     => MSV::Unspecified,
      Some (v) => MSV::Specified (v), }};
  let followed_fields : FollowedFields = composed . followed_fields;
  Some ( Graphnode {
    title                        :
      if followed_fields . title {
        UNREACHABLE_FOLLOWED_TITLE . to_string () }
      else { composed . title ? },
    followed_fields,
    overPrivateText_telescope,
    aliases                      : match composed . aliases {
      None     => MSV::Unspecified,
      Some (v) => MSV::Specified (v), },
    home_skgrepo                       : home,
    pid,
    extra_ids,
    body                         : composed . body,
    contains                     : composed . contains,
    forks                        : msv ( composed . forks ),
    hides                        :
      msv ( composed . hides ),
    flags,
    attribution, } ) }

/// Compose sections (already in fold order, most public first -- the
/// caller orders them via 'SkgConfig::ordered_skgrepos') into effective
/// lists. 'resolve' maps any ID to its primary ID ('pid_of');
/// anchors and members are compared through it.
pub fn compose_sections (
  sections : &[(SkgrepoName, SectionSlices)],
  resolve  : &dyn Fn (&ID) -> ID,
) -> (ComposedNode, Vec<CompositionWarning>) {
  let mut warnings : Vec<CompositionWarning> = Vec::new ();
  let mut composed : ComposedNode = ComposedNode::default ();
  { // Title/body text select independently: the first title and first body
    // in fold order win. The home remains the first section,
    // whether or not it carries either scalar. A field the home
    // follows and does not hold is selected at the home, holding no
    // text, so a later section's text for it is not selected.
    composed . home = sections . first ()
      . map ( |(skgrepo, _)| skgrepo . clone () );
    composed . followed_fields = followed_at_home (sections);
    if composed . followed_fields . title {
      composed . title_skgrepo = composed . home . clone (); }
    if composed . followed_fields . body {
      composed . body_skgrepo = composed . home . clone (); }
    for (position, (skgrepo, section)) in sections . iter () . enumerate () {
      follows_warnings (
        position == 0, skgrepo, section, &composed . home, &mut warnings );
      // One loop, title then body per section: the warnings interleave so.
      select_text_scalar (
        skgrepo, &section . title, &composed . home,
        &mut composed . title, &mut composed . title_skgrepo,
        |home, title_at| CompositionWarning::TitleBelowHome { home, title_at },
        |skgrepo, selected_at| CompositionWarning::NonHomeTitle { skgrepo, selected_at },
        &mut warnings );
      select_text_scalar (
        skgrepo, &section . body, &composed . home,
        &mut composed . body, &mut composed . body_skgrepo,
        |home, body_at| CompositionWarning::BodyBelowHome { home, body_at },
        |skgrepo, selected_at| CompositionWarning::NonHomeBody { skgrepo, selected_at },
        &mut warnings ); }
    if composed . title . is_none () && ! composed . followed_fields . title {
      warnings . push ( CompositionWarning::MissingTitle ); }}
  composed . contains = compose_ordered (
    sections, |s| s . contains . as_deref (),
    resolve, &mut warnings );
  let mentioned = |proj : &dyn Fn (&SectionSlices) -> bool| -> bool {
    sections . iter () . any ( |(_, s)| proj (s) ) };
  composed . forks =
    if mentioned ( &|s| s . forks . is_some () ) {
      Some ( compose_ordered (
        sections, |s| s . forks . as_deref (),
        resolve, &mut warnings ) ) }
    else { None };
  composed . hides =
    if mentioned ( &|s| s . hides . is_some () ) {
      Some ( compose_unordered (
        sections, |s| s . hides . as_deref (),
        resolve, &mut warnings ) ) }
    else { None };
  composed . aliases = compose_aliases (sections, &mut warnings);
  (composed, warnings) }

/// The fields the home section (the first) lists under 'follows' and
/// does not hold: the node's followed fields. A field it lists and
/// holds is kept ('CompositionWarning::FollowsAndHolds').
fn followed_at_home (
  sections : &[(SkgrepoName, SectionSlices)],
) -> FollowedFields {
  let Some ((_, home)) = sections . first () else {
    return FollowedFields::default (); };
  FollowedFields {
    title : home . follows . title && home . title . is_none (),
    body  : home . follows . body  && home . body  . is_none (), }}

/// One section's warnings about its 'follows' list: at the home
/// ('is_home'), 'FollowsAndHolds' for the fields it lists and holds;
/// below it, 'FollowsBelowHome' for any list at all. One warning per
/// section at most.
fn follows_warnings (
  is_home  : bool,
  skgrepo  : &SkgrepoName,
  section  : &SectionSlices,
  home     : &Option<SkgrepoName>,
  warnings : &mut Vec<CompositionWarning>,
) {
  if section . follows . is_none () { return; }
  if is_home {
    let held_and_followed : FollowedFields = FollowedFields {
      title : section . follows . title && section . title . is_some (),
      body  : section . follows . body  && section . body  . is_some (), };
    if ! held_and_followed . is_none () {
      warnings . push ( CompositionWarning::FollowsAndHolds {
        skgrepo : skgrepo . clone (),
        fields  : held_and_followed } ); }}
  else {
    warnings . push ( CompositionWarning::FollowsBelowHome {
      home    : home . clone () . expect ("a section establishes the home"),
      skgrepo : skgrepo . clone () } ); }}

/// One section's turn at a text scalar (its title or its body,
/// 'text'): the first section in fold order to carry one selects it,
/// into 'selected' and 'selected_at', with the warning 'below_home'
/// (home, where it sits) when that section is not the home; a later
/// one is not selected, with the warning 'not_selected' (this
/// section's skgrepo, where the selected one sits).
fn select_text_scalar (
  skgrepo      : &SkgrepoName,
  text         : &Option<String>,
  home         : &Option<SkgrepoName>,
  selected     : &mut Option<String>,
  selected_at  : &mut Option<SkgrepoName>,
  below_home   : impl Fn (SkgrepoName, SkgrepoName) -> CompositionWarning,
  not_selected : impl Fn (SkgrepoName, SkgrepoName) -> CompositionWarning,
  warnings     : &mut Vec<CompositionWarning>,
) {
  let Some (text) : &Option<String> = text else { return; };
  match selected_at {
    None => {
      *selected = Some (text . clone ());
      *selected_at = Some (skgrepo . clone ());
      if home . as_ref () != Some (skgrepo) {
        warnings . push ( below_home (
          home . clone () . expect ("a section establishes the home"),
          skgrepo . clone () )); }}
    Some (selected_at) =>
      warnings . push ( not_selected (
        skgrepo . clone (), selected_at . clone () )), }}

/// The aliases' compose, None if no section mentions them: a union
/// like the unordered relations', but members are strings, deduped
/// verbatim.
fn compose_aliases (
  sections : &[(SkgrepoName, SectionSlices)],
  warnings : &mut Vec<CompositionWarning>,
) -> Option<Vec<RelPartner<String>>> {
  if ! sections . iter () . any ( |(_, s)| s . aliases . is_some () ) {
    return None; }
  let mut seen : HashSet<String> =
    HashSet::new ();
  let mut out : Vec<RelPartner<String>> = Vec::new ();
  for (skgrepo, s) in sections {
    if let Some (aliases) = &s . aliases {
      for a in aliases {
        if seen . insert ( a . clone () ) {
          out . push ( RelPartner::at_relRepo (
            skgrepo . clone (), a . clone () )); }
        else {
          // No per-alias id to report; reuse DuplicateMember with
          // a synthetic ID carrying the alias text.
          warnings . push ( CompositionWarning::DuplicateMember {
            member : ID ( a . clone () ) } ); }}}}
  Some (out) }

/// One ordered relation's compose. 'slice_of' projects a section's
/// stored item sequence for this relation (None = no opinion).
fn compose_ordered (
  sections : &[(SkgrepoName, SectionSlices)],
  slice_of : impl Fn (&SectionSlices) -> Option<&[ListItem]>,
  resolve  : &dyn Fn (&ID) -> ID,
  warnings : &mut Vec<CompositionWarning>,
) -> Vec<RelPartner<ID>> {
  let mut effective : Vec<RelPartner<ID>> = Vec::new ();
  let mut any_section_yet : bool = false;
  for (skgrepo, s) in sections {
    let Some (items) = slice_of (s) else { continue; };
    let is_base : bool = ! any_section_yet;
    any_section_yet = true;
    let members_so_far : HashSet<ID> =
      effective . iter ()
      . map ( |m| resolve ( &m . member ) )
      . collect ();
    let (prepend, queues) : (Vec<ID>, HashMap<ID, Vec<ID>>) =
      prepend_and_anchored_runs (
        items, &members_so_far, resolve, is_base, warnings );
    effective = splice_section_runs (
      effective, members_so_far, skgrepo, prepend, queues, resolve,
      warnings ); }
  effective }

/// The compose through one more section: 'effective' (the compose of
/// the more public sections, whose members, resolved, are
/// 'members_so_far') with the section's 'prepend' at the front
/// and each run of 'queues' right after its anchor, each new member at
/// the section's 'skgrepo'. A member already in the compose, or
/// earlier in this section, is dropped with a 'DuplicateMember'
/// warning.
fn splice_section_runs (
  effective      : Vec<RelPartner<ID>>,
  members_so_far : HashSet<ID>,
  skgrepo        : &SkgrepoName,
  prepend    : Vec<ID>,
  mut queues : HashMap<ID, Vec<ID>>,
  resolve    : &dyn Fn (&ID) -> ID,
  warnings   : &mut Vec<CompositionWarning>,
) -> Vec<RelPartner<ID>> {
  // Dedup against the composition so far and within this section.
  let mut seen : HashSet<ID> = members_so_far;
  let mut keep = |gnid : &ID, warnings : &mut Vec<CompositionWarning>|
  -> bool {
    if seen . insert ( resolve (gnid) ) { true }
    else {
      warnings . push ( CompositionWarning::DuplicateMember {
        member : gnid . clone () } );
      false }};
  let mut next : Vec<RelPartner<ID>> =
    Vec::with_capacity ( effective . len ()
                         + prepend . len () );
  for gnid in prepend {
    if keep (&gnid, warnings) {
      next . push ( RelPartner::at_relRepo (
        skgrepo . clone (), gnid )); }}
  for m in effective {
    let key : ID = resolve ( &m . member );
    next . push (m);
    if let Some (queue) = queues . remove (&key) {
      for gnid in queue {
        if keep (&gnid, warnings) {
          next . push ( RelPartner::at_relRepo (
            skgrepo . clone (), gnid )); }} }}
  next }

/// One section's items for an ordered relation, parsed into its
/// prepend and, for each anchor (resolved) that names a member of
/// 'members_so_far' (the compose of the more public sections, each
/// member resolved), the run to
/// insert after that member. Runs sharing an anchor concatenate in
/// file order; a dangling anchor's run attaches after the preceding
/// run (or joins the prepend). 'is_base': no more public section
/// mentions the relation, so every anchor is out of place.
fn prepend_and_anchored_runs (
  items          : &[ListItem],
  members_so_far : &HashSet<ID>,
  resolve        : &dyn Fn (&ID) -> ID,
  is_base        : bool,
  warnings       : &mut Vec<CompositionWarning>,
) -> (Vec<ID>, HashMap<ID, Vec<ID>>) {
  let mut prepend : Vec<ID> = Vec::new ();
  let mut queues : HashMap<ID, Vec<ID>> = HashMap::new ();
  enum Dest { Prepend, Queue (ID) }
  let mut dest : Dest = Dest::Prepend;
  for item in items {
    match item {
      ListItem::Anchor { anchor : a } => {
        let key : ID = resolve (a);
        if is_base {
          warnings . push ( CompositionWarning::AnchorInBase {
            anchor : a . clone () } );
          // fall through to the dangling handling below
        }
        if members_so_far . contains (&key) {
          if ! queues . contains_key (&key) {
            queues . insert ( key . clone (), Vec::new () ); }
          dest = Dest::Queue (key);
        } else {
          if ! is_base { // base already warned above
            warnings . push ( CompositionWarning::DanglingAnchor {
              anchor : a . clone () } ); }
          // Fallback: keep writing into whatever preceded this
          // run -- the previous run's queue, or the prepend.
        }}
      ListItem::Member (gnid) => {
        match &dest {
          Dest::Prepend    => prepend . push ( gnid . clone () ),
          Dest::Queue (k)  =>
            queues . get_mut (k) . expect ("queue exists")
            . push ( gnid . clone () ), }} }}
  (prepend, queues) }

/// One unordered relation's compose: union in skgrepo order, most public
/// occurrence winning.
fn compose_unordered (
  sections : &[(SkgrepoName, SectionSlices)],
  slice_of : impl Fn (&SectionSlices) -> Option<&[ID]>,
  resolve  : &dyn Fn (&ID) -> ID,
  warnings : &mut Vec<CompositionWarning>,
) -> Vec<RelPartner<ID>> {
  let mut seen : HashSet<ID> =
    HashSet::new ();
  let mut out : Vec<RelPartner<ID>> = Vec::new ();
  for (skgrepo, s) in sections {
    let Some (members) = slice_of (s) else { continue; };
    for gnid in members {
      if seen . insert ( resolve (gnid) ) {
        out . push ( RelPartner::at_relRepo (
          skgrepo . clone (), gnid . clone () ));
      } else {
        warnings . push ( CompositionWarning::DuplicateMember {
          member : gnid . clone () } ); }}}
  out }
