//! The relationship-herald semantic facts, emitted for the client to
//! render however it likes. The server sends what relates to what (per
//! relation, per side: a member count and which tracked ancestors are
//! members), plus the birth; the client decides letters,
//! colors, order, and layout (see elisp/heralds-minor-mode.el and
//! nvim/lua/skg/heralds.lua). No presentation lives here.
//!
//! Wire shape, three forms inside a node's '(view ...)' (a form,
//! relation, side or sub-list is omitted when it would be empty apart
//! from its key):
//!   (rels
//!     (contains          (in  COUNT (ancestors GEN...))
//!                        (out COUNT (ancestors GEN...)))
//!     (follows            (in ...) (out ...))
//!     (hides (in ...) (out ...))
//!     (mentions         (in COUNT (ancestors GEN...)
//!                            (substantive COUNT (ancestors GEN...)))
//!                        (out COUNT (ancestors GEN...))))
//!   (props (aliases K) (extraIds K) (flags K))
//!   (birth (RELNAME SIDE [GEN])...)
//! GEN is an ancestor generation: 1 = viewparent, 2 = grandparent,
//! ... `in` = "N nodes RELATION it"; `out` = "it RELATIONs N nodes".
//! The in-side of 'contains' and of 'hides' carries, when any of its
//! members is foreign ('ForeignMembers'), that subset:
//! `(in COUNT (ancestors GEN...) (foreign COUNT (ancestors GEN...)))`.
//! Each birth fact names a relation explaining why this occurrence is
//! here, the side of this node it is on, and the ancestor generation
//! it accounts for -- omitted when no ancestor does, as for a
//! mirror shown in another note's place.
//! See 'docs/heralds.org'.

use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::types::viewnode::RelationCounts;

/// Which side of a node a relation fact is on: 'In' = "N nodes
/// RELATION it"; 'Out' = "it RELATIONs N nodes".
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Side { In, Out }

impl Side {
  pub fn wire_name (self) -> &'static str {
    match self { Side::In => "in", Side::Out => "out" } } }

/// One reason an occurrence stands where it is: a relation, the side
/// of this node it is on, and the ancestor generation it
/// accounts for (None when it accounts for no ancestor).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BirthFact {
  pub relation            : NodeRelation,
  pub side                : Side,
  pub ancestor_generation : Option<usize>,
}

impl BirthFact {
  pub fn new (
    relation            : NodeRelation,
    side                : Side,
    ancestor_generation : Option<usize>,
  ) -> BirthFact {
    BirthFact { relation, side, ancestor_generation } }

  /// '(RELNAME SIDE [GEN])'
  fn sexp (self) -> String {
    match self . ancestor_generation {
      Some (ancestor_generation) => format! ( "({} {} {})",
        self . relation . relation_name (), self . side . wire_name (),
        ancestor_generation ),
      None => format! ( "({} {})",
        self . relation . relation_name (), self . side . wire_name () ), } } }

/// Per-relation, per-side ancestor generations of the flags (1 = the
/// viewparent, 2 = grandparent, ...). Transient: computed in the
/// viewnodestats pass and consumed immediately when emitting the
/// relationship heralds.
#[derive(Debug, Default, Clone, PartialEq)]
pub struct AncestorFlags {
  pub contains_in    : Vec<usize>, pub contains_out    : Vec<usize>,
  pub contents_unintegrated_out : Vec<usize>,
  pub containers_foreign_in : Vec<usize>, pub hiders_foreign_in : Vec<usize>,
  pub mentions_in      : Vec<usize>, pub mentions_substantive_in : Vec<usize>,
  pub mentions_out     : Vec<usize>,
  pub hides_in       : Vec<usize>, pub hides_out       : Vec<usize>,
  pub follows_in       : Vec<usize>, pub follows_out       : Vec<usize>,
}

impl AncestorFlags {
  /// Record a flag at 'ancestor_generation' for relation 'rel' on the
  /// given side (inbound = "ancestor R's the node", outbound = "the node
  /// R's the ancestor").
  pub fn record (
    &mut self,
    rel                 : NodeRelation,
    inbound             : bool,
    ancestor_generation : usize,
  ) {
    let slot : Option<&mut Vec<usize>> = match (rel, inbound) {
      (NodeRelation::Contains,                  true ) => Some (&mut self . contains_in),
      (NodeRelation::Contains,                  false) => Some (&mut self . contains_out),
      (NodeRelation::Mentions,              true ) => Some (&mut self . mentions_in),
      (NodeRelation::Mentions,              false) => Some (&mut self . mentions_out),
      (NodeRelation::Hides, true )             => Some (&mut self . hides_in),
      (NodeRelation::Hides, false)             => Some (&mut self . hides_out),
      (NodeRelation::Follows,                     true ) => Some (&mut self . follows_in),
      (NodeRelation::Follows,                     false) => Some (&mut self . follows_out), };
    if let Some (v) = slot {
      if ! v . contains (&ancestor_generation) { v . push (ancestor_generation); } } }
}

/// `(ancestors GEN...)`, or None if empty. Ancestor generations are sorted and
/// de-duped for a stable wire.
fn ancestors_sexp (
  flags : &[usize],
) -> Option<String> {
  if flags . is_empty () { return None; }
  let mut g : Vec<usize> = flags . to_vec ();
  g . sort ();
  g . dedup ();
  let nums : Vec<String> = g . iter () . map ( |n| n . to_string () ) . collect ();
  Some ( format! ("(ancestors {})", nums . join (" ")) ) }

/// `COUNT (ancestors GEN...)`, the ancestors omitted when there are
/// none: how a side, or a subset of one, begins.
fn count_and_ancestors (
  count : usize,
  flags : &[usize],
) -> Vec<String> {
  let mut parts : Vec<String> = vec! [ count . to_string () ];
  if let Some (a) = ancestors_sexp (flags) { parts . push (a); }
  parts }

/// `(HEAD PART...)`, or None when there are no parts.
fn form (
  head  : &str,
  parts : Vec<String>,
) -> Option<String> {
  ( ! parts . is_empty () )
    . then ( || format! ("({} {})", head, parts . join (" ")) ) }

/// `(KEY (in ...) (out ...))` of the sides present, or None when
/// neither is.
fn relation_form (
  key : &str,
  inb : Option<String>,
  out : Option<String>,
) -> Option<String> {
  form ( key, inb . into_iter () . chain (out) . collect () ) }

/// How many of the members of the in-sides of contains and hides
/// are foreign: homed in a skgrepo the user does not own
/// ('is_a_foreign_note'). Each counts among the members the side
/// counts ('RelationCounts'). On the wire, the subset
/// '(foreign COUNT (ancestors GEN...))' of that side, omitted when
/// none is.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct ForeignMembers {
  pub containers : usize,
  pub hiders     : usize,
}

/// One ordinary (non-link) side: `(SIDE COUNT (ancestors ...))`, or None
/// when the side is empty (count 0 and no ancestors). COUNT is always
/// present when the side is present -- it is a fact; the client omits it
/// when it equals the ancestor count. 'foreign', when it counts any
/// member, adds the subset `(foreign COUNT (ancestors ...))`.
fn side_sexp (
  side    : &str,
  count   : usize,
  flags   : &[usize],
  foreign : Option<(usize, &[usize])>,
) -> Option<String> {
  if count == 0 && flags . is_empty () { return None; }
  let mut parts : Vec<String> = count_and_ancestors (count, flags);
  if let Some ((numerator, foreign_flags)) = foreign {
    assert! (numerator <= count);
    if numerator > 0 {
      parts . push ( format! ( "(foreign {})",
                               count_and_ancestors (numerator, foreign_flags)
                               . join (" ") )); }}
  Some ( format! ("({} {})", side, parts . join (" ")) ) }

/// One ordinary relation `(KEY (in ...) (out ...))`, or None if both
/// sides are empty.
fn relation_sexp (
  key        : &str,
  in_count   : usize,
  in_flags   : &[usize],
  in_foreign : Option<(usize, &[usize])>,
  out_count  : usize,
  out_flags  : &[usize],
) -> Option<String> {
  let inb : Option<String> = side_sexp ("in",  in_count,  in_flags, in_foreign);
  let out : Option<String> = side_sexp ("out", out_count, out_flags, None);
  relation_form (key, inb, out) }

fn contains_sexp (
  counts             : &RelationCounts,
  flags              : &AncestorFlags,
  unintegrated       : Option<usize>,
  foreign_containers : usize,
) -> Option<String> {
  let inb : Option<String> = side_sexp (
    "in", counts . containers, &flags . contains_in,
    Some (( foreign_containers, &flags . containers_foreign_in )) );
  let out : Option<String> = if let Some (numerator) = unintegrated {
    assert! (numerator <= counts . contents);
    let mut facts : Vec<String> =
      count_and_ancestors (counts . contents, &flags . contains_out);
    let subset : Vec<String> =
      count_and_ancestors (numerator, &flags . contents_unintegrated_out);
    facts . push (format! ("(unintegrated {})", subset . join (" ")));
    Some (format! ("(out {})", facts . join (" ")))
  } else {
    side_sexp ("out", counts . contents, &flags . contains_out, None) };
  relation_form ("contains", inb, out) }

/// The mentions relation reports the substantive inbound subset and
/// distinct resolved outbound targets. All counts are complete facts.
fn links_sexp (
  total             : usize,
  substantive       : usize,
  in_flags          : &[usize],
  substantive_flags : &[usize],
  targets           : usize,
  out_flags         : &[usize],
) -> Option<String> {
  assert! (substantive <= total);
  let inb : Option<String> = if total == 0 && in_flags . is_empty () {
    None
  } else {
    let mut parts : Vec<String> = count_and_ancestors (total, in_flags);
    let subset : Vec<String> = count_and_ancestors (substantive, substantive_flags);
    parts . push (format! ("(substantive {})", subset . join (" ")));
    Some ( format! ("(in {})", parts . join (" ")) ) };
  let out : Option<String> = side_sexp ("out", targets, out_flags, None);
  relation_form ("mentions", inb, out) }

/// The three semantic forms of a node's relationship heralds, each
/// None when it has nothing to say.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RelationshipHeralds {
  pub rels  : Option<String>, // '(rels ...)': the relations
  pub props : Option<String>, // '(props ...)': the property counts
  pub birth : Option<String>, // '(birth ...)': why it stands here
}

impl RelationshipHeralds {
  /// The forms that have something to say, in their order on the wire.
  pub fn forms (&self) -> impl Iterator<Item = &String> {
    [ &self . rels, &self . props, &self . birth ]
      . into_iter () . flatten () }
}

/// Emit the semantic '(rels ...)', '(props ...)' and '(birth ...)'
/// forms for a node from its member counts, alias/extra-id/flag
/// counts, ancestor flags, birth relations, and how many members of
/// the in-sides of contains and hides are foreign. Relations are emitted
/// in a fixed order for a stable wire, but order is not meaningful
/// (the client re-orders; the tests canonicalize).
pub fn relationship_heralds_sexp (
  counts    : &RelationCounts,
  aliases   : usize,
  extra_ids : usize,
  flag_count : usize,
  flags     : &AncestorFlags,
  birth     : &[BirthFact],
  unintegrated : Option<usize>,
  foreign      : &ForeignMembers,
) -> RelationshipHeralds {
  let mut parts : Vec<String> = Vec::new ();
  if let Some (s) = contains_sexp (
    counts, flags, unintegrated, foreign . containers)
  { parts . push (s); }
  if let Some (s) = links_sexp (
    counts . link_total, counts . link_substantive,
    &flags . mentions_in, &flags . mentions_substantive_in,
    counts . link_targets, &flags . mentions_out) { parts . push (s); }
  if let Some (s) = relation_sexp (
    NodeRelation::Follows . relation_name (), counts . followers, &flags . follows_in,
    None, counts . followees, &flags . follows_out) { parts . push (s); }
  if let Some (s) = relation_sexp (
    NodeRelation::Hides . relation_name (), counts . hiders, &flags . hides_in,
    Some (( foreign . hiders, &flags . hiders_foreign_in )),
    counts . hides, &flags . hides_out)
  { parts . push (s); }
  let props : Vec<String> =
    [ ("aliases", aliases), ("extraIds", extra_ids), ("flags", flag_count) ]
    . into_iter ()
    . filter ( |(_, count)| *count > 0 )
    . map ( |(key, count)| format! ("({} {})", key, count) )
    . collect ();
  RelationshipHeralds {
    rels  : form ("rels", parts),
    props : form ("props", props),
    birth : form ("birth",
                  birth . iter () . map ( |fact| fact . sexp () ) . collect () ), } }
