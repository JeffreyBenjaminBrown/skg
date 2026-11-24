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
//!     (forks            (in ...) (out ...))
//!     (hides (in ...) (out ...))
//!     (linksTo          (in COUNT (ancestors GEN...)
//!                            (substantive COUNT (ancestors GEN...)))
//!                        (out COUNT (ancestors GEN...))))
//!   (props (aliases K) (extraIds K) (flags K))
//!   (birth (RELNAME SIDE [GEN])...)
//! GEN is an ancestor generation: 1 = viewparent, 2 = grandparent,
//! ... `in` = "N nodes RELATION it"; `out` = "it RELATIONs N nodes".
//! The in-side of 'contains' and of 'hides' ends in the atom
//! 'usersGraph' when a note of the user's graph is among its members
//! ('UsersGraphMembers'): `(in COUNT (ancestors GEN...) usersGraph)`.
//! Each birth fact names a relation explaining why this occurrence is
//! here, the side of this node it is on, and the ancestor generation
//! it accounts for -- omitted when no ancestor does, as for a
//! mirror shown in another note's place.
//! See 'docs/heralds.org'.

use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;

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
use crate::types::viewnode::RelationCounts;

/// Per-relation, per-side ancestor generations of the flags (1 = the
/// viewparent, 2 = grandparent, ...). Transient: computed in the
/// viewnodestats pass and consumed immediately when emitting the
/// relationship heralds.
#[derive(Debug, Default, Clone, PartialEq)]
pub struct AncestorFlags {
  pub contains_in    : Vec<usize>, pub contains_out    : Vec<usize>,
  pub contents_unintegrated_out : Vec<usize>,
  pub links_in       : Vec<usize>, pub links_substantive_in : Vec<usize>,
  pub links_out      : Vec<usize>,
  pub hides_in       : Vec<usize>, pub hides_out       : Vec<usize>,
  pub forks_in       : Vec<usize>, pub forks_out       : Vec<usize>,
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
      (NodeRelation::LinksTo,               true ) => Some (&mut self . links_in),
      (NodeRelation::LinksTo,               false) => Some (&mut self . links_out),
      (NodeRelation::Hides, true )             => Some (&mut self . hides_in),
      (NodeRelation::Hides, false)             => Some (&mut self . hides_out),
      (NodeRelation::Forks,                     true ) => Some (&mut self . forks_in),
      (NodeRelation::Forks,                     false) => Some (&mut self . forks_out), };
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

/// Which in-sides count a note of the user's graph ('docs/glossary.org',
/// "integrated, the user's graph, kept elsewhere"): a note homed in an
/// owned skgrepo, which the skgrepo restriction shows by a record it
/// shows. On the wire, the atom 'usersGraph' ending that in-side.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct UsersGraphMembers {
  /// A note of the user's graph but the nearest node occurrence above
  /// this one contains it: the user keeps it elsewhere.
  pub contains_it_elsewhere : bool,
  /// A note of the user's graph hides it.
  pub hides_it              : bool,
}

/// The atom that ends an in-side when a note of the user's graph is
/// among its members ('UsersGraphMembers').
pub const USERS_GRAPH_ATOM : &str = "usersGraph";

/// One ordinary (non-link) side: `(SIDE COUNT (ancestors ...))`, or None
/// when the side is empty (count 0 and no ancestors). COUNT is always
/// present when the side is present -- it is a fact; the client omits it
/// when it equals the ancestor count. 'usersGraph' ends it when
/// 'users_graph' says a note of the user's graph is among its members.
fn side_sexp (
  side        : &str,
  count       : usize,
  flags       : &[usize],
  users_graph : bool,
) -> Option<String> {
  if count == 0 && flags . is_empty () { return None; }
  let mut parts : Vec<String> = vec! [ count . to_string () ];
  if let Some (a) = ancestors_sexp (flags) { parts . push (a); }
  if users_graph { parts . push (USERS_GRAPH_ATOM . to_string ()); }
  Some ( format! ("({} {})", side, parts . join (" ")) ) }

/// One ordinary relation `(KEY (in ...) (out ...))`, or None if both
/// sides are empty.
fn relation_sexp (
  key            : &str,
  in_count       : usize,
  in_flags       : &[usize],
  in_users_graph : bool,
  out_count      : usize,
  out_flags      : &[usize],
) -> Option<String> {
  let inb : Option<String> = side_sexp ("in",  in_count,  in_flags, in_users_graph);
  let out : Option<String> = side_sexp ("out", out_count, out_flags, false);
  if inb . is_none () && out . is_none () { return None; }
  let mut inner : Vec<String> = Vec::new ();
  if let Some (s) = inb { inner . push (s); }
  if let Some (s) = out { inner . push (s); }
  Some ( format! ("({} {})", key, inner . join (" ")) ) }

fn contains_sexp (
  counts                : &RelationCounts,
  flags                 : &AncestorFlags,
  unintegrated          : Option<usize>,
  contains_it_elsewhere : bool,
) -> Option<String> {
  let inb : Option<String> = side_sexp (
    "in", counts . containers, &flags . contains_in, contains_it_elsewhere);
  let out : Option<String> = if let Some (numerator) = unintegrated {
    assert! (numerator <= counts . contents);
    let mut facts : Vec<String> = vec![counts . contents . to_string ()];
    if let Some (a) = ancestors_sexp (&flags . contains_out) {
      facts . push (a); }
    let mut subset : Vec<String> = vec![numerator . to_string ()];
    if let Some (a) = ancestors_sexp (&flags . contents_unintegrated_out) {
      subset . push (a); }
    facts . push (format! ("(unintegrated {})", subset . join (" ")));
    Some (format! ("(out {})", facts . join (" ")))
  } else {
    side_sexp ("out", counts . contents, &flags . contains_out, false) };
  if inb . is_none () && out . is_none () { return None; }
  let mut sides : Vec<String> = Vec::new ();
  if let Some (s) = inb { sides . push (s); }
  if let Some (s) = out { sides . push (s); }
  Some (format! ("(contains {})", sides . join (" "))) }

/// The linksTo relation reports the substantive inbound subset and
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
    let mut parts : Vec<String> = vec! [ total . to_string () ];
    if let Some (a) = ancestors_sexp (in_flags) { parts . push (a); }
    let mut subset : Vec<String> = vec! [substantive . to_string ()];
    if let Some (a) = ancestors_sexp (substantive_flags) {
      subset . push (a); }
    parts . push (format! ("(substantive {})", subset . join (" ")));
    Some ( format! ("(in {})", parts . join (" ")) ) };
  let out : Option<String> = side_sexp ("out", targets, out_flags, false);
  if inb . is_none () && out . is_none () { return None; }
  let mut inner : Vec<String> = Vec::new ();
  if let Some (s) = inb { inner . push (s); }
  if let Some (s) = out { inner . push (s); }
  Some ( format! ("(linksTo {})", inner . join (" ")) ) }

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
/// counts, ancestor flags, birth relations, and which in-sides count a
/// note of the user's graph. Relations are emitted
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
  users_graph  : &UsersGraphMembers,
) -> RelationshipHeralds {
  let form = |head : &str, parts : Vec<String>| -> Option<String> {
    ( ! parts . is_empty () )
      . then ( || format! ("({} {})", head, parts . join (" ")) ) };
  let mut parts : Vec<String> = Vec::new ();
  if let Some (s) = contains_sexp (
    counts, flags, unintegrated, users_graph . contains_it_elsewhere)
  { parts . push (s); }
  if let Some (s) = links_sexp (
    counts . link_total, counts . link_substantive,
    &flags . links_in, &flags . links_substantive_in,
    counts . link_targets, &flags . links_out) { parts . push (s); }
  if let Some (s) = relation_sexp (
    NodeRelation::Forks . relation_name (), counts . forkers, &flags . forks_in,
    false, counts . forkees, &flags . forks_out) { parts . push (s); }
  if let Some (s) = relation_sexp (
    NodeRelation::Hides . relation_name (), counts . hiders, &flags . hides_in,
    users_graph . hides_it, counts . hides, &flags . hides_out)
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
