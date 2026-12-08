//! PURPOSE: The herald rule table for non-relationship '(skg ...)'
//! metadata. The Neovim client and the herald schemes render semantic
//! relationship facts and their per-character styles themselves.
//!
//! The data lives here; the code that uses the data, the lens
//! engine, lives in the Neovim client ('nvim/lua/skg/sexpr/lens.lua'),
//! which fetches the table over the "herald rules" endpoint at connect
//! time and hands it, unchanged, to its engine. The Emacs client draws
//! by the herald schemes ('server/herald_schemes.rs'), whose default
//! ('heralds/Skg/Herald/Default.hs') draws the same heralds in plain
//! Haskell; both are held to 'tests/shared/herald-rendering-cases.txt',
//! so a change here is made there too. Rust never
//! interprets labels, and takes each rule's style by name from
//! 'shared/herald-styles.json'; the conformance test in
//! 'tests/unit/heralds.rs' guarantees that the table and the metadata
//! vocabulary the server emits stay in sync ('herald_conformance.rs'
//! lists that vocabulary and checks the styles file).
//!
//! GRAMMAR (mirrored one-to-one by 'HeraldRule'; the semantics follow it):
//!   rule        ::= when-body | [style] (interc-body | simple-body)
//!   interc-body ::= INTERC sep [label] [child...]
//!   when-body   ::= WHEN label... [child...]
//!   simple-body ::= label [ABUT] [child...]
//!   child       ::= "literal" | IT | rule
//! Capitals are keywords, written as shown, as bare atoms (INTERC, WHEN,
//! ABUT, IT; ANY is a label that matches anything). A lowercase name
//! stands for what its own line, or this paragraph, says: a style is
//! a style's name in capitals (MESSAGE), as a bare atom; a sep and a
//! literal are quoted strings; a label is a bare atom. "a | b" is one
//! of a and b; "[x]" is x or nothing; "x..." is one x or more, so
//! "[x...]" is any number of them; parentheses group. A rule is a list
//! of what its body says, in that order:
//! (MESSAGE INTERC "; " otherChanges (contentOrder "...") ...).
//!
//! SEMANTICS. A rule matches a part of a headline's metadata by the
//! labels on the way to it, and emits tokens of styled text; the
//! table's order is the order the tokens are shown in. A simple rule
//! whose children hold no rule is a leaf: it emits its literals,
//! joined by ":", once per atom 'label' among the children of the list
//! it is applied to (with the label ANY, once per child, IT standing
//! for that child, or once in all when it has no IT). A simple rule
//! with nested rules applies them to each child list labeled 'label',
//! its literals a prefix to each token they emit. An INTERC rule makes
//! one token of its children's outputs, joined by 'sep'. ABUT joins a
//! token to the one before it with no space; other tokens are
//! separated by one, and a token's structural colons (those the
//! joining put beside a character that is not alphanumeric) are
//! removed. A rule's style is named by a key of 'node_heralds' in
//! 'shared/herald-styles.json', and holds for the rules nested in it
//! that name none.
//! The special label ANY matches any leaf; IT echoes
//! the matched value(s). A WHEN rule applies its children to the
//! object it stands in when that object holds an element labeled
//! one of its labels (an atom, or a list headed by one): the table
//! keys a headline's parts on its kind atom, since every part
//! stands beside the kind at the top level of '(skg ...)'. The WHEN
//! directive stays because '(view ...)' and '(diff ...)' are the only
//! nested forms and a '(diff ...)' reads differently by kind: a node's
//! and a ghost's has two diff objects (∃+, ~+), an unknown's and a
//! restricted viewnode's one relationship (~+), a property's or a
//! change viewnode's one object
//! (+). A WHEN emits nothing of its own, so it takes no style. The
//! conformance tests check that a WHEN names only kind atoms and
//! carries no style.
//!
//! Three heralds need what one headline's metadata cannot say, so the
//! clients supply it before or instead of the lens: the label of a
//! node's home skgrepo ('repoBoundary'), from the table
//! 'skgrepo_labels_sexp' serves beside the rules; a pending
//! detachment, which depends on the parent; and a changed folder,
//! which depends on the members, whose labels the clients take from
//! 'folder_heralds' in 'shared/herald-styles.json'.

use crate::sexp_string::quote_sexp_string;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoChange, SkgrepoName};
use crate::types::nodes::complete::Flag;
use crate::types::viewnode::{PropertyMember, Warrant};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::{
  ChangesetMarkerKind, OtherChange, ChangeViewnode, DiffObject};

use serde_json::Value;
use std::collections::{BTreeMap, HashSet};
use std::sync::OnceLock;

// 'shared/herald-styles.json' ('HERALD_STYLES_JSON'): its
// 'node_heralds' table gives the style of each styled atom in the rule
// table below; the clients define each style's look from its 'styles'.
// See docs/heralds.org.
use crate::shared_data::HERALD_STYLES_JSON;

static HERALD_STYLES : OnceLock<Value> = OnceLock::new ();

/// The parsed 'shared/herald-styles.json'.
pub fn herald_styles () -> &'static Value {
  HERALD_STYLES . get_or_init ( || {
    serde_json::from_str (HERALD_STYLES_JSON)
      . expect ("shared/herald-styles.json should parse as JSON") } ) }

/// The style named by KEY in 'node_heralds', if any.
fn node_herald_style (
  key : &str,
) -> Option<&'static str> {
  herald_styles () ["node_heralds"] [key] . as_str () }

/// The style directive in the served rule table: the style's name in
/// capitals, like the table's other directives (ANY, IT, ABUT, INTERC).
pub fn style_repr_in_client (
  style_name : &str,
) -> String {
  style_name . to_uppercase () }

/// One element of a rule's tail.
#[derive(Debug, Clone, PartialEq)]
pub enum RuleChild {
  Str  (&'static str), // serialized as a quoted string
  It,                  // the IT engine directive (echo the matched value)
  Rule (HeraldRule),   // a nested sub-rule
}

/// One rule, mirroring the sexp grammar above one-to-one.
#[derive(Debug, Clone, PartialEq)]
pub struct HeraldRule {
  pub node_heralds_key : Option<&'static str>, // where 'node_heralds' gives the style
  pub interc   : Option<&'static str>, // Some(separator) makes this an INTERC rule
  pub when     : Vec<&'static str>,    // nonempty makes this a WHEN rule, on these kinds
  pub label    : Option<&'static str>, // None only for unlabeled INTERC rules
  pub abut     : bool,                 // glue output to the preceding token
  pub children : Vec<RuleChild>,
}

impl HeraldRule {
  /// The rule's style name, from 'node_heralds'. Startup asserts that
  /// every key the table uses is present ('herald_styles_inconsistencies').
  pub fn style (&self) -> Option<&'static str> {
    self . node_heralds_key . map ( |key| {
      node_herald_style (key)
        . unwrap_or_else ( || panic! (
          "shared/herald-styles.json: node_heralds has no entry {}",
          key )) } ) }
}

//
// Constructor sugar, so the table below stays close to the sexp it serializes to.
//

/// (label children...)
fn rule (
  label    : &'static str,
  children : Vec<RuleChild>,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : None, interc : None, when : vec! [], label : Some (label),
    abut : false, children } ) }

/// (STYLE label children...), with STYLE from 'node_heralds' under the label
fn crule (
  label    : &'static str,
  children : Vec<RuleChild>,
) -> RuleChild {
  crule_styled_as ( label, label, children ) }

/// (STYLE label children...), with STYLE from 'node_heralds' under
/// NODE_HERALDS_KEY, for an atom styled differently in different places
fn crule_styled_as (
  node_heralds_key : &'static str,
  label            : &'static str,
  children         : Vec<RuleChild>,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : Some (node_heralds_key),
    interc : None, when : vec! [], label : Some (label),
    abut : false, children } ) }

/// (WHEN kinds... children...): 'children' applied to a headline
/// whose kind is one of 'kinds'.
fn when (
  kinds    : &[&'static str],
  children : Vec<RuleChild>,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : None, interc : None, when : kinds . to_vec (),
    label : None, abut : false, children } ) }

/// (STYLE label "text") -- a one-token leaf
fn leaf (
  label : &'static str,
  text  : &'static str,
) -> RuleChild {
  crule ( label, vec! [ s (text) ] ) }

/// (STYLE label "text"), with STYLE from 'node_heralds' under NODE_HERALDS_KEY
fn leaf_styled_as (
  node_heralds_key : &'static str,
  label            : &'static str,
  text             : &'static str,
) -> RuleChild {
  crule_styled_as ( node_heralds_key, label, vec! [ s (text) ] ) }

/// The two rules for a write-protected label: one emits ☮, styled
/// like 'writeProtected', meaning "this cannot be changed from here"
/// -- the sense ☮ carries on a node -- and the other the label's
/// text, styled under the label. Both match the same atom; the
/// renderer's ordinary space separates their tokens.
fn write_protected_leaves (
  label : &'static str,
  text  : &'static str,
) -> Vec<RuleChild> {
  vec! [ leaf_styled_as ("writeProtected", label, "☮"),
         leaf (label, text) ] }

/// (label) -- matches and emits nothing; consumes the atom so the
/// table documents it. (The engine ignores unmatched atoms anyway;
/// vacuous rules exist so the conformance test can see them.)
fn vac (
  label : &'static str,
) -> RuleChild {
  rule ( label, vec! [] ) }

/// (STYLE label ABUT "text")
fn leaf_abut (
  label : &'static str,
  text  : &'static str,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : Some (label), interc : None, when : vec! [], label : Some (label),
    abut : true, children : vec! [ s (text) ] } ) }

/// (STYLE label ABUT "text"), with STYLE from 'node_heralds' under
/// NODE_HERALDS_KEY
fn leaf_abut_styled_as (
  node_heralds_key : &'static str,
  label            : &'static str,
  text             : &'static str,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : Some (node_heralds_key), interc : None, when : vec! [],
    label : Some (label), abut : true, children : vec! [ s (text) ] } ) }

/// (STYLE ANY ABUT "text"), with STYLE from 'node_heralds' under
/// NODE_HERALDS_KEY
fn any_abut_styled_as (
  node_heralds_key : &'static str,
  text             : &'static str,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : Some (node_heralds_key), interc : None, when : vec! [],
    label : Some ("ANY"), abut : true, children : vec! [ s (text) ] } ) }

/// (STYLE INTERC "sep" label children...), with STYLE from
/// 'node_heralds' under NODE_HERALDS_KEY: one token, each child's
/// output a slot in the child's own style, the slots joined by SEP
fn interc_styled_as (
  node_heralds_key : &'static str,
  sep              : &'static str,
  label            : &'static str,
  children         : Vec<RuleChild>,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : Some (node_heralds_key), interc : Some (sep),
    when : vec! [], label : Some (label), abut : false, children } ) }

/// (STYLE ANY children...), with STYLE from 'node_heralds' under
/// NODE_HERALDS_KEY
fn any_styled_as (
  node_heralds_key : &'static str,
  children         : Vec<RuleChild>,
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : Some (node_heralds_key), interc : None, when : vec! [],
    label : Some ("ANY"), abut : false, children } ) }

/// The diff view's properties, each a label. A processed one's ✓
/// comes from the property-leaf rules after them in the table.
/// "⌂ -OLD +NEW" and "relationship moved from OLD to NEW" show the
/// skgrepo names in their own style.
fn diffView_property_rules (
) -> Vec<RuleChild> {
  vec! [
    crule ("oldText", vec! [
      rule ("titleAndBody", vec! [ s ("old title and body") ]),
      rule ("title",        vec! [ s ("old title") ]),
      rule ("body",         vec! [ s ("old body") ]) ]),
    leaf ("bodyDiff", "body diff"),
    crule ("homeSkgrepoMove", vec! [
      any (vec! [ s ("⌂") ]),
      // The sign is a prefix: an ANY rule would join it to the name
      // with a colon.
      crule_styled_as ("homeSkgrepoMove_skgrepo", "old", vec! [
        s ("-"), any (vec! [ RuleChild::It ]) ]),
      crule_styled_as ("homeSkgrepoMove_skgrepo", "new", vec! [
        s ("+"), any (vec! [ RuleChild::It ]) ]) ]),
    crule ("relRepoMove", vec! [
      any (vec! [ s ("relationship moved from") ]),
      rule ("old", vec! [ any_styled_as ("relRepoMove_skgrepo",
                                         vec! [ RuleChild::It ]) ]),
      rule ("new", vec! [ any (vec! [ s ("to") ]) ]),
      rule ("new", vec! [ any_styled_as ("relRepoMove_skgrepo",
                                         vec! [ RuleChild::It ]) ]) ]),
    crule ("changesetMarker", ChangesetMarkerKind::ALL . into_iter ()
      . map ( |kind| rule ( kind . wire_name (), vec! [ s (
        match kind {
          ChangesetMarkerKind::Content   => "its content changed",
          ChangesetMarkerKind::RelRepo   => "some content relationships changed skgrepo", } ) ] ))
      . collect () ),
    other_changes_rule () ] }

/// The node's other changes, each in the user's words
/// ('OtherChange::in_words'), joined by "; ": "its content was
/// reordered; its attribution changed".
fn other_changes_rule (
) -> RuleChild {
  RuleChild::Rule ( HeraldRule {
    node_heralds_key : Some ("otherChanges"), interc : Some ("; "),
    when : vec! [], label : Some ("otherChanges"), abut : false,
    children : OtherChange::ALL . into_iter ()
      . map ( |change| rule ( change . wire_name (),
                              vec! [ s ( change . in_words () ) ] ))
      . collect () } ) }

/// The diff view's '(diff ...)' form on a vognode: its node's
/// existence ('(node added)', '(node removed)') as ∃+ ∃-, its other
/// properties ('(properties changed)') as Δ, and the existence of its
/// relationship to its viewparent ('(rel added)', '(rel removed)') as
/// ~+ ~-, each followed by a ✓ when '(processed ...)' names that diff
/// object ('node' for ∃ or M, which never stand together), then the
/// processed request. '(leaves ...)'
/// is for the clients' gestures and shows nothing. The processed part is
/// matched once per object, so each ✓ lands after its own object
/// whatever the raw order.
fn change_fact_rules_for_two_objects (
) -> Vec<RuleChild> {
  vec! [
    rule ("diff", vec! [
      rule ("node", vec! [
        leaf_styled_as ("existence", "added",   "∃+"),
        leaf_styled_as ("removedExistence", "removed", "∃-") ]),
      rule ("properties", vec! [
        leaf_styled_as ("properties", "changed", "Δ") ]),
      rule ("processed", vec! [ leaf_abut_styled_as ("processed", "node", "✓") ]),
      rule ("rel", vec! [
        leaf_styled_as ("existence", "added",   "~+"),
        leaf_styled_as ("removedExistence", "removed", "~-") ]),
      rule ("processed", vec! [ leaf_abut_styled_as ("processed", "rel", "✓") ]),
      vac ("leaves") ]) ] }

/// The processed request inside '(editRequest ...)', rendered after
/// the change facts it acts on.
fn processed_request_rules (
) -> Vec<RuleChild> {
  vec! [
    rule ("editRequest", vec! [
      processed_request_rule ("processedRequest",   "processed",   "request:processed"),
      processed_request_rule ("unprocessedRequest", "unprocessed", "request:unprocessed") ]) ] }

/// The same for a leaf with a single diff object (a property member, an
/// unknown viewnode, a restricted viewnode), whose '(processed)' names no object, or
/// 'rel' on a changeset marker. 'added' and 'removed' render its
/// existence, whichever object it names.
fn change_fact_rules_for_one_object (
  added   : &'static str,
  removed : &'static str,
) -> Vec<RuleChild> {
  let existence = |object : &'static str| -> RuleChild {
    rule ( object, vec! [
      leaf_styled_as ("existence", "added",   added),
      leaf_styled_as ("removedExistence", "removed", removed) ] ) };
  vec! [
    rule ("diff", vec! [
      existence ("node"),
      existence ("rel"),
      rule ("processed", vec! [ any_abut_styled_as ("processed", "✓") ]),
      vac ("leaves") ]) ] }

/// "request:processed", then ":OBJECT" for each object the request names,
/// styled under 'node_heralds_key'.
fn processed_request_rule (
  node_heralds_key : &'static str,
  label            : &'static str,
  prefix           : &'static str,
) -> RuleChild {
  crule_styled_as ( node_heralds_key, label,
          [ vec! [ s (prefix) ],
            DiffObject::ALL . into_iter ()
            . map ( |object| rule ( object . wire_name (), vec! [ s (
              match object {
                DiffObject::Node => ":node",
                DiffObject::Rel  => ":rel",
                DiffObject::NewContent => ":newContent",
                DiffObject::NewOutward => ":newOutward", } ) ] ))
            . collect () ] . concat () ) }

/// The position glyphs, first among a headline's heralds: ᗣ on a
/// ghost and on what HEAD alone warrants ('ghostWarrant'), ⊥ on what
/// the graph does not relate to its viewparent as its position
/// implies ('noWarrant'; see 'Warrant'). The ☮ of a write-protected
/// position abuts them, from its kind's rules below.
fn position_glyph_rules (
) -> Vec<RuleChild> {
  vec! [
    leaf ("ghost", "ᗣ"),
    rule ("view", vec! [
      leaf ("ghostWarrant", "ᗣ"),
      leaf ("noWarrant",    "⊥") ]) ] }

/// A child that is 'noClaim' and warranted under an editable parent:
/// the user detached it, and the next save takes it out of its
/// parent's list. Neither the warrant's absence nor the parent shows
/// in the child's own metadata, so the client adds the atom
/// 'pendingDetachment' before it hands the headline to the lens.
/// Rendered as a request.
fn pending_detachment_rule (
) -> RuleChild {
  leaf ("pendingDetachment", "detach") }

/// The view requests a headline carries, each "req:...".
fn view_request_rules (
) -> RuleChild {
  crule ("viewRequests", vec! [
    rule ("folder",  vec! [ any (vec! [ s ("req:folder:"),  RuleChild::It ]) ]),
    rule ("flags", vec! [ s ("req:flags") ]),
    rule ("editableView", vec! [ s ("req:editable") ]),
    rule ("writeProtectedView", vec! [ s ("req:write-protected") ]),
    rule ("writeProtectedSubtreeView", vec! [ s ("req:write-protected-subtree") ]) ]) }

/// (ANY children...)
fn any (
  children : Vec<RuleChild>,
) -> RuleChild {
  rule ( "ANY", children ) }

fn s ( text : &'static str ) -> RuleChild { RuleChild::Str (text) }

/// The placeholder token the `rels` and `props` rules emit. The
/// relationship heralds are per-character styled spans the lens engine
/// cannot style, so the rules only position them: each emits this
/// sentinel where the relationship heralds belong, and the client
/// (`heralds-from-metadata`) replaces the first sentinel token with
/// the spans it renders itself from the `(rels ...)`, `(props ...)`
/// and `(birth ...)` payloads of `(view ...)`, dropping any other.
/// Kept in sync with `heralds--rels-sentinel` in
/// elisp/heralds-minor-mode.el.
pub const RELS_SPANS_SENTINEL : &str = "__RELS_SPANS__";

//
// The table
//

/// The complete herald rule table, as a single root rule labeled
/// "skg". Rule order is presentation order, independent of the raw
/// metadata order.
///
/// A few patterns (full engine semantics in this file's header):
///
///   * Simple leaves -- e.g. the aliasFolder rule matches the bare atom
///     'aliasFolder' and emits the literal "aliases" as a message. Children
///     are consumed positionally; 'any' in a child position matches
///     any leaf/atom.
///
///   * 'leaf_abut' -- the emitted token glues onto the preceding
///     token with no space (used so the omitted-body glyph "B" sits
///     directly on the write-protected glyph "☮").
///
///   * 'when' -- a headline's parts stand beside its kind atom, so a
///     part that renders differently by kind ('(diff ...)' above all)
///     has its rules under a WHEN on the kinds it renders for.
///
/// WHY SOME RULES LOOK EMPTY OR REDUNDANT:
///
///   * 'vac' rules (focused, folded, a node's nodeRepo, a gnid...)
///     match and emit nothing. The engine would ignore the atoms
///     anyway; the vacuous rules document that the atom is known, and
///     let the conformance test demand that every emittable atom
///     appear here.
///
pub fn herald_rule_table () -> HeraldRule {
  HeraldRule {
    node_heralds_key : None, interc : None, when : vec! [], label : Some ("skg"),
    abut : false,
    children : [ vec! [
      vac ("focused"),
      vac ("folded"),
      vac ("bodyFolded"),
      vac ("vnid") ], // the viewnode ID starts every wrapper
      position_glyph_rules (),
      vec! [
      leaf (Folder::Alias . repr_in_client (), "aliases"),
      leaf ("alias", "alias"), // PropertyMember::Alias
      // An alias's stored relRepo is a derived fact.  A
      // requested replacement lives under editRequest below, so the
      // two values can be rendered side by side without conflation.
      when ( &[ "alias" ], vec! [
        rule ("skgRepos", vec! [
          crule ("relRepo", vec! [ any (vec! [ s ("~"), RuleChild::It ]) ]) ]),
        rule ("editRequest", vec! [
          crule_styled_as ("editRequest_relRepo", "relRepo", vec! [
            any (vec! [ s ("request:~"), RuleChild::It ]) ]) ]) ]) ],
      // The write-protected folders carry ☮ ("cannot be changed
      // from here"); the editable folders (flockFolder,
      // hiddenOutsideOfFollowPartnersFolder, mirroredContentFolder,
      // hiddenMirroredContentFolder, aliasFolder) do not.
      // The compound folders name the notes whose hides they show by
      // their ancestor letters (docs/heralds.org, "Ancestor flags and
      // floors"), styled apart from the words around them. The hider
      // stands three generations up in note > flockFolder > member >
      // hiddenInFollowPartnerFolder, so 'c', and two up in note >
      // flockFolder > hiddenOutsideOfFollowPartnersFolder and in note >
      // mirroredContentFolder > hiddenMirroredContentFolder, so 'b'; in
      // note > flockFolder > follower > hiddenByFollowerFolder the
      // hider is the follower, 'a', and the note containing what it
      // hides is 'c' (see 'CompoundFolderParties').
      vec! [
      leaf_styled_as ("writeProtected",
                      Folder::HiddenInFollowPartner . repr_in_client (), "☮"),
      leaf (Folder::HiddenInFollowPartner . repr_in_client (),
            "It contains these, but"),
      leaf_styled_as ("hiddenInFollowPartnerFolder_hider",
                      Folder::HiddenInFollowPartner . repr_in_client (), "c"),
      leaf (Folder::HiddenInFollowPartner . repr_in_client (),
            "hides them."),
      // Under a follower as such, what it hides of the note's content:
      // the follower is the folder's viewparent, 'a', and the note
      // three generations up, 'c'.
      leaf_styled_as ("writeProtected",
                      Folder::HiddenByFollower . repr_in_client (), "☮"),
      leaf_styled_as ("hiddenByFollowerFolder_hider",
                      Folder::HiddenByFollower . repr_in_client (), "a"),
      leaf (Folder::HiddenByFollower . repr_in_client (),
            "hides these, which"),
      leaf_styled_as ("hiddenByFollowerFolder_container",
                      Folder::HiddenByFollower . repr_in_client (), "c"),
      leaf (Folder::HiddenByFollower . repr_in_client (),
            "contains."),
      leaf_styled_as ("hiddenOutsideOfFollowPartnersFolder_hider",
                      Folder::HiddenOutsideOfFollowPartners . repr_in_client (), "b"),
      leaf (Folder::HiddenOutsideOfFollowPartners . repr_in_client (),
            "hides these, but no follow partner shown contains them."),
      leaf (Folder::Follows . repr_in_client (),
            "Its mirrors are these."),
      leaf (Folder::MirroredContent . repr_in_client (),
            "Its mirrors contain these."),
      leaf_styled_as ("hiddenMirroredContentFolder_hider",
                      Folder::HiddenMirroredContent . repr_in_client (), "b"),
      leaf (Folder::HiddenMirroredContent . repr_in_client (),
            "hides these, which its mirrors contain.") ],
      // Under a member as such, what it contains that the user keeps
      // elsewhere (in an owned note but the member, the note whose
      // flock folder holds the member among them when owned): names
      // no ancestor.
      write_protected_leaves (Folder::IntegratedElsewhere . repr_in_client (),
            "It contains these, and you keep them elsewhere."),
      // In a mirrored-content folder, what its note's mirrors contain
      // that the user keeps in a note but that note: names no
      // ancestor.
      write_protected_leaves (Folder::IntegratedMirroredContent . repr_in_client (),
            "Its mirrors contain these, and you keep them elsewhere."),
      write_protected_leaves (Folder::Hidden . repr_in_client (),
            "the nodes it hides, each with its containerward forest"),
      write_protected_leaves (Folder::Hider . repr_in_client (),
            "These hide it from their followers."),
      write_protected_leaves (Folder::Container . repr_in_client (),
            "These also contain it."),
      write_protected_leaves (Folder::Mentioner . repr_in_client (),
            "These mention it."),
      write_protected_leaves (Folder::AcquiredBy . repr_in_client (),
            "it was acquired by"),
      write_protected_leaves (Folder::Acquired . repr_in_client (),
            "it acquired"),
      // A section the user wrote into another owner's node: shown
      // under the node, never part of it ('IllegalEdit').
      write_protected_leaves (Folder::illegal_edit () . repr_in_client (),
            "ILLEGAL EDIT TO FOREIGN NODE"),
      vec! [
      leaf (Folder::ID . repr_in_client (), "IDs"),
      leaf ("id", "ID"), // PropertyMember::ID
      when ( &[ "alias", "id" ], vec! [ pending_detachment_rule () ]) ],
      write_protected_leaves (Folder::flags () . repr_in_client (),
                "flags"),
      vec! [
      // A flag row is write-protected too: one rule emits its ☮, the
      // other its text.
      crule_styled_as ("writeProtected", "flag", vec! [ any (vec! [ s ("☮") ]) ]),
      crule ("flag", Flag::ALL . into_iter ()
        . map (|flag| rule (
          flag . wire_name (), vec! [s (flag . herald_text ())]))
        . collect ()) ],
      diffView_property_rules (),
      // The diff view's facts on a property member: + and - for
      // its existence in its folder, ✓ when processed, then its processed
      // request.
      vec! [ when ( &kinds_whose_diff_has_one_object (),
                    [ change_fact_rules_for_one_object ("+", "-"),
                      processed_request_rules () ] . concat () ) ],
      vec! [
      // One kind of tombstone, which says only that something stood
      // here: a node a save deleted, or one the skgrepo restriction
      // now hides.
      crule ("tombstone", vec! [ s ("something stood here") ]),
      gnid_only_vognode_rule ("unknown", "Reference to unknown node."),
      // A node the skgrepo restriction keeps out, which a visible
      // record names: nothing of it shows but this.
      gnid_only_vognode_rule ("restricted", "restricted"),
      // A ghost is write-protected: its ☮ abuts its ᗣ. Its two
      // objects are its existence (∃-) and its relationship to its
      // viewparent.
      when ( &[ "ghost" ], [
        vec! [
          leaf_abut_styled_as ("writeProtected", "ghost", "☮"),
          vac ("gnid"),
          rule ("skgRepos", vec! [ vac ("nodeRepo") ]),
          // Its one edit request, beside its change facts.
          rule ("editRequest", vec! [
            leaf ("restoreNode", "request:restore node") ]),
          view_request_rules () ],
        change_fact_rules_for_two_objects (),
        processed_request_rules () ] . concat () ),
      when ( &[ "node" ], [ vec! [
        vac ("node"),
        vac ("gnid"),
        // A child that does not claim membership carries the atom
        // 'noClaim'; it has no glyph of its own.
        vac ("noClaim"),
        // The server emits the atom 'writeProtected'
        // (see org_to_text.rs); we match that here. ABUT so the ☮
        // rides the position glyphs before it.
        leaf_abut ("writeProtected", "☮"),
        rule ("view", vec! [
          // Emitted only on a write-protected node whose graphnode has a
          // body -- one the rendering hides. ABUT so the B rides the ☮.
          leaf_abut ("omittedBody", "B"),
          // The relationship heralds are per-character styled spans
          // that the lens cannot style, so the server assembles
          // semantic (rels ...), (props ...) and (birth ...) facts and
          // the client renders them. These rules only position them:
          // the ANY child makes each match its list form and consume
          // the sub-forms, and emit the sentinel token, which the
          // client swaps for the rendered spans.
          rule ("rels",  vec! [ any (vec! [ s (RELS_SPANS_SENTINEL) ]) ]),
          rule ("props", vec! [ any (vec! [ s (RELS_SPANS_SENTINEL) ]) ]),
          vac ("birth"),
          leaf ("cycle", "⟳") ]),
        // inPlaceOf is displayed as a crucial ĥ inside the K token
        // by the client relationship renderer. The atom's
        // ID payload is load-bearing save metadata, never displayed.
        vac ("inPlaceOf"),
        rule ("skgRepos", vec! [
          vac ("nodeRepo"),
          // relRepo is a derived fact, not a save request.  It
          // echoes its own value directly:
          // "~" + the skgrepo name, ugly, immediately before the ⌂
          // of repoBoundary below (table order is presentation order,
          // per the module doc, so placing this rule first guarantees
          // that regardless of the atoms' order in the raw sexp).
          crule ("relRepo", vec! [ any (vec! [ s ("~"), RuleChild::It ]) ]) ]),
        rule ("view", vec! [
          // The node's home skgrepo differs from its nearest
          // occurrence ancestor's, or it is a root. The client hands
          // the lens '(repoBoundary (home LABEL))', LABEL from the
          // skgrepo label table ('skgrepo_labels_sexp'), for
          // "⌂:LABEL"; the bare atom, which it keeps when the node
          // names no nodeRepo, shows "⌂". On an attributed follower the
          // client hands it '(repoBoundary (home "<LABEL") (original
          // "/ORIGINAL>"))' from '(attribution NAME [unverified])',
          // ORIGINAL NAME's label, followed by "?" when unverified,
          // for "⌂:<LABEL/ORIGINAL>"; the form itself shows nothing.
          // A part whose skgrepo the user does not own comes as
          // 'foreignHome' or 'foreignOriginal', styled
          // 'foreignSkgrepo'. One token, each part in its own style.
          vac ("attribution"),
          interc_styled_as ("repoBoundary", "", "repoBoundary", vec! [
            crule_styled_as ("repoBoundary",   "home",
                             vec! [ any (vec! [ s ("⌂"), RuleChild::It ]) ]),
            crule_styled_as ("foreignSkgrepo", "foreignHome",
                             vec! [ any (vec! [ s ("⌂"), RuleChild::It ]) ]),
            crule_styled_as ("repoBoundary",   "original",
                             vec! [ any (vec! [ RuleChild::It ]) ]),
            crule_styled_as ("foreignSkgrepo", "foreignOriginal",
                             vec! [ any (vec! [ RuleChild::It ]) ]) ]),
          leaf ("repoBoundary", "⌂"),
          // Beside it: the node echoes its followee's title or body
          // (or both), and shows the text it reads through its follow
          // chain, "≡"; "≡?" where that text is unreachable here, so
          // it shows the unreachable-text placeholder or no body. The
          // prefix "≡" stands alone unless 'unreachable' adds its "?".
          crule ("echoed", vec! [
            s ("≡"),
            vac ("title"),
            vac ("body"),
            rule ("unreachable", vec! [ s ("?") ]) ]) ]),
        rule ("diff", vec! [
          // The skgrepo-changes buffer of the diff view: the
          // node's home skgrepo move, "-OLD +NEW", then "Δ⌂=a" when its
          // nearest moved vognode ancestor (here a) moved the same way.
          rule ("homeSkgrepoMove", vec! [
            crule_styled_as ("homeSkgrepoMove_skgrepo", "old", vec! [
              s ("-"), any (vec! [ RuleChild::It ]) ]),
            crule_styled_as ("homeSkgrepoMove_skgrepo", "new", vec! [
              s ("+"), any (vec! [ RuleChild::It ]) ]) ]),
          crule ("movedLikeAncestor", vec! [
            any (vec! [ s ("Δ⌂="), RuleChild::It ]) ]) ]),
        pending_detachment_rule (),
        rule ("editRequest", vec! [
          leaf ("delete", "request:delete"),
          crule ("merge", vec! [
            any ( vec! [ s ("request:merge:"), RuleChild::It ] ) ]),
          leaf ("restoreRel", "request:restore membership"),
          leaf ("stripAttribution", "request:strip attribution"),
          crule_styled_as ("editRequest_relRepo", "relRepo", vec! [
            any (vec! [ s ("request:~"), RuleChild::It ]) ]),
          crule_styled_as ("editRequest_flag", "flag", vec! [
            // A flag request is flat metadata:
            //   (flag noSearchMatching true|false)
            // Matching the literal boolean child lets the existing rule
            // language render the desired user-facing state as one token.
            // noSearchMatching is currently the only mutable flag, and
            // the save parser rejects every other flag in this position.
            vac (Flag::NoSearchMatching . wire_name ()),
            rule ("true",  vec! [s ("request:no search matching")]),
            rule ("false", vec! [s ("request:search matching")]) ]) ]),
        view_request_rules () ],
        change_fact_rules_for_two_objects (),
        processed_request_rules () ] . concat ()) ] ] . concat (),
  }}

/// The rules of a vognode that shows only a gnid, an unknown or a
/// restricted viewnode, whose kind atom is KIND: HERALD for the kind,
/// the relRepo of its record, a pending detachment, a relRepo
/// request, and, in the diff view, the change facts of its one
/// object, its relationship to its viewparent.
fn gnid_only_vognode_rule (
  kind   : &'static str,
  herald : &'static str,
) -> RuleChild {
  when ( &[ kind ], [
    vec! [
      leaf (kind, herald),
      vac ("gnid"),
      rule ("skgRepos", vec! [
        crule ("relRepo", vec! [
          any (vec! [ s ("~"), RuleChild::It ]) ]) ]),
      pending_detachment_rule (),
      rule ("editRequest", vec! [
        crule_styled_as ("editRequest_relRepo", "relRepo", vec! [
          any (vec! [ s ("request:~"), RuleChild::It ]) ]) ]) ],
    change_fact_rules_for_one_object ("~+", "~-"),
    processed_request_rules () ] . concat () ) }

/// The kinds whose '(diff ...)' renders a single diff object: the
/// property members and the diff view's change viewnodes but the body
/// diff, which carries none. A node's, a ghost's, an unknown's and a
/// restricted viewnode's have rules of their own; a folder carries
/// none.
fn kinds_whose_diff_has_one_object (
) -> Vec<&'static str> {
  property_and_change_kind_atoms () . into_iter ()
    . filter ( |kind| *kind != "bodyDiff" )
    . collect () }

/// The kind atoms of the property members and the change viewnodes,
/// as their 'repr_in_client' writes them, from one value of each kind.
pub(crate) fn property_and_change_kind_atoms (
) -> Vec<&'static str> {
  fn propertyMember_guard ( // a compile error here: update the values below
    q : &PropertyMember,
  ) {
    match q {
      PropertyMember::Alias { .. } | PropertyMember::ID { .. }
        | PropertyMember::Flag { .. } => () }}
  let _ = propertyMember_guard;
  fn changeViewnode_guard ( // ditto
    q : &ChangeViewnode,
  ) {
    match q {
      ChangeViewnode::OldText { .. }
        | ChangeViewnode::BodyDiff { .. } | ChangeViewnode::HomeSkgrepoMove { .. }
        | ChangeViewnode::RelRepoMove { .. } | ChangeViewnode::ChangesetMarker { .. }
        | ChangeViewnode::OtherChanges { .. }
        => () }}
  let _ = changeViewnode_guard;
  let no_change : &dyn Fn () -> SkgrepoChange = &|| -> SkgrepoChange {
    SkgrepoChange { old : SkgrepoName::from (""),
                    new : SkgrepoName::from ("") } };
  [ PropertyMember::Alias { text : String::new (), relRepo : None,
                            relationshipEditRequest : None,
                            claimsMembership : true, warrant : Warrant::ByGraph },
    PropertyMember::ID { gnid : ID::from (""), claimsMembership : true,
                         warrant : Warrant::ByGraph },
    PropertyMember::Flag { flag : Flag::ALL [0], title : String::new (),
                           body : None, warrant : Warrant::ByGraph } ]
    . iter () . map (PropertyMember::repr_in_client)
    . chain ( [ ChangeViewnode::OldText { title : None, body : None },
                ChangeViewnode::BodyDiff { diff : String::new () },
                ChangeViewnode::HomeSkgrepoMove { skgrepo_change : no_change () },
                ChangeViewnode::RelRepoMove { skgrepo_change : no_change () },
                ChangeViewnode::ChangesetMarker { kind : ChangesetMarkerKind::Content },
                ChangeViewnode::OtherChanges { changes : Vec::new (),
                                               orders  : String::new () } ]
              . iter () . map (ChangeViewnode::repr_in_client) )
    . collect () }

//
// Serialization
//

/// The skgrepo label table served beside the rules:
/// '(skgrepoLabels ("REPO" "LABEL" [foreign])...)', one entry per
/// configured skgrepo in the config's order, LABEL its
/// 'herald_label', 'foreign' when the user does not own it. The
/// clients render a 'repoBoundary' as "⌂:LABEL", LABEL looked up by
/// the node's nodeRepo, so no rendered text rides in the metadata,
/// and style a foreign one 'foreignSkgrepo'.
pub fn skgrepo_labels_sexp (
  config : &SkgConfig,
) -> String {
  let entries : Vec<String> =
    config . ordered_skgrepos () . into_iter ()
    . filter_map ( |name| config . skgrepos . get (&name) . map ( |skgrepo|
      format! ( "({} {}{})",
                quote_sexp_string (&name . 0),
                quote_sexp_string (skgrepo . herald_label ()),
                if skgrepo . owned { "" } else { " foreign" } )))
    . collect ();
  format! ( "(skgrepoLabels{})",
            entries . iter () . map ( |entry| format! (" {}", entry) )
            . collect::<String> () ) }

/// Serialize the whole table to the sexp the lens engine interprets.
/// Strings are always quoted (unlike the 'sexp' crate, which leaves
/// space-free strings bare): the engine distinguishes strings from
/// symbols -- e.g. an INTERC's separator may be the empty string, and
/// a bare prefix string would be misread as the INTERC's label.
pub fn herald_rules_sexp () -> String {
  serialize_rule ( &herald_rule_table () ) }

fn serialize_rule (
  rule : &HeraldRule,
) -> String {
  let mut parts : Vec<String> = Vec::new ();
  if let Some (style) = rule . style () {
    parts . push ( style_repr_in_client (style) ); }
  if let Some (sep) = rule . interc {
    parts . push ( "INTERC" . to_string () );
    parts . push ( quote_sexp_string (sep) ); }
  if ! rule . when . is_empty () {
    parts . push ( "WHEN" . to_string () );
    parts . extend ( rule . when . iter () . map ( |kind| kind . to_string () )); }
  if let Some (label) = rule . label {
    parts . push ( label . to_string () ); }
  if rule . abut {
    parts . push ( "ABUT" . to_string () ); }
  for child in & rule . children {
    parts . push ( match child {
      RuleChild::Str (text) => quote_sexp_string (text),
      RuleChild::It         => "IT" . to_string (),
      RuleChild::Rule (r)   => serialize_rule (r), } ); }
  format! ( "({})", parts . join (" ")) }

/// The 'node_heralds' key of every styled rule in the table.
pub fn node_heralds_keys_in_rule_table () -> HashSet<&'static str> {
  rules_in_rule_table () . into_iter ()
    . filter_map ( |rule| rule . node_heralds_key )
    . collect () }

/// The path of every rule in the table that emits text, with the
/// style it emits in (its own, or else the nearest one above it). A
/// rule's path is the labels from the root down to it, joined by '/',
/// leaving out the root "skg", the WHEN rules, which match no element
/// of their own, and ANY, which matches the values of the element its
/// parent matched: so it is the path, in a headline's metadata, of
/// the element that makes the rule emit ("view/noWarrant",
/// "editRequest/delete"). Where two rules share a path, the first
/// one's style is kept. 'server/herald_descriptions.rs' keys its
/// sentences on these paths.
pub fn text_emitting_rule_paths (
) -> BTreeMap<String, Option<&'static str>> {
  fn collect (
    rule            : &HeraldRule,
    path            : &[&'static str],
    inherited_style : Option<&'static str>,
    out             : &mut BTreeMap<String, Option<&'static str>>,
  ) {
    let here : Vec<&'static str> = match rule . label {
      Some (label) if rule . when . is_empty ()
                      && label != "skg" && label != "ANY" =>
        [ path, &[label] ] . concat (),
      _ => path . to_vec (), };
    let style : Option<&'static str> = rule . style () . or (inherited_style);
    let emits_text : bool = rule . children . iter ()
      . any ( |child| ! matches! (child, RuleChild::Rule (_)) );
    if emits_text && ! here . is_empty () {
      out . entry ( here . join ("/") ) . or_insert (style); }
    for child in & rule . children {
      if let RuleChild::Rule (r) = child {
        collect ( r, &here, style, out ); }}}
  let mut out : BTreeMap<String, Option<&'static str>> = BTreeMap::new ();
  collect ( &herald_rule_table (), &[], None, &mut out );
  out }

/// The literal text of every rule at PATH ('text_emitting_rule_paths'),
/// in table order: for a folder's atom, the words of its label.
pub fn rule_texts_at_path (
  path : &str,
) -> Vec<&'static str> {
  fn collect (
    rule   : &HeraldRule,
    here   : &str,
    wanted : &str,
    out    : &mut Vec<&'static str>,
  ) {
    let here : String = match rule . label {
      Some (label) if rule . when . is_empty ()
                      && label != "skg" && label != "ANY" =>
        if here . is_empty () { label . to_string () }
        else { format! ("{}/{}", here, label) },
      _ => here . to_string (), };
    for child in & rule . children {
      match child {
        RuleChild::Str (text) if here == wanted => out . push (text),
        RuleChild::Rule (r) => collect ( r, &here, wanted, out ),
        _ => (), }}}
  let mut out : Vec<&'static str> = Vec::new ();
  collect ( &herald_rule_table (), "", path, &mut out );
  out }

/// The root rule and every rule nested in it.
pub(crate) fn rules_in_rule_table () -> Vec<HeraldRule> {
  fn collect (
    rule : &HeraldRule,
    out  : &mut Vec<HeraldRule>,
  ) {
    out . push ( rule . clone () );
    for child in & rule . children {
      if let RuleChild::Rule (r) = child {
        collect (r, out); }}}
  let mut out : Vec<HeraldRule> = Vec::new ();
  collect ( &herald_rule_table (), &mut out );
  out }

#[cfg(test)]
#[allow(non_snake_case)]
#[path = "../tests/unit/heralds.rs"]
mod tests;
