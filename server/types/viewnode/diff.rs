//! What the diff view adds to a viewnode: its change facts
//! ('ChangeFacts', the '(diff ...)' form, with 'DiffChange',
//! 'NodeChange', 'Existence', 'LeavesFact' and 'HomeSkgrepoMoveFact'), the objects
//! a processed request names ('DiffObject', 'ProcessedRequest'), and
//! the change viewnodes it draws to describe a change
//! ('ChangeViewnode', 'ChangesetMarkerKind', 'OtherChange',
//! 'OrderedList'). The rest of a viewnode is 'super'.

use crate::types::misc::SkgrepoChange;
use std::collections::BTreeSet;

/// The diff view's change facts about one viewnode, the parts of its
/// '(diff ...)' form: the three kinds of change ('(node ...)',
/// '(rel ...)', '(properties changed)'), which leaves a request on it
/// may name ('(leaves ...)'), and which of its change-forest leaves
/// are marked processed ('(processed ...)'). Derived facts: the refresh
/// derives them, and the parser skips them.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ChangeFacts {
  pub change   : DiffChange,
  /// None when nothing is processed. 'Some' of an empty set is the bare
  /// '(processed)' of a leaf with a single object.
  pub processed : Option<BTreeSet<DiffObject>>,
  /// None when the viewnode names no change-forest leaf.
  pub leaves   : Option<LeavesFact>,
  /// Some in the skgrepo-changes buffer of the diff view, on an
  /// occurrence whose node's home skgrepo moved since HEAD. The
  /// refresh's tail sets it ('set_homeSkgrepoMove_facts_in_viewforest').
  pub home_skgrepo_move : Option<HomeSkgrepoMoveFact>,
}

/// An occurrence's home skgrepo move, and whether it moved as an
/// ancestor did. Derived facts: the printer writes them in '(diff
/// ...)', which the parser skips.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HomeSkgrepoMoveFact {
  /// From OLD to NEW since HEAD. Written '(homeSkgrepoMove (old OLD)
  /// (new NEW))'. Herald "-OLD +NEW".
  pub skgrepo_change      : SkgrepoChange,
  /// Some(LETTER) when the nearest vognode ancestor whose home moved
  /// moved the same way. LETTER names that ancestor as the
  /// relationship heralds name ancestors: a for the viewparent, b for
  /// the grandparent, and so on. Written '(movedLikeAncestor LETTER)'.
  /// Herald "Δ⌂=LETTER".
  pub moved_like_ancestor : Option<String>,
}

/// '(leaves N OBJECT...)': the change-forest leaves a processed
/// request on a viewnode may name ('docs/diff-view.org', "Change
/// facts on the wire"). The OBJECTs are 'node' and/or 'rel' on a vognode or
/// ghost, each worth one leaf; 'all' on a modified node
/// (beside 'rel' when that names a leaf) and on a processed
/// aggregate; none where a bare request names them all.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LeavesFact {
  /// How many leaves a request naming every one of 'objects' touches.
  pub count   : usize,
  pub objects : BTreeSet<DiffObject>,
}

/// The three kinds of change a viewnode shows, the first three parts
/// of its '(diff ...)' form: its node's existence ('(node added)',
/// '(node removed)'), the existence of its relationship to its
/// viewparent ('(rel added)', '(rel removed)'), and whether its node's
/// other properties changed ('(properties changed)'). A node in only
/// one graph has no other properties to compare, so its node shows
/// one change or the other ('NodeChange'). None on 'node' means the
/// node is in both graphs of the straddle and nothing else of it
/// changed, or that it does not apply; on 'rel', that the
/// relationship is in both, or that it does not apply. On a property
/// member the one existence it shows is 'rel': that of its membership
/// in its folder.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DiffChange {
  pub node       : Option<NodeChange>,
  pub rel        : Option<Existence>,
}

/// What changed of a viewnode's node: its existence, when only one
/// graph of the straddle has it, or else its other properties.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NodeChange {
  /// '(node added)' or '(node removed)'.
  Existence (Existence),
  /// '(properties changed)': in a buffer of the diff view, only where
  /// the object 'node' names a leaf ('set_processed_facts_in_viewforest').
  PropertiesChanged,
}

/// One step of change between the two graphs of a straddle: 'Added'
/// when only the after-graph holds the thing (a node, a relationship,
/// a property member), 'Removed' when only the before-graph does.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Existence { Added, Removed }

/// The diff objects of a viewnode's change-forest leaves: 'node' (the
/// node's own leaves: on a vognode, every leaf its node records but
/// the relationships its 'rel' or a headline under it names; on a
/// changeset marker, the own leaves of the members it gathers), 'rel'
/// (its relationship to its viewparent; on a changeset marker, the
/// relationships it gathers), 'newContent' (of each new node reached
/// contentward from the node, through new nodes only, as the change
/// forest says, whatever the buffer shows: its existence, which covers
/// its text, and its content relationships) and 'newOutward' (the same
/// along every relationship, in its recorded direction: every leaf each
/// new node reached records). Beside a walk, 'node' and 'rel' also say
/// which leaves of the nodes it reaches are named: 'node' their
/// existence, 'rel' their relationships; with neither, both
/// ('leaves_named_at' in 'server/diff_view/processed_requests.rs').
/// Only a processed request names the last two; no '(leaves ...)' or
/// '(processed ...)' change fact lists them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum DiffObject {
  Node,
  Rel,
  NewContent,
  NewOutward,
}

/// '(editRequest (processed OBJECTS))' or '(editRequest (unprocessed OBJECTS))':
/// save intent that
/// sets or clears the processed marks of the viewnode's
/// leaves on those objects. No objects means the viewnode's only
/// change-forest leaf.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProcessedRequest {
  pub processed : bool, // true for (processed ...), false for (unprocessed ...)
  pub objects : BTreeSet<DiffObject>,
}

/// A headline the diff view adds to describe a change. Display-only
/// and save-inert: the validator ignores them, and the refresh draws
/// them in the diff view and knows them by their kind. Each but
/// BodyDiff is a change-forest leaf or processed aggregate, so
/// its viewnode carries '(processed ...)' and a processed request.
#[derive( Debug, Clone, PartialEq )]
pub enum ChangeViewnode {
  /// The node's text at HEAD, under a node whose text changed.
  /// 'title' is Some iff the title changed, 'body' Some iff the body
  /// changed (the empty string for a body HEAD lacked). Its
  /// change-forest leaf is the node's text change.
  OldText {
    title : Option<String>,
    body  : Option<String>, },
  /// The line diff of the node's body, under its OldText.
  BodyDiff { diff : String },
  /// The node's home skgrepo changed. Its change-forest leaf is the
  /// node's home skgrepo.
  HomeSkgrepoMove { skgrepo_change : SkgrepoChange },
  /// Under a member: the relationship to its viewparent moved from
  /// one skgrepo to another. Its change-forest leaf is that
  /// relationship's relRepo.
  RelRepoMove { skgrepo_change : SkgrepoChange },
  /// A childless stand-in for a set of changes recorded in its
  /// parent's files, carrying whether they are processed (derived).
  ChangesetMarker { kind : ChangesetMarkerKind },
  /// The node's file changed in ways no other leaf records
  /// ('OtherChange'): 'changes', in the order of 'OtherChange'.
  /// 'orders' is its body: for each reordered list, the line diff of
  /// the order of the members both graphs give it, empty when no list
  /// was reordered. Its change-forest leaf is the node's other
  /// changes.
  OtherChanges {
    changes : Vec<OtherChange>,
    orders  : String, },
}

/// Which changes a 'ChangeViewnode::ChangesetMarker' stands for.
#[derive( Debug, Clone, Copy, PartialEq, Eq, Hash )]
pub enum ChangesetMarkerKind {
  Content,   // "its content changed": the ~ change-forest leaves of its content
  RelRepo,   // "some content relationships changed skgrepo"
}

/// One way a node in both graphs changed that no other leaf records:
/// together they are one leaf, its other changes
/// ('docs/diff-view.org', "Other changes to a node's file").
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum OtherChange {
  /// Its title or body moved between its home and a more private
  /// section: it gained or lost overPrivateText.
  TextSection,
  /// Its attribution (what a follower records of its original) changed.
  Attribution,
  /// An alias it has in both graphs is recorded in another skgrepo.
  AliasSkgrepo,
  /// The members both graphs give one of its lists stand in another
  /// order.
  Order (OrderedList),
  /// Something else the graph holds of it changed: an ID in a list
  /// replaced by another ID of the same node, or anything else no
  /// other leaf records.
  OtherInGraph,
}

/// The lists of a node whose order no relationship leaf records.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum OrderedList {
  Content,
  Follows,
  Hidden,
  Aliases,
  ExtraIds,
  Flags,
}

//
// Implementations
//

impl ChangeViewnode {
  pub fn repr_in_client (&self) -> &'static str {
    match self {
      ChangeViewnode::OldText { .. }         => "oldText",
      ChangeViewnode::BodyDiff { .. }        => "bodyDiff",
      ChangeViewnode::HomeSkgrepoMove { .. } => "homeSkgrepoMove",
      ChangeViewnode::RelRepoMove { .. }     => "relRepoMove",
      ChangeViewnode::ChangesetMarker { .. } => "changesetMarker",
      ChangeViewnode::OtherChanges { .. }    => "otherChanges",
    } }

  pub fn title (&self) -> &str {
    match self {
      ChangeViewnode::OldText { title, .. } =>
        title . as_deref () . unwrap_or (""),
      ChangeViewnode::BodyDiff { .. }
        | ChangeViewnode::HomeSkgrepoMove { .. }
        | ChangeViewnode::RelRepoMove { .. }
        | ChangeViewnode::ChangesetMarker { .. }
        | ChangeViewnode::OtherChanges { .. } => "",
    } }

  pub fn body (&self) -> Option<&String> {
    match self {
      ChangeViewnode::OldText { body, .. } => body . as_ref (),
      ChangeViewnode::BodyDiff { diff } => Some (diff),
      ChangeViewnode::OtherChanges { orders, .. } =>
        ( ! orders . is_empty () ) . then_some (orders),
      ChangeViewnode::HomeSkgrepoMove { .. }
        | ChangeViewnode::RelRepoMove { .. }
        | ChangeViewnode::ChangesetMarker { .. } => None, } }
}

impl ChangesetMarkerKind {
  pub const ALL : [ChangesetMarkerKind; 2] = [
    ChangesetMarkerKind::Content,
    ChangesetMarkerKind::RelRepo ];

  pub fn wire_name (
    self,
  ) -> &'static str {
    match self {
      ChangesetMarkerKind::Content   => "content",
      ChangesetMarkerKind::RelRepo   => "relRepo", } }

  pub fn from_wire_name (
    s : &str,
  ) -> Option<ChangesetMarkerKind> {
    ChangesetMarkerKind::ALL . into_iter ()
      . find ( |kind| kind . wire_name () == s ) }
}

impl OtherChange {
  pub const ALL : [OtherChange; 10] = [
    OtherChange::TextSection,
    OtherChange::Attribution,
    OtherChange::AliasSkgrepo,
    OtherChange::Order (OrderedList::Content),
    OtherChange::Order (OrderedList::Follows),
    OtherChange::Order (OrderedList::Hidden),
    OtherChange::Order (OrderedList::Aliases),
    OtherChange::Order (OrderedList::ExtraIds),
    OtherChange::Order (OrderedList::Flags),
    OtherChange::OtherInGraph ];

  /// Its atom in '(otherChanges KIND...)'.
  pub fn wire_name (
    self,
  ) -> &'static str {
    match self {
      OtherChange::TextSection  => "sectionMove",
      OtherChange::Attribution  => "attributionChange",
      OtherChange::AliasSkgrepo => "aliasSkgrepoMove",
      OtherChange::Order (list) => match list {
        OrderedList::Content  => "contentOrder",
        OrderedList::Follows    => "followsOrder",
        OrderedList::Hidden   => "hiddenOrder",
        OrderedList::Aliases  => "aliasOrder",
        OrderedList::ExtraIds => "idOrder",
        OrderedList::Flags    => "flagOrder", },
      OtherChange::OtherInGraph => "otherInFile", } }

  pub fn from_wire_name (
    s : &str,
  ) -> Option<OtherChange> {
    OtherChange::ALL . into_iter ()
      . find ( |change| change . wire_name () == s ) }

  /// The change in the user's words, as its herald shows it.
  pub fn in_words (
    self,
  ) -> &'static str {
    match self {
      OtherChange::TextSection =>
        "its text moved between a private and a public section",
      OtherChange::Attribution  => "its attribution changed",
      OtherChange::AliasSkgrepo => "an alias moved to another skgrepo",
      OtherChange::Order (list) => match list {
        OrderedList::Content  => "its content was reordered",
        OrderedList::Follows    => "its followers were reordered",
        OrderedList::Hidden   => "the nodes it hides were reordered",
        OrderedList::Aliases  => "its aliases were reordered",
        OrderedList::ExtraIds => "its IDs were reordered",
        OrderedList::Flags    => "its flags were reordered", },
      OtherChange::OtherInGraph => "something else in its file changed", } }
}

impl OrderedList {
  /// The list as the header of its order's diff names it.
  pub fn name (
    self,
  ) -> &'static str {
    match self {
      OrderedList::Content  => "content",
      OrderedList::Follows    => "follows",
      OrderedList::Hidden   => "hidden nodes",
      OrderedList::Aliases  => "aliases",
      OrderedList::ExtraIds => "IDs",
      OrderedList::Flags    => "flags", } }
}

impl DiffChange {
  /// The forms of the change, in their order on the wire: '(node
  /// added|removed)', '(rel added|removed)', '(properties changed)',
  /// each only when true.
  pub fn forms (
    &self,
  ) -> Vec<String> {
    let existence = |head : &str, existence : Option<Existence>| -> Option<String> {
      existence . map ( |existence|
        format! ( "({} {})", head, existence . wire_name () )) };
    let node_existence : Option<Existence> = match self . node {
      Some (NodeChange::Existence (existence)) => Some (existence),
      Some (NodeChange::PropertiesChanged) | None => None, };
    existence ("node", node_existence) . into_iter ()
      . chain ( existence ("rel", self . rel) )
      . chain ( ( self . node == Some (NodeChange::PropertiesChanged) ) . then ( ||
        "(properties changed)" . to_string () ))
      . collect () }

  /// The atoms the serializer can emit, for the herald conformance test.
  pub const EMITTABLE_ATOMS : [&'static str; 6] =
    [ "node", "rel", "added", "removed", "properties", "changed" ];
}

impl Existence {
  pub fn wire_name (
    self,
  ) -> &'static str {
    match self {
      Existence::Added   => "added",
      Existence::Removed => "removed", } }

  pub fn from_wire_name (
    name : &str,
  ) -> Option<Existence> {
    match name {
      "added"   => Some (Existence::Added),
      "removed" => Some (Existence::Removed),
      _         => None, } }
}

impl DiffObject {
  pub const ALL : [DiffObject; 4] =
    [ DiffObject::Node, DiffObject::Rel,
      DiffObject::NewContent, DiffObject::NewOutward ];

  pub fn wire_name (
    self,
  ) -> &'static str {
    match self {
      DiffObject::Node => "node",
      DiffObject::Rel  => "rel",
      DiffObject::NewContent => "newContent",
      DiffObject::NewOutward => "newOutward", } }

  pub fn from_wire_name (
    s : &str,
  ) -> Option<DiffObject> {
    DiffObject::ALL . into_iter ()
      . find ( |object| object . wire_name () == s ) }
}

impl ProcessedRequest {
  pub fn form_head (
    &self,
  ) -> &'static str {
    if self . processed { "processed" } else { "unprocessed" } }
}
