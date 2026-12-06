//! This file defines lowering, which converts 'CollectedFieldIntents'
//! (the traversal's output) into ordered 'NodeIntent's -- the shape
//! that the downstream stages (visibility resolution, disk
//! supplementation, and the noop filter) consume. Lowering is pure
//! and synchronous, and reads no disk.
//! .
//! Entries lower as follows:
//! - A delete entry lowers to 'NodeIntent::Delete'.
//! - An entry with a title/body (that is, one owned by a
//!   save-eligible editable occurrence) lowers to
//!   'NodeIntent::Save', with its empty slots lowering to
//!   'MSV::Unspecified'.
//! - An entry holding only unresolved signals (visibility fieldIntents
//!   and text claims) lowers to no NodeIntent; the signals are
//!   returned beside the nodeIntents, for the downstream stages that
//!   consume them. ('node_merge' slots are likewise not lowered
//!   here: nodeMerge extraction reads them via 'nodeMerge_pairs'
//!   before lowering consumes the map.)

use crate::dbs::in_rust_graph::InRustGraph;
use crate::refresh::goal::users_graph::ContainsAfterSave;
use crate::from_text::local_fieldintent_collection::types::{
  CollectedFieldIntents, FollowsFolderMembers, HiddenOutsideEdit, FieldIntentsForOneId,
  MemberAsSuchVisibility };
use crate::types::misc::{
  ID, MSV, RelPartner, SkgrepoName, members_msv, members_of,
  rel_partners_at_relRepo, rel_partners_at_relRepo_msv };
use crate::types::nodes::complete::{Flag, EchoedFields, Graphnode};
use crate::types::nodes::attribution::Attribution;
use crate::types::config::SkgConfig;
use crate::types::save::{NodeInstruction, SaveNode, DeleteNode};

use std::collections::{HashMap, HashSet};

/// What the user appears to intend for this node.
/// Might eventually become a NodeInstruction.
/// Uses MSV values in the Save variant (whereas NodeInstruction uses
/// SaveNode, which uses Graphnode, which specifies all values).
pub enum NodeIntent {
  Save   (NodeSaveIntent),
  Delete (DeleteNode), // NodeInstruction uses the same DeleteNode type
}

pub struct NodeSaveIntent {
  pub pid               : ID,
  pub home_skgrepo      : SkgrepoName,
  pub title             : String,
  pub body              : Option<String>,
  // contains / follows pair each member
  // with an Option<RepoName>: Some when the buffer's headline
  // carried an '(editRequest (relRepo NAME))' request (see
  // 'RelationshipEditRequest::RelRepo', 'FieldIntent'); None means
  // "derive" (sticky-else-default). 'requested_relRepos' extracts the
  // Some entries into a side-channel before 'into_graphnode'
  // discards them, for 'apply_sticky_relRepos_in_graph' to validate against
  // each relationship's floor.
  pub contains          : MSV<(ID, Option<SkgrepoName>)>,
  pub extra_ids         : Vec<ID>,
  pub aliases           : MSV<(String, Option<SkgrepoName>)>,
  pub follows             : MSV<(ID, Option<SkgrepoName>)>,
  pub hides             : MSV<ID>,
  pub hide_floors       : HashMap<ID, SkgrepoName>, // by the hidden node's pid, the floor of the mirrors that explain a new hide of it ('LoweredNodeIntents::add_explained_hide_floor'); empty but where a gesture of a followed-and-followers folder or a mirrored-content folder hides
  pub flags              : Vec<Flag>,
  pub flag_request  : Option<(Flag, bool)>,
  pub attribution        : Option<Attribution>, // None from a buffer, which never shows it; the save supplements it from disk
  pub strip_attribution  : bool, // the '(editRequest stripAttribution)' request
  pub title_and_body_from_the_buffer : bool, // true when lowered from an entry whose title and body the buffer gave; false when seeded from the graph ('graph_save_from_graphnode'). The echoed-text step settles only the former ('settle_echoed_fields').
}

/// Repos the buffer explicitly requested via '(editRequest
/// (relRepo NAME))', keyed by member
/// ID, one map per relation that carries per-member relRepos (hides is
/// absent: it is inferred, and the folder that shows it is write-protected --
/// the set-relRepo gesture refuses there). Threaded
/// separately from
/// Graphnode because Graphnode's 'RelPartner::skgrepo' is a
/// plain RepoName with no "was this explicit" flag, and gets
/// unconditionally resolved by 'apply_sticky_relRepos_in_graph' -- this is the
/// side-channel that tells that pass which members carry a real,
/// user-requested skgrepo to validate against the default
/// floor, rather than deriving normally (see 'docs/telescopes.org',
/// "What leaks, and what repair fixes").
#[derive(Clone, Debug, Default)]
pub struct RequestedRelRepos {
  pub contains          : HashMap<ID, SkgrepoName>,
  pub aliases           : HashMap<String, SkgrepoName>,
  pub follows             : HashMap<ID, SkgrepoName>,
  /// Not a request of the buffer's but the save's: by the hidden
  /// node's pid, the floor of the mirrors that explain a new hide that
  /// a gesture of a followed-and-followers folder or a mirrored-content folder writes
  /// ('NodeSaveIntent::hide_floors').
  pub hide_floors       : HashMap<ID, SkgrepoName>,
}

/// Strip the per-member explicit-repo payload down to plain IDs, by
/// reference (read-only consumers, e.g.
/// 'nodeSaveIntents_with_specified_contains').
fn gnids_only_msv_ref (
  msv : &MSV<(ID, Option<SkgrepoName>)>,
) -> MSV<ID> {
  match msv {
    MSV::Unspecified   => MSV::Unspecified,
    MSV::Specified (v) => MSV::Specified (
      v . iter () . map ( |(gnid, _)| gnid . clone () ) . collect () ), }}

/// As 'gnids_only_msv_ref', consuming.
fn gnids_only_msv (
  msv : MSV<(ID, Option<SkgrepoName>)>,
) -> MSV<ID> {
  match msv {
    MSV::Unspecified   => MSV::Unspecified,
    MSV::Specified (v) => MSV::Specified (
      v . into_iter () . map ( |(gnid, _)| gnid ) . collect () ), }}

/// As above, for the non-MSV 'contains' slice.
fn gnids_only (
  list : &[(ID, Option<SkgrepoName>)],
) -> Vec<ID> {
  list . iter () . map ( |(gnid, _)| gnid . clone () ) . collect () }

impl NodeIntent {
  pub fn pid (
    &self,
  ) -> &ID {
    match self {
      NodeIntent::Save (intent) => &intent . pid,
      NodeIntent::Delete (intent) => &intent . gnid, }}

  pub fn apply_hiderel_delta (
    &mut self,
    base_hides       : &MSV<ID>,
    inferred_hides   : &[ID],
    inferred_unhides : &[ID],
  ) {
    match self {
      NodeIntent::Save (intent)
        => intent . apply_hiderel_delta (
             base_hides, inferred_hides, inferred_unhides),
      NodeIntent::Delete (_) => {}, }}

  pub fn graph_save_from_graphnode (
    node : Graphnode,
  ) -> NodeIntent {
    // No explicit skgrepos: this seeds a nodeIntent straight from disk
    // (an editable rebuild for hide-delta application), not from a
    // buffer headline that could carry a '(relRepo ...)' atom.
    // Preserves the MSV Unspecified/Specified distinction, unlike a
    // plain 'or_default()' round-trip.
    fn no_explicit_msv (
      msv : &MSV<RelPartner<ID>>,
    ) -> MSV<(ID, Option<SkgrepoName>)> {
      match msv {
        MSV::Unspecified   => MSV::Unspecified,
        MSV::Specified (v) => MSV::Specified (
          v . iter () . map ( |m| (m . member . clone (), None) ) . collect () ), }}
    NodeIntent::Save (NodeSaveIntent {
      pid                          : node . pid,
      home_skgrepo                 : node . home_skgrepo,
      title                        : node . title,
      body                         : node . body,
      contains                     : MSV::Specified (
        node . contains . iter ()
        . map ( |m| (m . member . clone (), None) ) . collect () ),
      extra_ids                    : node . extra_ids,
      aliases                      : match node . aliases {
        MSV::Unspecified => MSV::Unspecified,
        MSV::Specified (aliases) => MSV::Specified (
          aliases . into_iter ()
          . map ( |alias| (alias . member, None) )
          . collect () ), },
      follows                        : no_explicit_msv (&node . follows),
      hides                        :
        members_msv (&node . hides),
      hide_floors                   : HashMap::new (),
      flags                         : node . flags,
      flag_request             : None,
      attribution                   : node . attribution,
      strip_attribution             : false,
      title_and_body_from_the_buffer : false,
    }) }

  /// Whether this is a Save whose title and body came from the
  /// buffer: one lowered from an entry that holds them, not one seeded
  /// from the graph ('graph_save_from_graphnode').
  pub fn title_and_body_came_from_the_buffer (
    &self,
  ) -> bool {
    match self {
      NodeIntent::Save (intent) => intent . title_and_body_from_the_buffer,
      NodeIntent::Delete (_) => false, }}

  pub fn save_intent (
    self,
  ) -> Result<NodeSaveIntent, String> {
    match self {
      NodeIntent::Save (intent) =>
        Ok (intent),
      NodeIntent::Delete (_) =>
        Err ("Delete intent does not contain a SaveNode" . to_string()),
    }}

  pub fn into_node_instruction (
    self,
  ) -> Result<NodeInstruction, String> {
    match self {
      NodeIntent::Delete (intent)
        => Ok (NodeInstruction::Delete (intent)),
      NodeIntent::Save (intent)
        => Ok (NodeInstruction::Save (SaveNode (
          intent . into_graphnode() ))) }}
}

impl NodeSaveIntent {
  pub fn fill_unspecified_contains (
    &mut self,
    contains : &[ID],
  ) {
    if self . contains . is_unspecified() {
      // Disk-derived filler: no per-member explicit skgrepo (that only
      // ever comes from a buffer headline's own '(relRepo ...)').
      self . contains =
        MSV::Specified ( contains . iter () . cloned ()
                          . map ( |gnid| (gnid, None) ) . collect () ); }}

  /// The skgrepos the buffer explicitly requested (its headlines'
  /// '(relRepo NAME)' atoms), read out before 'into_graphnode'
  /// discards the Option<RepoName> payload. See 'RequestedRelRepos'.
  pub fn requested_relRepos (
    &self,
  ) -> RequestedRelRepos {
    fn collect (
      list : &[(ID, Option<SkgrepoName>)],
    ) -> HashMap<ID, SkgrepoName> {
      list . iter ()
        . filter_map ( |(gnid, skgrepo)| skgrepo . clone ()
                       . map ( |s| (gnid . clone (), s) ) )
        . collect () }
    RequestedRelRepos {
      contains          : collect (self . contains . or_default ()),
      aliases           : self . aliases . or_default () . iter ()
        . filter_map ( |(text, skgrepo)| skgrepo . clone ()
          . map ( |skgrepo| (text . clone (), skgrepo) ) )
        . collect (),
      follows             : collect (self . follows . or_default ()),
      hide_floors       : self . hide_floors . clone (),
    }}

  pub fn into_graphnode (
    self,
  ) -> Graphnode {
    let skgrepo  : SkgrepoName = self . home_skgrepo . clone();
    let mut node : Graphnode = Graphnode {
      title                        : self . title,
      echoed_fields              : EchoedFields::default (),
      overPrivateText_telescope               : false,
      aliases                      :
        rel_partners_at_relRepo_msv (
          &skgrepo,
          match self . aliases {
            MSV::Unspecified => MSV::Unspecified,
            MSV::Specified (aliases) => MSV::Specified (
              aliases . into_iter ()
              . map ( |(text, _)| text ) . collect () ), } ),
      home_skgrepo                 : self . home_skgrepo,
      pid                          : self . pid,
      extra_ids                    : self . extra_ids,
      body                         :
        crate::types::nodes::complete::normalize_body ( self . body ),
      contains                     :
        rel_partners_at_relRepo (
          &skgrepo, gnids_only (self . contains . or_default ()) ),
      follows                        :
        rel_partners_at_relRepo_msv (&skgrepo, gnids_only_msv (self . follows)),
      hides                        :
        rel_partners_at_relRepo_msv (&skgrepo, self . hides),
      flags                         : self . flags,
      attribution                   : self . attribution,
    };
    node . normalize_gnids ();
    node }

  fn apply_hiderel_delta (
    &mut self,
    base_hides       : &MSV<ID>,
    inferred_hides   : &[ID],
    inferred_unhides : &[ID],
  ) {
    let mut hides : Vec<ID> =
      if self . hides . is_unspecified() {
        base_hides . or_default() . to_vec()
      } else {
        self . hides . or_default() . to_vec()
      };
    hides . retain ( |gnid| ! inferred_unhides . contains (gnid) );
    for gnid in inferred_hides {
      if ! hides . contains (gnid) {
        hides . push (gnid . clone()); }}
    self . hides =
      MSV::Specified (hides); }}

/// This is an ordered map of one NodeIntent per PID; lowering
/// produces it, and visibility resolution mutates it. Its 'order'
/// field holds the PIDs in first save-or-delete-emission order.
pub struct LoweredNodeIntents {
  order  : Vec<ID>,
  by_pid : HashMap<ID, NodeIntent>,
}

pub struct LoweringOutput {
  pub intents        : LoweredNodeIntents,
  pub member_as_such_visibility : Vec<(ID, MemberAsSuchVisibility)>, // Each pair is (the note whose followed-and-followers folder shows the member as such, signal); the list is in the note's first-emission order.
  pub hidden_outside : Vec<(ID, HiddenOutsideEdit)>,
  pub follows_folder_members : Vec<(ID, FollowsFolderMembers)>, // Each pair is (the note the followed-and-followers folder describes, its members).
}

/// This returns the (acquirer, acquiree) pair of every nodeMerge
/// request in the map, in acquirer first-emission order. Callers
/// must read this before lowering consumes the map.
#[allow(non_snake_case)]
pub fn nodeMerge_pairs (
  collected : &CollectedFieldIntents,
) -> Vec<(ID, ID)> {
  let mut pairs : Vec<(ID, ID)> = Vec::new();
  for pid in &collected . order {
    if let Some (acquiree) =
      collected . by_pid . get (pid)
      . and_then ( |entry| entry . node_merge . as_ref() )
    { pairs . push (( pid . clone(), acquiree . clone() )); }}
  pairs }

pub fn lower_collected_fieldIntents (
  collected : CollectedFieldIntents,
) -> Result<LoweringOutput, String> {
  let CollectedFieldIntents { order, lowerable_order, mut by_pid, .. }
    = collected;
  // The signals are extracted across all entries, in first-emission
  // order -- including from the signals-only entries, which lower to
  // no NodeIntent.
  let member_as_such_visibility : Vec<(ID, MemberAsSuchVisibility)> =
    each_entrys_slot_in_order (
      &order, &by_pid, |entry| &entry . member_as_such_visibility ) ?;
  let hidden_outside : Vec<(ID, HiddenOutsideEdit)> =
    each_entrys_slot_in_order (
      &order, &by_pid, |entry| &entry . hidden_outside ) ?;
  let follows_folder_members : Vec<(ID, FollowsFolderMembers)> =
    each_entrys_slot_in_order (
      &order, &by_pid, |entry| &entry . follows_folder_members ) ?;
  let mut intents : LoweredNodeIntents =
    LoweredNodeIntents {
      order  : Vec::with_capacity (lowerable_order . len()),
      by_pid : HashMap::with_capacity (lowerable_order . len()) };
  for pid in lowerable_order {
    let entry : FieldIntentsForOneId =
      by_pid . remove (&pid)
      . ok_or ( "lower_collected_fieldIntents: lowerable_order names a PID missing from the map" . to_string() ) ?;
    let intent : NodeIntent =
      lower_one_entry (&pid, entry) ?;
    intents . order . push (pid . clone());
    intents . by_pid . insert (pid, intent); }
  for (pid, leftover) in &by_pid {
    // Whatever remains holds only signals. FieldIntents can only
    // come from folders under a save-eligible recorder, and a
    // save-eligible recorder emits a title/body, putting its entry in
    // 'lowerable_order'; so anything else here is a collection bug.
    if leftover . contains . is_some()
      || leftover . aliases       . is_some()
      || leftover . follows . is_some()
      || leftover . node_merge    . is_some()
      || leftover . flag      . is_some()
      || leftover . strip_attribution
    { return Err ( format!(
        "lower_collected_fieldIntents: entry for {} has field intents but no title/body",
        pid )); }}
  Ok (LoweringOutput { intents, member_as_such_visibility, hidden_outside, follows_folder_members }) }

/// Each item of the slot 'slot_of' picks, of each entry 'order'
/// names, in that order, paired with the entry's PID.
fn each_entrys_slot_in_order<T : Clone> (
  order   : &[ID],
  by_pid  : &HashMap<ID, FieldIntentsForOneId>,
  slot_of : impl Fn (&FieldIntentsForOneId) -> &Vec<T>,
) -> Result<Vec<(ID, T)>, String> {
  let mut items : Vec<(ID, T)> = Vec::new ();
  for pid in order {
    let entry : &FieldIntentsForOneId = by_pid . get (pid)
      . ok_or ( "lower_collected_fieldIntents: order names a PID missing from the map" . to_string () ) ?;
    for item in slot_of (entry) {
      items . push (( pid . clone (), item . clone () )); }}
  Ok (items) }

/// This assumes the entry is lowerable: it holds a delete or a
/// title/body, having been named by 'lowerable_order'.
fn lower_one_entry (
  pid   : &ID,
  entry : FieldIntentsForOneId,
) -> Result<NodeIntent, String> {
  if entry . delete {
    return Ok (NodeIntent::Delete (DeleteNode {
      gnid           : pid . clone(),
      home_skgrepo : entry . home_skgrepo . ok_or_else ( || format!(
        "lower_collected_fieldIntents: delete entry for {} lacks a repo",
        pid )) ?, } )); }
  match entry . title_and_body {
    None =>
      Err ( format!(
        "lower_collected_fieldIntents: lowerable entry for {} has neither delete nor title/body",
        pid )),
    Some (( title, body )) => {
      Ok (NodeIntent::Save (NodeSaveIntent {
        pid          : pid . clone(),
        home_skgrepo : entry . home_skgrepo . ok_or_else ( || format!(
          "lower_collected_fieldIntents: save entry for {} lacks a repo",
          pid )) ?,
        title,
        body,
        contains                     :
          msv_from_slot (entry . contains),
        extra_ids                    : vec![],
        aliases                      :
          msv_from_slot (entry . aliases),
        follows                        :
          msv_from_slot (entry . follows),
        hides                        : MSV::Unspecified,
        hide_floors              : HashMap::new (),
        flags                    : Vec::new(),
        flag_request             : entry . flag,
        attribution              : None,
        strip_attribution        : entry . strip_attribution,
        title_and_body_from_the_buffer : true,
      })) }} }

fn msv_from_slot<T> (
  slot : Option<Vec<T>>,
) -> MSV<T> {
  match slot {
    None      => MSV::Unspecified,
    Some (vs) => MSV::Specified (vs), }}

impl LoweredNodeIntents {
  pub fn into_ordered_intents (
    self,
  ) -> Vec<NodeIntent> {
    let LoweredNodeIntents { order, mut by_pid } = self;
    order . into_iter()
      . filter_map ( |pid| by_pid . remove (&pid) )
      . collect() }

  /// One (pid, skgrepo, contains, follows) tuple per Save
  /// nodeIntent whose contains is Specified -- the candidates for
  /// inferring hides from contains removals (see
  /// 'infer_hides_from_contains_removals'). Cloned out so the caller
  /// can mutate self (via 'apply_hiderel_delta_to_hider') while
  /// iterating.
  pub fn nodeSaveIntents_with_specified_contains (
    &self,
  ) -> Vec<(ID, SkgrepoName, Vec<ID>, MSV<ID>)> {
    self . order . iter ()
      . filter_map ( |pid| match self . by_pid . get (pid) {
          Some (NodeIntent::Save (intent)) =>
            match & intent . contains {
              MSV::Specified (contains) => Some ((
                pid . clone (),
                intent . home_skgrepo . clone (),
                gnids_only (contains),
                gnids_only_msv_ref (&intent . follows) )),
              _ => None },
          _ => None })
      . collect () }

  /// This returns the note's contains as it will stand after this
  /// save: from its Save nodeIntent if that specifies them, otherwise
  /// from disk (an owned member as such emits a Save for its title and
  /// body alone).
  pub fn note_contains_after_save (
    &self,
    note_from_disk : &Graphnode,
  ) -> HashSet<ID> {
    match self . by_pid . get (&note_from_disk . pid) {
      Some (NodeIntent::Save (intent))
        if ! intent . contains . is_unspecified () =>
          intent . contains . or_default () . iter ()
          . map ( |(gnid, _)| gnid . clone () ) . collect (),
      _ =>
        members_of (&note_from_disk . contains)
        . into_iter() . collect(),
    }}

  /// The notes this save writes, as the question which owned notes
  /// contain a node after it reads them ('owned_notes_containing' in
  /// 'server/refresh/goal/users_graph.rs'): each Save nodeIntent whose contains
  /// is specified, its contents resolved by 'graph', and each Delete
  /// nodeIntent. A Save that leaves its contains unspecified leaves
  /// them as the graph has them.
  pub(crate) fn contains_after_save (
    &self,
    graph : &InRustGraph,
  ) -> ContainsAfterSave {
    let mut after : ContainsAfterSave = ContainsAfterSave::default ();
    for pid in &self . order {
      match self . by_pid . get (pid) {
        Some (NodeIntent::Save (intent))
          if ! intent . contains . is_unspecified () =>
          after . saved . push ((
            pid . clone (), intent . home_skgrepo . clone (),
            intent . contains . or_default () . iter ()
              . map ( |(gnid, _)| graph . pid_else_raw_id (gnid) )
              . collect () )),
        Some (NodeIntent::Delete (_)) => {
          after . deleted . insert ( graph . pid_else_raw_id (pid) ); },
        _ => {}, }}
    after }

  /// As 'note_contains_after_save', but for the post-save list of
  /// followees.  Edits of the hidden-outside compound partner folder
  /// must classify hides against this list, not against a stale disk
  /// follow that the same buffer removed.
  pub fn note_follows_after_save (
    &self,
    note_from_disk : &Graphnode,
  ) -> Vec<ID> {
    match self . by_pid . get (&note_from_disk . pid) {
      Some (NodeIntent::Save (intent))
        if ! intent . follows . is_unspecified () =>
          gnids_only (intent . follows . or_default ()),
      _ =>
        members_of (
          note_from_disk . follows . or_default () ),
    }}

  /// The hide IDs after the preceding inference stages.  Edits of the
  /// hidden-outside compound partner folder run last, so they calculate
  /// their delta against this intermediate state.
  pub fn note_hides_after_resolution (
    &self,
    note_from_disk : &Graphnode,
  ) -> Vec<ID> {
    match self . by_pid . get (&note_from_disk . pid) {
      Some (NodeIntent::Save (intent))
        if ! intent . hides . is_unspecified () =>
          intent . hides . or_default () . to_vec (),
      _ =>
        members_of (
          note_from_disk . hides . or_default () ),
    }}

  /// This sets the contains of 'member', a member as such of a followed-and-followers
  /// folder, to 'contains', on its Save nodeIntent, made from its disk
  /// state where it has none. A Delete nodeIntent is left untouched.
  pub fn set_contains_of_member_as_such (
    &mut self,
    member   : Graphnode,
    contains : Vec<ID>,
  ) {
    let contains : MSV<(ID, Option<SkgrepoName>)> =
      MSV::Specified ( contains . into_iter ()
                       . map ( |gnid| (gnid, None) ) . collect () );
    match self . by_pid . get_mut (&member . pid) {
      Some (NodeIntent::Save (intent)) => {
        intent . contains = contains; },
      Some (NodeIntent::Delete (_)) => {},
      None => {
        let mut intent : NodeIntent =
          NodeIntent::graph_save_from_graphnode (member . clone ());
        if let NodeIntent::Save (save) = &mut intent {
          save . contains = contains; }
        self . order . push (member . pid . clone ());
        self . by_pid . insert (member . pid, intent); }, }}

  /// This sets the contains of 'member', a member as such of a followed-and-followers
  /// folder that the graph lacks (the user typed it there), to
  /// 'contains', on its Save nodeIntent (an owned one emits one for
  /// its title and body). It has no list on disk, so what it shows is
  /// all of it. One without a Save nodeIntent (a foreign one) is left
  /// alone.
  pub fn set_contains_of_new_member_as_such (
    &mut self,
    member   : &ID,
    contains : &[ID],
  ) {
    if let Some (NodeIntent::Save (intent)) = self . by_pid . get_mut (member) {
      intent . contains = MSV::Specified (
        contains . iter () . map ( |gnid| (gnid . clone (), None) ) . collect () ); }}

  /// This adds 'followee', once, to the followers of 'note', at the relRepo
  /// the save derives for a new record, or at 'relRepo' where given (as
  /// a buffer's '(relRepo NAME)' request is, and checked as one). A
  /// Delete nodeIntent is left untouched, because deleting wins.
  pub fn add_followee_to_note (
    &mut self,
    note    : Graphnode,
    followee  : &ID,
    relRepo : Option<SkgrepoName>,
  ) {
    if ! self . by_pid . contains_key (&note . pid) {
      self . order . push (note . pid . clone ());
      self . by_pid . insert (
        note . pid . clone (),
        NodeIntent::graph_save_from_graphnode (note . clone ()) ); }
    let Some (NodeIntent::Save (intent)) = self . by_pid . get_mut (&note . pid)
      else { return; };
    let mut follows : Vec<(ID, Option<SkgrepoName>)> =
      match &intent . follows {
        MSV::Specified (follows) => follows . clone (),
        MSV::Unspecified =>
          members_of ( note . follows . or_default () ) . into_iter ()
          . map ( |gnid| (gnid, None) ) . collect (), };
    if ! follows . iter () . any ( |(gnid, _)| gnid == followee ) {
      follows . push (( followee . clone (), relRepo )); }
    intent . follows = MSV::Specified (follows); }

  /// This applies inferred hides/unhides to the hider's
  /// nodeIntent, creating a Save nodeIntent from its disk state if it has
  /// none. A Delete nodeIntent is left untouched, because deleting wins.
  pub fn apply_hiderel_delta_to_hider (
    &mut self,
    hider           : Graphnode,
    inferred_hides   : &[ID],
    inferred_unhides : &[ID],
  ) {
    let base_hides : MSV<ID> =
      members_msv (&hider . hides);
    if let Some (intent) =
      self . by_pid . get_mut (&hider . pid)
    { intent . apply_hiderel_delta (
        &base_hides,
        inferred_hides,
        inferred_unhides);
      return; }
    let mut intent : NodeIntent =
      NodeIntent::graph_save_from_graphnode (
        hider . clone());
    intent . apply_hiderel_delta (
      &base_hides,
      inferred_hides,
      inferred_unhides);
    let pid : ID =
      hider . pid;
    self . order . push (pid . clone());
    self . by_pid . insert (pid, intent); }

  /// Where the save writes a new hide of 'hidden' by 'hider' (a Save
  /// of 'hider' must stand, as 'apply_hiderel_delta_to_hider' leaves
  /// one), mirrors whose floor is 'floor' explain it, as a partner on
  /// record would ('hide_skgrepo' in 'supplement_from_disk.rs'). The
  /// gestures of the followed-and-followers folder and the mirrored-content folder call
  /// it ('resolve_visibility/chain_floor.rs'); of two floors for one
  /// hide, the more public stands, either explaining it.
  pub fn add_explained_hide_floor (
    &mut self,
    hider  : &ID,
    hidden : &ID,
    floor  : SkgrepoName,
    config : &SkgConfig,
  ) {
    let Some (NodeIntent::Save (intent)) = self . by_pid . get_mut (hider)
      else { return; };
    let explained : SkgrepoName = match intent . hide_floors . get (hidden) {
      Some (set) if config . is_strictly_more_public (set, &floor) => set . clone (),
      _ => floor, };
    intent . hide_floors . insert ( hidden . clone (), explained ); }}
