//! The ID rule: what a headline that stands for a gnid becomes. Five
//! questions, in order, the first yes deciding. Does the truth have
//! the node? Then an occurrence. Otherwise, does the truth say the
//! node is restricted? Then a gnid-only vognode of kind Restricted, if
//! the goal of the headline's parent names the gnid (its record is
//! visible) or the headline is a root of the view (the view is the
//! user's own request, so its gnid reveals nothing they did not ask
//! for), and otherwise a tombstone. Otherwise, is the mode the diff
//! view, and does HEAD have the node? Then a ghost, unless the
//! skgrepo restriction keeps out HEAD's node's home, which is answered as a
//! restricted node is: a restricted node is never a ghost. Otherwise,
//! does the list of the headline's parent name this gnid? Then a
//! gnid-only vognode of kind Unknown. Otherwise a tombstone; but an
//! occurrence the rule answers so in a content view, a view root
//! included, vanishes with its subtree ('vanish' in 'claims.rs'): its
//! node is gone, or restricted, and its viewparent's list does not
//! name it.
//!
//! The headline is re-kinded where it stands, keeping its vnid, its
//! fold state, its children and, for an occurrence, its editability.
//! An edit request its new kind has no slot for is dropped.

use crate::dbs::in_rust_graph::relation_accessors::GnidPresence;
use crate::echoed_text::title_and_body_of_note_under;
use crate::diff_view::change_viewnodes::mk_historical_viewnode;
use crate::graph_straddle::types::GraphStraddle;
use crate::refresh::Walk;
use crate::refresh::editability::{
  DrawnEditability, EditabilityAndClaim, drawn_occurrence_editability,
  forget_editable_occurrence, occurrence_from_truth, write_protect_occurrence};
use crate::refresh::diff_view::fold_body_of_drawn_occurrence;
use crate::refresh::claims::vanish;
use crate::refresh::reinstate::add_containers_folder_under_member;
use crate::refresh::visit::children_of;
use crate::refresh::goal::{Goal, GoalItem, GoalMember};
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::viewnode::{
  Editability, Ghost, GnidOnlyKind, GnidOnlyVognode,
  RelationshipEditRequest, Occurrence, Viewnode, ViewnodeKind, ViewnodeStats,
  Vognode, Warrant, viewnode_of};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::ChangeFacts;
use crate::refresh::mode::RefreshMode;
use crate::skgrepo_sets::SkgrepoRestriction;

use ego_tree::{NodeId, NodeMut, Tree};
use std::error::Error;

/// What the ID rule makes of a gnid.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum IdRuleAnswer {
  /// An occurrence of the node with this pid.
  Occurrence (ID),
  /// The ghost of the node HEAD had under this pid.
  Ghost (ID),
  /// A gnid-only vognode: of kind Restricted where the node is
  /// restricted and the parent's goal names it, marked so, or it is a
  /// root of the view; of kind Unknown where no node answers to a gnid
  /// the parent's goal names.
  GnidOnly (GnidOnlyKind),
  Tombstone,
}

/// Where the headline the ID rule answers for stands: a root of the
/// view (under the buffer root, which has no goal), or under a parent
/// with a goal, or under one without.
#[derive(Clone, Copy)]
pub(crate) enum WhereTheHeadlineStands<'a> {
  ViewRoot,
  Under (&'a Goal),
  UnderNoGoal,
}

impl<'a> WhereTheHeadlineStands<'a> {
  /// Where a child of the headline at 'parent', whose goal is
  /// 'parent_goal', stands.
  pub(crate) fn of_child_of (
    tree        : &Tree<Viewnode>,
    parent      : NodeId,
    parent_goal : Option<&'a Goal>,
  ) -> WhereTheHeadlineStands<'a> {
    match ( &tree . get (parent) . unwrap () . value () . kind, parent_goal ) {
      ( ViewnodeKind::BufferRoot, _ ) => WhereTheHeadlineStands::ViewRoot,
      ( _, Some (goal) )              => WhereTheHeadlineStands::Under (goal),
      ( _, None )                     => WhereTheHeadlineStands::UnderNoGoal, } }

  /// Whether the parent's goal names 'gnid'.
  fn goal_names (
    &self,
    gnid : &ID,
  ) -> bool {
    matches! ( self, WhereTheHeadlineStands::Under (goal)
                       if goal . names_gnid (gnid) ) }
}

/// The ID rule for 'gnid', for a headline standing 'where_it_stands'.
/// In the diff view, a node HEAD had under 'gnid' that a nodeMerge
/// has since made an extra ID of another node is not back: 'gnid' is
/// its ghost's, not an occurrence of the acquirer.
pub(crate) fn id_rule (
  gnid            : &ID,
  where_it_stands : WhereTheHeadlineStands,
  walk            : &Walk,
) -> IdRuleAnswer {
  let head : Option<&GraphStraddle> = match walk . mode {
    RefreshMode::DiffView { straddle, .. } => Some (straddle),
    RefreshMode::ContentView => None, };
  let presence : GnidPresence =
    walk . truth . graph . gnid_presence_gated (gnid, walk . truth . restriction );
  if presence == GnidPresence::Present {
    let pid : ID = walk . truth . graph . pid_of (gnid)
      . expect ("a present gnid resolves");
    if ! acquired_since_head (gnid, &pid, walk) {
      return IdRuleAnswer::Occurrence (pid); }}
  let restricted_answer : &dyn Fn () -> IdRuleAnswer = &|| -> IdRuleAnswer {
    if where_it_stands . goal_names (gnid)
       || matches! ( where_it_stands, WhereTheHeadlineStands::ViewRoot ) {
      IdRuleAnswer::GnidOnly (GnidOnlyKind::Restricted) }
    else { IdRuleAnswer::Tombstone } };
  if presence == GnidPresence::Restricted {
    return restricted_answer (); }
  if let Some (straddle) = head {
    if let Some (pid) = straddle . before . pid_of (gnid) {
      if ! straddle . after . nodes . contains_key (&pid) {
        let restricted_at_head : bool = // by HEAD's home, the worktree lacking the node
          straddle . before . pid_and_skgrepo (gnid) . is_some_and (
            |(_pid, home)| SkgrepoRestriction::node_is_restricted (
              walk . truth . restriction, &home ));
        return if restricted_at_head { restricted_answer () }
               else { IdRuleAnswer::Ghost (pid) }; }}}
  if where_it_stands . goal_names (gnid) {
    return IdRuleAnswer::GnidOnly (GnidOnlyKind::Unknown); }
  IdRuleAnswer::Tombstone }

/// Whether, in the diff view, 'gnid' named a node of HEAD's own that
/// a nodeMerge has since made an extra ID of the node 'pid': then
/// 'gnid' is its ghost's, not an occurrence of the acquirer. Never in
/// a content view.
pub(crate) fn acquired_since_head (
  gnid : &ID,
  pid  : &ID,
  walk : &Walk,
) -> bool {
  match walk . mode {
    RefreshMode::DiffView { straddle, .. } =>
      pid != gnid && straddle . before . nodes . contains_key (gnid),
    RefreshMode::ContentView => false, } }

/// The relationship request the vognode carries, if any: a ghost
/// has no slot for one.
fn relationship_edit_request_of (
  vognode : &Vognode,
) -> Option<RelationshipEditRequest> {
  match vognode {
    Vognode::Occurrence (occurrence) => occurrence . relationshipEditRequest . clone (),
    Vognode::Ghost (_) => None,
    Vognode::GnidOnly (gnid_only) => gnid_only . relationshipEditRequest . clone (), } }

/// Re-kind the vognode at 'child' (a child of 'parent', whose goal
/// is 'parent_goal') by the ID rule, where it stands. Its eleven
/// cases, by the answer and the kind the vognode was:
/// - an occurrence, from an occurrence: pointed at the pid as the
///   truth has it ('point_occurrence_at');
/// - an occurrence, from a ghost or a gnid-only vognode: its node is
///   back, or the skgrepo restriction widened ('rekind_to_occurrence'), two
///   cases;
/// - a ghost, from a ghost: refreshed from HEAD, keeping its requests
///   and its claim ('refresh_ghost_in_place');
/// - a ghost, from an occurrence or a gnid-only vognode: its node was
///   deleted since HEAD ('rekind_to_ghost'), two cases;
/// - a gnid-only vognode, from one of the same kind: its relRepo taken
///   from the goal, where the goal's item names one;
/// - a gnid-only vognode, from one of the other kind, an occurrence or
///   a ghost ('rekind_to_gnid_only'), three cases;
/// - a tombstone, from any kind ('entombstone'), but for an
///   occurrence in a content view, which vanishes ('vanish').
pub(crate) fn rekind_vognode (
  tree        : &mut Tree<Viewnode>,
  parent      : NodeId,
  child       : NodeId,
  parent_goal : Option<&Goal>,
  walk        : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  let vognode : Vognode = match &tree . get (child) . unwrap () . value () . kind {
    ViewnodeKind::Vognode (vognode) => vognode . clone (),
    _ => return Ok (( )), };
  let gnid : ID = vognode . gnid () . clone ();
  let where_it_stands : WhereTheHeadlineStands =
    WhereTheHeadlineStands::of_child_of (tree, parent, parent_goal);
  match ( id_rule (&gnid, where_it_stands, walk), vognode ) {
    ( IdRuleAnswer::Occurrence (pid), Vognode::Occurrence (_) ) =>
      point_occurrence_at (tree, child, &pid, walk) ?,
    ( IdRuleAnswer::Occurrence (pid), other ) =>
      rekind_to_occurrence (tree, parent, child, &pid, other, walk) ?,
    ( IdRuleAnswer::Ghost (pid), Vognode::Ghost (ghost) ) =>
      refresh_ghost_in_place (tree, child, ghost, &pid, walk),
    ( IdRuleAnswer::Ghost (pid), other ) =>
      rekind_to_ghost (tree, child, &pid, other, parent_goal, walk) ?,
    ( IdRuleAnswer::GnidOnly (kind), Vognode::GnidOnly (gnid_only) )
      if gnid_only . kind == kind => {
      let relRepo : Option<SkgrepoName> = goal_relRepo (parent_goal, &gnid);
      if let ViewnodeKind::Vognode (Vognode::GnidOnly (gnid_only_mut)) =
        &mut tree . get_mut (child) . unwrap () . value () . kind
      { gnid_only_mut . relRepo = relRepo . or ( gnid_only . relRepo ); }},
    ( IdRuleAnswer::GnidOnly (kind), other ) =>
      rekind_to_gnid_only (tree, child, &gnid, kind, other, parent_goal, walk) ?,
    ( IdRuleAnswer::Tombstone, Vognode::Occurrence (_) ) if ! walk . is_diff_view () =>
      vanish (tree, child, walk) ?,
    ( IdRuleAnswer::Tombstone, other ) => {
      forget_editable_occurrence (&other, child, walk);
      entombstone (tree, child); }, }
  Ok (( )) }

/// Make the ghost or gnid-only vognode 'other' at 'child' (a child of
/// 'parent') an occurrence of 'pid', where it stands: its node is
/// back, or the skgrepo restriction widened to show it. It stands as an
/// occurrence drawn there would ('drawn_occurrence_editability'). It keeps its claim (a ghost's
/// becomes a claim) and its relationship request; a restoreNode
/// request it drops. Under what was a gnid-only vognode, every child
/// claims again ('reset_the_claims_of_children'). A member of a
/// content view's followed-and-followers folder gets its containers folder, as a member
/// drawn there does.
fn rekind_to_occurrence (
  tree   : &mut Tree<Viewnode>,
  parent : NodeId,
  child  : NodeId,
  pid    : &ID,
  other  : Vognode,
  walk   : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  let (claims, was_gnid_only) : (bool, bool) = match &other {
    Vognode::GnidOnly (gnid_only) => ( gnid_only . claimsMembership, true ),
    _ => (true, false), };
  let editability : DrawnEditability =
    drawn_occurrence_editability (tree, parent, pid, walk);
  let occurrence : Occurrence =
    occurrence_from_truth (
      pid, EditabilityAndClaim { editability, claims }, walk) ?;
  let occurrence : Occurrence = Occurrence {
    relationshipEditRequest : relationship_edit_request_of (&other),
    .. occurrence };
  set_vognode_keeping_processed (tree, child, Vognode::Occurrence (occurrence));
  if was_gnid_only {
    reset_the_claims_of_children (tree, child); }
  if editability == DrawnEditability::Editable {
    walk . hold_editability (pid, child); }
  if stands_in_a_content_views_follows_folder (tree, child, walk) {
    // as a member drawn there is ('after_drawing')
    add_containers_folder_under_member (tree, child, walk); }
  Ok (( )) }

/// Make the occurrence or gnid-only vognode 'other' at 'child' the
/// ghost of 'pid', where it stands. It keeps the claim it carried,
/// where the list still names it; every edit request it carried it
/// drops.
fn rekind_to_ghost (
  tree        : &mut Tree<Viewnode>,
  child       : NodeId,
  pid         : &ID,
  other       : Vognode,
  parent_goal : Option<&Goal>,
  walk        : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  forget_editable_occurrence (&other, child, walk);
  let named_by_the_list : bool = // and claimable there: a follower-only or an indirect member is named by no list of its viewparent's
    parent_goal . and_then ( |goal| goal . item_for ( &GoalMember::Gnid ( pid . clone () )))
    . is_some_and ( |item| item . warrant == Warrant::ByGraph && item . claimable );
  let ghost : Ghost = Ghost {
    // The claim it carried, where the list still names it: a ghost
    // claims nothing else.
    claimsMembership : other . claims () && named_by_the_list,
    .. ghost_from_head (pid, walk)
       . ok_or ("rekind_vognode: HEAD lacks the node it has") ? };
  set_vognode_keeping_processed (tree, child, Vognode::Ghost (ghost));
  Ok (( )) }

/// Make the vognode 'other' at 'child' a gnid-only vognode of 'kind'
/// for 'gnid', where it stands, keeping its claim, its relRepo request
/// (an edit request of another kind it drops) and its processed
/// request. An occurrence that stood as a member of a content view's
/// followed-and-followers folder loses the folders it showed as a member
/// ('stands_in_a_content_views_follows_folder'): a gnid-only vognode
/// there shows nothing, and the occurrence, back, draws them anew
/// ('rekind_to_occurrence'). Elsewhere its folders stay, as tombstones
/// ('is_unsayable').
fn rekind_to_gnid_only (
  tree        : &mut Tree<Viewnode>,
  child       : NodeId,
  gnid        : &ID,
  kind        : GnidOnlyKind,
  other       : Vognode,
  parent_goal : Option<&Goal>,
  walk        : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  let relationship_edit_request : Option<RelationshipEditRequest> =
    // a relRepo request, the one request a gnid-only vognode takes
    relationship_edit_request_of (&other)
    . filter ( |request| matches! ( request, RelationshipEditRequest::RelRepo (_) ));
  forget_editable_occurrence (&other, child, walk);
  if matches! ( other, Vognode::Occurrence (_) )
     && stands_in_a_content_views_follows_folder (tree, child, walk) {
    for folder in children_of (tree, child) {
      if matches! ( tree . get (folder) . unwrap () . value () . kind,
                    ViewnodeKind::Folder (_) ) {
        vanish (tree, folder, walk) ?; }}}
  set_vognode_keeping_processed (
    tree, child, Vognode::GnidOnly ( GnidOnlyVognode {
      relationshipEditRequest : relationship_edit_request,
      .. GnidOnlyVognode::new (
        kind, gnid . clone (), goal_relRepo (parent_goal, gnid),
        other . claims (),
        Warrant::ByGraph ) } )); // the warrant rung sets it
  Ok (( )) }

/// Whether the headline at 'treeid' stands in a followed-and-followers folder of a
/// content view, as a member.
fn stands_in_a_content_views_follows_folder (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
  walk   : &Walk,
) -> bool {
  ! walk . is_diff_view ()
  && tree . get (treeid) . unwrap () . parent () . is_some_and (
       |parent| matches! ( parent . value () . kind,
                           ViewnodeKind::Folder (Folder::Follows) )) }

/// Each child of the headline at 'treeid', which stood as a gnid-only
/// vognode and is now an occurrence, claims membership again. Under
/// such a parent the save reads no claim, so the claims rung
/// ('mark_claims') marked every child as claiming nothing, and the
/// printer wrote no 'noClaim': the buffer's text, parsed, says each
/// child claims, while a view kept between refreshes (a switch's
/// rerender) said none did, which a save would read as the removal of
/// every member. Each claims, as parsed text would; the claims rung
/// then makes those vanish that the truth does not warrant.
fn reset_the_claims_of_children (
  tree   : &mut Tree<Viewnode>,
  treeid : NodeId,
) {
  for grandchild in children_of (tree, treeid) {
    tree . get_mut (grandchild) . unwrap () . value () . set_claim (true); }}

/// Make the headline at 'treeid' a tombstone, keeping its children,
/// dropping any request it carried.
pub(crate) fn entombstone (
  tree   : &mut Tree<Viewnode>,
  treeid : NodeId,
) {
  tree . get_mut (treeid) . unwrap () . value ()
    . replace_kind (ViewnodeKind::Tombstone); }

/// Point the occurrence at 'child' at the node 'pid' as the truth has
/// it: its pid, title and home skgrepo, and, when editable, its body,
/// the text as it reads under the view's restriction
/// ('title_and_body_of_note_under').
/// It keeps where it stands, its fold state and its requests. When it
/// was editable as another gnid (one that became an extra ID, or the
/// original a mirror is shown in place of), the gnid's one
/// editability passes to 'pid', unless another occurrence holds that,
/// and then it is write-protected.
pub(crate) fn point_occurrence_at (
  tree  : &mut Tree<Viewnode>,
  child : NodeId,
  pid   : &ID,
  walk  : &mut Walk,
) -> Result<(), Box<dyn Error>> {
  let node : &GraphnodeInRust = walk . truth . graph . get (pid)
    . ok_or ("point_occurrence_at: the truth lacks the node") ?;
  let was_editable_as : Option<ID> =
    tree . get (child) . unwrap () . value () . editable_gnid () . cloned ();
  if let Some (was) = was_editable_as . filter ( |was| was != pid ) {
    // Write-protecting releases the gnid it holds, so it goes before
    // the gnid becomes 'pid', which the other occurrence keeps.
    walk . release_editability (&was, child);
    if ! walk . hold_editability (pid, child) {
      write_protect_occurrence (tree, child, walk); }}
  if let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
    &mut tree . get_mut (child) . unwrap () . value () . kind
  { let (title, text_of_body) : (String, Option<String>) = // as it reads under the view's restriction
      title_and_body_of_note_under (
        walk . truth . graph, node, Some (walk . truth . restriction) );
    occurrence . gnid         = pid . clone ();
    occurrence . title        = title;
    occurrence . home_skgrepo = node . home_skgrepo . clone ();
    if let Editability::Editable { body, .. } = &mut occurrence . editability
    { *body = text_of_body; }}
  Ok (( )) }

/// A ghost HEAD still has, with HEAD's home skgrepo and the title and
/// body it reads as there ('ghost_from_head').
fn refresh_ghost_in_place (
  tree  : &mut Tree<Viewnode>,
  child : NodeId,
  ghost : Ghost,
  pid   : &ID,
  walk  : &Walk,
) {
  if let Some (fresh) = ghost_from_head (pid, walk) {
    if let ViewnodeKind::Vognode (Vognode::Ghost (ghost_mut)) =
      &mut tree . get_mut (child) . unwrap () . value () . kind
    { *ghost_mut = Ghost { restoreNode_request : ghost . restoreNode_request,
                           claimsMembership    : ghost . claimsMembership,
                           warrant             : ghost . warrant,
                           .. fresh }; }}}

/// The vognode that stands for 'gnid', the member of the goal item
/// 'item', as the ID rule answered 'answer': an occurrence as the
/// truth has it, standing as 'editability_and_claim' says; a ghost
/// from HEAD; a gnid-only vognode with the relRepo the item records.
/// Each claims as 'editability_and_claim' says and carries the item's
/// warrant. An occurrence that may be editable shows its body as the
/// diff view folds it. None for a tombstone, which there is no point
/// in drawing, or a ghost HEAD lacks.
pub(crate) fn vognode_for_answer (
  answer                : IdRuleAnswer,
  gnid                  : &ID,
  item                  : &GoalItem,
  editability_and_claim : EditabilityAndClaim,
  walk                  : &Walk,
) -> Result<Option<Viewnode>, Box<dyn Error>> {
  let claims : bool = editability_and_claim . claims;
  Ok ( match answer {
    IdRuleAnswer::Occurrence (pid) => {
      let occurrence : Occurrence =
        occurrence_from_truth (&pid, editability_and_claim, walk) ?;
      let mut viewnode : Viewnode = viewnode_of ( ViewnodeKind::Vognode (
        Vognode::Occurrence ( Occurrence {
          viewStats : ViewnodeStats { warrant : item . warrant,
                                      .. ViewnodeStats::default () },
          .. occurrence } )));
      if editability_and_claim . editability != DrawnEditability::WriteProtected {
        fold_body_of_drawn_occurrence (&mut viewnode, &pid, walk); }
      Some (viewnode) },
    IdRuleAnswer::Ghost (pid) =>
      ghost_from_head (&pid, walk) . map ( |ghost|
        viewnode_of ( ViewnodeKind::Vognode (Vognode::Ghost ( Ghost {
          claimsMembership : claims,
          warrant          : item . warrant,
          .. ghost } )))),
    IdRuleAnswer::GnidOnly (kind) =>
      Some ( viewnode_of ( ViewnodeKind::Vognode ( Vognode::GnidOnly (
        GnidOnlyVognode::new (
          kind, gnid . clone (), item . relRepo . clone (), claims, item . warrant ))))),
    IdRuleAnswer::Tombstone => None, } ) }

/// The ghost of 'pid', from HEAD, with the text it reads as there under
/// the view's restriction. None outside the diff view, or if HEAD lacks
/// the node.
pub(crate) fn ghost_from_head (
  pid  : &ID,
  walk : &Walk,
) -> Option<Ghost> {
  let RefreshMode::DiffView { straddle, .. } : RefreshMode = walk . mode
    else { return None; };
  match mk_historical_viewnode (
    straddle, pid, None, Some (walk . truth . restriction) ) ? . kind {
    ViewnodeKind::Vognode (Vognode::Ghost (ghost)) => Some (ghost),
    _ => None, } }

/// The relRepo the goal's item names for a gnid-only vognode's 'gnid'.
fn goal_relRepo (
  goal : Option<&Goal>,
  gnid : &ID,
) -> Option<SkgrepoName> {
  goal . and_then ( |goal| goal . item_for ( &GoalMember::Gnid ( gnid . clone () )) )
    . and_then ( |item| item . relRepo . clone () ) }

/// Set the vognode at 'treeid' to 'vognode', keeping its fold state,
/// vnid and processed request (an edit request every vognode has a
/// slot for). Its change facts describe the kind replaced, so they go.
fn set_vognode_keeping_processed (
  tree    : &mut Tree<Viewnode>,
  treeid  : NodeId,
  vognode : Vognode,
) {
  let mut node : NodeMut<Viewnode> = tree . get_mut (treeid) . unwrap ();
  let viewnode : &mut Viewnode = node . value ();
  viewnode . kind         = ViewnodeKind::Vognode (vognode);
  viewnode . change_facts = ChangeFacts::default (); }
