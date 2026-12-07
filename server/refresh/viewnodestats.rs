//! The view's stats of each occurrence, the facts that depend on where
//! it stands ('set_viewnodestats_in_viewforest'): which relations
//! explain its place (its birth), which relations it has with its
//! ancestors, how many of its containers and hiders are foreign
//! ('ForeignMembers'), 'cycle', 'repoBoundary',
//! 'omittedBody', its relRepo and the fields its node follows.
//! Each relation shown only where the skgrepo restriction shows its
//! record. The heralds draw these; the graph's own stats are
//! 'graphnodestats.rs'.
//! This file walks the view and says what every part reads: whether
//! an occurrence stands as a member of its viewparent (in which roles,
//! in a followed-and-followers folder), what kind of parent it has, and whether the
//! restriction shows a relationship's record; it sets 'cycle' and
//! 'omittedBody'. The relationship heralds' facts are
//! 'viewnodestats/relationship_heralds.rs', the relRepo
//! 'viewnodestats/relRepo.rs', and the home skgrepo herald's
//! attribution and boundary 'viewnodestats/home_voice.rs'.

mod home_voice;
mod relRepo;
mod relationship_heralds;

use home_voice::{set_attribution, set_echoed_fields, set_skgrepo_at_boundary};
use relRepo::request_relRepo;
use relationship_heralds::set_herald_strings_in_viewnode;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::echoed_text::title_and_body_of_note_under;
use crate::dbs::in_rust_graph::relation_accessors::{
  NodeRelation, RelRepoLookup, RelationRole };
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::refresh::ancestry::parent_reads_claims;
use crate::types::config::SkgConfig;
use crate::types::misc::ID;
use crate::types::viewnode::{
  Viewnode, ViewnodeKind, ViewnodeStats, Vognode, Warrant};
use crate::types::viewnode::folder::Folder;
use ego_tree::{Tree, NodeId, NodeRef};
use std::collections::{HashMap, HashSet};

/// The stats of each occurrence (its rels, props, birth, 'cycle',
/// 'repoBoundary', 'omittedBody', relRepo). The warrants and the
/// claims are the refresh's rungs' ('server/refresh/'); this pass
/// leaves them as they are.
pub fn set_viewnodestats_in_viewforest (
  viewforest            : &mut Tree<Viewnode>,
  graph                 : &InRustGraph,
  container_to_contents : &HashMap<ID, HashSet<ID>>,
  content_to_containers : &HashMap<ID, HashSet<ID>>,
  config                : &SkgConfig,
  restriction           : &SkgrepoRestriction,
  relRepos              : &mut RelRepoLookup,
  is_diff_view          : bool, // where a member as such counts what the user keeps elsewhere among its content ('what_the_member_shows')
) {
  let mut pass : ViewnodestatsPass = ViewnodestatsPass {
    graph, config, restriction, relRepos,
    container_to_contents, content_to_containers, is_diff_view,
    multi_skgrepo : config . skgrepos . len () > 1, };
  let mut ancestor_gnids : HashSet<ID> = HashSet::new ();
  let root_treeid : NodeId = viewforest . root () . id ();
  set_viewnodestats_recursive (
    viewforest, root_treeid, &mut ancestor_gnids, &mut pass ); }

/// What the stats pass reads at every occurrence, and the relRepo
/// lookup it shares across them: the arguments of
/// 'set_viewnodestats_in_viewforest', and whether more than one
/// skgrepo is configured.
struct ViewnodestatsPass<'a, 'g> {
  graph                 : &'a InRustGraph,
  config                : &'a SkgConfig,
  restriction           : &'a SkgrepoRestriction,
  relRepos              : &'a mut RelRepoLookup<'g>,
  container_to_contents : &'a HashMap<ID, HashSet<ID>>,
  content_to_containers : &'a HashMap<ID, HashSet<ID>>,
  is_diff_view          : bool,
  multi_skgrepo         : bool,
}

fn set_viewnodestats_recursive (
  tree           : &mut Tree<Viewnode>,
  treeid         : NodeId,
  ancestor_gnids : &mut HashSet<ID>,
  pass           : &mut ViewnodestatsPass,
) {
  let opt_pid : Option<ID> =
    if let ViewnodeKind::Vognode (Vognode::Occurrence (t)) =
      & tree . get (treeid) . unwrap () . value () . kind
    { let node_pid : ID = t . gnid . clone ();
      detect_and_mark_cycle (
        tree, treeid, &node_pid, ancestor_gnids );
      set_attribution (tree, treeid, &node_pid, pass . graph, pass . config);
      set_skgrepo_at_boundary (tree, treeid, pass . multi_skgrepo);
      set_echoed_fields (tree, treeid, &node_pid, pass . graph, pass . restriction);
      let follow_roles : Option<FollowsFolderMemberRoles> =
        follows_folder_member_roles (
          tree, treeid, pass . graph, pass . restriction, pass . relRepos );
      let stands_as_member_here : bool = match &follow_roles {
        Some (roles) => roles . as_followee || roles . as_follower,
        None => stands_as_member (tree, treeid), };
      set_herald_strings_in_viewnode (
        tree, treeid, &node_pid, stands_as_member_here, follow_roles . as_ref (),
        pass );
      set_omitted_body (tree, treeid, &node_pid, pass . graph, pass . restriction);
      request_relRepo (tree, treeid, stands_as_member_here, follow_roles . as_ref (),
                   pass . graph, pass . relRepos, pass . config);
      Some (node_pid)
    } else { None };
  let was_new : bool =
    if let Some ( ref pid ) = opt_pid
    { ancestor_gnids . insert ( pid . clone() ) }
    else { false };
  let child_treeids : Vec<NodeId> =
    tree . get (treeid) . unwrap ()
    . children () . map ( |c| c . id () ) . collect ();
  for child_treeid in child_treeids {
    set_viewnodestats_recursive (
      tree, child_treeid, ancestor_gnids, pass ); }
  if was_new {
    if let Some ( ref pid ) = opt_pid
    { ancestor_gnids . remove (pid); } } }

/// Whether the occurrence at 'treeid' stands as a member of
/// its viewparent, for the facts its membership explains (its birth,
/// its relRepo). Where the viewparent reads its children's claims
/// ('parent_reads_claims'), that is its claim. Under any other parent
/// a child claims nothing: a root stands as one, a folder's member
/// does when the truth warrants it, and a write-protected occurrence's
/// child does not.
fn stands_as_member (
  tree     : &Tree<Viewnode>,
  treeid   : NodeId,
) -> bool {
  let node : NodeRef<Viewnode> = tree . get (treeid) . unwrap ();
  let ViewnodeKind::Vognode (Vognode::Occurrence (t)) = &node . value () . kind
    else { return false; };
  let Some (parent) = node . parent () else { return t . claimsMembership; };
  if parent_reads_claims (tree, parent . id ()) {
    return t . claimsMembership; }
  match &parent . value () . kind {
    ViewnodeKind::BufferRoot => true,
    ViewnodeKind::Folder (_) => t . viewStats . warrant == Warrant::ByGraph,
    _ => false, } }

/// The roles ('FOLLOWS_FOLDER_MEMBER_ROLES') in which a member of a followed-and-followers
/// folder stands as a member of it. As a followee: where the folder
/// reads its members' claims, when it claims; elsewhere, when the
/// graph's warrant and a record the skgrepo restriction shows say the
/// viewparent follows it. As a follower: when such a warrant and record
/// say that it follows the viewparent, whatever it claims. A followee the
/// user detached, and an indirect member, stand in neither: no birth
/// fact and no relRepo.
struct FollowsFolderMemberRoles {
  as_followee : bool,
  as_follower : bool,
}

/// The roles the occurrence at 'treeid' plays as a member of the
/// followed-and-followers folder it stands in; None for any other viewnode.
fn follows_folder_member_roles (
  tree        : &Tree<Viewnode>,
  treeid      : NodeId,
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  relRepos    : &mut RelRepoLookup,
) -> Option<FollowsFolderMemberRoles> {
  let node : NodeRef<Viewnode> = tree . get (treeid) ?;
  let ViewnodeKind::Vognode (Vognode::Occurrence (t)) = &node . value () . kind
    else { return None; };
  let folder : NodeRef<Viewnode> = node . parent () ?;
  if ! matches! ( folder . value () . kind, ViewnodeKind::Folder (Folder::Follows) ) {
    return None; }
  let note : ID = folder . parent () ? . value () . occurrence_gnid () ? . clone ();
  let warranted : bool = t . viewStats . warrant == Warrant::ByGraph;
  let note_plays : &mut dyn FnMut (RelationRole) -> bool =
    &mut |role : RelationRole| -> bool {
    warranted && relationship_is_visible (
      graph, restriction, relRepos, &t . gnid, &note, role ) };
  let note_follows_it : bool = note_plays (RelationRole::FOLLOWER);
  let it_follows_note : bool = note_plays (RelationRole::FOLLOWEE);
  Some ( FollowsFolderMemberRoles {
    as_followee : if parent_reads_claims (tree, folder . id ()) { t . claimsMembership }
                else { note_follows_it },
    as_follower : it_follows_note, } ) }

/// What the occurrence at treeid is born of, and which ancestors to
/// flag. The viewparent is at ancestor generation 1 (a non-vognode folder
/// carries no flag); a folder member additionally flags the folder's
/// required-ancestry vognodes (recorder = the last entry) at their tree-gen
/// distances.
enum ParentKind {
  Vognode (ID),                 // an occurrence parent
  Folder (Folder, NodeId),   // a partner folder parent (its treeid)
  Other,
}

fn parent_kind_of (
  tree   : &Tree<Viewnode>,
  treeid : NodeId,
) -> ParentKind {
  let parent_ref = match tree . get (treeid) . unwrap () . parent () {
    Some (p) => p, None => return ParentKind::Other, };
  match & parent_ref . value () . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (t)) =>
      ParentKind::Vognode ( t . gnid . clone () ),
    ViewnodeKind::Folder (folder) if ! folder . members_are_properties () =>
      ParentKind::Folder ( folder . clone (), parent_ref . id () ),
    _ => ParentKind::Other, } }

/// Whether 'member' plays 'member_role' to 'node' in a relationship
/// whose record the skgrepo restriction shows. The record is the
/// list of whichever of the two plays the relation's first role.
fn relationship_is_visible (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  relRepos    : &mut RelRepoLookup,
  node        : &ID,
  member      : &ID,
  member_role : RelationRole,
) -> bool {
  let (recorder, target) : (&ID, &ID) =
    if member_role . is_first_role () { (member, node) }
    else { (node, member) };
  graph . relation_membership_is_real (node, member, member_role)
  && record_of_relationship_is_visible (
    restriction, relRepos, recorder, member_role . relation, target ) }

/// Whether the skgrepo restriction shows the record, in 'recorder''s
/// list, of its 'relation' to 'target': always when it keeps nothing
/// out, else when there is such a record and its relRepo is visible.
fn record_of_relationship_is_visible (
  restriction : &SkgrepoRestriction,
  relRepos    : &mut RelRepoLookup,
  recorder    : &ID,
  relation    : NodeRelation,
  target      : &ID,
) -> bool {
  restriction . is_unrestricted ()
  || relRepos . relRepo_memoized (recorder, relation, target)
     . is_some_and ( |relRepo| SkgrepoRestriction::record_is_visible (
       restriction, &relRepo )) }

/// Sets omitted_body on the occurrence at treeid: true iff the node
/// is shown WRITE_PROTECTED here while it has a body, as it reads
/// under 'restriction' ('title_and_body_of_note_under') -- one the
/// rendering hides. Herald "B" on the ☮.
fn set_omitted_body (
  tree        : &mut Tree<Viewnode>,
  treeid      : NodeId,
  node_pid    : &ID,
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
) {
  let omitted_body : bool = {
    let ViewnodeKind::Vognode (Vognode::Occurrence (t)) =
      & tree . get (treeid) . unwrap () . value () . kind
    else { return; };
    t . is_writeProtected ()
      && { let pid : ID = graph . pid_else_raw_id (node_pid);
           graph . nodes . get (&pid)
             . map_or ( false, |n| title_and_body_of_note_under (
                          graph, n, Some (restriction) ) . 1 . is_some () ) } };
  set_viewStats_of_occurrence (
    tree, treeid, |stats| stats . omitted_body = omitted_body ); }

/// The node's 'cycle' field becomes equal to
/// whether the 'ancestor_gnids' argument contains its ID.
fn detect_and_mark_cycle (
  tree            : &mut Tree<Viewnode>,
  treeid          : NodeId,
  node_pid        : &ID,
  ancestor_gnids : &HashSet<ID>,
) {
  set_viewStats_of_occurrence (
    tree, treeid, |stats| stats . cycle = ancestor_gnids . contains (node_pid) ); }

/// Apply 'set' to the view stats of the occurrence at 'treeid'; at any
/// other viewnode, do nothing.
fn set_viewStats_of_occurrence (
  tree   : &mut Tree<Viewnode>,
  treeid : NodeId,
  set    : impl FnOnce (&mut ViewnodeStats),
) {
  if let ViewnodeKind::Vognode (Vognode::Occurrence (t)) =
    &mut tree . get_mut (treeid) . unwrap () . value () . kind
  { set (&mut t . viewStats); } }
