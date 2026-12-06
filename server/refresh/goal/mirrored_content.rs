//! The goals of the mirrored-content folder and of its two
//! subfolders, the folder of mirrored content its note hides and the
//! folder of mirrored content the user keeps elsewhere, which stand
//! under an occurrence of a note x, beside x's followed-and-followers folder
//! ('docs/glossary.org', "mirrored content"). Each splits the members
//! of x's followed-and-followers folder, as the tree
//! shows them at the folder's visit, into those drawn editable there,
//! which draw their own content, and the rest
//! ('follows_folder_members_by_editability'). The followed-and-followers folder and the
//! mirrored-content folder are siblings, so the walk has settled the
//! followed-and-followers folder's members before any of the three folders' visits; beside a
//! mirrored-content folder a member the refresh draws is drawn
//! write-protected ('member_as_such_may_be_editable'), so only one an
//! editable-view request made editable before the walk, or one the
//! buffer showed editable, is editable there.

use super::{
  GoalItem, GoalMember, follows_folder_goal, gnid_items,
  unknown_or_restricted_members_relRepos, resolve_all};
use super::users_graph::{integrated_elsewhere, what_the_member_shows};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::refresh::Walk;
use crate::refresh::ancestry::described_node;
use crate::refresh::folders::child_folder;
use crate::refresh::goal::Goal;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::{ID, RelPartner, RelationshipMemberKey, SkgrepoName};
use crate::types::viewnode::Viewnode;
use crate::types::viewnode::folder::Folder;

use ego_tree::{NodeId, Tree};
use std::collections::{HashMap, HashSet};

/// The members of x's followed-and-followers folder by the graph, in that folder's
/// order ('follows_folder_goal'), split by how the tree draws them.
struct FollowsFolderMembersByEditability {
  /// Each member not drawn editable in x's followed-and-followers folder, in the
  /// folder's order: a member the tree lacks, or draws
  /// write-protected.
  not_editable : Vec<ID>,
  /// Each member drawn editable there, in the folder's order.
  editable     : Vec<ID>,
}

/// The goal of the mirrored-content folder at 'folder', of the note
/// x it describes: what each member of x's followed-and-followers folder that the view
/// does not draw editable there shows ('what_the_member_shows', x the
/// note, the user's graph counting), less what any member drawn
/// editable there shows (that member draws it), each node once, in
/// reverse priority order ('in_reverse_priority_order'). Each unknown
/// or restricted member carries the relRepo its mirror's record gives
/// it where that differs from the mirror's home. Ordered. None where
/// the folder describes no occurrence.
pub(crate) fn mirrored_content_goal (
  tree   : &Tree<Viewnode>,
  folder : NodeId,
  walk   : &Walk,
) -> Option<Goal> {
  let x_treeid : NodeId = described_node (tree, folder) ?;
  let x : ID = tree . get (x_treeid) ? . value () . occurrence_gnid () ? . clone ();
  let (shown, relRepos) : (Vec<ID>, HashMap<ID, SkgrepoName>) =
    mirrored_content (
      &x, &drawn_editable_in_the_follows_folder (tree, x_treeid, walk), walk );
  Some ( Goal::ordered ( gnid_items (shown, &relRepos) )) }

/// Whether 'note' has novel mirrored content (what its folder lists
/// itself, its subfolders aside) where its followed-and-followers folder draws no
/// member editable, as a followed-and-followers folder drawn afresh beside a
/// mirrored-content folder draws none.
pub(crate) fn has_mirrored_content (
  note : &ID,
  walk : &Walk,
) -> bool {
  ! mirrored_content (note, &HashSet::new (), walk) . 0 . is_empty () }

/// Whether the mirrored-content folder of 'note' would hold anything,
/// its followed-and-followers folder drawing no member editable (drawn afresh): novel
/// mirrored content ('has_mirrored_content'), or what the user keeps
/// elsewhere, or what the note hides, which its two subfolders list.
/// What a re-pointed root's redrawn mirrored-content folder would
/// hold ('redraw_folders').
pub(crate) fn mirrored_content_folder_would_hold_anything (
  note : &ID,
  walk : &Walk,
) -> bool {
  let none_editable : HashSet<ID> = HashSet::new ();
  has_mirrored_content (note, walk)
  || ! integrated_mirrored_content_given (note, &none_editable, walk) . is_empty ()
  || ! hidden_mirrored_content_given (note, &none_editable, walk) . is_empty () }

/// The mirrored content of 'note', as 'mirrored_content_goal' says,
/// the members of its followed-and-followers folder in 'drawn_editable' counting as
/// drawn editable there; and the relRepos of its unknown or
/// restricted members.
fn mirrored_content (
  x              : &ID,
  drawn_editable : &HashSet<ID>,
  walk           : &Walk,
) -> (Vec<ID>, HashMap<ID, SkgrepoName>) {
  let graph : &InRustGraph = walk . truth . graph;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let members : FollowsFolderMembersByEditability =
    follows_folder_members_by_editability (x, drawn_editable, walk);
  let drawn_by_an_editable_member : HashSet<ID> =
    members . editable . iter ()
    . flat_map ( |member| shown_by (member, x, walk) )
    . collect ();
  let mut relRepos : HashMap<ID, SkgrepoName> = HashMap::new ();
  let mut shown : Vec<ID> = Vec::new ();
  for member in &members . not_editable {
    for (gnid, relRepo) in unknown_or_restricted_members_relRepos (
      graph, restriction, member, &contents_of (graph, restriction, member) )
    { relRepos . entry (gnid) . or_insert (relRepo); }
    shown . extend ( shown_by (member, x, walk) . into_iter ()
                     . filter ( |gnid| ! drawn_by_an_editable_member . contains (gnid) )); }
  ( in_reverse_priority_order (shown, &members . not_editable, walk), relRepos ) }

/// What 'member', a member of the followed-and-followers folder of 'x', shows of its
/// content there ('what_the_member_shows', the user's graph counting).
fn shown_by (
  member : &ID,
  x      : &ID,
  walk   : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  what_the_member_shows (
    graph, walk . truth . config, restriction, member, Some (x),
    &contents_of (graph, restriction, member) . iter ()
      . map ( |content| content . member . id () . clone () )
      . collect::<Vec<ID>> (),
    true ) }

/// The goal of the folder of mirrored content the user keeps
/// elsewhere, at 'folder', x being the note two generations up
/// ('integrated_mirrored_content'). Ordered. None where the folder
/// stands where its ancestry is missing.
pub(crate) fn integrated_mirrored_content_goal (
  tree   : &Tree<Viewnode>,
  folder : NodeId,
  walk   : &Walk,
) -> Option<Goal> {
  let x_treeid : NodeId = described_node (tree, folder) ?;
  let x : ID = tree . get (x_treeid) ? . value () . occurrence_gnid () ? . clone ();
  Some ( Goal::ordered ( gnid_items (
    integrated_mirrored_content (tree, x_treeid, &x, walk),
    &HashMap::new () ))) }

/// What x, the note at 'x_treeid', has among its mirrored content that
/// the user keeps elsewhere: what each member of x's followed-and-followers folder not
/// drawn editable there contains, by records the skgrepo restriction
/// shows, that a note of the user's graph other than that member
/// contains ('integrated_elsewhere', which leaves out what x hides),
/// but what x contains (drawn just below, as x's content), what the
/// mirrored-content folder lists itself (a node one member shows and
/// another keeps stands there, once: a member still offers it), and
/// what a member drawn editable shows or keeps (that member draws it,
/// among its content or in its own folder of what the user keeps
/// elsewhere); each node once, in reverse priority order
/// ('in_reverse_priority_order'). Disjoint from the mirrored-content
/// folder's goal and from the hidden subfolder's. The goal reads it,
/// and so does the visit that draws the folder
/// ('add_mirrored_content_subfolders').
pub(crate) fn integrated_mirrored_content (
  tree     : &Tree<Viewnode>,
  x_treeid : NodeId,
  x        : &ID,
  walk     : &Walk,
) -> Vec<ID> {
  integrated_mirrored_content_given (
    x, &drawn_editable_in_the_follows_folder (tree, x_treeid, walk), walk ) }

/// As 'integrated_mirrored_content', the members of x's followed-and-followers folder
/// in 'drawn_editable' counting as drawn editable there.
fn integrated_mirrored_content_given (
  x              : &ID,
  drawn_editable : &HashSet<ID>,
  walk           : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let members : FollowsFolderMembersByEditability =
    follows_folder_members_by_editability (x, drawn_editable, walk);
  let drawn_elsewhere : HashSet<ID> =
    resolve_all (
      &graph . outbound_gnids_for_relation_gated (
        x, NodeRelation::Contains, walk . truth . restriction ),
      graph ) . into_iter ()
    . chain ( mirrored_content (x, drawn_editable, walk) . 0 )
    . chain ( members . editable . iter ()
              . flat_map ( |member| shown_by (member, x, walk) . into_iter ()
                           . chain ( integrated_elsewhere (member, x, walk) )))
    . collect ();
  in_reverse_priority_order (
    members . not_editable . iter ()
      . flat_map ( |member| integrated_elsewhere (member, x, walk) )
      . filter ( |gnid| ! drawn_elsewhere . contains (gnid) )
      . collect (),
    &members . not_editable, walk ) }

/// The goal of the folder of mirrored content x hides, at 'folder',
/// x being the note two generations up: x's hides, by records the
/// skgrepo restriction shows, that some member of x's followed-and-followers folder
/// not drawn editable there contains and no member drawn editable
/// there contains, in reverse priority order, as the
/// mirrored-content folder's own ('in_reverse_priority_order') (that member shows the
/// hide in its folder of what x hides in it). Disjoint from the
/// hidden-outside folder's goal, whose hides no member contains
/// ('hidden_outside_of_follow_partners'). Ordered. None where the
/// folder stands where its ancestry is missing.
pub(crate) fn hidden_mirrored_content_goal (
  tree   : &Tree<Viewnode>,
  folder : NodeId,
  walk   : &Walk,
) -> Option<Goal> {
  let x_treeid : NodeId = described_node (tree, folder) ?;
  let x : ID = tree . get (x_treeid) ? . value () . occurrence_gnid () ? . clone ();
  Some ( Goal::ordered ( gnid_items (
    hidden_mirrored_content (tree, x_treeid, &x, walk),
    &HashMap::new () ))) }

/// What x, the note at 'x_treeid', hides among its mirrored content,
/// as 'hidden_mirrored_content_goal' says. The goal reads it, and so
/// does the visit that draws the folder ('add_mirrored_content_subfolders').
pub(crate) fn hidden_mirrored_content (
  tree     : &Tree<Viewnode>,
  x_treeid : NodeId,
  x        : &ID,
  walk     : &Walk,
) -> Vec<ID> {
  hidden_mirrored_content_given (
    x, &drawn_editable_in_the_follows_folder (tree, x_treeid, walk), walk ) }

/// As 'hidden_mirrored_content', the members of x's followed-and-followers folder in
/// 'drawn_editable' counting as drawn editable there.
fn hidden_mirrored_content_given (
  x              : &ID,
  drawn_editable : &HashSet<ID>,
  walk           : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let members : FollowsFolderMembersByEditability =
    follows_folder_members_by_editability (x, drawn_editable, walk);
  let contained_by : &dyn Fn (&[ID]) -> HashSet<ID> = &|pids : &[ID]| -> HashSet<ID> {
    pids . iter ()
    . flat_map ( |member| resolve_all (
        &graph . outbound_gnids_for_relation_gated (
          member, NodeRelation::Contains, restriction ),
        graph ))
    . collect () };
  let explained_here : HashSet<ID> = contained_by (&members . not_editable);
  let explained_under_an_editable_member : HashSet<ID> = contained_by (&members . editable);
  in_reverse_priority_order (
    resolve_all (
      &graph . outbound_gnids_for_relation_gated (x, NodeRelation::Hides, restriction),
      graph )
      . into_iter ()
      . filter ( |gnid| explained_here . contains (gnid)
                        && ! explained_under_an_editable_member . contains (gnid) )
      . collect (),
    &members . not_editable, walk ) }

/// Where a node stands in reverse priority order
/// ('docs/glossary.org', "author priority"): the author priority of
/// a member containing it ('SkgConfig::author_rank' of the owner of
/// the member's home skgrepo), the member's place among the members
/// in the followed-and-followers folder's order (so one author's members stand in
/// that order, one note's content together), and the node's position
/// in the member's contains list. Lower is more urgent.
type PriorityKey = (usize, usize, usize);

/// 'nodes', each once, in reverse priority order: by the most urgent
/// key ('PriorityKey') of any place where one of 'members' (x's followed-and-followers
/// folder's members not drawn editable there, in the folder's order)
/// contains it, most urgent last, so that the folder's last line, the
/// most urgent author's first content, meets x's first content line.
/// Read from what each member contains, not from what it shows, so
/// that the two subfolders order what it does not show by the same key. A
/// node no member contains (none, as the goals are built) goes first.
fn in_reverse_priority_order (
  nodes   : Vec<ID>,
  members : &[ID],
  walk    : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let mut keys : HashMap<ID, PriorityKey> = HashMap::new ();
  for (rank_among_members, member) in members . iter () . enumerate () {
    let author_rank : usize = graph . get (member) . map_or (
      usize::MAX,
      |node| walk . truth . config . author_rank (
        &walk . truth . config . skgrepo_owner (&node . home_skgrepo) ));
    let contents : Vec<ID> = resolve_all (
      &contents_of (graph, walk . truth . restriction, member) . iter ()
        . map ( |content| content . member . id () . clone () )
        . collect::<Vec<ID>> (),
      graph );
    for (position, gnid) in contents . into_iter () . enumerate () {
      let key : PriorityKey = (author_rank, rank_among_members, position);
      keys . entry (gnid)
        . and_modify ( |least| if key < *least { *least = key; } )
        . or_insert (key); }}
  let mut seen : HashSet<ID> = HashSet::new ();
  let mut ordered : Vec<ID> = nodes . into_iter ()
    . filter ( |gnid| seen . insert ( gnid . clone () ))
    . collect ();
  ordered . sort_by_key ( |gnid| std::cmp::Reverse (
    keys . get (gnid) . copied () . unwrap_or ((usize::MAX, usize::MAX, usize::MAX)) ));
  ordered }

/// The pids of the members the tree draws editable in the followed-and-followers
/// folder of the note at 'x_treeid': its children that are editable
/// occurrences. None where the note has no followed-and-followers folder in the view.
fn drawn_editable_in_the_follows_folder (
  tree     : &Tree<Viewnode>,
  x_treeid : NodeId,
  walk     : &Walk,
) -> HashSet<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  child_folder (tree, x_treeid, &Folder::Follows) . into_iter ()
    . flat_map ( |follows_folder| tree . get (follows_folder) . unwrap () . children ()
                 . filter_map ( |child| child . value () . editable_gnid ()
                                . map ( |gnid| graph . pid_else_raw_id (gnid) ))
                 . collect::<Vec<ID>> () )
    . collect () }

/// The members of the followed-and-followers folder of 'x' by the graph, in the
/// folder's order ('follows_folder_goal'), each resolved to its pid,
/// split by whether 'drawn_editable' names it.
fn follows_folder_members_by_editability (
  x              : &ID,
  drawn_editable : &HashSet<ID>,
  walk           : &Walk,
) -> FollowsFolderMembersByEditability {
  let graph : &InRustGraph = walk . truth . graph;
  let (editable, not_editable) : (Vec<ID>, Vec<ID>) =
    follows_folder_goal (x, walk) . items . into_iter ()
    . filter_map ( |item : GoalItem| match item . member {
        GoalMember::Gnid (gnid) => Some ( graph . pid_else_raw_id (&gnid) ),
        _ => None, } )
    . partition ( |member| drawn_editable . contains (member) );
  FollowsFolderMembersByEditability { not_editable, editable } }

/// What 'member' contains, by the records the skgrepo restriction
/// shows, in its list's order, with their raw IDs.
fn contents_of (
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
  member      : &ID,
) -> Vec<RelPartner<RelationshipMemberKey>> {
  graph . outbound_member_keys_for_relation_gated (
    member, NodeRelation::Contains, restriction ) }
