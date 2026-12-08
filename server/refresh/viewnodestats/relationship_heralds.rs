//! The relationship heralds' facts of an occurrence
//! ('set_herald_strings_in_viewnode'): its relations with the
//! ancestors the view tracks ('flag_ancestor_relations'), which of
//! them explain its place ('birth_facts'), a member as such's
//! unintegrated content, and how many of its containers and hiders
//! are foreign ('foreign_members'). Each relation
//! counts only where the skgrepo restriction shows its record
//! ('relationship_is_visible', in 'viewnodestats.rs').

use super::{
  FlockFolderMemberRoles, ParentKind, ViewnodestatsPass, parent_kind_of,
  record_of_relationship_is_visible, relationship_is_visible,
  set_viewStats_of_occurrence};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::mirrors::side_of_mirror_shown;
use crate::dbs::in_rust_graph::stats::mentioner_is_substantive;
use crate::dbs::in_rust_graph::relation_accessors::{
  BinaryRolePosition, NodeRelation, RelRepoLookup, RelationRole };
use crate::herald_tokens::{
  AncestorFlags, BirthFact, ForeignMembers, RelationshipHeralds, Side,
  relationship_heralds_sexp };
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::ID;
use crate::types::viewnode::{
  GraphnodeStats, RelationCounts, Viewnode, ViewnodeKind, Vognode};
use crate::types::viewnode::diff::Existence;
use crate::refresh::extent::is_chain_parent;
use crate::types::viewnode::folder::Folder;
use crate::refresh::ancestry::{
  CompoundFolderParties, compound_folder_parties, required_ancestors};
use crate::refresh::goal::flock_folder::note_of_member_as_such;
use crate::refresh::goal::users_graph::{
  is_a_foreign_note, what_the_member_shows};
use ego_tree::{Tree, NodeId};
use std::collections::{HashMap, HashSet};
use std::iter::once;

/// The three graph relations whose flags the H/K/L checks consult via
/// the in-Rust graph (contains, the fourth, is checked via the
/// containment maps).
const GRAPH_RELATIONS : [NodeRelation; 3] = [
  NodeRelation::Mentions,
  NodeRelation::Hides,
  NodeRelation::Follows, ];

/// Compute and store semantic relationship and birth facts for
/// the occurrence at treeid.
pub(super) fn set_herald_strings_in_viewnode (
  tree                  : &mut Tree<Viewnode>,
  treeid                : NodeId,
  node_pid              : &ID,
  stands_as_member_here : bool, // see 'stands_as_member'
  follow_roles            : Option<&FlockFolderMemberRoles>,
  pass                  : &mut ViewnodestatsPass,
) {
  let ViewnodestatsPass { graph, config, restriction, ref mut relRepos,
                          container_to_contents, content_to_containers,
                          is_diff_view, .. } = *pass;
  let (gstats, in_place_of)
    : (GraphnodeStats, Option<ID>) = {
    let ViewnodeKind::Vognode (Vognode::Occurrence (t)) =
      & tree . get (treeid) . unwrap () . value () . kind
    else { return; };
    ( t . graphStats . clone (), t . in_place_of . clone () ) };
  let mut counts = match & gstats . rels {
    Some (c) => c . clone (),
    None => return, }; // no stats -> no heralds
  let parent_kind : ParentKind = parent_kind_of (tree, treeid);
  // Gather tracked ancestors (pid, generation), then flag relations.
  let mut flags : AncestorFlags = AncestorFlags::default ();
  if is_diff_view {
    if let Some (removed) = removed_relationship_to_its_place (tree, treeid, &parent_kind) {
      count_and_flag_removed_relationship (&mut counts, &mut flags, &removed); }}
  let ancestors : Vec<(ID, usize)> = tracked_ancestors (tree, &parent_kind);
  for (anc_pid, generation) in &ancestors {
    flag_ancestor_relations (
      &mut flags, graph, restriction, relRepos,
      container_to_contents, content_to_containers,
      node_pid, anc_pid, *generation );
    flag_foreign_ancestor (
      &mut flags, graph, config, restriction, anc_pid, *generation ); }
  if ! stands_as_member_here {
    flag_hidden_by_the_note_above_its_member_as_such (
      &mut flags, tree, treeid, node_pid, graph, config, restriction,
      relRepos ); }
  let unintegrated : Option<usize> = unintegrated_content_count (
    tree, treeid, node_pid, &ancestors, &mut flags,
    graph, config, restriction, is_diff_view );
  let side_of_mirror : Option<Side> = // shown in another's place: which side of it
    in_place_of . as_ref () . and_then ( |original|
      side_of_mirror_shown (graph, restriction, node_pid, original) );
  let birth_facts : Vec<BirthFact> =
    birth_facts (tree, &parent_kind, stands_as_member_here, follow_roles, &flags, side_of_mirror);
  let foreign : ForeignMembers = foreign_members (
    node_pid, graph, config, restriction, relRepos );
  let rel_heralds : RelationshipHeralds = relationship_heralds_sexp (
    &counts, gstats . aliases, gstats . extra_ids, gstats . flags,
    &flags, &birth_facts, unintegrated, &foreign );
  set_viewStats_of_occurrence (
    tree, treeid, |stats| stats . rel_heralds = rel_heralds ); }

/// In the diff view, the relationship that put the occurrence at
/// 'treeid' where it stands, when the worktree removed it ('(diff (rel
/// removed))'): a member of the containerward chain contains its
/// viewparent, other content is contained by it, and a folder's
/// member is related as the folder says ('birth_facts_for_folder').
/// The graph the stats read lacks it, so without it the herald could
/// not say which relationship the '~-' is of.
fn removed_relationship_to_its_place (
  tree        : &Tree<Viewnode>,
  treeid      : NodeId,
  parent_kind : &ParentKind,
) -> Option<BirthFact> {
  let node : ego_tree::NodeRef<Viewnode> = tree . get (treeid) ?;
  if node . value () . change_facts . change . rel != Some (Existence::Removed) {
    return None; }
  match parent_kind {
    ParentKind::Vognode (_) => {
      let parent : NodeId = node . parent () ? . id ();
      Some ( BirthFact::new (
        NodeRelation::Contains,
        if is_chain_parent (tree, parent, true) { Side::Out } else { Side::In },
        Some (1) )) },
    ParentKind::Folder (folder, folder_treeid) =>
      birth_facts_for_folder (tree, folder, *folder_treeid) . into_iter ()
      . find ( |fact| fact . ancestor_generation . is_some () ),
    ParentKind::Other => None, } }

/// Count the relationship 'removed' among the occurrence's
/// relationships, and flag its ancestor, as if the worktree kept it:
/// the herald then shows it beside its '~-' ("3aC ~-": it contained
/// the node above it, and no longer does). Links count skgrepos, not
/// nodes, so a removed link only flags its ancestor.
fn count_and_flag_removed_relationship (
  counts  : &mut RelationCounts,
  flags   : &mut AncestorFlags,
  removed : &BirthFact,
) {
  let Some (generation) = removed . ancestor_generation else { return; };
  let inbound : bool = removed . side == Side::In;
  let already : bool = match (removed . relation, inbound) {
    (NodeRelation::Contains, true)  => flags . contains_in  . contains (&generation),
    (NodeRelation::Contains, false) => flags . contains_out . contains (&generation),
    (NodeRelation::Hides,    true)  => flags . hides_in     . contains (&generation),
    (NodeRelation::Hides,    false) => flags . hides_out    . contains (&generation),
    (NodeRelation::Follows,  true)  => flags . follows_in   . contains (&generation),
    (NodeRelation::Follows,  false) => flags . follows_out  . contains (&generation),
    (NodeRelation::Mentions, true)  => flags . mentions_in  . contains (&generation),
    (NodeRelation::Mentions, false) => flags . mentions_out . contains (&generation), };
  if already { return; }
  flags . record (removed . relation, inbound, generation);
  match (removed . relation, inbound) {
    (NodeRelation::Contains, true)  => counts . containers += 1,
    (NodeRelation::Contains, false) => counts . contents   += 1,
    (NodeRelation::Hides,    true)  => counts . hiders     += 1,
    (NodeRelation::Hides,    false) => counts . hides      += 1,
    (NodeRelation::Follows,  true)  => counts . followers  += 1,
    (NodeRelation::Follows,  false) => counts . followees  += 1,
    (NodeRelation::Mentions, _)     => (), } }

/// The generation, above a child of a member as such, of the note
/// whose flock folder shows that member: the member is 1, the flock
/// folder 2, the note 3 (as 'generation_above_a_member' counts above
/// the member).
const GENERATION_OF_THE_NOTE_ABOVE_A_CHILD_OF_A_MEMBER_AS_SUCH : usize = 3;

/// A child standing as no member under a member as such: the
/// content the note hides, retained there claiming nothing,
/// with its subtree, says so, as the hiddenInFollowPartnerFolder's
/// members do.
fn flag_hidden_by_the_note_above_its_member_as_such (
  flags       : &mut AncestorFlags,
  tree        : &Tree<Viewnode>,
  treeid      : NodeId,
  node_pid    : &ID,
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  relRepos    : &mut RelRepoLookup,
) {
  if let Some (note_pid) =
    tree . get (treeid) . unwrap () . parent ()
    . and_then ( |parent| note_of_member_as_such (tree, parent . id ()) )
  { if relationship_is_visible (
      graph, restriction, relRepos, node_pid, &note_pid,
      RelationRole::new (NodeRelation::Hides, BinaryRolePosition::First) )
    { flags . record (
        NodeRelation::Hides, true,
        GENERATION_OF_THE_NOTE_ABOVE_A_CHILD_OF_A_MEMBER_AS_SUCH );
      flag_foreign_ancestor (
        flags, graph, config, restriction, &note_pid,
        GENERATION_OF_THE_NOTE_ABOVE_A_CHILD_OF_A_MEMBER_AS_SUCH ); }}}

/// For a member as such of a flock folder
/// ('note_of_member_as_such'), how many nodes its content goal
/// ('content_goal') draws as occurrences: nodes the skgrepo
/// restriction shows, as the count of its contents is
/// ('RelationCounts'). Each tracked ancestor among them that it
/// contains is flagged in 'contents_unintegrated_out'. None for any
/// other occurrence.
fn unintegrated_content_count (
  tree         : &Tree<Viewnode>,
  treeid       : NodeId,
  node_pid     : &ID,
  ancestors    : &[(ID, usize)], // 'tracked_ancestors'
  flags        : &mut AncestorFlags,
  graph        : &InRustGraph,
  config       : &SkgConfig,
  restriction  : &SkgrepoRestriction,
  is_diff_view : bool,
) -> Option<usize> {
  note_of_member_as_such (tree, treeid) . map ( |note| {
    let contents : Vec<ID> =
      graph . outbound_member_keys_for_relation_gated (
        node_pid, NodeRelation::Contains, restriction )
      . iter () . map ( |member| member . member . id () . clone () )
      . collect ();
    let members : HashSet<ID> = what_the_member_shows (
      graph, config, restriction, node_pid,
      Some (&note), &contents, ! is_diff_view )
      . into_iter ()
      . filter ( |gnid| graph . node_is_shown (gnid, restriction) )
      . collect ();
    for (gnid, generation) in ancestors {
      if members . contains (gnid)
        && flags . contains_out . contains (generation) {
        flags . contents_unintegrated_out . push (*generation); } }
    members . len () }) }

/// How many of the containers and of the hiders of 'node_pid' that
/// its in-sides count ('RelationCounts': by the records the skgrepo
/// restriction shows, of nodes it shows) are foreign
/// ('is_a_foreign_note').
fn foreign_members (
  node_pid    : &ID,
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  relRepos    : &mut RelRepoLookup,
) -> ForeignMembers {
  let foreign_partners : &mut dyn FnMut (NodeRelation) -> usize =
    &mut |relation : NodeRelation| -> usize {
    relRepos . inbound_pids_for_relation_gated_memoized (
      node_pid, relation, restriction )
    . iter ()
    . filter ( |partner| is_a_foreign_note (
                           graph, config, restriction, partner ) )
    . count () };
  ForeignMembers {
    containers : foreign_partners (NodeRelation::Contains),
    hiders     : foreign_partners (NodeRelation::Hides), } }

/// When the tracked ancestor 'anc_pid' at 'generation' contains or
/// hides the node (as 'flags' records) and is foreign
/// ('is_a_foreign_note'), record it among the foreign members of
/// that side.
fn flag_foreign_ancestor (
  flags       : &mut AncestorFlags,
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  anc_pid     : &ID,
  generation  : usize,
) {
  if ! is_a_foreign_note (graph, config, restriction, anc_pid) { return; }
  for (side, foreign) in [
    ( &flags . contains_in, &mut flags . containers_foreign_in ),
    ( &flags . hides_in,    &mut flags . hiders_foreign_in ) ] {
    if side . contains (&generation) && ! foreign . contains (&generation) {
      foreign . push (generation); }}}

/// The (pid, generation) of each tracked ancestor: the viewparent
/// vognode (gen 1), or -- for a folder member -- the occurrences of the
/// folder's required ancestry ('generation_above_a_member').
/// Non-vognode ancestors in the chain carry no flag and are skipped.
fn tracked_ancestors (
  tree        : &Tree<Viewnode>,
  parent_kind : &ParentKind,
) -> Vec<(ID, usize)> {
  match parent_kind {
    ParentKind::Vognode (pid) => vec![ (pid . clone (), 1) ],
    ParentKind::Folder (_folder, folder_treeid) =>
      required_ancestors (tree, *folder_treeid) . into_iter ()
      . filter_map ( |ancestor| {
        let pid : &ID = tree . get (ancestor) ? . value () . occurrence_gnid () ?;
        Some (( pid . clone (),
                generation_above_a_member (tree, *folder_treeid, ancestor) ? )) } )
      . collect (),
    ParentKind::Other => Vec::new (), } }

/// How many generations above a member of the folder at 'folder' its
/// ancestor 'ancestor' stands: the folder is 1, its viewparent 2.
fn generation_above_a_member (
  tree     : &Tree<Viewnode>,
  folder   : NodeId,
  ancestor : NodeId,
) -> Option<usize> {
  tree . get (folder) ? . ancestors ()
    . position ( |above| above . id () == ancestor )
    . map ( |steps_above_the_folder| steps_above_the_folder + 2 ) }

/// Record, for the tracked ancestor 'anc_pid' at 'generation', every
/// relation it is a member of on each side relative to 'node_pid'.
/// Contains membership is read from the repo-filtered containment
/// maps; the other three relations from the in-Rust graph. Every flag
/// is relRepo gated: a relationship recorded outside the skgrepo restriction
/// must not tint an ancestor herald in a more public view (it would
/// reveal the very relationship the user privatized). The contains
/// gate asks the graph, since the maps carry no relRepos.
fn flag_ancestor_relations (
  flags                 : &mut AncestorFlags,
  graph                 : &InRustGraph,
  restriction           : &SkgrepoRestriction,
  relRepos              : &mut RelRepoLookup,
  container_to_contents : &HashMap<ID, HashSet<ID>>,
  content_to_containers : &HashMap<ID, HashSet<ID>>,
  node_pid              : &ID,
  anc_pid               : &ID,
  generation            : usize,
) {
  let contains_rel_is_visible : &mut dyn FnMut (&ID, &ID) -> bool =
    &mut |recorder : &ID, target : &ID| -> bool {
    record_of_relationship_is_visible (
      restriction, relRepos, recorder, NodeRelation::Contains, target ) };
  // Contains, via the maps. inbound: ancestor contains node.
  if content_to_containers . get (node_pid)
    . map_or (false, |s| s . contains (anc_pid))
    && contains_rel_is_visible (anc_pid, node_pid) {
    flags . record (NodeRelation::Contains, true, generation); }
  // outbound: node contains ancestor.
  if container_to_contents . get (node_pid)
    . map_or (false, |s| s . contains (anc_pid))
    && contains_rel_is_visible (node_pid, anc_pid) {
    flags . record (NodeRelation::Contains, false, generation); }
  for rel in GRAPH_RELATIONS {
    // inbound: ancestor R's node (ancestor plays the first role).
    if relationship_is_visible (
      graph, restriction, relRepos, node_pid, anc_pid,
      RelationRole::new (rel, BinaryRolePosition::First) ) {
      flags . record (rel, true, generation);
      if rel == NodeRelation::Mentions
        && mentioner_is_substantive (graph, restriction, anc_pid) {
        flags . mentions_substantive_in . push (generation); } }
    // outbound: node R's ancestor (ancestor plays the second role).
    if relationship_is_visible (
      graph, restriction, relRepos, node_pid, anc_pid,
      RelationRole::new (rel, BinaryRolePosition::Second) ) {
      flags . record (rel, false, generation); } } }

/// The birth facts -- which relations explain this occurrence, on which
/// side of it, accounting for which ancestor -- read from the kind of
/// its viewparent: for a folder's member, the relation the folder
/// names, in the direction its role implies; for a content member, its
/// viewparent's containment; for a child standing as no member
/// ('stands_as_member'), none. Usually a singleton; a
/// HiddenInFollowPartner member has two, and so has a mutual in a flock
/// folder, one per side it stands on ('follow_roles'). A mirror shown in
/// another's place leads with its follow relation, on the side
/// 'side_of_mirror_shown' gives.
fn birth_facts (
  tree                  : &Tree<Viewnode>,
  parent_kind           : &ParentKind,
  stands_as_member_here : bool,
  follow_roles            : Option<&FlockFolderMemberRoles>,
  flags                 : &AncestorFlags,
  side_of_mirror        : Option<Side>, // shown in another's place, reaching it by follower (out) or followee (in) steps only
) -> Vec<BirthFact> {
  let mut facts : Vec<BirthFact> = {
    if ! stands_as_member_here { Vec::new ()
    } else {
      match parent_kind {
        ParentKind::Vognode (_) =>
          // Ordinary content: born of its parent containing it.
          if flags . contains_in . contains (&1) {
            vec![ BirthFact::new ( NodeRelation::Contains, Side::In, Some (1) ) ]
          } else { Vec::new () },
        ParentKind::Folder (folder, folder_treeid) => match follow_roles {
          Some (roles) => birth_facts_of_follow_roles (roles),
          None => birth_facts_for_folder (tree, folder, *folder_treeid), },
        ParentKind::Other => Vec::new (), }}};
  if let Some (side) = side_of_mirror {
    if ! facts . iter () . any ( |fact| fact . relation == NodeRelation::Follows ) {
      // A mirror shown in place of another is born of the followers
      // between them: it leads with their herald, like every other
      // birth relation. The original is not an ancestor.
      facts . insert ( 0, BirthFact::new ( NodeRelation::Follows, side, None ) ); }}
  facts }

/// A flock folder member's birth facts: '(follows in 2)' where it stands
/// as a followee, '(follows out 2)' where it stands as a follower, both for
/// a mutual ('FlockFolderMemberRoles').
fn birth_facts_of_follow_roles (
  roles : &FlockFolderMemberRoles,
) -> Vec<BirthFact> {
  [ ( roles . as_followee, Side::In ), ( roles . as_follower, Side::Out ) ]
    . into_iter ()
    . filter ( |(stands, _)| *stands )
    . map ( |(_, side)| BirthFact::new ( NodeRelation::Follows, side, Some (2) ))
    . collect () }

/// The side of a node playing ROLE: the first role states the relationship
/// ("it RELATIONs N nodes"), so it is on the out side.
fn side_of_role (
  role : RelationRole,
) -> Side {
  if role . is_first_role () { Side::Out } else { Side::In } }

/// A partner-folder member's birth facts. The folder's recorder is the
/// member's grandparent; the compound partner folders sit one or two
/// levels deeper under the hider. (The table of birth facts is in
/// docs/api-and-formats.org.)
fn birth_facts_for_folder (
  tree          : &Tree<Viewnode>,
  folder        : &Folder,
  folder_treeid : NodeId,
) -> Vec<BirthFact> {
  match folder {
    // A flock folder's member's facts are those of its roles
    // ('birth_facts'); one standing in neither has none.
    Folder::Follows => Vec::new (),
    Folder::Hider | Folder::Hidden
    | Folder::Container | Folder::Mentioner
    | Folder::AcquiredBy | Folder::Acquired =>
      match folder . relation_member_role () {
        Some (role) => vec![ BirthFact::new (
          role . relation, side_of_role (role), Some (2) ) ],
        None => Vec::new (), },
    // In
    //   note > flockFolder > member
    //     > integratedElsewhereFolder > member of it
    // the member as such (generation 2) contains it; whatever else
    // contains it is no ancestor.
    Folder::IntegratedElsewhere => vec! [ BirthFact::new (
      NodeRelation::Contains, Side::In, Some (2) ) ],
    // The other compound partner folders. In
    //   note > flockFolder > member
    //     > hiddenInFollowPartnerFolder > member of it
    // the note (generation 4) hides it, and the member as such
    // (generation 2) contains it; in
    //   note > flockFolder > follower
    //     > hiddenByFollowerFolder > member of it
    // the follower (generation 2) hides it, and the note (generation 4)
    // contains it. In
    //   note > flockFolder
    //     > hiddenOutsideOfFollowPartnersFolder > member of it
    // and in
    //   note > mirroredContentFolder
    //     > hiddenMirroredContentFolder > member of it
    // the note (generation 3) hides it.
    Folder::HiddenInFollowPartner | Folder::HiddenByFollower
      | Folder::HiddenOutsideOfFollowPartners
      | Folder::HiddenMirroredContent => {
      let Some (parties) : Option<CompoundFolderParties> =
        compound_folder_parties (tree, folder_treeid)
        else { return Vec::new (); }; // unsayable, so entombstoned
      once ( BirthFact::new (
          NodeRelation::Hides, Side::In,
          generation_above_a_member (tree, folder_treeid, parties . hider) ))
        . chain ( parties . container . map ( |container| BirthFact::new (
            NodeRelation::Contains, Side::In,
            generation_above_a_member (tree, folder_treeid, container) )) )
        . collect () },
    // Mirrored content, novel or kept elsewhere: no ancestor in the
    // view relates to it (the note above contains none of what the
    // folder of what you keep elsewhere lists).
    Folder::MirroredContent | Folder::IntegratedMirroredContent => Vec::new (),
    // 'ParentKind::Folder' holds partner folders only.
    Folder::Alias | Folder::ID | Folder::Flags { .. } => Vec::new (),
    // What an illegal section contains is no relationship of the node's.
    Folder::IllegalEdit { .. } => Vec::new (), } }
