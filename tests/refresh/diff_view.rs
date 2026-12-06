// The diff view: the goal also holds what HEAD alone warrants (a ghost
// for a node HEAD has and the worktree lacks, under the parent that
// contained it at HEAD; a ghost warrant, 'ByHead', on what HEAD alone
// relates to its parent); a ghost, a pending change, stays until it is
// restored or committed, and becomes an occurrence again, in place, when
// its node is back; change viewnodes are recomputed in place.

use super::*;
use crate::consts::UNREACHABLE_ECHOED_TITLE;
use crate::types::nodes::complete::EchoedFields;
use crate::types::viewnode::diff::{Existence, NodeChange};
use indoc::formatdoc;

fn diff_run_asserting_fixpoint (
  text     : &str,
  straddle : &GraphStraddle,
) -> Run {
  let processed_store : ProcessedStore = ProcessedStore::default ();
  run_asserting_fixpoint_in ( text, &straddle . after, &unrestricted (),
           RefreshMode::DiffView { straddle,
                                   buffer_kind : DiffViewBufferKind::AllChanges,
                                   processed_store : &processed_store },
           100 ) }

#[test]
fn an_occurrence_whose_node_head_has_and_the_worktree_lacks_becomes_its_ghost () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["c", "d"]), .. node ("p") },
       node ("c"), node ("d") ],
    &[ Graphnode { contains : ids (&["c"]), .. node ("p") },
       node ("c") ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    ** (skg (vnid dd) node (gnid d) (skgRepos (nodeRepo main))) d
    ", occurrence_metadata ("p", ""), occurrence_metadata ("c", "writeProtected") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  changesetMarker content
  node c wp
  ghost d noClaim ᗣ",
    "p's list no longer names d, so its ghost claims nothing" );
  let d : NodeRef<Viewnode> = run . forest . roots () . next () . unwrap ()
    . children () . nth (2) . unwrap ();
  assert_eq! ( d . value () . viewnode_id, Some ( ViewnodeId ("dd" . into ()) ));
  assert_eq! ( d . value () . change_facts . change . node,
               Some (NodeChange::Existence (Existence::Removed)) );
  assert_eq! ( d . value () . change_facts . change . rel, Some (Existence::Removed) ); }

/// A dangling reference: the worktree deleted d but p still lists it.
/// The occurrence re-kinded to d's ghost keeps its claim, since the
/// list names it, so that a save keeps that list as it is.
#[test]
fn an_occurrence_re_kinded_to_a_ghost_claims_where_the_list_still_names_it () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["d"]), .. node ("p") }, node ("d") ],
    &[ Graphnode { contains : ids (&["d"]), .. node ("p") } ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} d
    ", occurrence_metadata ("p", ""), occurrence_metadata ("d", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  ghost d" );
  let d : NodeRef<Viewnode> =
    run . forest . roots () . next () . unwrap () . first_child () . unwrap ();
  let ViewnodeKind::Vognode (Vognode::Ghost (ghost)) = &d . value () . kind
    else { panic! ("d is no ghost: {:?}", d . value () . kind) };
  assert! ( ghost . claimsMembership );
  assert_eq! ( ghost . warrant, Warrant::ByGraph );
  assert! ( ! run . text . contains ("noClaim"), "{}", run . text ); }

#[test]
fn a_relationship_head_alone_has_is_drawn_with_a_ghost_warrant_and_no_claim () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["m"]), .. node ("p") }, node ("m") ],
    &[ node ("p"), node ("m") ] );
  let run : Run = diff_run_asserting_fixpoint (
    &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  assert_eq! ( run . outline (), "\
node p
  changesetMarker content
  node m noClaim ᗣ" );
  assert! ( run . text . contains ("ghostWarrant"), "{}", run . text ); }

/// x is in neither HEAD nor the worktree, and p's list does not name
/// it. Where a content view's refresh would make its occurrence vanish,
/// the diff view keeps the tombstone, with what stands under it.
#[test]
fn in_the_diff_view_an_occurrence_no_node_answers_to_stays_a_tombstone () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["c"]), .. node ("p") }, node ("c"), node ("k") ],
    &[ Graphnode { contains : ids (&["c"]), .. node ("p") }, node ("c"), node ("k") ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    ** {} x
    *** {} k
    ", occurrence_metadata ("p", ""), occurrence_metadata ("c", "writeProtected"),
       occurrence_metadata ("x", ""), occurrence_metadata ("k", "writeProtected") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  node c wp
  tombstone
    node k wp noClaim ⊥" ); }

#[test]
fn a_ghost_whose_node_is_back_becomes_an_occurrence_in_place () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["g"]), .. node ("p") }, node ("g") ],
    &[ Graphnode { contains : ids (&["g"]), .. node ("p") }, node ("g") ] );
  let input : String = formatdoc! ("
    * {} p
    ** (skg (vnid gg) ghost (gnid g) (skgRepos (nodeRepo main))) g
    ", occurrence_metadata ("p", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  node g wp" ); }

/// The ghost asked that its node be restored, and the node is back:
/// the occurrence it becomes has no slot for the request.
#[test]
fn a_restoreNode_request_on_a_ghost_whose_node_is_back_is_dropped () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["g"]), .. node ("p") }, node ("g") ],
    &[ Graphnode { contains : ids (&["g"]), .. node ("p") }, node ("g") ] );
  let input : String = formatdoc! ("
    * {} p
    ** (skg (vnid gg) ghost (gnid g) (skgRepos (nodeRepo main)) (editRequest restoreNode)) g
    ", occurrence_metadata ("p", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  node g wp" ); }

/// d, marked for deletion, was deleted since HEAD by another means:
/// its ghost carries no delete.
#[test]
fn a_delete_on_an_occurrence_that_becomes_a_ghost_is_dropped () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["d"]), .. node ("p") }, node ("d") ],
    &[ node ("p") ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} d
    ", occurrence_metadata ("p", ""),
       occurrence_metadata ("d", "(editRequest delete)") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  changesetMarker content
  ghost d noClaim ᗣ" );
  let d : NodeRef<Viewnode> = run . forest . roots () . next () . unwrap ()
    . children () . nth (1) . unwrap ();
  let ViewnodeKind::Vognode (Vognode::Ghost (ghost)) = &d . value () . kind
    else { panic! ("d is no ghost: {:?}", d . value () . kind) };
  assert! ( ! ghost . restoreNode_request ); }

#[test]
fn a_property_head_alone_has_is_a_member_with_a_ghost_warrant () {
  let alias = |texts : &[&str]| -> MSV<RelPartner<String>> {
    MSV::Specified ( rel_partners_at_relRepo (
      &SkgrepoName::from ("main"),
      texts . iter () . map ( |text| text . to_string () ) . collect () )) };
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { aliases : alias (&["a", "b"]), .. node ("p") } ],
    &[ Graphnode { aliases : alias (&["b"]), .. node ("p") } ] );
  let input : String = formatdoc! ("
    * {} p
    ** (skg aliasFolder)
    ", occurrence_metadata ("p", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  aliasFolder
    alias a noClaim ᗣ
    alias b" ); }

#[test]
fn change_viewnodes_are_kept_while_their_change_exists_and_entombstoned_when_gone () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { title : "old" . into (), contains : ids (&["c"]), .. node ("p") },
       node ("c") ],
    &[ Graphnode { contains : ids (&["c"]), .. node ("p") }, node ("c") ] );
  let input : String = formatdoc! ("
    * {} p
    ** (skg (vnid ot) (oldText title)) old
    ** (skg (changesetMarker content))
    ** {} c
    ", occurrence_metadata ("p", ""), occurrence_metadata ("c", "writeProtected") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  oldText
  node c wp",
    "the old text stays; the content marker, whose change is gone, goes" );
  let old_text : NodeRef<Viewnode> =
    run . forest . roots () . next () . unwrap () . first_child () . unwrap ();
  assert_eq! ( old_text . value () . viewnode_id, Some ( ViewnodeId ("ot" . into ()) )); }

/// The user wrote a note, n, under the old text of p's title, and
/// saved it; the title change is then committed, so the old text is
/// gone. Its tombstone keeps the note.
#[test]
fn a_gone_change_viewnodes_tombstone_keeps_what_the_user_wrote_under_it () {
  let graph_nodes : Vec<Graphnode> = vec! [ node ("p"), node ("n") ];
  let straddle : GraphStraddle = straddle (&graph_nodes, &graph_nodes);
  let input : String = formatdoc! ("
    * {} p
    ** (skg (vnid ot) (oldText title)) old
    *** {} n
    ", occurrence_metadata ("p", ""), occurrence_metadata ("n", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  tombstone
    node n noClaim ⊥" ); }

#[test]
fn a_missing_change_viewnode_is_drawn () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { title : "old" . into (), body : Some ("was\n" . into ()),
                   .. node ("p") } ],
    &[ Graphnode { body : Some ("is\n" . into ()), .. node ("p") } ] );
  let run : Run = diff_run_asserting_fixpoint (
    &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  assert_eq! ( run . outline (), "\
node p
  oldText
    bodyDiff" ); }

/// What a content view adds unasked, the diff view does not: s's
/// followed-and-followers folder, though an editable-view request extends s, and
/// the folder of what s hides in e, though e is an editable followee
/// as such. (The content view's followed-and-followers folders hold every mirror, u in
/// s's and s in u's, each an indirect member: both follower e.)
#[test]
fn the_diff_view_adds_no_default_folders () {
  let graph_nodes : Vec<Graphnode> = vec! [
    Graphnode { follows : msv_ids (&["e"]),
                hides : msv_ids (&["h"]), .. node ("s") },
    Graphnode { contains : ids (&["h"]), .. node ("e") },
    node ("h"),
    Graphnode { follows : msv_ids (&["e"]), .. node ("u") }, ];
  let straddle : GraphStraddle = straddle (&graph_nodes, &graph_nodes);
  let input : String = formatdoc! ("
    * {} s
    ** (skg followsFolder)
    *** {} e
    * {} u
    ", occurrence_metadata ("s", ""), occurrence_metadata ("e", ""),
       occurrence_metadata ("u", "(viewRequests editableView)") );
  assert_eq! ( diff_run_asserting_fixpoint (&input, &straddle) . outline (), "\
node s
  followsFolder
    node e
node u" );
  assert_eq! ( run_asserting_fixpoint (&input, &graph (&graph_nodes)) . outline (), "\
node s
  followsFolder
    node e
      hiddenInFollowPartnerFolder
        node h wp noClaim folded
          node e wp noClaim
    node u wp noClaim
node u
  followsFolder
    node e wp
    node s wp noClaim",
    "a content view adds both" ); }

/// s follows e (theirs), which contains a and b; y (owned) keeps a. The
/// diff view draws no folder of what the user keeps elsewhere, so e
/// shows a and b as its content there, and counts both; a content
/// view sets a aside in that folder, and counts b alone.
#[test]
fn in_the_diff_view_a_member_counts_what_it_draws_kept_elsewhere_included () {
  let graph_nodes : Vec<Graphnode> = vec! [
    Graphnode { follows : msv_ids (&["e"]), .. node ("s") },
    Graphnode { contains : ids (&["a", "b"]), .. node_in ("theirs", "e") },
    node_in ("theirs", "a"),
    node_in ("theirs", "b"),
    Graphnode { contains : ids (&["a"]), .. node ("y") }, ];
  let straddle : GraphStraddle = straddle (&graph_nodes, &graph_nodes);
  let input : String = formatdoc! ("
    * {} s
    ** (skg followsFolder)
    *** {} e
    ", occurrence_metadata ("s", ""), occurrence_metadata_in ("theirs", "e") );
  let in_the_diff_view : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( in_the_diff_view . outline (), "\
node s
  followsFolder
    node e
      node a wp
      node b wp" );
  let e_line : &str = in_the_diff_view . text . lines ()
    . find ( |line| line . contains ("(gnid e)") ) . unwrap ();
  assert! ( e_line . contains ("(unintegrated 2)"), "{}", in_the_diff_view . text );
  let in_a_content_view : Run = run_asserting_fixpoint (&input, &graph (&graph_nodes));
  let e_line : &str = in_a_content_view . text . lines ()
    . find ( |line| line . contains ("(gnid e)") ) . unwrap ();
  assert! ( e_line . contains ("(unintegrated 1)")
            && in_a_content_view . text . contains ("integratedElsewhereFolder"),
            "{}", in_a_content_view . text ); }

#[test]
fn the_diff_view_substitutes_nothing () {
  let graph_nodes : Vec<Graphnode> = vec! [
    Graphnode { contains : ids (&["n"]), .. node ("p") },
    node ("n"),
    Graphnode { follows : msv_ids (&["n"]), .. node ("o") }, ];
  let straddle : GraphStraddle = straddle (&graph_nodes, &graph_nodes);
  let run : Run = diff_run_asserting_fixpoint (
    &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  assert_eq! ( run . outline (), "\
node p
  node n wp" ); }

#[test]
fn a_ghost_where_content_stands_holds_its_old_content () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["d"]), .. node ("p") },
       Graphnode { contains : ids (&["d1"]), .. node ("d") },
       node ("d1") ],
    &[ node ("p"), node ("d1") ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} d
    ", occurrence_metadata ("p", ""), occurrence_metadata ("d", "writeProtected") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  changesetMarker content
  ghost d noClaim ᗣ
    node d1 noClaim ᗣ",
    "d1, which lost its container, is in U, so it is editable; the \
     container it lost, d, stands above it, so it has no containers folder" ); }

#[test]
fn a_deleted_node_that_its_parent_listed_by_an_extra_id_becomes_its_ghost () {
  // As 're_kind.rs' has it in a content view; here HEAD knows that x
  // was n's extra ID.
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["x"]), .. node ("p") },
       Graphnode { extra_ids : vec! [ ID::from ("x") ], .. node ("n") } ],
    &[ Graphnode { contains : ids (&["x"]), .. node ("p") } ] );
  let input : String = formatdoc! ("
    * {} p
    ** (skg (vnid nn) node (gnid n) (skgRepos (nodeRepo main))) n
    ", occurrence_metadata ("p", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  changesetMarker content
  ghost n noClaim ᗣ",
    "n's occurrence is its ghost, where it stood, and by the ID rule \
     the worktree's x, which HEAD resolves to n, is that ghost too" ); }

/// HEAD has a (containing c) and b apart, r1 containing a and r2
/// containing b; the worktree has the nodeMerge, a holding b as an
/// extra ID and r2 containing a. The buffer holds an editable root of
/// each, b's first. HEAD had b as a node of its own, so the ID rule
/// makes b's root the ghost of b, and the pass before the walk gives
/// it none of a's editability: a's root, the acquirer, stays
/// editable.
#[test]
fn the_acquirer_keeps_its_editable_occurrence_beside_the_ghost_of_the_acquiree () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["c"]), .. node ("a") },
       node ("b"), node ("c"),
       Graphnode { contains : ids (&["a"]), .. node ("r1") },
       Graphnode { contains : ids (&["b"]), .. node ("r2") } ],
    &[ Graphnode { extra_ids : vec! [ ID::from ("b") ],
                   contains  : ids (&["c"]), .. node ("a") },
       node ("c"),
       Graphnode { contains : ids (&["a"]), .. node ("r1") },
       Graphnode { contains : ids (&["a"]), .. node ("r2") } ] );
  let processed_store : ProcessedStore = ProcessedStore::default ();
  let input : String = formatdoc! ("
    * {} b
    * {} a
    ", occurrence_metadata ("b", ""), occurrence_metadata ("a", "") );
  let run : Run = run_as_written_asserting_fixpoint_in (
    &input, &straddle . after,
    RefreshMode::DiffView { straddle        : &straddle,
                            buffer_kind     : DiffViewBufferKind::AllChanges,
                            processed_store : &processed_store } );
  assert_eq! ( run . outline (), "\
ghost b noClaim
  acquiredByFolder
    node a wp noClaim
node a
  acquiredFolder
    ghost b noClaim ᗣ
  idFolder
    id a noClaim
    id b noClaim
  containerFolder
    node r1 wp noClaim
    node r2 wp noClaim
  node c wp" ); }

#[test]
fn a_buffer_of_many_changes_is_a_fixpoint () {
  // a acquired b by a nodeMerge; d was deleted; m left p's content;
  // p's title, aliases and flags changed; q's relationship to p moved
  // to another skgrepo; new joined p's content.
  let alias = |texts : &[&str]| -> MSV<RelPartner<String>> {
    MSV::Specified ( rel_partners_at_relRepo (
      &SkgrepoName::from ("main"),
      texts . iter () . map ( |text| text . to_string () ) . collect () )) };
  let private_q : Vec<RelPartner<ID>> = vec! [
    RelPartner::at_relRepo ( SkgrepoName::from ("private"), ID::from ("q") ) ];
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { title    : "old p" . into (),
                   contains : ids (&["b", "d", "m", "q"]),
                   aliases  : alias (&["one"]), .. node ("p") },
       node ("a"), node ("b"),
       Graphnode { contains : ids (&["d1"]), .. node ("d") },
       node ("d1"), node ("m"), node ("q"),
       Graphnode { contains : ids (&["p"]), .. node ("top") } ],
    &[ Graphnode { contains : [ ids (&["b", "new"]), private_q ] . concat (),
                   aliases  : alias (&["two"]),
                   flags    : vec! [ crate::types::nodes::complete::Flag::NoSearchMatching ],
                   .. node ("p") },
       Graphnode { extra_ids : vec! [ ID::from ("b") ], .. node ("a") },
       node ("d1"), node ("m"), node ("q"), node ("new"),
       Graphnode { contains : ids (&["p"]), .. node ("top") } ] );
  let input : String = formatdoc! ("
    * {} p
    ** (skg aliasFolder)
    ** {} b
    ** {} d
    ** {} m
    ** {} q
    ", occurrence_metadata ("p", "(viewRequests (folder containers) flags)"),
       occurrence_metadata ("b", ""), occurrence_metadata ("d", ""),
       occurrence_metadata ("m", ""), occurrence_metadata ("q", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  oldText
  containerFolder
    node top wp noClaim
  flagsFolder
    flag noSearchMatching
  changesetMarker content
  changesetMarker relRepo
  aliasFolder
    alias one noClaim ᗣ
    alias two
  ghost b noClaim ᗣ
    acquiredByFolder
      node a wp noClaim
  ghost d noClaim ᗣ
    node d1 noClaim ᗣ
  node m noClaim ᗣ
  node a
    acquiredFolder
      ghost b noClaim ᗣ
    idFolder
      id a noClaim
      id b noClaim
  node new
  node q
    relRepoMove" ); }

/// Refresh 'text' over 'straddle' under no skgrepo restriction, as
/// the diff view opens, then refresh the same forest under the
/// skgrepo restriction to 'main' alone, as a switch's rerender does,
/// and assert that its output is a fixpoint under that
/// skgrepo restriction. Returns the two runs' texts and the forest as
/// narrowed.
fn diff_view_narrowed_by_a_switch (
  text     : &str,
  straddle : &GraphStraddle,
) -> (String, String, ViewForest) {
  let config : SkgConfig = config ();
  let restriction : SkgrepoRestriction = main_only ();
  let processed_store : ProcessedStore = ProcessedStore::default ();
  let mode : RefreshMode = RefreshMode::DiffView {
    straddle, buffer_kind : DiffViewBufferKind::AllChanges,
    processed_store : &processed_store };
  let graph : &InRustGraph = &straddle . after;
  let mut forest : ViewForest = parse (text, IdResolution::ThroughGraph (graph));
  let mut steps : Vec<(String, String)> = refresh_across_switches (
    &mut forest, graph, &[ &unrestricted (), &restriction ], mode );
  let (narrowed, _) : (String, String) = steps . pop () . unwrap ();
  let (opened, _) : (String, String) = steps . pop () . unwrap ();
  let narrowed_truth : Truth = Truth { graph, config : &config,
                                       restriction : &restriction };
  if let Err (failure) = refresh_reaches_fixpoint (
    &narrowed, graph,
    |again, again_record| refresh_viewforest (
      again, again_record, &narrowed_truth, mode, 100, Perspective::RootHomes )) {
    panic! ( "the narrowed diff view is no fixpoint: {}", failure ); }
  (opened, narrowed, forest) }

/// p contained k, private, at HEAD; the worktree deleted k. Under
/// 'all' the diff view shows k's ghost, with its HEAD title; narrowed,
/// k is a restricted node, which is never a ghost: p's record of k is
/// visible, so k stands as a Restricted vognode, its title gone.
/// Widened again, it is k's ghost again.
#[test]
fn a_switch_makes_the_ghost_of_a_deleted_private_node_a_restricted_vognode () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["k", "c"]), .. node ("p") },
       Graphnode { title        : "k's secret title" . into (),
                   home_skgrepo : SkgrepoName::from ("private"),
                   .. node ("k") },
       node ("c") ],
    &[ Graphnode { contains : ids (&["c"]), .. node ("p") }, node ("c") ] );
  let (opened, narrowed, forest) : (String, String, ViewForest) =
    diff_view_narrowed_by_a_switch (
      &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  assert! ( opened . contains ("ghost (gnid k)")
            && opened . contains ("k's secret title"), "{}", opened );
  assert_eq! ( outline (&forest), "\
node p
  changesetMarker content
  restricted k noClaim ᗣ
  node c wp" );
  assert! ( ! narrowed . contains ("ghost")
            && ! narrowed . contains ("secret"), "{}", narrowed );
  let mut forest : ViewForest = forest;
  let processed_store : ProcessedStore = ProcessedStore::default ();
  let (widened, _) : (String, String) = refresh_across_switches (
    &mut forest, &straddle . after, &[ &unrestricted () ],
    RefreshMode::DiffView { straddle : &straddle,
                            buffer_kind : DiffViewBufferKind::AllChanges,
                            processed_store : &processed_store } )
    . remove (0);
  assert_eq! ( widened, opened ); }

/// The worktree added h, private, to the content of p and of k,
/// recording it in their files. Narrowed, h is a Restricted vognode
/// carrying the change of its relationship, and none of the change
/// viewnodes that would show its text. The partner folder drawn under
/// h, whose membership changed by k (p, above h, stands in no such
/// folder), stands under a Restricted vognode no more: as in a
/// content view, it is a tombstone, keeping k, which is no secret.
#[test]
fn a_switch_makes_a_private_member_with_a_visible_record_a_restricted_vognode_with_its_change () {
  let straddle : GraphStraddle = straddle (
    &[ node ("p"), node ("k"),
       Graphnode { title        : "h's old secret title" . into (),
                   home_skgrepo : SkgrepoName::from ("private"),
                   .. node ("h") } ],
    &[ Graphnode { contains : ids (&["h"]), .. node ("p") },
       Graphnode { contains : ids (&["h"]), .. node ("k") },
       Graphnode { title        : "h's secret title" . into (),
                   home_skgrepo : SkgrepoName::from ("private"),
                   .. node ("h") } ] );
  let (opened, narrowed, forest) : (String, String, ViewForest) =
    diff_view_narrowed_by_a_switch (
      &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  assert! ( opened . contains ("h's secret title")
            && opened . contains ("h's old secret title"),
            "under 'all' h shows, with its old title: {}", opened );
  assert_eq! ( outline (&forest), "\
node p
  changesetMarker content
  restricted h
    tombstone
      node k wp noClaim ⊥" );
  let h : NodeRef<Viewnode> = forest . roots () . next () . unwrap ()
    . children () . nth (1) . unwrap ();
  assert_eq! ( h . value () . change_facts . change . rel, Some (Existence::Added) );
  assert! ( narrowed . contains ("restricted (gnid h)")
            && narrowed . contains ("restricted (gnid h) (diff (rel added)")
            && ! narrowed . contains ("oldText")
            && ! narrowed . contains ("secret"), "{}", narrowed ); }

/// The worktree added c, public, to p's content, recording it in p's
/// private section. Under no skgrepo restriction the diff view shows
/// c with its change; narrowed, the record is restricted, so the goal
/// leaves c out ('partner_items'): nothing of the private
/// relationship shows, though c itself is public.
#[test]
fn a_switch_leaves_out_a_member_whose_record_is_private () {
  let straddle : GraphStraddle = straddle (
    &[ node ("p"), node ("c") ],
    &[ Graphnode { contains : rel_partners_at_relRepo (
                     &SkgrepoName::from ("private"), vec! [ ID::from ("c") ] ),
                   .. node ("p") },
       node ("c") ] );
  let (opened, narrowed, forest) : (String, String, ViewForest) =
    diff_view_narrowed_by_a_switch (
      &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  assert! ( opened . contains ("(gnid c)"), "unrestricted, c shows: {}", opened );
  assert! ( ! narrowed . contains ("(gnid c)"), "{}", narrowed );
  assert_eq! ( outline (&forest), "\
node p
  changesetMarker content",
    "c is left out; the changeset marker of p's content stays, though \
     the change it tells of is a restricted record's" ); }

//
// An echoing follower ('docs/diff-view.org', "text"): the
// diff view compares what the files hold, so it reports a following
// follow's text only where its file changed, and draws every text as it
// reads (through the follow chain) in the graph it belongs to.
//

/// 'node (pid)' following its first followee 'followee''s title and body:
/// in the graph, the unreachable-text placeholder and no body.
fn following (
  pid    : &str,
  followee : &str,
) -> Graphnode {
  Graphnode { title           : UNREACHABLE_ECHOED_TITLE . to_string (),
              echoed_fields : EchoedFields { title : true, body : true },
              follows          : msv_ids (&[followee]),
              .. node (pid) } }

/// The original n, with 'title' and 'body'.
fn original (
  title : &str,
  body  : &str,
) -> Graphnode {
  Graphnode { title : title . to_string (),
              body  : Some ( body . to_string () ),
              .. node ("n") } }

/// The lines of the headline in 'text' whose metadata holds 'atom', and
/// of its body, up to the next headline.
fn headline_and_body_holding (
  text : &str,
  atom : &str,
) -> Vec<String> {
  let mut lines : Vec<String> = Vec::new ();
  let mut in_it : bool = false;
  for line in text . lines () {
    if line . starts_with ('*') {
      if in_it { break; }
      in_it = line . contains (atom); }
    if in_it { lines . push ( line . to_string () ); }}
  assert! ( ! lines . is_empty (), "no headline holding {} in:\n{}", atom, text );
  lines }

/// HEAD holds n and its echoing follower f, both in p; the worktree
/// changed n's title and body only. The diff view reports n's old text,
/// and nothing on f, which shows n's new text.
#[test]
fn a_echoing_follow_whose_original_changed_shows_no_change () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["n", "f"]), .. node ("p") },
       original ("n at HEAD", "the body at HEAD\n"), following ("f", "n") ],
    &[ Graphnode { contains : ids (&["n", "f"]), .. node ("p") },
       original ("n now", "the body now\n"), following ("f", "n") ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} n
    ** {} f
    ", occurrence_metadata ("p", ""), occurrence_metadata ("n", ""),
       occurrence_metadata ("f", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  node n
    oldText
      bodyDiff
  node f" );
  assert_eq! ( headline_and_body_holding (&run . text, "(oldText titleAndBody)"),
               [ "*** (skg (vnid 0c) (oldText titleAndBody) (diff (leaves 1))) n at HEAD",
                 "the body at HEAD" ] );
  let f : Vec<String> = headline_and_body_holding (&run . text, "(gnid f)");
  assert! ( f [0] . ends_with (") n now") && ! f [0] . contains ("(diff "), "{}", run . text );
  assert_eq! ( f [1 ..], [ "the body now" . to_string () ] ); }

/// F's title and body made kept, while n changed too: f's old text is
/// what f read as at HEAD (n's text there), its body diff runs from
/// that to f's new body, and f shows its new text.
#[test]
fn a_echoed_field_made_kept_shows_what_head_read_as_its_old_text () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["f"]), .. node ("p") },
       original ("n at HEAD", "the body at HEAD\n"), following ("f", "n") ],
    &[ Graphnode { contains : ids (&["f"]), .. node ("p") },
       original ("n now", "the body now\n"),
       Graphnode { title : "f's own title" . to_string (),
                   body  : Some ( "f's own body\n" . to_string () ),
                   follows : msv_ids (&["n"]),
                   .. node ("f") } ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} f
    ", occurrence_metadata ("p", ""), occurrence_metadata ("f", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  node f
    oldText
      bodyDiff
    otherChanges",
    "what f follows changed in its file too ('OtherChange::OtherInGraph')" );
  let f : Vec<String> = headline_and_body_holding (&run . text, "(gnid f)");
  assert! ( f [0] . ends_with (") f's own title"), "{}", run . text );
  assert_eq! ( f [1 ..], [ "f's own body" . to_string () ] );
  assert_eq! ( headline_and_body_holding (&run . text, "(oldText titleAndBody)") [1 ..],
               [ "the body at HEAD" . to_string () ] );
  assert! ( headline_and_body_holding (&run . text, "(oldText titleAndBody)") [0]
            . ends_with (") n at HEAD"), "{}", run . text );
  assert_eq! ( headline_and_body_holding (&run . text, "bodyDiff") [1 ..],
               [ "-the body at HEAD" . to_string (), "+f's own body" . to_string () ] );
  assert! ( ! run . text . contains (UNREACHABLE_ECHOED_TITLE), "{}", run . text ); }

/// F's title, kept at HEAD, became followed: its old text is the title
/// it kept, and it shows n's.
#[test]
fn a_kept_field_made_echoed_shows_its_old_kept_text () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["f"]), .. node ("p") },
       original ("n's title", "n's body\n"),
       Graphnode { title           : "f's old title" . to_string (),
                   echoed_fields : EchoedFields { title : false, body : true },
                   follows          : msv_ids (&["n"]),
                   .. node ("f") } ],
    &[ Graphnode { contains : ids (&["f"]), .. node ("p") },
       original ("n's title", "n's body\n"), following ("f", "n") ] );
  let input : String = formatdoc! ("
    * {} p
    ** {} f
    ", occurrence_metadata ("p", ""), occurrence_metadata ("f", "") );
  let run : Run = diff_run_asserting_fixpoint (&input, &straddle);
  assert_eq! ( run . outline (), "\
node p
  node f
    oldText
    otherChanges" );
  assert! ( headline_and_body_holding (&run . text, "(oldText title)") [0]
            . ends_with (") f's old title"), "{}", run . text );
  assert! ( headline_and_body_holding (&run . text, "(gnid f)") [0]
            . ends_with (") n's title"), "{}", run . text ); }

/// The worktree deleted f, which followed n, private. Its ghost shows
/// what f read as at HEAD: n's title, with no skgrepo restriction;
/// narrowed to main, which keeps n out, the unreachable-text
/// placeholder, and n's title appears nowhere.
#[test]
fn the_ghost_of_a_echoing_follow_reads_as_head_read_it_under_the_restriction () {
  let n : Graphnode = Graphnode { home_skgrepo : SkgrepoName::from ("private"),
                                  .. original ("n's secret title", "n's secret body\n") };
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["f", "c"]), .. node ("p") },
       n . clone (), following ("f", "n"), node ("c") ],
    &[ Graphnode { contains : ids (&["c"]), .. node ("p") }, n, node ("c") ] );
  let (opened, narrowed, _) : (String, String, ViewForest) =
    diff_view_narrowed_by_a_switch (
      &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  let ghost : Vec<String> = headline_and_body_holding (&opened, "ghost (gnid f)");
  assert! ( ghost [0] . ends_with (") n's secret title"), "{}", opened );
  assert_eq! ( ghost [1 ..], [ "n's secret body" . to_string () ] );
  let ghost : Vec<String> = headline_and_body_holding (&narrowed, "ghost (gnid f)");
  assert! ( ghost [0] . ends_with ( &format! (") {}", UNREACHABLE_ECHOED_TITLE )),
            "{}", narrowed );
  assert! ( ! narrowed . contains ("secret"), "{}", narrowed ); }

/// p's content was reordered, f, an echoing follower of n, among it: the
/// order diff names f by the title it reads as.
#[test]
fn an_order_diff_names_a_echoing_follow_by_the_title_it_reads_as () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["f", "c"]), .. node ("p") },
       original ("n's title", "n's body\n"), following ("f", "n"), node ("c") ],
    &[ Graphnode { contains : ids (&["c", "f"]), .. node ("p") },
       original ("n's title", "n's body\n"), following ("f", "n"), node ("c") ] );
  let run : Run = diff_run_asserting_fixpoint (
    &format! ("* {} p\n", occurrence_metadata ("p", "")), &straddle );
  let other_changes : Vec<String> =
    headline_and_body_holding (&run . text, "(otherChanges");
  assert_eq! ( other_changes [1 ..],
               [ "The order of its content (- at HEAD, + now):", "+c", " n's title", "-c" ] );
  assert! ( ! run . text . contains (UNREACHABLE_ECHOED_TITLE), "{}", run . text ); }
