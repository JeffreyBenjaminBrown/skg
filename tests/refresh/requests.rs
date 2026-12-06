// Rung 8: requests. A view request on a child is fulfilled and
// dropped: 'editableView' makes it the node's editable occurrence and
// its content is drawn; 'writeProtectedView' and
// 'writeProtectedSubtreeView' write-protect it, alone or with its
// content subtree; 'flags' and '(folder REL)' add the folders, filled
// from their goals; 'follow' is the save's and stays. ('tombstone', on a
// ghost, is the diff view's: 'diff_view.rs'.) An edit request is
// carried through unchanged, unless the child's new kind has no slot
// for it: then it is dropped.

use super::*;
use crate::types::nodes::complete::Flag;
use crate::types::viewnode::{NodeEditRequest, Occurrence, ViewRequest};
use indoc::formatdoc;

/// p contains c and d; c contains c1; q contains p, and top contains q.
fn family () -> InRustGraph {
  graph (&[
    Graphnode { contains : ids (&["c", "d"]), .. node ("p") },
    Graphnode { contains : ids (&["c1"]), .. node ("c") },
    node ("c1"), node ("d"),
    Graphnode { contains : ids (&["p"]), .. node ("q") },
    Graphnode { contains : ids (&["q"]), .. node ("top") }, ]) }

/// The occurrence at 'path' (child indices from the first root).
fn occurrence_at<'a> (
  run  : &'a Run,
  path : &[usize],
) -> &'a Occurrence {
  let mut viewnode : NodeRef<Viewnode> = run . forest . roots () . next () . unwrap ();
  for index in path {
    viewnode = viewnode . children () . nth (*index) . unwrap (); }
  match &viewnode . value () . kind {
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) => occurrence,
    other => panic! ("no occurrence at {:?}: {:?}", path, other), }}

#[test]
fn editableView_moves_the_editable_occurrence_and_draws_its_content () {
  let input : String = formatdoc! ("
    * {} c
    * {} p
    ** {} c
    ** {} d
    ", occurrence_metadata ("c", ""), occurrence_metadata ("p", ""),
       occurrence_metadata ("c", "writeProtected (viewRequests editableView)"),
       occurrence_metadata ("d", "") );
  let run : Run = run_asserting_fixpoint (&input, &family ());
  assert_eq! ( run . outline (), "\
node c wp
node p
  node c
    node c1
  node d" ); }

/// A request on an occurrence whose content is shown write-protected
/// extends it: each child that claims membership becomes editable, as
/// a drawn occurrence would, and draws its own content.
#[test]
fn editableView_extends_content_shown_write_protected () {
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    ** {} d
    ", occurrence_metadata ("p", "(viewRequests editableView)"),
       occurrence_metadata ("c", "writeProtected"),
       occurrence_metadata ("d", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint (&input, &family ()) . outline (), "\
node p
  node c
    node c1
  node d" ); }

/// Within the budget: here it allows p's extension and c's, so d,
/// reached after it is spent, stays write-protected.
#[test]
fn editableView_extends_content_shown_write_protected_within_the_budget () {
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    ** {} d
    ", occurrence_metadata ("p", "(viewRequests editableView)"),
       occurrence_metadata ("c", "writeProtected"),
       occurrence_metadata ("d", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint_in ( &input, &family (), &unrestricted (), RefreshMode::ContentView, 2 )
               . outline (), "\
node p
  node c
    node c1 wp
  node d wp" ); }

/// Two siblings stand for c, the second asking to be c's editable
/// occurrence. The viewnode merge keeps the first, which takes the
/// second's editability and its request: c's content is drawn as c is
/// first extended.
#[test]
fn editableView_on_a_merged_sibling_passes_to_the_result () {
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    ** {} c
    ** {} d
    ", occurrence_metadata ("p", ""),
       occurrence_metadata ("c", "writeProtected"),
       occurrence_metadata ("c", "writeProtected (viewRequests editableView)"),
       occurrence_metadata ("d", "") );
  let run : Run = run_asserting_fixpoint (&input, &family ());
  assert_eq! ( run . outline (), "\
node p
  node c
    node c1
  node d" ); }

/// An occurrence the buffer already shows editable charges the budget
/// when its content is drawn, though the budget never write-protects
/// it: here p and c spend it, so d, drawn at p's visit, stays
/// write-protected at its own.
#[test]
fn an_occurrence_shown_editable_charges_the_budget () {
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    *** {} c1
    ", occurrence_metadata ("p", ""), occurrence_metadata ("c", ""),
       occurrence_metadata ("c1", "") );
  assert_eq! ( run_asserting_fixpoint_in ( &input, &family (), &unrestricted (), RefreshMode::ContentView, 2 )
               . outline (), "\
node p
  node c
    node c1
  node d wp" ); }

/// In the diff view every extension charges the budget, a node of U's
/// too, though the budget never refuses a node of U. p, whose body
/// changed, is U; a request on it passes to a and b, outside U. With
/// a budget of 2, p's extension leaves one for a; with 1, none.
#[test]
fn in_the_diff_view_a_node_of_u_charges_the_budget () {
  let straddle : GraphStraddle = straddle (
    &[ Graphnode { contains : ids (&["a", "b"]), body : Some ("old" . to_string ()),
                   .. node ("p") },
       node ("a"), node ("b") ],
    &[ Graphnode { contains : ids (&["a", "b"]), body : Some ("new" . to_string ()),
                   .. node ("p") },
       node ("a"), node ("b") ] );
  let input : String = format! (
    "* {} p\n", occurrence_metadata ("p", "(viewRequests editableView)") );
  let processed_store : ProcessedStore = ProcessedStore::default ();
  let mode : RefreshMode = RefreshMode::DiffView {
    straddle : &straddle, buffer_kind : DiffViewBufferKind::AllChanges,
    processed_store : &processed_store };
  let editable_members = |budget : usize| -> Vec<bool> {
    let run : Run = run_asserting_fixpoint_in (
      &input, &straddle . after, &unrestricted (), mode, budget );
    run . forest . roots () . next () . unwrap () . children ()
      . filter_map ( |child| match &child . value () . kind {
        ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
          Some ( ! occurrence . is_writeProtected () ),
        _ => None, } )
      . collect () };
  assert_eq! ( editable_members (2), vec! [ true, false ] );
  assert_eq! ( editable_members (1), vec! [ false, false ] ); }

#[test]
fn writeProtectedView_write_protects_the_occurrence_alone () {
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    *** {} c1
    ** {} d
    ", occurrence_metadata ("p", ""),
       occurrence_metadata ("c", "(viewRequests writeProtectedView)"),
       occurrence_metadata ("c1", ""), occurrence_metadata ("d", "") );
  assert_eq! ( run_asserting_fixpoint (&input, &family ()) . outline (), "\
node p
  node c wp
    node c1 noClaim
  node d" ); }

#[test]
fn writeProtectedSubtreeView_write_protects_the_content_subtree () {
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    *** {} c1
    ** {} d
    ", occurrence_metadata ("p", "(viewRequests writeProtectedSubtreeView)"),
       occurrence_metadata ("c", ""), occurrence_metadata ("c1", ""),
       occurrence_metadata ("d", "") );
  assert_eq! ( run_asserting_fixpoint (&input, &family ()) . outline (), "\
node p wp
  node c wp noClaim
    node c1 wp noClaim
  node d wp noClaim" ); }

#[test]
fn a_containers_request_adds_the_folder_with_each_members_chain () {
  let input : String = format! ( "* {} p\n",
    occurrence_metadata ("p", "(viewRequests (folder containers))") );
  let run : Run = run_asserting_fixpoint (&input, &family ());
  assert_eq! ( run . outline (), "\
node p
  containerFolder
    node q wp noClaim
      node top wp noClaim
  node c
    node c1
  node d" );
  assert! ( ! run . text . contains ("viewRequests"), "{}", run . text ); }

/// a and c contain b; g contains a and b. In g's view, b under a.
fn b_under_a_and_g () -> InRustGraph {
  graph (&[
    Graphnode { contains : ids (&["a", "b"]), .. node ("g") },
    Graphnode { contains : ids (&["b"]), .. node ("a") },
    Graphnode { contains : ids (&["b"]), .. node ("c") },
    node ("b"), ]) }

/// Jeff's example: under a, b's containers folder lists c, and not a,
/// which the view shows above b, nor g, which it shows above a.
#[test]
fn a_containers_folder_lists_no_view_ancestor () {
  let input : String = formatdoc! ("
    * {} g
    ** {} a
    *** {} b
    ", occurrence_metadata ("g", ""), occurrence_metadata ("a", ""),
       occurrence_metadata ("b", "(viewRequests (folder containers))") );
  assert_eq! ( run_asserting_fixpoint (&input, &b_under_a_and_g ()) . outline (), "\
node g
  node a
    node b
      containerFolder
        node c wp noClaim
  node b wp" ); }

/// A containers folder already holding view-ancestors loses them: a
/// and g vanish from b's folder, and c stays. Once no other container
/// is left, the folder goes too.
#[test]
fn a_view_ancestor_drawn_in_a_containers_folder_vanishes () {
  let folder_holding = |members : &[&str]| -> String {
    formatdoc! ("
      * {} g
      ** {} a
      *** {} b
      **** (skg containerFolder)
      {}", occurrence_metadata ("g", ""), occurrence_metadata ("a", ""),
           occurrence_metadata ("b", ""),
      members . iter ()
        . map ( |member| format! ( "***** {} {}\n",
                                   occurrence_metadata (member, "writeProtected"),
                                   member ))
        . collect::<String> () ) };
  assert_eq! ( run_asserting_fixpoint (
                 &folder_holding (&["a", "c", "g"]), &b_under_a_and_g ()) . outline (), "\
node g
  node a
    node b
      containerFolder
        node c wp noClaim
  node b wp" );
  let only_a : InRustGraph = graph (&[
    Graphnode { contains : ids (&["a"]), .. node ("g") },
    Graphnode { contains : ids (&["b"]), .. node ("a") },
    node ("b"), ]);
  assert_eq! ( run_asserting_fixpoint (
                 &folder_holding (&["a"]), &only_a ) . outline (), "\
node g
  node a
    node b" ); }

/// The followee e is drawn editable, as a followee as such under an
/// editable note is, and shows no followed-and-followers folder of its own: a member as
/// such shows one only when asked ('a_follows_request_on_a_member_draws_its_follows_folder').
#[test]
fn a_follows_request_adds_the_follows_folder () {
  let graph : InRustGraph = graph (&[
    Graphnode { follows : msv_ids (&["e"]),
                hides : msv_ids (&["o"]), .. node ("s") },
    node ("e"), node ("o"), ]);
  let input : String = format! ( "* {} s\n",
    occurrence_metadata ("s", "(viewRequests (folder follows))") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node s
  followsFolder
    node e
    hiddenOutsideOfFollowPartnersFolder
      node o wp folded" ); }

/// A member as such asked for its followed-and-followers folder ('(folder follows)',
/// C-c l f there) draws one: e, which s and f follow, shows both in it,
/// follower-only members in one skgrepo, so by pid (s write-protected,
/// a repeat of the root); f is in s's folder too, an indirect member.
#[test]
fn a_follows_request_on_a_member_draws_its_follows_folder () {
  let graph : InRustGraph = graph (&[
    Graphnode { follows : msv_ids (&["e"]), .. node ("s") },
    node ("e"),
    Graphnode { follows : msv_ids (&["e"]), .. node ("f") }, ]);
  let input : String = formatdoc! ("
    * {} s
    ** (skg followsFolder)
    *** {} e
    ", occurrence_metadata ("s", "(viewRequests (folder follows))"),
       occurrence_metadata ("e", "(viewRequests (folder follows))") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node s
  followsFolder
    node e
      followsFolder
        node f wp noClaim
        node s wp noClaim
    node f noClaim" ); }

#[test]
fn a_flags_request_adds_the_flags_folder_even_when_no_flag_is_true () {
  let graph : InRustGraph = graph (&[
    Graphnode { flags : vec! [ Flag::NoSearchMatching ], .. node ("p") },
    node ("r"), ]);
  let input : String = formatdoc! ("
    * {} p
    * {} r
    ", occurrence_metadata ("p", "(viewRequests flags)"),
       occurrence_metadata ("r", "(viewRequests flags)") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node p
  flagsFolder
    flag noSearchMatching
node r
  flagsFolder" ); }

#[test]
fn an_aliases_request_adds_the_alias_folder () {
  let graph : InRustGraph = graph (&[
    Graphnode { aliases : MSV::Specified ( rel_partners_at_relRepo (
                  &SkgrepoName::from ("main"), vec! [ "b" . to_string (), "a" . to_string () ] )),
                .. node ("p") } ]);
  let input : String = format! ( "* {} p\n",
    occurrence_metadata ("p", "(viewRequests (folder aliases))") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node p
  aliasFolder
    alias b
    alias a" ); }

#[test]
fn a_follow_request_stays_for_the_save () {
  let graph : InRustGraph = graph (&[ node ("p") ]);
  let input : String = format! ( "* {} p\n", occurrence_metadata ("p", "(viewRequests follow)") );
  let run : Run = run_asserting_fixpoint (&input, &graph);
  assert_eq! ( occurrence_at (&run, &[]) . view_requests,
               HashSet::from ([ ViewRequest::Follow ]) ); }

#[test]
fn an_edit_request_is_carried_through () {
  let graph : InRustGraph = graph (&[
    Graphnode { contains : ids (&["d"]), .. node ("p") }, node ("d") ]);
  let input : String = formatdoc! ("
    * {} p
    ** {} d
    ", occurrence_metadata ("p", ""),
       occurrence_metadata ("d", "(editRequest delete)") );
  let run : Run = run_asserting_fixpoint (&input, &graph);
  assert_eq! ( occurrence_at (&run, &[0]) . edit_request (),
               Some (&NodeEditRequest::Delete) ); }

#[test]
fn an_edit_request_the_new_kind_has_no_slot_for_is_dropped () {
  let graph : InRustGraph = graph (&[
    Graphnode { contains : ids (&["x"]), .. node ("p") } ]);
  let input : String = formatdoc! ("
    * {} p
    ** {} x
    ", occurrence_metadata ("p", ""),
       occurrence_metadata ("x", "(editRequest delete)") );
  let run : Run = run_asserting_fixpoint (&input, &graph);
  assert_eq! ( run . outline (), "\
node p
  unknown x" );
  let x : NodeRef<Viewnode> =
    run . forest . roots () . next () . unwrap () . first_child () . unwrap ();
  let ViewnodeKind::Vognode (Vognode::GnidOnly (unknown)) = &x . value () . kind
    else { panic! ("x is no unknown: {:?}", x . value () . kind) };
  assert_eq! ( unknown . relationshipEditRequest, None ); }

/// x is in no graph and p's list does not name it, so its occurrence
/// becomes a tombstone, which has no slot for a request; being
/// childless, the tombstone is pruned.
#[test]
fn an_edit_request_on_what_becomes_a_tombstone_is_dropped () {
  let graph : InRustGraph = graph (&[ node ("p") ]);
  let input : String = formatdoc! ("
    * {} p
    ** {} x
    ", occurrence_metadata ("p", ""),
       occurrence_metadata ("x", "(editRequest delete)") );
  let run : Run = run_asserting_fixpoint (&input, &graph);
  assert_eq! ( run . outline (), "node p" ); }

/// A subtree view request write-protects c, whose new state has no
/// slot for the delete it carried.
#[test]
fn an_edit_request_on_what_becomes_write_protected_is_dropped () {
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    ** {} d
    ", occurrence_metadata ("p", "(viewRequests writeProtectedSubtreeView)"),
       occurrence_metadata ("c", "(editRequest delete)"),
       occurrence_metadata ("d", "") );
  let run : Run = run_asserting_fixpoint (&input, &family ());
  assert_eq! ( run . outline (), "\
node p wp
  node c wp noClaim
  node d wp noClaim" );
  assert_eq! ( occurrence_at (&run, &[0]) . edit_request (), None ); }

#[test]
fn a_search_stub_of_write_protected_hits_draws_each_hits_containers () {
  let input : String = formatdoc! ("
    * {} p
    * {} c
    ", occurrence_metadata ("p", "writeProtected (viewRequests (folder containers))"),
       occurrence_metadata ("c", "writeProtected (viewRequests (folder containers))") );
  assert_eq! ( run_asserting_fixpoint (&input, &family ()) . outline (), "\
node p wp
  containerFolder
    node q wp noClaim
      node top wp noClaim
node c wp
  containerFolder
    node p wp noClaim
      node q wp noClaim
        node top wp noClaim" ); }

/// e, standing write-protected, stays so: only an editable-view
/// request on s extends what its followed-and-followers folder already holds.
#[test]
fn a_follows_request_completes_a_follows_folder_already_there () {
  let graph : InRustGraph = graph (&[
    Graphnode { follows : msv_ids (&["e"]),
                hides : msv_ids (&["o"]), .. node ("s") },
    node ("e"), node ("o"), ]);
  let input : String = formatdoc! ("
    * {} s
    ** (skg followsFolder)
    *** {} e
    ", occurrence_metadata ("s", "(viewRequests (folder follows))"),
       occurrence_metadata ("e", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node s
  followsFolder
    node e wp
    hiddenOutsideOfFollowPartnersFolder
      node o wp folded" ); }

/// s follows e and contains c, and hides o; e contains c, m and o; q
/// contains s. So e shows m, which s neither contains nor hides, and
/// o, which s hides.
fn s_follows_e () -> InRustGraph {
  graph (&s_follows_e_nodes ()) }

fn s_follows_e_nodes () -> Vec<Graphnode> {
  vec! [
    Graphnode { follows : msv_ids (&["e"]), contains : ids (&["c"]),
                hides : msv_ids (&["o"]), .. node ("s") },
    Graphnode { contains : ids (&["c", "m", "o"]), .. node ("e") },
    Graphnode { contains : ids (&["s"]), .. node ("q") },
    node ("c"), node ("m"), node ("o"), ] }

/// 'text' with 'request' among the view requests of the first
/// occurrence of 'pid' in 'main'.
fn with_request_on (
  text    : &str,
  pid     : &str,
  request : &str,
) -> String {
  let at : String = format! ("(gnid {}) (skgRepos (nodeRepo main))", pid);
  text . replacen ( &at, &format! ("{} (viewRequests {})", at, request), 1 ) }

/// '(folder mirroredContent)' on s, which holds no followed-and-followers folder, adds
/// its followed-and-followers folder and, right after it, the mirrored-content folder:
/// e, beside it, write-protected and bare; in the folder, first its
/// hidden subfolder, holding o, which e contains and s hides, then m,
/// which e shows. The request is dropped.
#[test]
fn a_mirroredContent_request_adds_the_follows_folder_and_the_folder_after_it () {
  let input : String = format! ( "* {} s\n",
    occurrence_metadata ("s", "(viewRequests (folder mirroredContent))") );
  let run : Run = run_asserting_fixpoint (&input, &s_follows_e ());
  assert_eq! ( run . outline (), "\
node s
  followsFolder
    node e wp
  mirroredContentFolder
    hiddenMirroredContentFolder
      node o wp folded
    node m wp
  node c" );
  assert! ( ! run . text . contains ("viewRequests"), "{}", run . text ); }

/// Where s's followed-and-followers folder stands, drawn as a fresh view draws it (e
/// editable, showing m, with its folders of what the user keeps
/// elsewhere and of what s hides in it), the request draws it afresh:
/// e is write-protected and bare, and what it showed stands in the
/// mirrored-content folder. The rest of the view keeps its viewnode
/// IDs.
#[test]
fn a_mirroredContent_request_draws_the_follows_folder_afresh () {
  let input : String = format! ( "* {} s\n",
    occurrence_metadata ("s", "(viewRequests (folder follows))") );
  let before : Run = run_asserting_fixpoint (&input, &s_follows_e ());
  assert_eq! ( before . outline (), "\
node s
  followsFolder
    node e
      integratedElsewhereFolder
        node c wp noClaim folded
      hiddenInFollowPartnerFolder
        node o wp noClaim folded
          node e wp noClaim
      node m
  node c" );
  let after : Run = run_asserting_fixpoint (
    &with_request_on (&before . text, "s", "(folder mirroredContent)"), &s_follows_e ());
  assert_eq! ( after . outline (),
               run_asserting_fixpoint (&input . replace ("follows", "mirroredContent"),
                                       &s_follows_e ()) . outline () );
  let c_line = |text : &str| -> String {
    text . lines () . find ( |line| line . contains ("(gnid c)") && line . starts_with ("** ") )
      . unwrap () . to_string () };
  assert_eq! ( c_line (&after . text), c_line (&before . text), "c is drawn as it was" ); }

/// Where the mirrored-content folder stands already, the request
/// leaves the followed-and-followers folder as it is: e, which the user made editable
/// there, stays so, showing its content, and the folder lacks what e
/// shows.
#[test]
fn a_mirroredContent_request_beside_the_folder_leaves_the_follows_folder_alone () {
  let input : String = format! ( "* {} s\n",
    occurrence_metadata ("s", "(viewRequests (folder mirroredContent))") );
  let drawn : Run = run_asserting_fixpoint (&input, &s_follows_e ());
  let e_editable : Run = run_asserting_fixpoint (
    &with_request_on (&drawn . text, "e", "editableView") . replacen (" writeProtected", "", 1),
    &s_follows_e ());
  let again : Run = run_asserting_fixpoint (
    &with_request_on (&e_editable . text, "s", "(folder mirroredContent)"), &s_follows_e ());
  assert_eq! ( again . outline (), e_editable . outline () );
  assert! ( again . outline () . starts_with ("\
node s
  followsFolder
    node e
"), "{}", again . outline () );
  assert! ( ! again . outline () . contains ("node m wp"), "{}", again . outline () ); }

/// Among the folders requested at once, the followed-and-followers folder stands after
/// the containers folder and before the hiding folders, and the
/// mirrored-content folder last among them all, right before s's
/// content; and where a followed-and-followers folder already stands after other
/// folders, the new folder stands right after it, not first.
#[test]
fn a_mirroredContent_request_places_the_folder_after_the_follows_folder () {
  let input : String = format! ( "* {} s\n",
    occurrence_metadata ( "s",
      "(viewRequests (folder hides) (folder mirroredContent) (folder containers))" ));
  assert_eq! ( run_asserting_fixpoint (&input, &s_follows_e ()) . outline (), "\
node s
  containerFolder
    node q wp noClaim
  followsFolder
    node e wp
  hiddenFolder
    node o wp noClaim
      node e wp noClaim
  mirroredContentFolder
    hiddenMirroredContentFolder
      node o wp folded
    node m wp
  node c" );
  let containers_then_follows : String = formatdoc! ("
    * {} s
    ** (skg containerFolder)
    ** (skg followsFolder)
    ** {} c
    ", occurrence_metadata ("s", "(viewRequests (folder mirroredContent))"),
       occurrence_metadata ("c", "") );
  assert_eq! ( run_asserting_fixpoint (&containers_then_follows, &s_follows_e ()) . outline (), "\
node s
  containerFolder
    node q wp noClaim
  followsFolder
    node e wp
  mirroredContentFolder
    hiddenMirroredContentFolder
      node o wp folded
    node m wp
  node c" ); }

/// The diff view draws no mirrored-content folder: it drops the
/// request, and draws for it no followed-and-followers folder either.
#[test]
fn in_the_diff_view_a_mirroredContent_request_draws_nothing () {
  let straddle : GraphStraddle = straddle (&s_follows_e_nodes (), &s_follows_e_nodes ());
  let processed_store : ProcessedStore = ProcessedStore::default ();
  let mode : RefreshMode = RefreshMode::DiffView {
    straddle : &straddle, buffer_kind : DiffViewBufferKind::AllChanges,
    processed_store : &processed_store };
  let plain : Run = run_asserting_fixpoint_in (
    &format! ( "* {} s\n", occurrence_metadata ("s", "") ),
    &straddle . after, &unrestricted (), mode, 100 );
  let requested : Run = run_asserting_fixpoint_in (
    &format! ( "* {} s\n",
               occurrence_metadata ("s", "(viewRequests (folder mirroredContent))") ),
    &straddle . after, &unrestricted (), mode, 100 );
  assert_eq! ( requested . outline (), plain . outline () );
  assert! ( ! requested . text . contains ("Folder"), "{}", requested . text );
  assert! ( ! requested . text . contains ("viewRequests"), "{}", requested . text ); }
