// The containerward chain ('server/refresh/chain.rs'): each chain node
// is what the ID rule makes of its gnid under its parent's chain goal,
// built as the refresh builds that kind. Under a member of a flock
// folder a content view draws it in a containers folder, folded, and
// under a repeat nothing; the diff view hangs it directly.

use super::*;
use crate::refresh::chain::draw_containerward_chain;
use crate::refresh::goal::{Goal, chain_goal};
use crate::refresh::id_rule::{IdRuleAnswer, WhereTheHeadlineStands, id_rule};
use crate::types::tree::forest::stands_in_containerward_chain;
use indoc::formatdoc;

/// m, in 'main', is contained by a. a's containers are top, h and s.
/// h is private, and records its containment of a in 'main' (a visible
/// record of a restricted node); hc contains h. s is in 'main' and
/// records its containment of a in 'private' (a restricted record).
fn m_and_its_chain () -> InRustGraph {
  let in_private = |pids : &[&str]| -> Vec<RelPartner<ID>> {
    rel_partners_at_relRepo (
      &SkgrepoName::from ("private"),
      pids . iter () . map ( |pid| ID::from (*pid) ) . collect () ) };
  graph (&[
    node ("m"),
    Graphnode { contains : ids (&["m"]), .. node ("a") },
    Graphnode { contains : ids (&["a"]), .. node ("top") },
    Graphnode { home_skgrepo : SkgrepoName::from ("private"),
                title        : "h's secret title" . to_string (),
                contains     : ids (&["a"]), .. node ("h") },
    Graphnode { contains : ids (&["h"]), .. node ("hc") },
    Graphnode { contains : in_private (&["a"]), .. node ("s") } ]) }

#[test]
fn a_chain_node_is_what_the_id_rule_answers () {
  let graph : InRustGraph = m_and_its_chain ();
  let restriction : SkgrepoRestriction = main_only ();
  let input : String = formatdoc! ("
    * {} m
    ** (skg containerFolder)
    ", occurrence_metadata ("m", "") );
  let run : Run = run_asserting_fixpoint_in (
    &input, &graph, &restriction, RefreshMode::ContentView, 100 );
  assert_eq! ( run . outline (), "\
node m
  containerFolder
    node a wp noClaim
      restricted h noClaim
      node top wp noClaim",
    "a's chain shows top, and h as a restricted headline, where it \
     stops; s, whose record is restricted, is not drawn" );
  for secret in [ "secret title", "(gnid hc)", "(gnid s)" ] {
    assert! ( ! run . text . contains (secret), "{}: {}", secret, run . text ); }
  let config : SkgConfig = config ();
  let truth : Truth = Truth { graph : &graph, config : &config,
                              restriction : &restriction };
  let walk : Walk = Walk::new (&truth, RefreshMode::ContentView, 0, Perspective::RootHomes);
  let mut chain_nodes : usize = 0;
  for node in run . forest . nodes () . filter ( |node| stands_in_containerward_chain (*node, false) ) {
    chain_nodes += 1;
    let parent_pid : ID = node . parent () . unwrap () . value () . occurrence_gnid ()
      . expect ("a chain node stands under an occurrence") . clone ();
    let goal : Goal = chain_goal (&parent_pid, &walk);
    let ViewnodeKind::Vognode (vognode) = &node . value () . kind
      else { panic! ("a chain node is a vognode") };
    assert! ( ! vognode . claims (), "{:?} claims nothing", vognode );
    match ( id_rule (vognode . gnid (), WhereTheHeadlineStands::Under (&goal), &walk), vognode ) {
      ( IdRuleAnswer::Occurrence (pid), Vognode::Occurrence (occurrence) ) =>
        assert! ( occurrence . gnid == pid && occurrence . is_writeProtected () ),
      ( IdRuleAnswer::GnidOnly (kind), Vognode::GnidOnly (gnid_only) ) =>
        assert_eq! ( gnid_only . kind, kind ),
      ( answer, vognode ) =>
        panic! ( "the ID rule answers {:?} for {:?}", answer, vognode ), }}
  assert_eq! ( chain_nodes, 2 ); }

/// The chain drawn outside a refresh, under an editable occurrence,
/// is drawn alike: write-protected and claiming nothing, though its
/// parent reads claims.
#[test]
fn a_chain_under_an_editable_occurrence_claims_nothing () {
  let graph : InRustGraph = m_and_its_chain ();
  let restriction : SkgrepoRestriction = main_only ();
  let input : String = formatdoc! ("
    * {} m
    ", occurrence_metadata ("m", "") );
  let mut forest : ViewForest = parse (&input, IdResolution::ThroughGraph (&graph));
  let config : SkgConfig = config ();
  let truth : Truth = Truth { graph : &graph, config : &config,
                              restriction : &restriction };
  let mut walk : Walk = Walk::new (&truth, RefreshMode::ContentView, 0, Perspective::RootHomes);
  let m : NodeId = forest . roots () . next () . unwrap () . id ();
  draw_containerward_chain ( forest . as_internal_tree_mut (), m, &mut walk ) . unwrap ();
  assert_eq! ( outline (&forest), "\
node m
  node a wp noClaim
    restricted h noClaim
    node top wp noClaim" ); }

/// p contains n, e and f; q contains e and f; top contains q. n follows
/// e, and f follows n.
fn n_and_its_follow_partners () -> InRustGraph {
  graph (&[
    Graphnode { contains : ids (&["n", "e", "f"]), .. node ("p") },
    Graphnode { contains : ids (&["e", "f"]), .. node ("q") },
    Graphnode { contains : ids (&["q"]), .. node ("top") },
    Graphnode { follows : msv_ids (&["e"]), .. node ("n") },
    node ("e"),
    Graphnode { follows : msv_ids (&["n"]), .. node ("f") }, ]) }

/// In a content view each mirror is drawn to a depth of one: a member
/// of the flock folder carries no chain, neither directly nor in a
/// containers folder, though q contains e and f: under e, the
/// followee (drawn editable), and under f, a follower claiming nothing
/// (editable too), nothing stands. Neither, a member as such, shows a
/// flock folder unasked. (p is write-protected, so its content does
/// not draw e or f, whose occurrences there would hold their nodes'
/// editability.)
#[test]
fn a_flock_folder_member_carries_no_chain () {
  let input : String = formatdoc! ("
    * {} p
    ** {} n
    ", occurrence_metadata ("p", "writeProtected"),
       occurrence_metadata ("n", "(viewRequests editableView)") );
  let run : Run = run_asserting_fixpoint (&input, &n_and_its_follow_partners ());
  assert_eq! ( run . outline (), "\
node p wp
  node n noClaim
    flockFolder
      node e
      node f noClaim" ); }

/// Each mirror is drawn to a depth of one: e, the followee as such,
/// drawn editable, shows its content, e1, write-protected and carrying
/// no request, so e1's own content, e11, is not drawn, nor e1's flock
/// folder, though e1 has a follow partner.
#[test]
fn a_flock_folder_member_shows_its_content_write_protected () {
  let graph : InRustGraph = graph (&[
    Graphnode { follows : msv_ids (&["e"]), .. node ("n") },
    Graphnode { contains : ids (&["e1"]), .. node ("e") },
    Graphnode { contains : ids (&["e11"]), follows : msv_ids (&["x"]), .. node ("e1") },
    node ("e11"), node ("x"), ]);
  let input : String = formatdoc! ("
    * {} n
    ", occurrence_metadata ("n", "(viewRequests editableView)") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node n
  flockFolder
    node e
      node e1 wp" ); }

/// A repeat (an occurrence of a node another occurrence holds the
/// editability of) in the flock folder shows nothing, not even its
/// containers folder: e, a root of the view too. g, which n also
/// follows, is no repeat: it is drawn editable, and shows no
/// containers folder, each mirror being drawn to a depth of one (and
/// no flock folder: a member as such shows one only when asked).
#[test]
fn a_repeat_in_the_flock_folder_shows_nothing () {
  let graph : InRustGraph = graph (&[
    Graphnode { contains : ids (&["e", "g"]), .. node ("q") },
    Graphnode { follows : msv_ids (&["e", "g"]), .. node ("n") },
    node ("e"), node ("g"), ]);
  let input : String = formatdoc! ("
    * {} n
    * {} e
    ", occurrence_metadata ("n", "(viewRequests editableView)"),
       occurrence_metadata ("e", "") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node n
  flockFolder
    node e wp
    node g
node e" ); }

/// The diff view hangs the chain directly under a member of the flock
/// folder, as under every partner folder's member, and draws it
/// write-protected; a content view draws each mirror to a depth of
/// one, with no chain, and a followee as such editable, with no flock
/// folder of its own.
#[test]
fn the_diff_view_hangs_a_flock_folder_members_chain_directly () {
  let graph_nodes : Vec<Graphnode> = vec! [
    Graphnode { contains : ids (&["e"]), .. node ("q") },
    Graphnode { follows : msv_ids (&["e"]), .. node ("s") },
    node ("e"), ];
  let straddle : GraphStraddle = straddle (&graph_nodes, &graph_nodes);
  let processed_store : ProcessedStore = ProcessedStore::default ();
  let input : String = formatdoc! ("
    * {} s
    ** (skg flockFolder)
    ", occurrence_metadata ("s", "") );
  assert_eq! ( run_asserting_fixpoint_in (
    &input, &straddle . after, &unrestricted (),
    RefreshMode::DiffView { straddle        : &straddle,
                            buffer_kind     : DiffViewBufferKind::AllChanges,
                            processed_store : &processed_store },
    100 ) . outline (), "\
node s
  flockFolder
    node e wp
      node q wp noClaim" );
  assert_eq! ( run_asserting_fixpoint (&input, &graph (&graph_nodes)) . outline (), "\
node s
  flockFolder
    node e",
    "a content view puts the chain in a containers folder" ); }

/// n, in 'main', is contained by c, contained by top. c follows t, in
/// 'theirs', which u, in 'theirs' too, follows: c, t and u are mirrors,
/// across two skgrepos. tt contains t, and uu contains u.
fn n_whose_container_has_mirrors () -> InRustGraph {
  graph (&nodes_of_n_whose_container_has_mirrors ()) }

fn nodes_of_n_whose_container_has_mirrors () -> Vec<Graphnode> {
  vec! [
    node ("n"),
    Graphnode { contains : ids (&["n"]), follows : msv_ids (&["t"]), .. node ("c") },
    Graphnode { contains : ids (&["c"]), .. node ("top") },
    node_in ("theirs", "t"),
    Graphnode { follows : msv_ids (&["t"]), .. node_in ("theirs", "u") },
    Graphnode { contains : ids (&["t"]), .. node_in ("theirs", "tt") },
    Graphnode { contains : ids (&["u"]), .. node_in ("theirs", "uu") }, ] }

/// The chain passes through mirrors: c, n's container, holds its
/// flock folder, first, before its own containers; there t and u stand
/// write-protected, and carry no containers, each mirror being drawn
/// to a depth of one, as in every flock folder of a content view.
#[test]
fn a_chain_node_with_mirrors_holds_its_flock_folder () {
  let input : String = formatdoc! ("
    * {} n
    ** (skg containerFolder)
    ", occurrence_metadata ("n", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint (&input, &n_whose_container_has_mirrors ())
               . outline (), "\
node n wp
  containerFolder
    node c wp noClaim
      flockFolder
        node t wp noClaim
        node u wp noClaim
      node top wp noClaim" ); }

/// A class of mirrors is listed once in a view. With c's flock folder
/// already in the buffer (a root's, here), c in n's chain holds none.
#[test]
fn a_class_listed_elsewhere_in_the_view_is_not_listed_again () {
  let input : String = formatdoc! ("
    * {} c
    ** (skg flockFolder)
    * {} n
    ** (skg containerFolder)
    ", occurrence_metadata ("c", "writeProtected"),
       occurrence_metadata ("n", "writeProtected") );
  let run : Run = run_asserting_fixpoint (&input, &n_whose_container_has_mirrors ());
  assert! ( run . outline () . ends_with ( "\
node n wp
  containerFolder
    node c wp noClaim
      node top wp noClaim" ),
    "{}", run . outline () ); }

/// m is contained by a, a by b. b follows b2, which a2 contains, and a2
/// follows a: a cycle of containment and follows, which a chain through
/// mirrors would walk forever if it listed a class twice. Each mirror
/// is drawn to a depth of one, so b2, in b's flock folder, carries no
/// chain, and the walk ends there.
#[test]
fn a_cycle_through_mirrors_ends () {
  let graph : InRustGraph = graph (&[
    node ("m"),
    Graphnode { contains : ids (&["m"]), .. node ("a") },
    Graphnode { contains : ids (&["a"]), follows : msv_ids (&["b2"]), .. node ("b") },
    node ("b2"),
    Graphnode { contains : ids (&["b2"]), follows : msv_ids (&["a"]), .. node ("a2") }, ]);
  let input : String = formatdoc! ("
    * {} m
    ** (skg containerFolder)
    ", occurrence_metadata ("m", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node m wp
  containerFolder
    node a wp noClaim
      flockFolder
        node a2 wp noClaim
      node b wp noClaim
        flockFolder
          node b2 wp noClaim" ); }

/// A mirror the skgrepo restriction keeps out is not drawn, nor is a
/// flock folder for it: c's follower p is private, and records its follower
/// in 'private'. (A visible record of a restricted follower would draw it
/// as a restricted headline, titleless, as the chain draws any.)
#[test]
fn a_restricted_mirror_makes_no_flock_folder_in_the_chain () {
  let graph : InRustGraph = graph (&[
    node ("n"),
    Graphnode { contains : ids (&["n"]), .. node ("c") },
    Graphnode { title    : "p's secret title" . to_string (),
                follows   : MSV::Specified ( rel_partners_at_relRepo (
                  &SkgrepoName::from ("private"), vec! [ ID::from ("c") ] )),
                .. node_in ("private", "p") },
    Graphnode { contains : ids (&["p"]), .. node_in ("private", "pc") }, ]);
  let input : String = formatdoc! ("
    * {} n
    ** (skg containerFolder)
    ", occurrence_metadata ("n", "writeProtected") );
  let run : Run = run_asserting_fixpoint_in (
    &input, &graph, &main_only (), RefreshMode::ContentView, 100 );
  assert_eq! ( run . outline (), "\
node n wp
  containerFolder
    node c wp noClaim" );
  assert! ( ! run . text . contains ("secret"), "{}", run . text );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node n wp
  containerFolder
    node c wp noClaim
      flockFolder
        node p wp noClaim",
    "unrestricted, the private follower is listed" ); }

/// The diff view's chain does not pass through mirrors: c, n's
/// container, holds no flock folder there.
#[test]
fn the_diff_views_chain_lists_no_mirrors () {
  let graph_nodes : Vec<Graphnode> = nodes_of_n_whose_container_has_mirrors ();
  let straddle : GraphStraddle = straddle (&graph_nodes, &graph_nodes);
  let processed_store : ProcessedStore = ProcessedStore::default ();
  let input : String = formatdoc! ("
    * {} n
    ** (skg containerFolder)
    ", occurrence_metadata ("n", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint_in (
    &input, &straddle . after, &unrestricted (),
    RefreshMode::DiffView { straddle        : &straddle,
                            buffer_kind     : DiffViewBufferKind::AllChanges,
                            processed_store : &processed_store },
    100 ) . outline (), "\
node n wp
  containerFolder
    node c wp noClaim
      node top wp noClaim" ); }
