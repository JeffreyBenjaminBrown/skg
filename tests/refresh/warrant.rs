// Rung 3: the goal and the warrant. Each child's warrant is set from
// its parent's goal: 'ByGraph' when the truth's part names it, 'No'
// otherwise (and in the diff view 'ByHead' when only HEAD's part
// does, which 'diff_view.rs' tests). Where the position implies no
// relationship, and at a root, a child is warranted.

use super::*;
use indoc::formatdoc;

#[test]
fn content_is_warranted_when_its_parent_lists_it () {
  let graph : InRustGraph = graph (&[
    Graphnode { contains : ids (&["c"]), .. node ("p") },
    node ("c"), node ("z"), ]);
  let input : String = formatdoc! ("
    * {} p
    ** {} c
    ** {} z
    ", occurrence_metadata ("p", ""), occurrence_metadata ("c", ""),
       occurrence_metadata ("z", "writeProtected noClaim") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node p
  node c
  node z wp noClaim ⊥" ); }

#[test]
fn a_folder_member_is_warranted_when_the_folders_relation_holds () {
  let graph : InRustGraph = graph (&[
    Graphnode { contains : ids (&["p"]), .. node ("q") },
    node ("p"), node ("z"), ]);
  let input : String = formatdoc! ("
    * {} p
    ** (skg containerFolder)
    *** {} q
    *** {} z
    ", occurrence_metadata ("p", ""), occurrence_metadata ("q", "writeProtected"),
       occurrence_metadata ("z", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node p
  containerFolder
    node q wp noClaim
    node z wp noClaim ⊥" ); }

#[test]
fn a_chain_node_is_warranted_when_it_contains_the_node_above () {
  let graph : InRustGraph = graph (&[
    Graphnode { contains : ids (&["q"]), .. node ("top") },
    Graphnode { contains : ids (&["p"]), .. node ("q") },
    node ("p"), node ("z"), ]);
  let input : String = formatdoc! ("
    * {} p
    ** (skg containerFolder)
    *** {} q
    **** {} top
    **** {} z
    ", occurrence_metadata ("p", ""), occurrence_metadata ("q", "writeProtected"),
       occurrence_metadata ("top", "writeProtected noClaim"),
       occurrence_metadata ("z", "writeProtected noClaim") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node p
  containerFolder
    node q wp noClaim
      node top wp noClaim
      node z wp noClaim ⊥",
    "the chain under a member already drawn is never reinstated, \
     and a node of it that does not contain the node above is unwarranted" ); }

#[test]
fn a_property_member_is_warranted_when_its_node_has_the_property () {
  let graph : InRustGraph = graph (&[
    Graphnode { aliases : MSV::Specified ( rel_partners_at_relRepo (
                  &SkgrepoName::from ("main"), vec! [ "a" . to_string () ] )),
                .. node ("p") } ]);
  let input : String = formatdoc! ("
    * {} p
    ** (skg aliasFolder)
    *** (skg alias) a
    *** (skg alias noClaim) b
    ", occurrence_metadata ("p", "") );
  let run : Run = run_asserting_fixpoint (&input, &graph);
  assert_eq! ( run . outline (), "\
node p
  aliasFolder
    alias a
    alias b noClaim ⊥" ); }

/// A tombstone has no goal, so a child under it carries no warrant
/// fact, but for an orphan graphnode, which no list contains: it is
/// unwarranted, as under a write-protected occurrence. c is an orphan;
/// d is contained by e. A root carries no warrant fact.
#[test]
fn under_a_tombstone_an_orphan_graphnode_alone_is_unwarranted () {
  let graph : InRustGraph = graph (&[
    node ("p"), node ("c"), node ("d"),
    Graphnode { contains : ids (&["d"]), .. node ("e") } ]);
  let input : String = formatdoc! ("
    * {} p
    ** (skg tombstone)
    *** {} c
    *** {} d
    ", occurrence_metadata ("p", ""), occurrence_metadata ("c", "writeProtected"),
       occurrence_metadata ("d", "writeProtected") );
  let run : Run = run_asserting_fixpoint (&input, &graph);
  assert_eq! ( run . outline (), "\
node p
  tombstone
    node c wp noClaim ⊥
    node d wp noClaim" );
  assert_eq! ( run . text . matches ("noWarrant") . count (), 1, "{}", run . text ); }

/// A followed-and-followers folder under a write-protected note, as under a search hit,
/// reads no claims, so the printer writes no 'noClaim' there. Read
/// back, its follower-only member f and its indirect member g claim;
/// they stay warranted, and the refresh of the refresh's output gives
/// it back. n follows e; f follows n; g follows e.
#[test]
fn a_follows_folder_under_a_write_protected_note_keeps_its_members_warranted () {
  let graph : InRustGraph = graph (&[
    Graphnode { follows : msv_ids (&["e"]), .. node ("n") },
    node ("e"),
    Graphnode { follows : msv_ids (&["n"]), .. node ("f") },
    Graphnode { follows : msv_ids (&["e"]), .. node ("g") }, ]);
  let input : String = formatdoc! ("
    * {} n
    ** (skg followsFolder)
    ", occurrence_metadata ("n", "writeProtected") );
  assert_eq! ( run_asserting_fixpoint (&input, &graph) . outline (), "\
node n wp
  followsFolder
    node e wp noClaim
    node f wp noClaim
    node g wp noClaim" ); }
