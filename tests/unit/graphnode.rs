use super::{
  Flag, Graphnode, empty_graphnode,
  flag_is_true, set_flag, strip_trailing_whitespace_from_body};
use crate::types::misc::ID;

fn node_with_gnids (
  pid : &str,
  extra_ids : &[&str],
) -> Graphnode {
  let mut node : Graphnode = empty_graphnode ();
  node . pid = ID::from (pid);
  node . extra_ids = extra_ids . iter ()
    . map ( |gnid| ID::from (*gnid) )
    . collect ();
  node
}

#[test]
fn normalize_ids_treats_the_pid_as_first_and_keeps_first_extra_order () {
  let mut node : Graphnode =
    node_with_gnids ("P", &["B", "P", "A", "B", "C", "A"]);
  node . normalize_gnids ();
  assert_eq! (
    node . extra_ids,
    vec![ID::from ("B"), ID::from ("A"), ID::from ("C")]);
}

#[test]
fn normalize_gnids_is_idempotent () {
  let mut node : Graphnode =
    node_with_gnids ("P", &["A", "A", "P", "B"]);
  node . normalize_gnids ();
  let once : Vec<ID> = node . extra_ids . clone ();
  node . normalize_gnids ();
  assert_eq! (node . extra_ids, once);
}

#[test]
fn normalize_gnids_leaves_an_already_normal_list_alone () {
  let mut node : Graphnode =
    node_with_gnids ("P", &["A", "B", "C"]);
  let before : Vec<ID> = node . extra_ids . clone ();
  node . normalize_gnids ();
  assert_eq! (node . extra_ids, before);
}

#[test]
fn flag_registry_has_stable_public_names_and_order () {
  assert_eq! (
    Flag::ALL . map (Flag::wire_name),
    ["hadId", "wasOverloaded", "noSearchMatching"] );
  assert_eq! (
    Flag::ALL . map (Flag::herald_text),
    ["had ID before import",
     "was overloaded during org-roam import",
     "no search matching"] );
  for flag in Flag::ALL {
    assert_eq! (
      Flag::from_wire_name (flag . wire_name ()),
      Some (flag)); }
  assert_eq! (Flag::from_wire_name ("NoIndex"), None);
  assert! (! Flag::Had_ID_Before_Import . is_mutable ());
  assert! (! Flag::Was_Overloaded . is_mutable ());
  assert! (Flag::NoSearchMatching . is_mutable ());
}

#[test]
fn setting_one_flag_preserves_the_others_and_repairs_duplicates () {
  let mut misc : Vec<Flag> = vec! [
    Flag::Was_Overloaded,
    Flag::NoSearchMatching,
    Flag::Had_ID_Before_Import,
    Flag::NoSearchMatching,
  ];
  set_flag (
    &mut misc, Flag::NoSearchMatching, false );
  assert_eq! (misc, vec! [
    Flag::Was_Overloaded,
    Flag::Had_ID_Before_Import]);
  assert! (! flag_is_true (
    &misc, Flag::NoSearchMatching ));

  set_flag (
    &mut misc, Flag::NoSearchMatching, true );
  set_flag (
    &mut misc, Flag::NoSearchMatching, true );
  assert_eq! (misc, vec! [
    Flag::Was_Overloaded,
    Flag::Had_ID_Before_Import,
    Flag::NoSearchMatching]);
}

#[test]
fn no_search_matching_has_the_exact_persisted_yaml_spelling () {
  assert_eq! (yaml_serde::to_string (&Flag::NoSearchMatching)
              . unwrap (), "NoSearchMatching\n");
  assert_eq! (yaml_serde::from_str::<Flag> ("NoSearchMatching")
              . unwrap (), Flag::NoSearchMatching);
}

#[test]
fn strip_preserves_interior_structure_and_trims_the_tail () {
  assert_eq! ( strip_trailing_whitespace_from_body ("a  \nb\t\r\n\n c"),
               "a\nb\n\n c" );
  assert_eq! ( // a final newline is trimmed (the canonical on-disk
               // block scalar cannot carry one)
    strip_trailing_whitespace_from_body ("x \n"), "x" );
  assert_eq! ( // trailing blank lines are trimmed, interior ones kept
    strip_trailing_whitespace_from_body ("x\n\ny\n\n \n"), "x\n\ny" );
  assert_eq! ( // already-clean text is a fixed point
    strip_trailing_whitespace_from_body ("x\ny"), "x\ny" );
  assert_eq! ( // a whitespace-only body strips to nothing
    strip_trailing_whitespace_from_body ("   "), "" ); }
