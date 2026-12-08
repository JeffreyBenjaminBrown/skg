use super::*;
use crate::test_utils::owned_skgrepos_config_in_order;
use crate::types::misc::{RelPartner, SkgrepoName, rel_partners_at_relRepo};
use crate::types::nodes::complete::{Flag, Graphnode, empty_graphnode};

fn node (
  pid      : &str,
  contains : &[&str],
) -> Graphnode {
  Graphnode {
    pid          : ID::from (pid),
    title        : format! ("title of {}", pid),
    home_skgrepo : SkgrepoName::from ("main"),
    contains     : rel_partners_at_relRepo (
      &SkgrepoName::from ("main"),
      contains . iter () . map ( |id| ID::from (*id) ) . collect () ),
    .. empty_graphnode () }}

fn graph () -> InRustGraph {
  let a : Graphnode = Graphnode {
    body    : Some ("see [[id:c][c]]" . to_string ()),
    flags   : vec! [Flag::NoSearchMatching],
    aliases : MSV::Specified ( vec! [ RelPartner::at_relRepo (
      SkgrepoName::from ("main"), "an alias" . to_string () ) ] ),
    extra_ids : vec! [ ID::from ("a-old") ],
    .. node ("a", &["b", "c"]) };
  InRustGraph::from_graphnodes ( &[ a, node ("b", &[]), node ("c", &["b"]) ] ) }

fn ask (
  questions : &str,
) -> String {
  let config : SkgConfig = owned_skgrepos_config_in_order (&["main"]);
  answer_questions ( &format! ("(ask {})", questions), &graph (), &config,
                     &SkgrepoRestriction::unrestricted (&config) ) }

use crate::types::misc::MSV;

#[test]
fn the_relations_are_answered_as_lists_of_nodes () {
  assert_eq! ( ask ( "(1 (content \"a\")) (2 (containers \"b\")) (3 (mentions \"a\")) \
                      (4 (mentioners \"c\")) (5 (follows \"a\"))" ),
               "(answers (1 (\"b\" \"c\")) (2 (\"a\" \"c\")) (3 (\"c\")) (4 (\"a\")) (5 ()))" ); }

#[test]
fn the_properties_are_answered () {
  assert_eq! ( ask ( "(1 (title \"a\")) (2 (skgrepo \"a\")) (3 (isMine \"a\")) \
                      (4 (hasBody \"a\")) (5 (hasBody \"b\")) (6 (aliases \"a\")) \
                      (7 (extraIds \"a\")) (8 (flags \"a\"))" ),
               "(answers (1 \"title of a\") (2 \"main\") (3 t) (4 t) (5 nil) \
                (6 (\"an alias\")) (7 (\"a-old\")) (8 (\"noSearchMatching\")))" ); }

#[test]
fn an_extra_id_asks_of_its_node () {
  assert_eq! ( ask ("(1 (content \"a-old\"))"), "(answers (1 (\"b\" \"c\")))" ); }

#[test]
fn an_absent_node_or_unknown_question_gets_nothing () {
  assert_eq! ( ask ("(1 (content \"zzz\")) (2 (title \"zzz\")) (3 (isMine \"zzz\")) (4 (frobs \"a\"))"),
               "(answers (1 ()) (2 \"\") (3 nil) (4 nil))" ); }
