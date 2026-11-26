// cargo nextest run --test grouped_unit -E 'test(render_util::)'

use skg::assert_metadata_eq;
use skg::org_to_text::viewnode_to_text;
use skg::herald_tokens::RelationshipHeralds;
use skg::from_text::buffer_to_viewnodes::parse_metadata_sexp::parse_metadata_to_viewnodemd;
use skg::from_text::buffer_to_viewnodes::viewnode_metadata::{MetadataKind, ViewnodeMetadata};
use skg::types::misc::{ID, SkgrepoName};
use skg::types::nodes::complete::FollowedFields;
use skg::types::viewnode::{ Viewnode, ViewnodeKind, Vognode, Occurrence, Editability, ViewnodeStats, default_occurrence };
use skg::types::viewnode::{Warrant, viewnode_of};
use skg::types::viewnode::folder::Folder;

#[test]
fn test_viewnode_to_text_no_metadata () {
  let node : Viewnode = viewnode_of (ViewnodeKind::Vognode (Vognode::Occurrence (
      default_occurrence ( ID::from ("test"),
                         SkgrepoName::from ("main"),
                         "Test Title" . to_string() ))));
  let result : String =
    viewnode_to_text ( 1, &node )
    . expect ("Occurrence rendering never fails");
  assert_metadata_eq! ( result, "* (skg node (gnid test) (skgRepos (nodeRepo main))) Test Title\n" ); }

#[test]
fn test_viewnode_to_text_with_body () {
  let t : Occurrence = Occurrence {
    editability : Editability::Editable {
      body         : Some ( "Test body content" . to_string() ),
      edit_request : None },
    .. default_occurrence ( ID::from ("test"),
                          SkgrepoName::from ("main"),
                          "Test Title" . to_string() ) };
  let node : Viewnode = viewnode_of (ViewnodeKind::Vognode (Vognode::Occurrence (t)));
  let result : String =
    viewnode_to_text ( 2, &node )
    . expect ("Occurrence rendering never fails");
  assert_metadata_eq! ( result, "** (skg node (gnid test) (skgRepos (nodeRepo main))) Test Title\nTest body content\n" ); }

#[test]
fn test_viewnode_to_text_with_metadata () {
  let mut node = viewnode_of (ViewnodeKind::Folder (
      Folder::Alias));
  node . foldAndFocus . folded = true;
  let result : String =
    viewnode_to_text ( 1, &node )
    . expect ("AliasFolder rendering never fails");
  assert_metadata_eq! ( result, "* (skg folded aliasFolder)\n" ); }

#[test]
fn test_viewnode_to_text_with_gnid_metadata () {
  let t : Occurrence = Occurrence {
    editability : Editability::WriteProtected,
    .. default_occurrence ( ID::from ("test123"),
                          SkgrepoName::from ("main"),
                          "Test Title" . to_string() ) };
  let node : Viewnode = viewnode_of (ViewnodeKind::Vognode (Vognode::Occurrence (t)));
  let result : String =
    viewnode_to_text ( 3, &node )
    . expect ("Occurrence rendering never fails");
  assert_metadata_eq! ( result, "*** (skg node (gnid test123) (skgRepos (nodeRepo main)) writeProtected) Test Title\n" ); }

#[test]
fn skgrepo_name_with_whitespace_is_one_round_trippable_atom () {
  let skgrepo         : SkgrepoName = SkgrepoName::from ("Mr Cheese");
  let mut occurrence : Occurrence =
    default_occurrence (
      ID::from ("cheese-node"), skgrepo . clone (),
      "Cooking" . to_string () );
  occurrence . viewStats . repoBoundary = true;
  let node : Viewnode =
    viewnode_of ( ViewnodeKind::Vognode (
      Vognode::Occurrence (occurrence) ));
  let rendered : String =
    viewnode_to_text (1, &node)
    . expect ("Occurrence rendering never fails");
  assert_eq! (
    rendered,
    "* (skg node (gnid cheese-node) (skgRepos (nodeRepo \"Mr Cheese\")) (view repoBoundary)) Cooking\n" );
  let metadata = parse_metadata_to_viewnodemd (
    rendered
      . split_once (" Cooking")
      . expect ("rendered headline has title") . 0
      . strip_prefix ("* ")
      . expect ("rendered headline has bullet") )
    . expect ("quoted repo should parse");
  let MetadataKind::Occurrence (occurrence) = &metadata . kind
    else { panic! ("parsed as {:?}", metadata . kind) };
  assert_eq! (
    occurrence . home_skgrepo, Some (SkgrepoName::from ("Mr Cheese")) );
}

#[test]
fn test_metadata_ordering () {
  let t : Occurrence = Occurrence {
    viewStats : ViewnodeStats {
      cycle             : true,
      .. ViewnodeStats::default() },
    .. default_occurrence ( ID::from ("xyz"),
                          SkgrepoName::from ("main"),
                          "Test" . to_string() ) };
  let node : Viewnode = viewnode_of (ViewnodeKind::Vognode (Vognode::Occurrence (t)));
  let result : String =
    viewnode_to_text ( 1, &node )
    . expect ("Occurrence rendering never fails");
  assert_metadata_eq! ( result, "* (skg node (gnid xyz) (skgRepos (nodeRepo main)) (view cycle)) Test\n" ); }

#[test]
fn an_unwarranted_occurrence_says_noWarrant_and_the_parser_drops_it () {
  let t : Occurrence = Occurrence {
    viewStats : ViewnodeStats {
      warrant : Warrant::No,
      cycle       : true,
      .. ViewnodeStats::default() },
    .. default_occurrence ( ID::from ("xyz"),
                          SkgrepoName::from ("main"),
                          "Test" . to_string() ) };
  let node : Viewnode = viewnode_of (ViewnodeKind::Vognode (Vognode::Occurrence (t)));
  let result : String =
    viewnode_to_text ( 1, &node )
    . expect ("Occurrence rendering never fails");
  assert_metadata_eq! ( result, "* (skg node (gnid xyz) (skgRepos (nodeRepo main)) (view noWarrant cycle)) Test\n" );
  let metadata : ViewnodeMetadata =
    parse_metadata_to_viewnodemd (
      "(skg node (gnid xyz) (skgRepos (nodeRepo main)) (view noWarrant cycle))" )
    . expect ("noWarrant parses");
  assert_eq! ( metadata . viewStats . warrant, Warrant::ByGraph ); }

/// A note that follows its forkee's text says which fields in
/// '(followed ...)', last in '(view ...)', with 'unreachable' where
/// their text is; a note that follows nothing says nothing. The parser
/// drops it, as it drops all of '(view ...)'.
#[test]
fn a_following_occurrence_says_which_fields_it_follows () {
  let rendered = |followed_fields : FollowedFields, unreachable : bool| -> String {
    let t : Occurrence = Occurrence {
      viewStats : ViewnodeStats {
        repoBoundary              : true,
        followed_fields,
        followed_text_unreachable : unreachable,
        .. ViewnodeStats::default () },
      .. default_occurrence ( ID::from ("f"),
                            SkgrepoName::from ("main"),
                            "F" . to_string () ) };
    viewnode_to_text ( 1, &viewnode_of (ViewnodeKind::Vognode (Vognode::Occurrence (t))) )
      . expect ("Occurrence rendering never fails") };
  assert_metadata_eq! (
    rendered ( FollowedFields { title : true, body : true }, false ),
    "* (skg node (gnid f) (skgRepos (nodeRepo main)) (view repoBoundary (followed title body))) F\n" );
  assert_metadata_eq! (
    rendered ( FollowedFields { title : true, body : false }, true ),
    "* (skg node (gnid f) (skgRepos (nodeRepo main)) (view repoBoundary (followed title unreachable))) F\n" );
  assert_metadata_eq! (
    rendered ( FollowedFields::default (), false ),
    "* (skg node (gnid f) (skgRepos (nodeRepo main)) (view repoBoundary)) F\n" );
  let metadata : ViewnodeMetadata =
    parse_metadata_to_viewnodemd (
      "(skg node (gnid f) (skgRepos (nodeRepo main)) (view (followed body unreachable)))" )
    . expect ("the followed form parses");
  assert_eq! ( metadata . viewStats . followed_fields, FollowedFields::default () ); }

#[test]
fn test_rel_heralds_emitted () {
  // The semantic (rels ...), (props ...) and (birth ...) strings are
  // emitted verbatim inside (view ...); a node with none emits no view.
  let mk = | heralds : RelationshipHeralds | -> String {
    let t : Occurrence = Occurrence {
      viewStats : ViewnodeStats {
        rel_heralds : heralds,
        .. ViewnodeStats::default () },
      .. default_occurrence ( ID::from ("n"),
                            SkgrepoName::from ("main"),
                            "N" . to_string () ) };
    let node = viewnode_of (ViewnodeKind::Vognode (Vognode::Occurrence (t)));
    viewnode_to_text (
      1, &node )
      . unwrap () };
  let with_rels : String = mk ( RelationshipHeralds {
    rels  : Some ("(rels (contains (in 2 (ancestors 1)) (out 1)))" . to_string ()),
    props : Some ("(props (aliases 2))" . to_string ()),
    birth : Some ("(birth (contains in 1))" . to_string ()) } );
  assert_eq! ( with_rels,
    "* (skg node (gnid n) (skgRepos (nodeRepo main)) (view (rels (contains (in 2 (ancestors 1)) (out 1))) (props (aliases 2)) (birth (contains in 1)))) N\n",
    "rels not emitted verbatim: {}", with_rels );
  let neither : String = mk ( RelationshipHeralds::default () );
  assert! ( ! neither . contains ("(view ") );
  assert_metadata_eq! ( neither, "* (skg node (gnid n) (skgRepos (nodeRepo main))) N\n" ); }
