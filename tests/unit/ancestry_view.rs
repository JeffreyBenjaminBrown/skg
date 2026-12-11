use super::*;
use crate::from_text::buffer_to_viewnodes::add_missing_info::IdResolution;
use crate::from_text::buffer_to_viewnodes::uninterpreted::org_to_viewforest;
use indoc::indoc;

fn forest (text : &str) -> ViewForest {
  let (forest, errors, _warnings, _supplied) =
    org_to_viewforest (text, IdResolution::AsWritten) . unwrap ();
  assert! (errors . is_empty (), "unexpected parse errors: {:?}", errors);
  forest }

fn vnids (ids : &[&str]) -> Vec<ViewnodeId> {
  ids . iter () . map ( |id| ViewnodeId ( id . to_string () )) . collect () }

/// The source of every test: a view as the server drew it. 'b' and
/// 'e' are editable; 'c' is folded.
const SOURCE : &str = indoc! {"
  * (skg (vnid va) node (gnid a) (skgRepos (nodeRepo main)) writeProtected) a
  ** (skg (vnid vb) node (gnid b) (skgRepos (nodeRepo main))) b
  b's body
  ** (skg (vnid vc) folded node (gnid c) (skgRepos (nodeRepo main)) writeProtected) c
  *** (skg (vnid vd) node (gnid d) (skgRepos (nodeRepo main)) writeProtected) d
  *** (skg (vnid ve) node (gnid e) (skgRepos (nodeRepo main))) e
  e's body
  *** (skg (vnid vf) node (gnid f) (skgRepos (nodeRepo main)) writeProtected) f
  * (skg (vnid vg) node (gnid g) (skgRepos (nodeRepo main)) writeProtected) g
"};

#[test]
fn the_ancestry_is_the_chain_alone_write_protected_unfolded_its_last_focused () {
  let ancestry : ViewForest =
    ancestry_viewforest ( &forest (SOURCE), &vnids (&["va", "vc", "ve"]) ) . unwrap ();
  let text : String = viewforest_to_string (&ancestry) . unwrap ();
  assert_eq! ( text, indoc! {"
    * (skg (vnid va) node (gnid a) (skgRepos (nodeRepo main)) writeProtected) a
    ** (skg (vnid vc) node (gnid c) (skgRepos (nodeRepo main)) writeProtected) c
    *** (skg (vnid ve) focused node (gnid e) (skgRepos (nodeRepo main)) writeProtected) e
  "} ); }

#[test]
fn a_root_alone_is_its_own_ancestry () {
  let ancestry : ViewForest =
    ancestry_viewforest ( &forest (SOURCE), &vnids (&["vg"]) ) . unwrap ();
  assert_eq! ( viewforest_to_string (&ancestry) . unwrap (),
               "* (skg (vnid vg) focused node (gnid g) (skgRepos (nodeRepo main)) writeProtected) g\n" ); }

#[test]
fn a_broken_chain_is_refused () {
  // 've' is not a child of 'vb': an unsaved edit could have moved it.
  assert! ( ancestry_viewforest ( &forest (SOURCE), &vnids (&["va", "vb", "ve"]) ) . is_err () );
  // 'vc' is not a root.
  assert! ( ancestry_viewforest ( &forest (SOURCE), &vnids (&["vc"]) ) . is_err () );
  assert! ( ancestry_viewforest ( &forest (SOURCE), &vnids (&["va", "vx"]) ) . is_err () );
  assert! ( ancestry_viewforest ( &forest (SOURCE), &[] ) . is_err () ); }
