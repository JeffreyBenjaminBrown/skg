use super::*;

#[test]
fn a_render_request_becomes_the_scripts_render_line () {
  let request : &str = concat! (
    "((request . \"render heralds\") (scheme . \"default\") ",
    "(headlines (\"(skg node (gnid \\\"x\\\"))\") ",
    "(\"(skg id)\" pendingDetachment) ",
    "(\"(skg containerFolder)\" (folderChange processed))))" );
  assert_eq! (
    render_line ("default", request) . unwrap (),
    concat! ( "(render \"default\" (\"(skg node (gnid \\\"x\\\"))\") ",
              "(\"(skg id)\" pendingDetachment) ",
              "(\"(skg containerFolder)\" (folderChange processed)))" )); }

#[test]
fn a_request_without_headlines_renders_none () {
  assert_eq! (
    render_line ("x", "((request . \"render heralds\") (scheme . \"x\"))") . unwrap (),
    "(render \"x\")" ); }
