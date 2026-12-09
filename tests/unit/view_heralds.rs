use super::*;

#[test]
fn top_level_items_keeps_strings_and_lists_whole () {
  assert_eq! ( top_level_items ("(heralds (\"1\" ((\"a (b\" nil)) (reads \"x\")) nil)"),
               vec! ["heralds", "(\"1\" ((\"a (b\" nil)) (reads \"x\"))", "nil"] );
  assert_eq! ( top_level_items ("(\"a \\\"q\\\" )\" b)"), vec! ["\"a \\\"q\\\" )\"", "b"] );
  assert! ( top_level_items ("nil") . is_empty () ); }

#[test]
fn unquote_reads_escapes () {
  assert_eq! ( unquote ("\"a\\\"b\\\\c\\nd\""), "a\"b\\c\nd" );
  assert_eq! ( unquote ("atom"), "atom" ); }

#[test]
fn the_render_line_names_each_parent_and_what_to_draw () {
  let outline : Vec<OutlineRow> = vec! [
    OutlineRow { vnid : "1" . into (), parent : None, metadata : "(skg (vnid 1) node)" . into () },
    OutlineRow { vnid : "2" . into (), parent : Some ("1" . into ()),
                 metadata : "(skg (vnid 2) \"q\")" . into () } ];
  assert_eq! ( render_line ("default", &outline, &["2" . to_string ()]),
               "(render \"default\" (outline (\"1\" nil \"(skg (vnid 1) node)\") \
                (\"2\" \"1\" \"(skg (vnid 2) \\\"q\\\")\")) (draw \"2\"))" ); }

#[test]
fn a_save_accounts_for_the_graph_only_when_its_generations_follow_on () {
  let mut heralds : HeraldsState = HeraldsState::default ();
  heralds . saves = SavesSince { base : 3, accounted : Some (3), ids : HashSet::new () };
  heralds . note_save ( 3, 4, [ID::from ("a")] );
  assert! ( heralds . saves_account_for (3, 4) );
  assert! ( ! heralds . saves_account_for (2, 4) );
  heralds . note_save ( 5, 6, [ID::from ("b")] ); // another change came between
  assert! ( ! heralds . saves_account_for (3, 6) ); }

#[test]
fn a_color_goes_to_the_client_after_the_herald () {
  let drawn = DrawnHerald { vnid : "3".to_string (), herald : "nil".to_string (),
                            color : Some ("#60e660".to_string ()), reads : Vec::new () };
  assert_eq! ( drawn . for_client (), " (\"3\" nil \"#60e660\")" );
  let plain = DrawnHerald { color : None, .. drawn };
  assert_eq! ( plain . for_client (), " (\"3\" nil)" );
  assert! ( is_hex_color ("#a0B0c0") );
  assert! ( ! is_hex_color ("red") ); }
