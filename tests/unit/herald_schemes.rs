use super::*;
use crate::serve::view_heralds::top_level_items;

use std::sync::OnceLock;

fn repo_path (
  path : &str,
) -> PathBuf {
  PathBuf::from ( env! ("CARGO_MANIFEST_DIR") ) . join (path) }

/// A script of the repo, built once for every test here into
/// 'target/heralds-test-build/NAME', where GHC finds what it built before.
fn script (
  source : &str,
  name   : &str,
) -> HeraldSchemes {
  HeraldSchemes::new ( repo_path (source),
                       repo_path ("target/heralds-test-build") . join (name) ) }

fn default_script () -> &'static HeraldSchemes {
  static SCRIPT : OnceLock<HeraldSchemes> = OnceLock::new ();
  SCRIPT . get_or_init ( || script ("heralds/Main.hs", "main") ) }

fn greedy_script () -> &'static HeraldSchemes {
  static SCRIPT : OnceLock<HeraldSchemes> = OnceLock::new ();
  SCRIPT . get_or_init ( || script ("heralds/tests/Greedy.hs", "greedy") ) }

/// The init line with the label table the shared cases render with.
fn test_init_line () -> String {
  let shared : Vec<String> = SHARED_FILES . iter ()
    . map ( |(name, text)| format! ( "({} {})", quote_for_script (name),
                                     quote_for_script (text) ))
    . collect ();
  format! ( "(init (sharedData {}) {})", shared . join (" "),
            std::fs::read_to_string ( repo_path ("tests/shared/herald-skgrepo-labels.sexp") )
            . unwrap () . trim () ) }

/// The render line for OUTLINE, each (VNID, PARENT, METADATA), drawing DRAW.
fn render (
  scheme  : &str,
  outline : &[(&str, Option<&str>, &str)],
  draw    : &[&str],
) -> String {
  format! ( "(render {} (outline{}) (draw{}))",
    quote_for_script (scheme),
    outline . iter () . map ( |(vnid, parent, metadata)| format! (
      " ({} {} {})", quote_for_script (vnid),
      parent . map_or ( "nil" . to_string (), quote_for_script ),
      quote_for_script (metadata) )) . collect::<String> (),
    draw . iter () . map ( |vnid| format! (" {}", quote_for_script (vnid)) )
      . collect::<String> () ) }

/// The text of each herald of a '(heralds ...)' answer, by viewnode
/// ID, and the nodes it read; "" for nil.
fn texts_and_reads (
  answer : &str,
) -> Vec<(String, String, Vec<String>)> {
  assert! ( answer . starts_with ("(heralds"), "{}", answer );
  top_level_items (answer) . into_iter () . skip (1) . map ( |item| {
    let parts : Vec<&str> = top_level_items (item);
    let text : String = top_level_items (parts [1]) . into_iter ()
      . map ( |run| unquote_str ( top_level_items (run) [0] ))
      . collect ();
    let reads : Vec<String> = top_level_items (parts [2]) . into_iter () . skip (1)
      . map (unquote_str) . collect ();
    ( unquote_str (parts [0]), text, reads ) } ) . collect () }

fn unquote_str (
  text : &str,
) -> String {
  text . trim_matches ('"') . to_string () }

fn no_questions (
  ask : &str,
) -> String {
  panic! ("the scheme asked {}", ask) }

#[test]
fn quote_for_script_keeps_a_string_on_one_line () {
  assert_eq! ( quote_for_script ("a \"b\"\\\nc"), "\"a \\\"b\\\"\\\\\\nc\"" ); }

/// Each case of 'tests/shared/herald-rendering-cases.txt', drawn by
/// the default scheme ('heralds/tests/DefaultCases.hs').
#[test]
fn the_default_scheme_draws_every_shared_case () {
  let built : Built = build (
    &herald_library_dir () . join ("tests/DefaultCases.hs"),
    &repo_path ("target/heralds-test-build/default-cases") ) . unwrap ();
  let output = Command::new (&built . program)
    . current_dir ( env! ("CARGO_MANIFEST_DIR") )
    . output () . unwrap ();
  assert! ( output . status . success (), "{}",
            String::from_utf8_lossy (&output . stdout) ); }

#[test]
fn the_default_script_names_its_schemes () {
  let answer : String = default_script ()
    . scheme_names (&test_init_line ()) . unwrap ();
  assert! ( answer . starts_with ("(schemes \"default\""), "{}", answer ); }

#[test]
fn an_unknown_scheme_is_an_error () {
  let answer : String = default_script ()
    . render ( &test_init_line (), &render ("no such scheme", &[], &[]),
               &mut no_questions ) . unwrap ();
  assert! ( answer . starts_with ("(error \"no herald scheme named no such scheme"),
            "{}", answer ); }

#[test]
fn a_headline_draws_its_herald_and_reads_its_own_node () {
  let answer : String = default_script ()
    . render ( &test_init_line (),
               &render ("default",
                        &[ ("1", None, "(skg (vnid 1) node (gnid a) (view (rels (contains (in 3)))))"),
                           ("2", Some ("1"), "(skg (vnid 2) node (gnid b))") ],
                        &["1", "2"] ),
               &mut no_questions ) . unwrap ();
  assert_eq! ( texts_and_reads (&answer),
               vec! [ ("1" . to_string (), "3C" . to_string (), vec! ["a" . to_string ()]),
                      ("2" . to_string (), "" . to_string (), vec! ["b" . to_string ()]) ] ); }

/// 'pendingDetachment' is read from the outline: a noClaim child of an
/// editable occurrence detaches; under a write-protected one it does not.
#[test]
fn a_detachment_is_read_from_the_outline () {
  let child : &str = "(skg (vnid 2) node (gnid b) noClaim)";
  let text_under = |parent : &str| -> String {
    let answer : String = default_script ()
      . render ( &test_init_line (),
                 &render ("default", &[ ("1", None, parent), ("2", Some ("1"), child) ], &["2"] ),
                 &mut no_questions ) . unwrap ();
    texts_and_reads (&answer) [0] . 1 . clone () };
  assert_eq! ( text_under ("(skg (vnid 1) node (gnid a))"), "detach" );
  assert_eq! ( text_under ("(skg (vnid 1) node (gnid a) writeProtected)"), "" ); }

/// A folder whose member carries a change of its relationship shows
/// its changed label, with ✓ once the change is processed.
#[test]
fn a_folder_change_is_read_from_the_outline () {
  let text_with_member = |member : &str| -> String {
    let answer : String = default_script ()
      . render ( &test_init_line (),
                 &render ("default",
                          &[ ("1", None, "(skg (vnid 1) node (gnid a))"),
                             ("2", Some ("1"), "(skg (vnid 2) aliasFolder)"),
                             ("3", Some ("2"), member) ],
                          &["2"] ),
                 &mut no_questions ) . unwrap ();
    texts_and_reads (&answer) [0] . 1 . clone () };
  assert_eq! ( text_with_member ("(skg (vnid 3) alias)"), "aliases" );
  assert_eq! ( text_with_member ("(skg (vnid 3) alias (diff (rel added)))"),
               "its aliases changed (this file)" );
  assert_eq! ( text_with_member ("(skg (vnid 3) alias (diff (rel added) (processed)))"),
               "its aliases changed (this file)✓" ); }

/// The 'ownership' scheme of 'heralds/Main.hs' asks about the graph:
/// each question once, however many headlines ask it, and its herald
/// reads every node it asked about.
#[test]
fn a_scheme_asks_about_the_graph () {
  let mut asked : Vec<String> = Vec::new ();
  let answer : String = default_script ()
    . render ( &test_init_line (),
               &render ("ownership",
                        &[ ("1", None, "(skg (vnid 1) node (gnid r))"),
                           ("2", Some ("1"), "(skg (vnid 2) node (gnid b))") ],
                        &["2"] ),
               &mut |ask : &str| {
                 asked . push ( ask . to_string () );
                 let answers : Vec<String> = top_level_items (ask) . into_iter () . skip (1)
                   . map ( |pair| {
                     let parts : Vec<&str> = top_level_items (pair);
                     let question : String = parts [1] . to_string ();
                     let answer : &str = match question . as_str () {
                       "(containers \"b\")" => "(\"x\" \"y\")",
                       "(isMine \"x\")"     => "t",
                       "(content \"b\")"    => "(\"c1\" \"c2\")",
                       "(mentions \"c1\")"  => "(\"r\")",
                       "(isMine \"y\")" | "(mentions \"c2\")" => "nil",
                       other => panic! ("unexpected question {}", other), };
                     format! ("({} {})", parts [0], answer) } )
                   . collect ();
                 format! ("(answers {})", answers . join (" ")) } ) . unwrap ();
  let drawn = texts_and_reads (&answer);
  assert_eq! ( drawn [0] . 1, "1/2C1/1" );
  assert_eq! ( drawn [0] . 2, vec! ["b", "c1", "c2", "x", "y"] );
  assert_eq! ( asked . len (), 4, "{:?}", asked ); }

/// A herald that asks more questions than 'questionBudget' is cut off
/// with "⋯"; one whose scheme fails draws nil. Neither stops the others.
#[test]
fn a_greedy_or_failing_scheme_spoils_only_its_headline () {
  let outline = [ ("1", None, "(skg (vnid 1) node (gnid a))") ];
  let mut rounds : usize = 0;
  let answer : String = greedy_script ()
    . render ( &test_init_line (), &render ("greedy", &outline, &["1"]),
               &mut |ask : &str| {
                 rounds += 1;
                 let qid : &str = top_level_items ( top_level_items (ask) [1] ) [0];
                 format! ("(answers ({} (\"n{}\")))", qid, rounds) } ) . unwrap ();
  assert_eq! ( texts_and_reads (&answer) [0] . 1, "⋯" );
  assert_eq! ( rounds, 1000 );
  let answer : String = greedy_script ()
    . render ( &test_init_line (), &render ("failing", &outline, &["1"]),
               &mut no_questions ) . unwrap ();
  assert_eq! ( answer, "(heralds (\"1\" nil (reads \"a\")))" ); }

#[test]
fn a_script_ghc_cannot_build_says_why () {
  let dir = tempfile::tempdir () . unwrap ();
  let source : PathBuf = dir . path () . join ("Broken.hs");
  std::fs::write (&source, "main = this is not haskell\n") . unwrap ();
  let script : HeraldSchemes =
    HeraldSchemes::new ( source, dir . path () . join ("build") );
  let why : String = script . render ("(init)", "(schemes)", &mut no_questions) . unwrap_err ();
  assert! ( why . starts_with ("GHC could not build the herald script"), "{}", why ); }
