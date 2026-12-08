use super::*;
use crate::heralds::herald_rules_sexp;
use crate::shared_data::SHARED_FILES;

use sexp::{Atom, Sexp};
use std::sync::OnceLock;

/// The repo's default script, built once for every test here into
/// 'target/heralds-test-build/', where GHC finds what it built before.
fn default_script () -> &'static HeraldSchemes {
  static SCRIPT : OnceLock<HeraldSchemes> = OnceLock::new ();
  SCRIPT . get_or_init ( || HeraldSchemes::new (
    herald_library_dir () . join ("Main.hs"),
    PathBuf::from ( env! ("CARGO_MANIFEST_DIR") )
      . join ("target/heralds-test-build") )) }

fn repo_file (
  path : &str,
) -> String {
  std::fs::read_to_string (
    PathBuf::from ( env! ("CARGO_MANIFEST_DIR") ) . join (path) )
    . unwrap () }

/// The init line with the label table the shared cases render with.
fn init_line_for_the_shared_cases () -> String {
  let shared : Vec<String> = SHARED_FILES . iter ()
    . map ( |(name, text)| format! ( "({} {})", quote_for_script (name),
                                     quote_for_script (text) ))
    . collect ();
  format! ( "(init (sharedData {}) {})", shared . join (" "),
            repo_file ("tests/shared/herald-skgrepo-labels.sexp") . trim () ) }

struct Case {
  name     : String,
  metadata : String,
  context  : String,
  text     : String,
  styles   : String,
}

/// The cases of 'tests/shared/herald-rendering-cases.txt'.
fn shared_cases () -> Vec<Case> {
  let text : String = repo_file ("tests/shared/herald-rendering-cases.txt");
  let lines : Vec<&str> = text . lines () . collect ();
  let mut cases : Vec<Case> = Vec::new ();
  let mut i : usize = 0;
  while i < lines . len () {
    if let Some (name) = lines [i] . strip_prefix ("==== ") {
      let metadata : String = lines [i + 1] . to_string ();
      let mut j : usize = i + 2;
      let mut context : String = String::new ();
      if let Some (c) = lines [j] . strip_prefix ("---- context: ") {
        context = c . to_string ();
        j += 1; }
      cases . push ( Case {
        name : name . to_string (), metadata, context,
        text   : lines [j] . strip_prefix ("---- text: ") . unwrap () . to_string (),
        styles : lines [j + 1] . strip_prefix ("---- styles: ") . unwrap () . to_string () } );
      i = j + 2;
    } else { i += 1; }}
  cases }

fn context_for_script (
  context : &str,
) -> &'static str {
  match context {
    "" => "",
    "pendingDetachment" => " pendingDetachment",
    "folderChange processed" => " (folderChange processed)",
    "folderChange unprocessed" => " (folderChange unprocessed)",
    other => panic! ("unknown context {}", other), }}

/// A herald of the script's answer as the cases write it: its text,
/// and its styles as runs STYLE*COUNT.
fn text_and_styles (
  herald : &Sexp,
) -> (String, String) {
  let mut text : String = String::new ();
  let mut runs : Vec<String> = Vec::new ();
  if let Sexp::List (parts) = herald {
    for part in parts {
      if let Sexp::List (pair) = part {
        let run : String = match &pair [0] {
          Sexp::Atom (Atom::S (s)) => s . clone (),
          Sexp::Atom (Atom::I (i)) => i . to_string (),
          other => panic! ("not a run: {:?}", other), };
        let style : String = match &pair [1] {
          Sexp::Atom (Atom::S (s)) if s == "nil" => "-" . to_string (),
          Sexp::Atom (Atom::S (s)) => s . clone (),
          other => panic! ("not a style: {:?}", other), };
        text . push_str (&run);
        runs . push ( format! ("{}*{}", style, run . chars () . count ()) ); }}}
  (text, runs . join (" ")) }

#[test]
fn quote_for_script_keeps_a_string_on_one_line () {
  assert_eq! ( quote_for_script ("a \"b\"\\\nc"), "\"a \\\"b\\\"\\\\\\nc\"" ); }

#[test]
fn the_default_scheme_draws_every_shared_case () {
  let cases : Vec<Case> = shared_cases ();
  assert! ( cases . len () > 100 );
  let line : String = format! ( "(render \"default\"{})",
    cases . iter () . map ( |case| format! ( " ({}{})",
      quote_for_script (&case . metadata), context_for_script (&case . context) ))
    . collect::<String> () );
  let answer : String = default_script ()
    . render (&init_line_for_the_shared_cases (), &line) . unwrap ();
  let parsed : Sexp = sexp::parse (&answer) . unwrap ();
  let heralds : Vec<Sexp> = match parsed {
    Sexp::List (items) => items [1..] . to_vec (),
    other => panic! ("not a list: {:?}", other), };
  assert_eq! ( heralds . len (), cases . len () );
  let failures : Vec<String> = cases . iter () . zip (heralds . iter ())
    . filter_map ( |(case, herald)| {
      let (text, styles) = text_and_styles (herald);
      ( text != case . text || styles != case . styles ) . then ( || format! (
        "{}\n  want {} | {}\n  got  {} | {}",
        case . name, case . text, case . styles, text, styles )) } )
    . collect ();
  assert! ( failures . is_empty (), "{}", failures . join ("\n") ); }

#[test]
fn the_default_script_names_its_schemes () {
  let answer : String = default_script ()
    . scheme_names (&init_line_for_the_shared_cases ()) . unwrap ();
  assert! ( answer . starts_with ("(schemes \"default\""), "{}", answer ); }

#[test]
fn an_unknown_scheme_is_an_error () {
  let answer : String = default_script ()
    . render ( &init_line_for_the_shared_cases (),
               "(render \"no such scheme\" (\"(skg node)\"))" ) . unwrap ();
  assert! ( answer . starts_with ("(error \"no herald scheme named no such scheme"),
            "{}", answer ); }

#[test]
fn a_headline_that_is_not_metadata_draws_no_herald () {
  let answer : String = default_script ()
    . render ( &init_line_for_the_shared_cases (),
               "(render \"default\" (\"not metadata (\") (\"(skg node)\"))" ) . unwrap ();
  assert_eq! ( answer, "(heralds nil nil)" ); }

#[test]
fn the_default_table_is_the_served_one () {
  let build_dir : PathBuf = PathBuf::from ( env! ("CARGO_MANIFEST_DIR") )
    . join ("target/heralds-test-build/print-default-table");
  let built : Built = build (
    &herald_library_dir () . join ("tests/PrintDefaultTable.hs"), &build_dir )
    . unwrap ();
  let output = Command::new (&built . program)
    . arg ( PathBuf::from ( env! ("CARGO_MANIFEST_DIR") )
            . join ("shared/herald-styles.json") )
    . output () . unwrap ();
  assert! ( output . status . success () );
  assert_eq! ( String::from_utf8 (output . stdout) . unwrap () . trim_end (),
               herald_rules_sexp () ); }

#[test]
fn a_script_ghc_cannot_build_says_why () {
  let dir = tempfile::tempdir () . unwrap ();
  let source : PathBuf = dir . path () . join ("Broken.hs");
  std::fs::write (&source, "main = this is not haskell\n") . unwrap ();
  let script : HeraldSchemes =
    HeraldSchemes::new ( source, dir . path () . join ("build") );
  let why : String = script . render ("(init)", "(schemes)") . unwrap_err ();
  assert! ( why . starts_with ("GHC could not build the herald script"), "{}", why ); }
