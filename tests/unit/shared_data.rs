use super::*;
use sexp::{Atom, Sexp};
use std::path::Path;

/// The reply's '(sharedData ...)' reads back, by an s-expression
/// reader, as each file of 'shared/' with its text exactly as on disk,
/// which is what the clients compare their own copies with.
#[test]
fn shared_data_carries_each_file_as_on_disk () {
  let Sexp::List (items) = sexp::parse (&shared_data_sexp ()) . unwrap ()
    else { panic! ("not a list") };
  assert_eq! ( items [0], Sexp::Atom ( Atom::S ("sharedData" . to_string ()) ));
  let shared : &Path = &Path::new (env! ("CARGO_MANIFEST_DIR")) . join ("shared");
  let mut names : Vec<String> = Vec::new ();
  for item in &items [1 ..] {
    let Sexp::List (pair) = item else { panic! ("{:?}", item) };
    let [ Sexp::Atom (Atom::S (name)), Sexp::Atom (Atom::S (text)) ] = pair . as_slice ()
      else { panic! ("{:?}", pair) };
    assert_eq! ( text, &std::fs::read_to_string (shared . join (name)) . unwrap (),
                 "{} differs from shared/{}", name, name );
    names . push (name . clone ()); }
  let mut on_disk : Vec<String> = std::fs::read_dir (shared) . unwrap ()
    . map ( |entry| entry . unwrap () . file_name () . into_string () . unwrap () )
    . collect ();
  on_disk . sort ();
  names . sort ();
  assert_eq! ( names, on_disk, "every file of shared/ is served" ); }
