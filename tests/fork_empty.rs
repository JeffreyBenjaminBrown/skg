// cargo nextest run --test grouped_forks -E 'test(fork_empty::)'
//
// The empty fork ('docs/forks.org', "The empty fork"), through its
// request's handler: one request makes a new note that forks a note,
// with its title and body, containing and hiding nothing, so that the
// original's content stands under it in the new note's forks folder.
//
// Fixture: the user owns 'mine' and 'mine-private'; 'theirs' is
// foreign. Their n ("their note", a body) contains c1 and c2; the
// user's p, in 'mine-private', contains n. The user's o, in 'mine',
// contains oc.

use std::error::Error;
use std::io::BufReader;
use std::net::TcpStream;

use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::in_rust_graph::InRustGraphHandle;
use skg::serve::ViewsState;
use skg::serve::handlers::fork_empty::handle_fork_empty_request;
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::reset_then_run_subtest;
use skg::test_utils::{
  mk_test_tcp_stream_pair,
  empty_views_state,
  graph_handle_from_config, read_lp_message, run_with_shared_test_stores,
  single_root_view, skg_env_from_parts};
use skg::types::env::SkgEnv;
use skg::types::config::SkgConfig;
use skg::types::misc::{ID, SkgrepoName, TantivyIndex, members_of};
use skg::types::nodes::complete::Graphnode;
use skg::types::views_state::ViewforestId;

#[test]
fn all_tests
  () -> Result<(), Box<dyn Error>> {
  let fixtures : &str = "tests/fork_empty/fixtures";
  run_with_shared_test_stores (
    "skg-test-fork-empty",
    |s| Box::pin ( async move {
      reset_then_run_subtest! (s . reset (fixtures),
        an_empty_fork_previews_then_forks_a_foreign_note_taking_nothing (
          &s . config, &s . tantivy ));
      reset_then_run_subtest! (s . reset (fixtures),
        an_empty_fork_asks_for_its_skgrepo_suggesting_the_fork_operations (
          &s . config, &s . tantivy ));
      reset_then_run_subtest! (s . reset (fixtures),
        an_empty_fork_refuses_a_skgrepo_not_owned (&s . config, &s . tantivy));
      reset_then_run_subtest! (s . reset (fixtures),
        a_second_empty_fork_is_made_and_the_first_named (&s . config, &s . tantivy));
      reset_then_run_subtest! (s . reset (fixtures),
        an_empty_fork_attributes_as_a_fork_does (&s . config, &s . tantivy));
      Ok (( )) } )) }

/// The handler's environment and a connection's views.
struct Session {
  env         : SkgEnv,
  views_state : ViewsState,
  restriction : SkgrepoRestriction,
}

fn session (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
  views   : &[(&str, &str)], // (view ID, root)
) -> Result<Session, Box<dyn Error>> {
  let graph : InRustGraphHandle = graph_handle_from_config (config) ?;
  let restriction : SkgrepoRestriction = SkgrepoRestriction::default_from_config (config) ?;
  let mut views_state : ViewsState = empty_views_state ();
  for (viewforest_id, root) in views {
    let (_text, pids, tree) = single_root_view (config, Some (tantivy), &ID::from (*root)) ?;
    views_state . open_views . register_view (
      &graph . load_full (), ViewforestId::ContentView (viewforest_id . to_string ()),
      tree, &pids, &restriction ); }
  Ok ( Session { env : skg_env_from_parts (config, tantivy, &graph),
                 views_state, restriction } ) }

/// Send the fork-empty request with these fields; return every
/// message the handler sent.
fn fork_empty (
  session : &mut Session,
  fields  : &[(&str, &str)],
) -> Vec<String> {
  let request : String = format! (
    "((request . \"fork-empty\"){})",
    fields . iter ()
      . map ( |(key, value)| format! ( " ({} . \"{}\")", key, value ) )
      . collect::<String> () );
  let (mut server, client) : (TcpStream, TcpStream) = mk_test_tcp_stream_pair ();
  std::thread::scope ( |scope| {
    scope . spawn ( || handle_fork_empty_request (
      &mut server, &request, &mut session . env, &mut session . views_state,
      &session . restriction )); } );
  drop (server);
  let mut reader : BufReader<TcpStream> = BufReader::new (client);
  let mut messages : Vec<String> = Vec::new ();
  while let Ok (message) = read_lp_message (&mut reader) {
    messages . push (message); }
  messages }

/// The owned notes that fork 'original'.
fn forks_of (
  config   : &SkgConfig,
  original : &str,
) -> Result<Vec<Graphnode>, Box<dyn Error>> {
  Ok ( read_all_skg_files_from_skgrepos (config) ? . into_iter ()
       . filter ( |n| config . skgrepo_is_owned (&n . home_skgrepo)
                  && members_of (n . forks . or_default ())
                     . contains (&ID::from (original)) )
       . collect () ) }

/// The one owned note that forks 'original'.
fn the_fork_of (
  config   : &SkgConfig,
  original : &str,
) -> Result<Graphnode, Box<dyn Error>> {
  let forks : Vec<Graphnode> = forks_of (config, original) ?;
  assert_eq! ( forks . len (), 1, "one fork of {}: {:?}", original, forks );
  Ok ( forks [0] . clone () ) }

/// The number of stars of the view's line naming 'gnid', and where
/// it stands among the lines, or None.
fn line_of (
  view : &str,
  gnid : &str,
) -> Option<(usize, usize)> {
  let needle : String = format! ( "(gnid {})", gnid );
  view . lines () . enumerate ()
    . find ( |(_, line)| line . contains (&needle) )
    . map ( |(index, line)| ( index, line . chars () . take_while ( |c| *c == '*' ) . count () )) }

/// A preview says what it would do and writes nothing. Then the fork
/// F of n goes into 'mine' with n's title and body, forking n,
/// containing and hiding nothing, attributed to 'theirs'; the view of
/// p, which shows n, is redrawn, the unrelated one is not; and a view
/// of F shows n in its forks folder with c1 and c2 under it.
fn an_empty_fork_previews_then_forks_a_foreign_note_taking_nothing (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let mut s : Session = session (
    config, tantivy, &[ ("shelf", "p"), ("unrelated", "o") ]) ?;
  let preview : Vec<String> = fork_empty (
    &mut s, &[ ("id", "n"), ("into", "mine"), ("preview", "true") ]);
  assert_eq! ( preview . len (), 3, "{:?}", preview );
  assert! ( preview [0] . contains ("fork-empty") && preview [0] . contains ("(preview true)")
            && preview [0] . contains (
              "Makes an empty fork of 'their note' (n, of 'theirs') in 'mine'")
            && ! preview [0] . contains ("fork-id"), "{:?}", preview );
  assert! ( preview [1] . contains ("(lock-views ())"), "{:?}", preview );
  assert! ( forks_of (config, "n") ? . is_empty (), "a preview writes nothing" );
  let done : Vec<String> = fork_empty ( &mut s, &[ ("id", "n"), ("into", "mine") ]);
  assert! ( done [0] . contains ("(preview false)"), "{:?}", done );
  assert! ( done [1] . contains ("rerender-lock") && done [1] . contains ("shelf")
            && ! done [1] . contains ("unrelated"), "{:?}", done );
  assert! ( done . last () . unwrap () . contains ("rerender-done"), "{:?}", done );
  let fork : Graphnode = the_fork_of (config, "n") ?;
  assert! ( done [0] . contains ( &format! ( "(fork-id {})", fork . pid ))
            || done [0] . contains ( &format! ( "(fork-id \"{}\")", fork . pid )),
            "the answer names the fork: {:?}", done );
  assert_eq! ( fork . home_skgrepo, SkgrepoName::from ("mine") );
  assert_eq! ( fork . title, "their note" );
  assert_eq! ( fork . body . as_deref (), Some ("Their words.") );
  assert! ( fork . contains . is_empty (), "it contains nothing: {:?}", fork . contains );
  assert! ( fork . hides . or_default () . is_empty (), "it hides nothing: {:?}", fork . hides );
  assert_eq! ( members_of ( fork . forks . or_default () ), vec! [ ID::from ("n") ] );
  let (view, _pids, _tree) = single_root_view (config, Some (tantivy), &fork . pid) ?;
  let (n_at, n_stars) : (usize, usize) = line_of (&view, "n")
    . unwrap_or_else ( || panic! ("the view of the fork shows n:\n{}", view) );
  assert_eq! ( n_stars, 3, "n stands in the fork's forks folder:\n{}", view );
  assert! ( view . lines () . nth (n_at - 1) . unwrap () . contains ("forksFolder"),
            "n's headline follows the forks folder's:\n{}", view );
  for child in [ "c1", "c2" ] {
    let (at, stars) : (usize, usize) = line_of (&view, child)
      . unwrap_or_else ( || panic! ("the view shows {}:\n{}", child, view) );
    assert! ( at > n_at && stars == 4,
              "{} stands under n, unintegrated:\n{}", child, view ); }
  assert_eq! ( view . lines () . filter ( |line| line . starts_with ("** ") ) . count (), 1,
               "the fork's one child is its forks folder:\n{}", view );
  Ok (( )) }

/// Unnamed, the skgrepo is asked for, nothing written: the choices
/// are the owned skgrepos, and the suggestion is the fork
/// operation's: the first-declared one, or, for a foreign note, that
/// of the owned node above it in the view.
fn an_empty_fork_asks_for_its_skgrepo_suggesting_the_fork_operations (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let mut s : Session = session (config, tantivy, &[]) ?;
  let bare : Vec<String> = fork_empty ( &mut s, &[ ("id", "n") ]);
  assert! ( bare [0] . contains ("refusal") && bare [0] . contains ("choose-skgrepo")
            && bare [0] . contains ("(mine mine-private)")
            && bare [0] . contains ("(suggested-skgrepo mine)"), "{:?}", bare );
  assert_eq! ( bare . len (), 3, "an empty rerender stream follows: {:?}", bare );
  let under_p : Vec<String> = fork_empty ( &mut s, &[ ("id", "n"), ("context", "p") ]);
  assert! ( under_p [0] . contains ("(suggested-skgrepo mine-private)"), "{:?}", under_p );
  let owned : Vec<String> = fork_empty ( &mut s, &[ ("id", "o"), ("context", "p") ]);
  assert! ( owned [0] . contains ("(suggested-skgrepo mine)"),
            "a note of one's own suggests no skgrepo from above it: {:?}", owned );
  assert! ( forks_of (config, "n") ? . is_empty () && forks_of (config, "o") ? . is_empty () );
  Ok (( )) }

/// A foreign skgrepo, or one the config lacks, is refused.
fn an_empty_fork_refuses_a_skgrepo_not_owned (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let mut s : Session = session (config, tantivy, &[]) ?;
  for skgrepo in [ "theirs", "nowhere" ] {
    let refused : Vec<String> = fork_empty ( &mut s, &[ ("id", "n"), ("into", skgrepo) ]);
    assert! ( refused [0] . contains ("refusal")
              && refused [0] . contains ("is no skgrepo you own"), "{:?}", refused ); }
  let unknown : Vec<String> = fork_empty ( &mut s, &[ ("id", "zz"), ("into", "mine") ]);
  assert! ( unknown [0] . contains ("No note the skgrepo restriction shows has the ID zz"),
            "{:?}", unknown );
  assert! ( forks_of (config, "n") ? . is_empty () );
  Ok (( )) }

/// The fork operation's guard does not apply: a second empty fork of
/// n is made, and the answer names the first.
fn a_second_empty_fork_is_made_and_the_first_named (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let mut s : Session = session (config, tantivy, &[]) ?;
  fork_empty ( &mut s, &[ ("id", "n"), ("into", "mine") ]);
  let first : Graphnode = the_fork_of (config, "n") ?;
  let second : Vec<String> = fork_empty ( &mut s, &[ ("id", "n"), ("into", "mine-private") ]);
  assert! ( second [0] . contains ( &format! (
              "You already fork it, in 'their note' ({})", first . pid )),
            "{:?}", second );
  assert_eq! ( forks_of (config, "n") ? . len (), 2 );
  Ok (( )) }

/// The attribution is the fork operation's: the original and its
/// skgrepo where the fork is homed elsewhere, and none where it is
/// homed in the original's skgrepo.
fn an_empty_fork_attributes_as_a_fork_does (
  config  : &SkgConfig,
  tantivy : &TantivyIndex,
) -> Result<(), Box<dyn Error>> {
  let mut s : Session = session (config, tantivy, &[]) ?;
  fork_empty ( &mut s, &[ ("id", "n"), ("into", "mine") ]);
  let of_theirs = the_fork_of (config, "n") ? . attribution
    . expect ("a fork of a foreign note is attributed");
  assert_eq! ( of_theirs . original, ID::from ("n") );
  assert_eq! ( of_theirs . skgrepo, SkgrepoName::from ("theirs") );
  let same : Vec<String> = fork_empty ( &mut s, &[ ("id", "o"), ("into", "mine") ]);
  assert! ( same [0] . contains ("Records no attribution"), "{:?}", same );
  let in_mine : Graphnode = the_fork_of (config, "o") ?;
  assert_eq! ( in_mine . attribution, None );
  assert! ( in_mine . contains . is_empty () );
  fork_empty ( &mut s, &[ ("id", "o"), ("into", "mine-private") ]);
  let in_private : Graphnode = forks_of (config, "o") ? . into_iter ()
    . find ( |fork| fork . home_skgrepo == SkgrepoName::from ("mine-private") )
    . expect ("a fork of o in mine-private");
  let attribution = in_private . attribution . expect ("attributed across skgrepos");
  assert_eq! ( ( attribution . original, attribution . skgrepo ),
               ( ID::from ("o"), SkgrepoName::from ("mine") ));
  Ok (( )) }
