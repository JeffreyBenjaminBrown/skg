// A 'tracing' subscriber that records the target and name of every
// span and event, for tests that pin the target a log line or span
// is under (a line moved between modules keeps the target its
// readers filter by: 'coding-advice/ai-agents.org', "A
// behaviour-preserving change preserves what the tests do not
// check"). It is the process's global subscriber, installed once,
// since the code under test may log from other threads (the search
// index's background writer). Each test should look only for the
// records it expects, which other tests of the same process cannot
// remove. Declared in 'tests/grouped_saves.rs' and
// 'tests/grouped_repos.rs'.

use std::fmt::Debug;
use std::sync::{Mutex, OnceLock};
use tracing::field::{Field, Visit};
use tracing::span::{Attributes, Id};
use tracing::{Event, Subscriber};
use tracing_subscriber::layer::{Context, Layer, SubscriberExt};
use tracing_subscriber::registry::Registry;

/// A span or an event, as recorded.
#[derive(Clone, Debug, PartialEq)]
pub struct Traced {
  pub is_span : bool,
  pub target  : String,
  pub name    : String,   // a span's name; an event's is its callsite's
  pub message : String,   // an event's message; empty for a span
}

static TRACED : OnceLock<Mutex<Vec<Traced>>> = OnceLock::new ();

fn traced (
) -> &'static Mutex<Vec<Traced>> {
  TRACED . get_or_init ( || Mutex::new (Vec::new ()) ) }

struct MessageOf (String);

impl Visit for MessageOf {
  fn record_str (&mut self, field : &Field, value : &str) {
    if field . name () == "message" { self . 0 = value . to_string (); }}
  fn record_debug (&mut self, field : &Field, value : &dyn Debug) {
    if field . name () == "message" { self . 0 = format! ("{:?}", value); }}}

struct Recorder;

impl<S : Subscriber> Layer<S> for Recorder {
  fn on_new_span (&self, attributes : &Attributes<'_>, _id : &Id, _context : Context<'_, S>) {
    traced () . lock () . unwrap () . push ( Traced {
      is_span : true,
      target  : attributes . metadata () . target () . to_string (),
      name    : attributes . metadata () . name () . to_string (),
      message : String::new () } ); }
  fn on_event (&self, event : &Event<'_>, _context : Context<'_, S>) {
    let mut message : MessageOf = MessageOf (String::new ());
    event . record (&mut message);
    traced () . lock () . unwrap () . push ( Traced {
      is_span : false,
      target  : event . metadata () . target () . to_string (),
      name    : event . metadata () . name () . to_string (),
      message : message . 0 } ); }}

/// Make the recorder the global subscriber, once per process. Panics
/// if another global subscriber was set first.
pub fn record_tracing (
) {
  static INSTALLED : OnceLock<()> = OnceLock::new ();
  INSTALLED . get_or_init ( || {
    tracing::subscriber::set_global_default (
      Registry::default () . with (Recorder) )
      . expect ("no other global tracing subscriber"); } ); }

/// Every span and event recorded so far.
pub fn traced_so_far (
) -> Vec<Traced> {
  traced () . lock () . unwrap () . clone () }

/// The targets of the spans named 'name' recorded so far.
pub fn targets_of_spans_named (
  name : &str,
) -> Vec<String> {
  traced_so_far () . into_iter ()
    . filter ( |record| record . is_span && record . name == name )
    . map ( |record| record . target )
    . collect () }

/// The targets of the events whose message starts with 'start'
/// recorded so far.
pub fn targets_of_events_starting (
  start : &str,
) -> Vec<String> {
  traced_so_far () . into_iter ()
    . filter ( |record| ! record . is_span && record . message . starts_with (start) )
    . map ( |record| record . target )
    . collect () }
