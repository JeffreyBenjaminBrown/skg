//! PURPOSE: Draw the heralds of a connection's open views with the herald
//! script ('server/herald_schemes.rs'), and send them to the client
//! when they change. A client that wants them says so ("heralds on");
//! after each request the server checks every open view and sends,
//! unprompted, the heralds that changed:
//!
//!   ((response-type view-heralds) (view "ID") (scheme "NAME") (complete t|nil)
//!    (heralds ("VNID" HERALD ["#RRGGBB"])...))
//!   or: ((response-type view-heralds) (view "ID") (scheme "NAME") (error "WHY"))
//!
//! HERALD is nil, for a headline drawn as its metadata, or its runs of
//! text, each ("TEXT" STYLE), STYLE a style's name or nil. The color,
//! when the script's coloring gives the headline one, is what its
//! stars and title are drawn in. With
//! '(complete t)' the heralds are every headline's, and replace what
//! the client had; with '(complete nil)' they replace only the
//! headlines named.
//!
//! A view is drawn again in full when its outline (each headline's
//! place and metadata), its scheme or the skgrepo restriction changed,
//! or the graph changed other than by this connection's saves. After
//! such a save, only the headlines whose heralds read a node the save
//! touched or its neighborhood ('SaveAffectedIds') are drawn again.
//!
//! Requests:
//!   ((request . "heralds on") (on . "true"|"false"))
//!     -> ((response-type heralds-on) (on t|nil))
//!   ((request . "set herald scheme") (view . "ID") (scheme . "NAME"))
//!     -> ((response-type herald-scheme-set) (view "ID") (scheme "NAME"))
//!     The view is drawn again in full, even if its scheme is the same.
//!   ((request . "draw edited") (view . "ID") (headlines ("VNID" "(skg ...)")...))
//!     -> a view-heralds message, '(complete nil)', of those headlines
//!     and their parents, drawn with the metadata given in place of what
//!     the server last drew: the heralds of metadata the user edited,
//!     before the save.
//!   ((request . "draw metadata") (scheme . "NAME") (metadata "(skg ...)"...))
//!     -> ((response-type drawn-metadata) (heralds HERALD...)) or (error "...")
//!     Each metadata drawn as a headline of a view of its own, as the
//!     metadata editor's hints show what a value would look like.
//!   ((request . "herald schemes"))
//!     -> ((response-type herald-schemes) (schemes "NAME"...)) or (error "...")
//!     Asking builds the script again, so that one the user changed answers.

use crate::herald_questions::answer_questions;
use crate::herald_schemes::{HeraldSchemes, init_line, quote_for_script};
use crate::org_to_text::{OutlineRow, viewforest_outline};
use crate::serve::ViewsState;
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{send_response_with_length_prefix, value_from_request_sexp};
use crate::sexp_string::quote_sexp_string;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::env::{RuntimeGeneration, SkgEnv};
use crate::types::misc::ID;
use crate::types::views_state::ViewforestId;

use std::collections::hash_map::DefaultHasher;
use std::collections::{HashMap, HashSet};
use std::hash::{Hash, Hasher};
use std::net::TcpStream;
use std::sync::Arc;

/// The scheme a view is drawn with until the client picks another.
pub const DEFAULT_SCHEME : &str = "default";

/// A connection's heralds: whether the client wants them, the scheme
/// of each view, and what was last sent of each.
#[derive(Default)]
pub struct HeraldsState {
  pub on   : bool,
  schemes  : HashMap<ViewforestId, String>,
  sent     : HashMap<ViewforestId, SentHeralds>,
  saves    : SavesSince,
}

/// What was last sent of a view's heralds.
struct SentHeralds {
  /// Of the outline, the scheme and the skgrepo restriction.
  hash       : u64,
  /// The runtime generation whose graph they were drawn from.
  generation : u64,
  /// Each headline's herald, as sent, and the nodes it read.
  by_vnid    : HashMap<String, (String, Vec<ID>)>,
}

/// One headline as the script drew it.
pub struct DrawnHerald {
  pub vnid   : String,
  /// Its herald as the script wrote it.
  pub herald : String,
  /// Its color, "#rrggbb", if the script's coloring gave one.
  pub color  : Option<String>,
  /// The nodes it read.
  pub reads  : Vec<ID>,
}

impl DrawnHerald {
  /// '("VNID" HERALD ["#RRGGBB"])', as the client takes it.
  fn for_client (
    &self,
  ) -> String {
    match &self . color {
      Some (color) => format! ( " ({} {} {})", quote_for_script (&self . vnid),
                                self . herald, quote_sexp_string (color) ),
      None => format! ( " ({} {})", quote_for_script (&self . vnid), self . herald ), }}
}

/// The nodes this connection's saves touched (with their
/// neighborhoods) since generation 'base', if they account for every
/// change of the graph from 'base' to 'accounted'.
#[derive(Default)]
struct SavesSince {
  base      : u64,
  accounted : Option<u64>,
  ids       : HashSet<ID>,
}

impl HeraldsState {
  /// Record a save of this connection, from generation BEFORE to
  /// AFTER, touching IDS: a herald that read none of them stands.
  pub fn note_save (
    &mut self,
    before : u64,
    after  : u64,
    ids    : impl IntoIterator<Item = ID>,
  ) {
    if self . saves . accounted == Some (before) {
      self . saves . ids . extend (ids);
      self . saves . accounted = Some (after);
    } else {
      self . saves . accounted = None; }}

  fn saves_account_for (
    &self,
    from : u64,
    to   : u64,
  ) -> bool {
    from >= self . saves . base && self . saves . accounted == Some (to) }

  fn scheme_of (
    &self,
    view : &ViewforestId,
  ) -> String {
    self . schemes . get (view) . cloned ()
      . unwrap_or_else ( || DEFAULT_SCHEME . to_string () ) }
}

pub fn handle_heralds_on_request (
  stream      : &mut TcpStream,
  request     : &str,
  views_state : &mut ViewsState,
) {
  let on : bool = value_from_request_sexp ("on", request)
    . map ( |value| value != "false" ) . unwrap_or (true);
  views_state . heralds . on = on;
  if ! on { views_state . heralds . sent . clear (); }
  send_response_with_length_prefix ( stream, &format! (
    "((response-type {}) (on {}))",
    TcpToClient::HeraldsOn . repr_in_client (),
    if on { "t" } else { "nil" } )); }

pub fn handle_set_herald_scheme_request (
  stream      : &mut TcpStream,
  request     : &str,
  views_state : &mut ViewsState,
) {
  let view : String = value_from_request_sexp ("view", request) . unwrap_or_default ();
  let scheme : String = value_from_request_sexp ("scheme", request)
    . unwrap_or_else ( |_| DEFAULT_SCHEME . to_string () );
  let id : ViewforestId = ViewforestId::from_client_string ( view . clone () );
  views_state . heralds . sent . remove (&id);
  views_state . heralds . schemes . insert ( id, scheme . clone () );
  send_response_with_length_prefix ( stream, &format! (
    "((response-type {}) (view {}) (scheme {}))",
    TcpToClient::HeraldSchemeSet . repr_in_client (),
    quote_sexp_string (&view), quote_sexp_string (&scheme) )); }

pub fn handle_herald_schemes_request (
  stream  : &mut TcpStream,
  config  : &SkgConfig,
  schemes : &HeraldSchemes,
) {
  let answer : String =
    schemes . scheme_names (&init_line (config))
    . and_then ( |answer| script_answer_else_error (answer, "(schemes") )
    . unwrap_or_else ( |why| error_sexp (&why) );
  send_response_with_length_prefix ( stream, &format! (
    "((response-type {}) {})",
    TcpToClient::HeraldSchemes . repr_in_client (), answer )); }

pub fn handle_draw_edited_request (
  stream      : &mut TcpStream,
  request     : &str,
  env         : &SkgEnv,
  views_state : &ViewsState,
  restriction : &SkgrepoRestriction,
) {
  let view : String = value_from_request_sexp ("view", request) . unwrap_or_default ();
  let id : ViewforestId = ViewforestId::from_client_string ( view . clone () );
  let edited : HashMap<String, String> = list_after_label (request, "headlines") . into_iter ()
    . filter_map ( |entry| match entry {
      sexp::Sexp::List (pair) => match pair . as_slice () {
        [sexp::Sexp::Atom (sexp::Atom::S (vnid)), sexp::Sexp::Atom (sexp::Atom::S (metadata))] =>
          Some (( vnid . clone (), metadata . clone () )),
        [sexp::Sexp::Atom (sexp::Atom::I (vnid)), sexp::Sexp::Atom (sexp::Atom::S (metadata))] =>
          Some (( vnid . to_string (), metadata . clone () )),
        _ => None, },
      _ => None, } )
    . collect ();
  let scheme : String = views_state . heralds . scheme_of (&id);
  let view_text : String = quote_sexp_string (&view);
  let mut outline : Vec<OutlineRow> = match views_state . open_views . views . get (&id)
    . map ( |state| viewforest_outline (&state . viewforest) ) {
      Some (Ok (outline)) => outline,
      _ => Vec::new (), };
  let mut draw : Vec<String> = Vec::new ();
  for row in outline . iter_mut () {
    if let Some (metadata) = edited . get (&row . vnid) {
      row . metadata = metadata . clone ();
      draw . push ( row . vnid . clone () );
      if let Some (parent) = &row . parent { draw . push ( parent . clone () ); }}}
  draw . sort ();
  draw . dedup ();
  let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
  let message : String = match draw_heralds (
    &env . runtime . herald_schemes, &runtime, restriction, &scheme, &outline, &draw ) {
    Ok (drawn) => format! (
      "((response-type {}) (view {}) (scheme {}) (complete nil) (heralds{}))",
      TcpToClient::ViewHeralds . repr_in_client (), view_text, quote_sexp_string (&scheme),
      drawn . iter () . map (DrawnHerald::for_client) . collect::<String> () ),
    Err (why) => format! (
      "((response-type {}) (view {}) (scheme {}) (error {}))",
      TcpToClient::ViewHeralds . repr_in_client (), view_text,
      quote_sexp_string (&scheme), quote_sexp_string (&why) ), };
  send_response_with_length_prefix ( stream, &message ); }

/// The elements after LABEL in REQUEST's entry '(LABEL ...)'.
fn list_after_label (
  request : &str,
  label   : &str,
) -> Vec<sexp::Sexp> {
  match sexp::parse (request) {
    Ok (sexp::Sexp::List (entries)) => entries . into_iter () . find_map ( |entry| match entry {
      sexp::Sexp::List (items) if matches! ( items . first (),
        Some (sexp::Sexp::Atom (sexp::Atom::S (s))) if s == label ) =>
        Some ( items . into_iter () . skip (1) . collect () ),
      _ => None, } ) . unwrap_or_default (),
    _ => Vec::new (), }}

pub fn handle_draw_metadata_request (
  stream      : &mut TcpStream,
  request     : &str,
  env         : &SkgEnv,
  restriction : &SkgrepoRestriction,
) {
  let scheme : String = value_from_request_sexp ("scheme", request)
    . unwrap_or_else ( |_| DEFAULT_SCHEME . to_string () );
  let metadata : Vec<String> = list_after_label (request, "metadata") . into_iter ()
    . filter_map ( |item| match item {
      sexp::Sexp::Atom (sexp::Atom::S (s)) => Some (s),
      _ => None, } )
    . collect ();
  let outline : Vec<OutlineRow> = metadata . iter () . enumerate ()
    . map ( |(i, m)| OutlineRow { vnid : i . to_string (), parent : None,
                                  metadata : m . clone () } )
    . collect ();
  let draw : Vec<String> = outline . iter () . map ( |row| row . vnid . clone () ) . collect ();
  let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
  let answer : String = match draw_heralds (
    &env . runtime . herald_schemes, &runtime, restriction, &scheme, &outline, &draw ) {
    Ok (drawn) => {
      let by_vnid : HashMap<String, String> = drawn . into_iter ()
        . map ( |d| (d . vnid, d . herald) ) . collect ();
      format! ( "(heralds{})", draw . iter () . map ( |vnid| format! ( " {}",
        by_vnid . get (vnid) . map_or ("nil", String::as_str) )) . collect::<String> () ) },
    Err (why) => error_sexp (&why), };
  send_response_with_length_prefix ( stream, &format! (
    "((response-type {}) {})", TcpToClient::DrawnMetadata . repr_in_client (), answer )); }

/// Send the client the heralds of its open views that changed since
/// they were last sent, if it wants them.
pub fn send_changed_view_heralds (
  stream      : &mut TcpStream,
  env         : &SkgEnv,
  views_state : &mut ViewsState,
  restriction : &SkgrepoRestriction,
) {
  if ! views_state . heralds . on { return; }
  let runtime : Arc<RuntimeGeneration> = env . runtime_snapshot ();
  let generation : u64 = runtime . generation;
  let open : HashSet<&ViewforestId> = views_state . open_views . views . keys () . collect ();
  views_state . heralds . sent . retain ( |id, _| open . contains (id) );
  views_state . heralds . schemes . retain ( |id, _| open . contains (id) );
  let mut ids : Vec<ViewforestId> =
    views_state . open_views . views . keys () . cloned () . collect ();
  ids . sort_by_key (ViewforestId::repr_in_client);
  for id in ids {
    let outline : Vec<OutlineRow> = match views_state . open_views . views . get (&id)
      . map ( |view| viewforest_outline (&view . viewforest) ) {
        Some (Ok (outline)) => outline,
        Some (Err (e)) => {
          tracing::warn! ("heralds: could not outline view {}: {}", id . repr_in_client (), e);
          continue; },
        None => continue, };
    let scheme : String = views_state . heralds . scheme_of (&id);
    let hash : u64 = outline_hash (&outline, &scheme, restriction);
    let heralds : &HeraldsState = &views_state . heralds;
    let redraw : Redraw = match heralds . sent . get (&id) {
      Some (sent) if sent . hash == hash && sent . generation == generation =>
        Redraw::Nothing,
      Some (sent) if sent . hash == hash
                  && heralds . saves_account_for (sent . generation, generation) =>
        Redraw::Some ( sent . by_vnid . iter ()
          . filter ( |(_, (_, reads))| reads . iter ()
                     . any ( |read| heralds . saves . ids . contains (read) ))
          . map ( |(vnid, _)| vnid . clone () ) . collect () ),
      _ => Redraw::All, };
    let (draw, complete) : (Vec<String>, bool) = match redraw {
      Redraw::Nothing => continue,
      Redraw::Some (vnids) if vnids . is_empty () => {
        if let Some (sent) = views_state . heralds . sent . get_mut (&id) {
          sent . generation = generation; }
        continue; },
      Redraw::Some (mut vnids) => { vnids . sort (); (vnids, false) },
      Redraw::All => ( outline . iter () . map ( |row| row . vnid . clone () ) . collect (),
                       true ), };
    let drawn : Result<Vec<DrawnHerald>, String> =
      draw_heralds (&env . runtime . herald_schemes, &runtime, restriction,
                    &scheme, &outline, &draw);
    let view_text : String = quote_sexp_string ( &id . repr_in_client () );
    match drawn {
      Err (why) => {
        tracing::warn! ("heralds of view {}: {}", id . repr_in_client (), why);
        views_state . heralds . sent . insert ( id . clone (), SentHeralds {
          hash, generation, by_vnid : HashMap::new () } );
        send_response_with_length_prefix ( stream, &format! (
          "((response-type {}) (view {}) (scheme {}) (error {}))",
          TcpToClient::ViewHeralds . repr_in_client (), view_text,
          quote_sexp_string (&scheme), quote_sexp_string (&why) )); },
      Ok (drawn) => {
        let mut message : String = format! (
          "((response-type {}) (view {}) (scheme {}) (complete {}) (heralds",
          TcpToClient::ViewHeralds . repr_in_client (), view_text,
          quote_sexp_string (&scheme), if complete { "t" } else { "nil" } );
        for d in &drawn {
          message . push_str ( &d . for_client () ); }
        message . push_str ("))");
        let sent : &mut SentHeralds = views_state . heralds . sent . entry ( id . clone () )
          . or_insert_with ( || SentHeralds { hash, generation, by_vnid : HashMap::new () } );
        if complete { sent . by_vnid . clear (); }
        sent . hash = hash;
        sent . generation = generation;
        for d in drawn {
          sent . by_vnid . insert ( d . vnid, (d . herald, d . reads) ); }
        send_response_with_length_prefix ( stream, &message ); }}}
  views_state . heralds . saves = SavesSince {
    base : generation, accounted : Some (generation), ids : HashSet::new () }; }

/// What of a view to draw again: nothing; the headlines named, whose
/// heralds read what the connection's saves touched; or all of it,
/// when it was never sent, or its outline, scheme or restriction
/// changed, or the graph changed other than by the connection's saves.
enum Redraw {
  Nothing,
  Some (Vec<String>),
  All,
}

fn outline_hash (
  outline     : &[OutlineRow],
  scheme      : &str,
  restriction : &SkgrepoRestriction,
) -> u64 {
  let mut hasher : DefaultHasher = DefaultHasher::new ();
  outline . hash (&mut hasher);
  scheme . hash (&mut hasher);
  format! ("{:?}", restriction) . hash (&mut hasher);
  hasher . finish () }

/// The heralds of the headlines DRAW of the view OUTLINE, by SCHEME.
pub fn draw_heralds (
  schemes     : &HeraldSchemes,
  runtime     : &RuntimeGeneration,
  restriction : &SkgrepoRestriction,
  scheme      : &str,
  outline     : &[OutlineRow],
  draw        : &[String],
) -> Result<Vec<DrawnHerald>, String> {
  let reply : String = schemes . render (
    &init_line (&runtime . config),
    &render_line (scheme, outline, draw),
    &mut |ask| answer_questions (ask, &runtime . graph, &runtime . config, restriction) ) ?;
  if reply . starts_with ("(error") {
    let why : String = top_level_items (&reply) . get (1)
      . map ( |why| unquote (why) ) . unwrap_or ( reply . clone () );
    return Err (why); }
  if ! reply . starts_with ("(heralds") {
    return Err ( format! ( "the herald script answered with something else: {}",
                           reply . chars () . take (200) . collect::<String> () )); }
  let mut drawn : Vec<DrawnHerald> = Vec::new ();
  for item in top_level_items (&reply) . into_iter () . skip (1) {
    let parts : Vec<&str> = top_level_items (item);
    let (vnid, herald, reads, color) = match parts . as_slice () {
      [vnid, herald, reads] => (vnid, herald, reads, None),
      [vnid, herald, reads, color] => (vnid, herald, reads, Some (color)),
      _ => continue, };
    let reads : Vec<ID> = top_level_items (reads) . into_iter () . skip (1)
      . map ( |gnid| ID ( unquote (gnid) )) . collect ();
    // '(color "#rrggbb")'; anything else is no color.
    let color : Option<String> = color . and_then ( |color| {
      let items : Vec<&str> = top_level_items (color);
      match items . as_slice () {
        ["color", hex] => Some ( unquote (hex) ) . filter ( |hex| is_hex_color (hex) ),
        _ => None, }} );
    drawn . push ( DrawnHerald { vnid : unquote (vnid), herald : herald . to_string (),
                                 color, reads } ); }
  Ok (drawn) }

/// Whether TEXT is "#rrggbb".
fn is_hex_color (
  text : &str,
) -> bool {
  text . len () == 7 && text . starts_with ('#')
    && text [1..] . chars () . all ( |c| c . is_ascii_hexdigit () ) }

/// The script's '(render ...)' line.
pub fn render_line (
  scheme  : &str,
  outline : &[OutlineRow],
  draw    : &[String],
) -> String {
  let mut line : String = format! ( "(render {} (outline", quote_for_script (scheme) );
  for row in outline {
    line . push_str ( &format! (
      " ({} {} {})", quote_for_script (&row . vnid),
      row . parent . as_deref () . map_or ( "nil" . to_string (), quote_for_script ),
      quote_for_script (&row . metadata) )); }
  line . push_str (") (draw");
  for vnid in draw {
    line . push (' ');
    line . push_str ( &quote_for_script (vnid) ); }
  line . push_str ("))");
  line }

/// The script's answer if it is the one expected (it begins with
/// EXPECTED) or an error, else why not.
fn script_answer_else_error (
  answer   : String,
  expected : &str,
) -> Result<String, String> {
  if answer . starts_with (expected) || answer . starts_with ("(error") {
    Ok (answer)
  } else {
    Err ( format! ("the herald script answered with something else: {}",
                   answer . chars () . take (200) . collect::<String> () )) }}

fn error_sexp (
  why : &str,
) -> String {
  format! ( "(error {})", quote_sexp_string (why) ) }

/// The elements of the list TEXT, each as written: strings with their
/// quotes, lists with their parentheses. Empty if TEXT is no list.
pub fn top_level_items (
  text : &str,
) -> Vec<&str> {
  let text : &str = text . trim ();
  let Some (inner) = text . strip_prefix ('(') . and_then ( |t| t . strip_suffix (')') )
    else { return Vec::new (); };
  let mut items : Vec<&str> = Vec::new ();
  let bytes : &[u8] = inner . as_bytes ();
  let mut i : usize = 0;
  while i < bytes . len () {
    if bytes [i] . is_ascii_whitespace () { i += 1; continue; }
    let start : usize = i;
    match bytes [i] {
      b'"' => {
        i += 1;
        while i < bytes . len () && bytes [i] != b'"' {
          if bytes [i] == b'\\' { i += 1; }
          i += 1; }
        i += 1; },
      b'(' => {
        let mut depth : usize = 0;
        while i < bytes . len () {
          match bytes [i] {
            b'"' => {
              i += 1;
              while i < bytes . len () && bytes [i] != b'"' {
                if bytes [i] == b'\\' { i += 1; }
                i += 1; }},
            b'(' => depth += 1,
            b')' => { depth -= 1; if depth == 0 { i += 1; break; }},
            _ => {}, }
          i += 1; }},
      _ => {
        while i < bytes . len () && ! bytes [i] . is_ascii_whitespace ()
              && bytes [i] != b'(' && bytes [i] != b')' { i += 1; }}, }
    items . push ( &inner [start .. i . min (bytes . len ())] ); }
  items }

/// A string as written, without its quotes and escapes; an atom as it is.
fn unquote (
  text : &str,
) -> String {
  let Some (inner) = text . strip_prefix ('"') . and_then ( |t| t . strip_suffix ('"') )
    else { return text . to_string (); };
  let mut out : String = String::with_capacity ( inner . len () );
  let mut chars = inner . chars ();
  while let Some (c) = chars . next () {
    if c == '\\' {
      match chars . next () {
        Some ('n') => out . push ('\n'),
        Some ('r') => out . push ('\r'),
        Some ('t') => out . push ('\t'),
        Some (other) => out . push (other),
        None => {}, }
    } else { out . push (c); }}
  out }

#[cfg(test)]
#[path = "../../tests/unit/view_heralds.rs"]
mod tests;
