//! PURPOSE: Draw headlines' heralds by a scheme of the herald script
//! ('server/herald_schemes.rs'), and name its schemes. The client
//! sends the metadata of the headlines it shows, and what it knows of
//! each from the headlines around it; the script's answer goes back
//! as it came.
//!
//! Request:  ((request . "render heralds") (scheme . "NAME")
//!            (headlines ("(skg ...)" CONTEXT...)...))
//!   CONTEXT: pendingDetachment | (folderChange processed|unprocessed)
//! Response: ((response-type rendered-heralds) (scheme "NAME")
//!            (heralds HERALD...))
//!   HERALD: nil, or (("TEXT" STYLE)...), STYLE a style or nil
//!   or:     ((response-type rendered-heralds) (scheme "NAME") (error "..."))
//!
//! Request:  ((request . "herald schemes"))
//! Response: ((response-type herald-schemes) (schemes "NAME"...))
//!   or:     ((response-type herald-schemes) (error "..."))
//!   Asking builds the script again, so that one the user changed answers.

use crate::herald_schemes::{HeraldSchemes, init_line, quote_for_script};
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{send_response_with_length_prefix, value_from_request_sexp};
use crate::sexp_string::quote_sexp_string;
use crate::types::config::SkgConfig;

use sexp::{Atom, Sexp};
use std::net::TcpStream;

pub fn handle_render_heralds_request (
  stream  : &mut TcpStream,
  request : &str,
  config  : &SkgConfig,
  schemes : &HeraldSchemes,
) {
  send_response_with_length_prefix (
    stream, &render_heralds_response (request, config, schemes) ); }

pub fn handle_herald_schemes_request (
  stream  : &mut TcpStream,
  config  : &SkgConfig,
  schemes : &HeraldSchemes,
) {
  send_response_with_length_prefix (
    stream, &herald_schemes_response (config, schemes) ); }

pub fn render_heralds_response (
  request : &str,
  config  : &SkgConfig,
  schemes : &HeraldSchemes,
) -> String {
  let scheme : String = value_from_request_sexp ("scheme", request)
    . unwrap_or_else ( |_| "default" . to_string () );
  let answer : String =
    render_line (&scheme, request)
    . and_then ( |line| schemes . render (&init_line (config), &line) )
    . and_then ( |answer| script_answer_else_error (answer, "(heralds") )
    . unwrap_or_else ( |why| error_sexp (&why) );
  format! ( "((response-type {}) (scheme {}) {})",
            TcpToClient::RenderedHeralds . repr_in_client (),
            quote_sexp_string (&scheme), answer ) }

pub fn herald_schemes_response (
  config  : &SkgConfig,
  schemes : &HeraldSchemes,
) -> String {
  let answer : String =
    schemes . scheme_names (&init_line (config))
    . and_then ( |answer| script_answer_else_error (answer, "(schemes") )
    . unwrap_or_else ( |why| error_sexp (&why) );
  format! ( "((response-type {}) {})",
            TcpToClient::HeraldSchemes . repr_in_client (), answer ) }

/// The script's answer if it is the one expected (it begins with
/// EXPECTED) or an error, else why not.
fn script_answer_else_error (
  answer   : String,
  expected : &str,
) -> Result<String, String> {
  if answer . starts_with (expected) || answer . starts_with ("(error") {
    Ok (answer)
  } else {
    Err ( format! ( "the herald script answered with something else: {}",
                    answer . chars () . take (200) . collect::<String> () )) }}

fn error_sexp (
  why : &str,
) -> String {
  format! ( "(error {})", quote_sexp_string (why) ) }

/// The script's '(render "SCHEME" ("METADATA" CONTEXT...)...)' for the
/// headlines of REQUEST.
fn render_line (
  scheme  : &str,
  request : &str,
) -> Result<String, String> {
  let parsed : Sexp = sexp::parse (request)
    . map_err ( |e| format! ("could not read the request: {}", e)) ?;
  let headlines : &[Sexp] = match &parsed {
    Sexp::List (entries) => entries . iter () . find_map ( |entry| match entry {
      Sexp::List (items) if matches! ( items . first (),
                                       Some (Sexp::Atom (Atom::S (s))) if s == "headlines" ) =>
        Some (&items [1..]),
      _ => None, } ) . unwrap_or (&[]),
    _ => &[], };
  let mut line : String = format! ( "(render {}", quote_for_script (scheme) );
  for headline in headlines {
    line . push (' ');
    line . push_str ( &headline_for_script (headline) ? ); }
  line . push (')');
  Ok (line) }

/// One headline as the script reads it: its metadata a string, its
/// context as the client wrote it.
fn headline_for_script (
  headline : &Sexp,
) -> Result<String, String> {
  match headline {
    Sexp::List (items) => match items . split_first () {
      Some ((Sexp::Atom (Atom::S (metadata)), context)) => Ok ( format! (
        "({}{})", quote_for_script (metadata),
        context . iter () . map ( |part| format! (" {}", bare (part)) )
          . collect::<String> () )),
      _ => Err ( "a headline's first element must be its metadata" . to_string () ), },
    _ => Err ( "each headline must be a list" . to_string () ), }}

/// A context part, its atoms bare: symbols only reach here.
fn bare (
  part : &Sexp,
) -> String {
  match part {
    Sexp::Atom (Atom::S (s)) => s . clone (),
    Sexp::Atom (Atom::I (i)) => i . to_string (),
    Sexp::Atom (Atom::F (f)) => f . to_string (),
    Sexp::List (items) => format! ( "({})",
      items . iter () . map (bare) . collect::<Vec<_>> () . join (" ") ), }}

#[cfg(test)]
#[path = "../../../tests/unit/render_heralds.rs"]
mod tests;
