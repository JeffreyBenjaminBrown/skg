//! PURPOSE: Serve the warnings the server raised as it started (see
//! 'unknown_top_level_config_key_warnings' and
//! 'foreign_section_warnings'). Each client asks once per
//! connection, before it requests any view, and shows a non-empty
//! answer in a buffer of its own.

use crate::serve::protocol::TcpToClient;
use crate::serve::util::{format_string_list_sexp, send_response_with_length_prefix, sexp_to_client_string, tag_sexp_response};

use sexp::Sexp;
use std::net::TcpStream;

pub fn handle_server_warnings_request (
  stream   : &mut TcpStream,
  warnings : &[String],
) {
  send_response_with_length_prefix (
    stream,
    & server_warnings_response (warnings) ); }

/// '((response-type server-warnings) (warnings ("..." ...)))'.
/// Every warning holds whitespace, so each prints double-quoted.
pub fn server_warnings_response (
  warnings : &[String],
) -> String {
  let payload : Sexp =
    Sexp::List ( vec! [
      format_string_list_sexp ("warnings", warnings), ] );
  tag_sexp_response (
    TcpToClient::ServerWarnings,
    & sexp_to_client_string (&payload) ) }
