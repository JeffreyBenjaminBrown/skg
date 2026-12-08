//! PURPOSE: Serve the herald rule table (see server/heralds.rs) and,
//! beside it, the skgrepo label table the clients render a
//! 'repoBoundary' with, and the files of 'shared/' as this server was
//! built with them ('shared_data_sexp'), which a client compares with
//! its own. Each client requests these once per connection and
//! caches them. The Neovim client hands the rules to its lens engine;
//! the Emacs client draws by the herald schemes
//! ('server/herald_schemes.rs', 'serve/view_heralds.rs'), whose default
//! draws the same heralds, and reads the labels and the shared files.
//!
//! Response: (("response-type" "herald-rules") (content "RULES")
//!            (skgrepoLabels ("REPO" "LABEL")...)
//!            (sharedData ("NAME" "TEXT")...))

use crate::heralds::{herald_rules_sexp, skgrepo_labels_sexp};
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{send_response_with_length_prefix, tag_sexp_response};
use crate::sexp_string::quote_sexp_string;
use crate::shared_data::shared_data_sexp;
use crate::types::config::SkgConfig;

use std::net::TcpStream;

pub fn handle_herald_rules_request (
  stream : &mut TcpStream,
  config : &SkgConfig,
) {
  send_response_with_length_prefix (
    stream,
    & herald_rules_response (config) ); }

pub fn herald_rules_response (
  config : &SkgConfig,
) -> String {
  tag_sexp_response (
    TcpToClient::HeraldRules,
    & format! ( "((content {}) {} {})",
                quote_sexp_string ( &herald_rules_sexp () ),
                skgrepo_labels_sexp (config),
                shared_data_sexp () )) }
