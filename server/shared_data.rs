//! PURPOSE: The files of 'shared/', the tables the server and both
//! clients read, as this server was built with them. The modules that
//! parse them take them from here; the herald-rules reply sends them
//! whole ('shared_data_sexp'), so that a client whose copies, read
//! when it loaded, differ can say so instead of drawing by the wrong
//! table.

use crate::sexp_string::quote_sexp_string;

/// 'shared/herald-styles.json': the styles of the heralds.
pub const HERALD_STYLES_JSON : &str =
  include_str! ("../shared/herald-styles.json");

/// 'shared/metadata-fields.json': the metadata fields a user may set.
pub const METADATA_FIELDS_JSON : &str =
  include_str! ("../shared/metadata-fields.json");

/// 'shared/relations.json': the relations, their letters and order.
pub const RELATIONS_JSON : &str =
  include_str! ("../shared/relations.json");

/// Each file of 'shared/' by its name there, with its text.
pub const SHARED_FILES : [(&str, &str); 3] = [
  ( "herald-styles.json",   HERALD_STYLES_JSON ),
  ( "metadata-fields.json", METADATA_FIELDS_JSON ),
  ( "relations.json",       RELATIONS_JSON ) ];

/// '(sharedData ("NAME" "TEXT")...)', one entry per file of
/// 'SHARED_FILES', the text exactly as embedded.
pub fn shared_data_sexp (
) -> String {
  let entries : Vec<String> = SHARED_FILES . iter ()
    . map ( |(name, text)| format! ( "({} {})",
                                     quote_sexp_string (name),
                                     quote_sexp_string (text) ) )
    . collect ();
  format! ( "(sharedData {})", entries . join (" ") ) }

#[cfg(test)]
#[path = "../tests/unit/shared_data.rs"]
mod tests;
