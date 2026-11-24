//! From a saved buffer's text to a viewforest, and the checks the tree
//! must pass before anything is extracted from it.
//! - 'uninterpreted': the parse ('org_to_viewforest'), headline by
//!   headline.
//! - 'add_missing_info': what the parse supplies that a headline may
//!   leave out (pids, skgrepos, aliases).
//! - 'validate_tree': the whole buffer's structure
//!   ('find_buffer_errors_for_saving_in_graph').
//! - 'local': checks of one viewnode at a time.
//! - 'parse_metadata_sexp': reading a headline's '(skg ...)' metadata.
//! - 'viewnode_metadata': what that metadata says ('ViewnodeMetadata'),
//!   and the viewnode it makes ('viewnode_from_metadata').
//! - 'metadata_fields': the table of which headline kind takes which
//!   field, shared with the clients.

pub mod uninterpreted;
pub mod validate_tree;
pub mod add_missing_info;
pub mod local;
pub mod metadata_fields;
pub mod parse_metadata_sexp;
pub mod viewnode_metadata;
