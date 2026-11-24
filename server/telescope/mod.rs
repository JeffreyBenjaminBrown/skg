//! Privacy telescopes: a node is its same-pid '.skg' files, one section
//! per skgrepo, most public first ('docs/telescopes.org'). This module
//! turns sections into a node and back, and holds the two rules for
//! a title or body selected below the node's home (overPrivateText);
//! reading and writing the files is 'dbs/filesystem/'.
//! - 'types': 'Telescope', sections, and illegal sections.
//! - 'compose': sections to the node's lists ('compose_telescope').
//! - 'decompose': a node to its sections ('decompose_node').
//! - 'invariants': the telescope violations a load or save reports.
//! - 'dependencies_manifest': the fold order of foreign skgrepos
//!   (OTHER_SKGREPO_DEPENDENCIES.toml).
//! - 'text_release': whether a response may carry such text
//!   ('decide'), and the challenge that asks the user.
//! - 'hoist': whether a save would publish such text, and the Hoist
//!   confirmation that offers to move it home.
//! .
//! Where the rules are applied, outside this folder:
//! - Reading and writing: 'dbs/filesystem/one_node.rs' (one node's
//!   telescope, and which sections a write may touch) and
//!   'multiple_nodes.rs' (every telescope, at load).
//! - Checking: 'dbs/init.rs' and 'dbs/in_rust_graph/complete_validation.rs'
//!   at load, 'dbs/in_rust_graph/prepared_update.rs' and 'save.rs' at a
//!   save, 'repo_watch/reload.rs' at a reload; illegal edits are drawn
//!   by 'refresh/goal.rs' and 'refresh/visit.rs'.
//! - Hoist: 'serve/handlers/save_buffer.rs' asks, 'save.rs' writes
//!   it and 'dbs/filesystem/one_node.rs' checks it ('verify_hoist'),
//!   'nodeMerge.rs' refuses a merge without it.
//! - Text release: 'rerender_pass.rs', 'serve/rerender_stream.rs' and
//!   the view handlers ('single_root_view', 'titles_by_gnids',
//!   'export_to_org', 'text_search'; search also excludes such nodes
//!   in 'dbs/tantivy/search.rs'); the 'export-org' subcommand applies
//!   its own copy of the rule ('main.rs', 'run_export_org').
//! - The graph at HEAD: 'git_ops/git_snapshot.rs'; the diff view's
//!   overPrivateText change: 'diff_view/other_changes.rs'.

pub mod dependencies_manifest;
pub mod compose;
pub mod hoist;
pub mod invariants;
pub mod text_release;
pub mod types;
pub mod decompose;

#[cfg(test)]
#[path = "../../tests/unit/telescope.rs"]
mod tests;
