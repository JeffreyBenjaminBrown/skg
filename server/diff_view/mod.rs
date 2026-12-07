//! The diff view (C-c v d): up to four buffers, each rendered over the
//! graph straddle ('server/graph_straddle/'). 'docs/diff-view.org'
//! describes it; this module implements it:
//! - 'pruned_change_view.rs': C, R, U and D, and each buffer's sets;
//! - 'root_walk.rs': the walk from a changed node to its root,
//!   containerward and through mirrors;
//! - 'buffer_rerender.rs': a whole buffer, its stub roots, its first
//!   rendering and its refresh, each a refresh in diff-view mode
//!   ('server/refresh/diff_view.rs');
//! - 'changes.rs': what changed about a node, and the change viewnodes
//!   that say it;
//! - 'change_viewnodes.rs': the diff view's own viewnodes;
//! - 'change_leaves.rs': the change-forest leaves and whether they are processed;
//! - 'processed_summary.rs': the changed and processed nodes counted;
//! - 'commit_choice.rs': which changed nodes a commit takes;
//! - 'commit.rs': the commit of those nodes, and its check;
//! - 'other_changes.rs': the changes to a node's files that no other
//!   leaf records;
//! - 'processed_store.rs': the marks the user set;
//! - 'processed_requests.rs': where the store meets a viewforest;
//! - 'named_leaf_set.rs': what a processed request names;
//! - 'reply_swaths.rs': the new notes of one skgrepo that follow
//!   notes of another, with their new content homed there too, which one request marks
//!   processed;
//! - 'restore_requests.rs': what a save writes for the two restore
//!   requests.

pub mod buffer_rerender;
pub mod change_leaves;
pub mod change_viewnodes;
pub mod commit;
pub mod commit_choice;
pub mod changes;
pub mod named_leaf_set;
pub mod pruned_change_view;
pub mod processed_requests;
pub mod processed_store;
pub mod processed_summary;
pub mod reply_swaths;
pub mod restore_requests;
pub mod root_walk;
pub mod other_changes;
