//! Test binary (see 'grouped_unit.rs' for why tests are grouped):
//! drawing views.
//! - content views and their budget: content_view, initial_view_bfs,
//!   editable_view_cascade_and_budget;
//! - viewnode IDs: viewnode_ids;
//! - the containerward chain: containerward_chain;
//! - follows in a view: hidden_from_follows, flock_folder_empty_persists,
//!   followee_heralds.

#[path = "shared/git_fixture_helpers.rs"]
#[allow(dead_code)] // This target uses only some of the helpers.
mod git_fixture_helpers;
#[path = "shared/view_and_save_helpers.rs"]
#[allow(dead_code)] // Each test file uses only some of the helpers.
mod view_and_save_helpers;

#[path = "content_view.rs"]
mod content_view;

#[path = "editable_view_cascade_and_budget.rs"]
mod editable_view_cascade_and_budget;

#[path = "hidden_from_follows.rs"]
mod hidden_from_follows;

#[path = "initial_view_bfs.rs"]
mod initial_view_bfs;

#[path = "flock_folder_empty_persists.rs"]
mod flock_folder_empty_persists;

#[path = "followee_heralds.rs"]
mod followee_heralds;

#[path = "viewnode_ids.rs"]
mod viewnode_ids;

#[path = "containerward_chain.rs"]
mod containerward_chain;

#[path = "title_completion.rs"]
mod title_completion;
