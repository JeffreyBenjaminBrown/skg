//! Test binary (see 'grouped_unit.rs' for why tests are grouped):
//! forks, mirrors and partner folders, and the views a save redraws.
//! - forking: fork, fork_attribution, receipt, fork_empty, forks_meet,
//!   cuts_from_forkers, hides_by_integration,
//!   hides_apply_to_every_fork_partner;
//! - forks folders and their members: forks_folder, flat_forks_folders,
//!   forkees_drawn_editable, forkers_drawn_editable,
//!   forkee_as_such_extension, forkee_content_named_by_an_extra_id,
//!   members_typed_into_a_forks_folder, forks_under_search_hits,
//!   mirrored_content_folder, mirrored_content_saves,
//!   mirrored_content_deletions;
//! - mirrors: mirror_substitution, mirror_in_place_of_an_extra_id;
//! - partner folders: partner_folder_matrix, partner_folder_order,
//!   partner_folder_warnings, extend_partner_folder_member;
//! - collateral redraws after a save: collateral_partner_folder,
//!   collateral_forkee_staleness, collateral_delete,
//!   collateral_new_link, collateral_skgrepo_move;
//! - what the refresh keeps and draws: what_the_refresh_keeps,
//!   idempotence (a refresh is a fixpoint),
//!   moved_headlines_whose_content_was_not_drawn,
//!   children_of_a_raw_root_are_raw, view_stats_sharing;
//! - a save's writes to nodes the skgrepo restriction keeps out:
//!   restricted_suppression.
//! Store-using tests across this binary are serialized by the fixture
//! mutex in 'server/test_utils.rs' when plain 'cargo test' runs them in
//! one process.

#[path = "shared/git_fixture_helpers.rs"]
#[allow(dead_code)] // This target uses only some of the helpers.
mod git_fixture_helpers;

#[path = "shared/git_fixture.rs"]
#[allow(dead_code)] // This target uses only some of the helpers.
mod git_fixture;

#[path = "shared/view_and_save_helpers.rs"]
#[allow(dead_code)] // Each test file uses only some of the helpers.
mod view_and_save_helpers;

#[path = "collateral_partner_folder.rs"]
mod collateral_partner_folder;

#[path = "collateral_forkee_staleness.rs"]
mod collateral_forkee_staleness;

#[path = "collateral_delete.rs"]
mod collateral_delete;

#[path = "collateral_new_link.rs"]
mod collateral_new_link;

#[path = "fork.rs"]
mod fork;

#[path = "fork_attribution.rs"]
mod fork_attribution;

#[path = "what_the_refresh_keeps.rs"]
mod what_the_refresh_keeps;

#[path = "collateral_repo_move.rs"]
mod collateral_skgrepo_move;

#[path = "extend_partner_folder_member.rs"]
mod extend_partner_folder_member;

#[path = "forks_folder.rs"]
mod forks_folder;

#[path = "mirrored_content_folder.rs"]
mod mirrored_content_folder;

#[path = "mirrored_content_saves.rs"]
mod mirrored_content_saves;

#[path = "mirrored_content_deletions.rs"]
mod mirrored_content_deletions;

#[path = "flat_forks_folders.rs"]
mod flat_forks_folders;

#[path = "hides_by_integration.rs"]
mod hides_by_integration;

#[path = "forkees_drawn_editable.rs"]
mod forkees_drawn_editable;
#[path = "forkers_drawn_editable.rs"]
mod forkers_drawn_editable;
#[path = "cuts_from_forkers.rs"]
mod cuts_from_forkers;
#[path = "forks_meet.rs"]
mod forks_meet;
#[path = "forkee_content_named_by_an_extra_id.rs"]
mod forkee_content_named_by_an_extra_id;
#[path = "members_typed_into_a_forks_folder.rs"]
mod members_typed_into_a_forks_folder;
#[path = "moved_headlines_whose_content_was_not_drawn.rs"]
mod moved_headlines_whose_content_was_not_drawn;

#[path = "hides_apply_to_every_fork_partner.rs"]
mod hides_apply_to_every_fork_partner;

#[path = "children_of_a_raw_root_are_raw.rs"]
mod children_of_a_raw_root_are_raw;

#[path = "idempotence.rs"]
mod idempotence;

#[path = "restricted_suppression.rs"]
mod restricted_suppression;

#[path = "forks_under_search_hits.rs"]
mod forks_under_search_hits;

#[path = "mirror_substitution.rs"]
mod mirror_substitution;

#[path = "partner_folder_matrix.rs"]
mod partner_folder_matrix;

#[path = "forkee_as_such_extension.rs"]
mod forkee_as_such_extension;

#[path = "partner_folder_order.rs"]
mod partner_folder_order;

#[path = "partner_folder_warnings.rs"]
mod partner_folder_warnings;

#[path = "view_stats_sharing.rs"]
mod view_stats_sharing;

#[path = "mirror_in_place_of_an_extra_id.rs"]
mod mirror_in_place_of_an_extra_id;

#[path = "receipt.rs"]
mod receipt;

#[path = "fork_empty.rs"]
mod fork_empty;
