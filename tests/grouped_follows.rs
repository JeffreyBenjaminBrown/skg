//! Test binary (see 'grouped_unit.rs' for why tests are grouped):
//! follows, mirrors and partner folders, and the views a save redraws.
//! - following: follow, follow_attribution, follow_empty, follows_meet,
//!   cuts_from_followers, hides_by_integration,
//!   hides_apply_to_every_follow_partner;
//! - followed-and-followers folders and their members: follows_folder, flat_follows_folders,
//!   followees_drawn_editable, followers_drawn_editable,
//!   followee_as_such_extension, followee_content_named_by_an_extra_id,
//!   members_typed_into_a_follows_folder, follows_under_search_hits,
//!   mirrored_content_folder, mirrored_content_saves,
//!   mirrored_content_deletions;
//! - mirrors: mirror_substitution, mirror_in_place_of_an_extra_id;
//! - partner folders: partner_folder_matrix, partner_folder_order,
//!   partner_folder_warnings, extend_partner_folder_member;
//! - collateral redraws after a save: collateral_partner_folder,
//!   collateral_followee_staleness, collateral_delete,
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

#[path = "collateral_followee_staleness.rs"]
mod collateral_followee_staleness;

#[path = "collateral_delete.rs"]
mod collateral_delete;

#[path = "collateral_new_link.rs"]
mod collateral_new_link;

#[path = "follow.rs"]
mod follow;

#[path = "follow_attribution.rs"]
mod follow_attribution;

#[path = "what_the_refresh_keeps.rs"]
mod what_the_refresh_keeps;

#[path = "collateral_repo_move.rs"]
mod collateral_skgrepo_move;

#[path = "extend_partner_folder_member.rs"]
mod extend_partner_folder_member;

#[path = "follows_folder.rs"]
mod follows_folder;

#[path = "mirrored_content_folder.rs"]
mod mirrored_content_folder;

#[path = "mirrored_content_saves.rs"]
mod mirrored_content_saves;

#[path = "mirrored_content_deletions.rs"]
mod mirrored_content_deletions;

#[path = "flat_follows_folders.rs"]
mod flat_follows_folders;

#[path = "hides_by_integration.rs"]
mod hides_by_integration;

#[path = "followees_drawn_editable.rs"]
mod followees_drawn_editable;
#[path = "followers_drawn_editable.rs"]
mod followers_drawn_editable;
#[path = "cuts_from_followers.rs"]
mod cuts_from_followers;
#[path = "follows_meet.rs"]
mod follows_meet;
#[path = "followee_content_named_by_an_extra_id.rs"]
mod followee_content_named_by_an_extra_id;
#[path = "members_typed_into_a_follows_folder.rs"]
mod members_typed_into_a_follows_folder;
#[path = "moved_headlines_whose_content_was_not_drawn.rs"]
mod moved_headlines_whose_content_was_not_drawn;

#[path = "hides_apply_to_every_follow_partner.rs"]
mod hides_apply_to_every_follow_partner;

#[path = "children_of_a_raw_root_are_raw.rs"]
mod children_of_a_raw_root_are_raw;

#[path = "idempotence.rs"]
mod idempotence;

#[path = "restricted_suppression.rs"]
mod restricted_suppression;

#[path = "follows_under_search_hits.rs"]
mod follows_under_search_hits;

#[path = "mirror_substitution.rs"]
mod mirror_substitution;

#[path = "partner_folder_matrix.rs"]
mod partner_folder_matrix;

#[path = "followee_as_such_extension.rs"]
mod followee_as_such_extension;

#[path = "partner_folder_order.rs"]
mod partner_folder_order;

#[path = "partner_folder_warnings.rs"]
mod partner_folder_warnings;

#[path = "view_stats_sharing.rs"]
mod view_stats_sharing;

#[path = "mirror_in_place_of_an_extra_id.rs"]
mod mirror_in_place_of_an_extra_id;


#[path = "follow_empty.rs"]
mod follow_empty;
