// The pruned change view and the "all changes" buffer of the diff view
// ('docs/diff-view.org', "C, R, U and D"),
// over git fixtures in 'tests/pruned_change_view/fixtures/'.
//
// cargo nextest run --test grouped_repos -E 'test(pruned_change_view::)'

#[path = "pruned_change_view/common.rs"]
pub(crate) mod common;
#[path = "pruned_change_view/sets.rs"]
mod sets;
#[path = "pruned_change_view/buffer.rs"]
mod buffer;
#[path = "pruned_change_view/request.rs"]
mod request;
#[path = "pruned_change_view/processed.rs"]
mod processed;
#[path = "pruned_change_view/marks_by_letter.rs"]
mod marks_by_letter;
#[path = "pruned_change_view/other_buffers.rs"]
mod other_buffers;
#[path = "pruned_change_view/stage_and_commit.rs"]
mod stage_and_commit;
#[path = "pruned_change_view/editing.rs"]
mod editing;
#[path = "pruned_change_view/folding.rs"]
mod folding;
#[path = "pruned_change_view/recomputed_sets.rs"]
mod recomputed_sets;
#[path = "pruned_change_view/write_protecting.rs"]
mod write_protecting;
#[path = "pruned_change_view/partner_folder_check.rs"]
mod partner_folder_check;
#[path = "pruned_change_view/users_notes.rs"]
mod users_notes;
#[path = "pruned_change_view/order.rs"]
mod order;
#[path = "pruned_change_view/after_a_commit.rs"]
mod after_a_commit;
#[path = "pruned_change_view/restore.rs"]
mod restore;
#[path = "pruned_change_view/one_child_per_key.rs"]
mod one_child_per_key;
#[path = "pruned_change_view/commit_processed.rs"]
mod commit_processed;
#[path = "pruned_change_view/flock_folder.rs"]
mod flock_folder;
#[path = "pruned_change_view/through_mirrors.rs"]
mod through_mirrors;
#[path = "pruned_change_view/opening_time.rs"]
mod opening_time;
#[path = "pruned_change_view/transformed_view.rs"]
mod transformed_view;
#[path = "pruned_change_view/unprocessed_buffers.rs"]
mod unprocessed_buffers;
