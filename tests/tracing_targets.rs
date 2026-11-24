// cargo nextest run --test grouped_saves -E 'test(tracing_targets::)'
//
// The 'tracing' targets pinned by hand where code moved between
// modules (a line's target is its module's unless it names one, and
// 'server.jsonl' and RUST_LOG filters name the old): the delete
// propagation's log line ('server/save/delete_propagation.rs') and the
// search index writer's spans ('server/dbs/tantivy/write.rs') stay
// under "skg::save". (The diff view's commit check,
// 'server/diff_view/commit.rs', is pinned in
// 'pruned_change_view/commit_processed.rs'.) The fixture's s contains
// k1 and k2; a save deletes k1, which strips it from s.

use crate::save_handler_helpers::{Fixture, fixture_from, new_connection, save, saved};
use crate::tracing_capture::{record_tracing, targets_of_events_starting, targets_of_spans_named};
use skg::dbs::tantivy::background_writer::wait_for_tantivy_writes_idle;
use skg::serve::ViewsState;

use std::error::Error;

/// Save a buffer deleting k1, which s contains: it must save.
fn delete_k1 (
) -> Result<(), Box<dyn Error>> {
  let mut f : Fixture = fixture_from (
    "tests/save_stale_buffers/fixtures", "tracing-targets", &["main", "theirs", "other"] ) ?;
  let mut connection : ViewsState = new_connection ();
  let result : String = save (
    &mut f, &mut connection, "unheld",
    "* (skg node (gnid k1) (skgRepos (nodeRepo main)) (editRequest delete)) k1\n",
    Some ("") );
  assert! ( saved (&result), "{}", result );
  wait_for_tantivy_writes_idle ();
  Ok (()) }

#[test]
fn the_delete_propagations_cleanup_line_is_logged_under_skg_save (
) -> Result<(), Box<dyn Error>> {
  record_tracing ();
  delete_k1 () ?;
  let targets : Vec<String> = targets_of_events_starting (
    "Adding 1 cleanup save(s) to remove references to deleted nodes." );
  assert! ( ! targets . is_empty () && targets . iter () . all ( |target| target == "skg::save" ),
            "{:?}", targets );
  Ok (()) }

#[test]
fn the_search_index_writers_spans_are_under_skg_save (
) -> Result<(), Box<dyn Error>> {
  record_tracing ();
  delete_k1 () ?;
  for name in [ "tantivy_writer_create", "tantivy_delete", "tantivy_add",
                "tantivy_commit", "tantivy_wait_merging_threads" ] {
    let targets : Vec<String> = targets_of_spans_named (name);
    assert! ( ! targets . is_empty () && targets . iter () . all ( |target| target == "skg::save" ),
              "{}: {:?}", name, targets ); }
  Ok (()) }
