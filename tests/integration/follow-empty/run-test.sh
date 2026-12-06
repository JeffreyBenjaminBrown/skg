#!/bin/bash

# Integration test for the empty follower (skg-follow-empty, C-c m e; in
# Neovim :SkgFollowEmpty). Two owned skgrepos (owned, owned2) plus a
# foreign one.
# - The client opens P, in owned2 (whose content is foreign N, holding
#   N1 and N2), puts point on N, and runs the command; it prompts for
#   the skgrepo, the suggestion being "owned2", P's (not "owned", the
#   first declared), and takes it.
# - The follower F lands in "owned2": it follows N, has N's title and body,
#   contains and hides nothing, and carries an attribution. The client
#   then shows F's view, where N stands in F's followed-and-followers folder with N1
#   and N2 under it, and F has no other child.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Empty-Follow Integration Test ==="
echo "Test directory: $TEST_DIR"

cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

# Restore the fixtures, and remove the follower the test makes, so reruns
# start clean.
restore_follow_fixtures() {
  git -C "$PROJECT_ROOT" checkout -- \
    "tests/integration/follow-empty/data" 2>/dev/null || true
  find "$TEST_DIR/data/owned/owned"  -name '*.skg' -delete 2>/dev/null || true
  find "$TEST_DIR/data/owned/owned2" -name '*.skg' ! -name 'P.skg' -delete 2>/dev/null || true
}
trap 'cleanup; restore_follow_fixtures' EXIT
restore_follow_fixtures


make_temp_config_in_data_folder << EOF2
[[repos]]
name = "foreign"
path = "$TEST_DIR/data/foreign"
foreign = true

[[repos]]
name = "owned"
path = "$TEST_DIR/data/owned/owned"

[[repos]]
name = "owned2"
path = "$TEST_DIR/data/owned/owned2"
EOF2

run_server_and_client_test_then_exit
