#!/bin/bash

# Integration test for the explicit follow gesture (skg-follow-node).
# - Starts an independent skg server with a single owned skgrepo.
# - Emacs opens the owned container Q (whose content is the owned M),
#   runs skg-follow-node on M, saves, and approves: a clone is created (it follows
#   M). In the one skgrepo, holding both, M stands as itself, so when Q
#   re-renders the clone stands in M's followed-and-followers folder.
# - Also checks that skg-follow-node itself saves nothing, and that
#   declining a follower strips the lingering (viewRequests follow) atom and
#   commits nothing.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Explicit-Follow (skg-follow-node) Integration Test ==="
echo "Test directory: $TEST_DIR"

cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

# Restore the fixtures the save mutates, so reruns start clean.
restore_follow_fixtures() {
  git -C "$PROJECT_ROOT" checkout -- \
    "tests/integration/follow-owned/data/owned" 2>/dev/null || true
  # Remove any clone .skg the test wrote into the owned skgrepo.
  find "$TEST_DIR/data/owned/owned" -name '*.skg' \
    ! -name 'Q.skg' ! -name 'M.skg' \
    ! -name 'Q2.skg' ! -name 'M2.skg' \
    ! -name 'Q3.skg' ! -name 'M3.skg' -delete 2>/dev/null || true
}
trap 'cleanup; restore_follow_fixtures' EXIT
restore_follow_fixtures


make_temp_config_in_data_folder << EOF
[[repos]]
name = "owned"
path = "$TEST_DIR/data/owned/owned"
EOF

run_server_and_client_test_then_exit
