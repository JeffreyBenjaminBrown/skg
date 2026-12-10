#!/bin/bash

# Integration test: followers of one note meet ('docs/follows.org', "Follows
# of one note meet"), driven through each client's own gestures.
# - Starts an independent skg server over one owned skgrepo: N
#   contains X1 to X4 and hides Z; R and T follow N; R contains X1 to
#   X3; T contains X1, X3, Y, Z and hides X2; Shelf contains N and T,
#   which, in R's flock folder, carry no containers folder all the same.
# - R's view: R's flat flock folder holds N, editable (herald bK),
#   keeping X1 to X3, which R contains, in its folder of what the user
#   keeps elsewhere, and T, an indirect member showing Y and Z (no 'b'
#   in its herald); the containers folders' members folded. X4 is cut
#   from N and the view saved: X4 stands in N's hidden-in folder.
# - N's view: Y is cut from T and pasted into N's content, and the
#   view saved: T stands first in N's flock folder, a mutual (bKb),
#   claiming, and Y in N's content.
# The test-emacs.el and test-nvim.lua headers say what each checks.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Follows Meet Integration Test ==="
echo "Test directory: $TEST_DIR"

cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

# Restore the fixtures the saves mutate, so reruns start clean.
restore_follows_meet_fixtures() {
  git -C "$PROJECT_ROOT" checkout -- \
    "tests/integration/follows-meet/data/main" 2>/dev/null || true
}
trap 'cleanup; restore_follows_meet_fixtures' EXIT
restore_follows_meet_fixtures


make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$TEST_DIR/data/main"
EOF

run_server_and_client_test_then_exit
