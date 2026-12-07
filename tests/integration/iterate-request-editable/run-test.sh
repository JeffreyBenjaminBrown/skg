#!/bin/bash

# Integration test for C-c i c (skg-iterate.el,
# nvim/lua/skg/iterate.lua) against a real server.
# - The owned skgrepo holds Top, which contains Child a, b and c and
#   then Mirror, which contains the same three; each child has an
#   alias. A view of Top draws the three under Top editable and the
#   three under Mirror write-protected.
# - The client, on Mirror, runs C-c i c C-c s e: each child under
#   Mirror gets an editable-view request; the save moves editability
#   there, write-protecting the three under Top.
# - Then C-c i c C-c l a on Mirror: three saves, one per child, each
#   waited for, each drawing an alias folder under its child.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Iterate-over-children Integration Test ==="
echo "Test directory: $TEST_DIR"

cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

# Restore the fixtures the saves may rewrite, so reruns start clean.
restore_fixtures() {
  git -C "$PROJECT_ROOT" checkout -- \
    "tests/integration/iterate-request-editable/data/owned" 2>/dev/null || true
  delete_skg_files_except --quiet "$TEST_DIR/data/owned" \
    top mirror a b c
}
trap 'cleanup; restore_fixtures' EXIT
restore_fixtures

make_temp_config_in_data_folder << EOF
[[repos]]
name = "owned"
path = "$TEST_DIR/data/owned"
EOF

run_server_and_client_test_then_exit
