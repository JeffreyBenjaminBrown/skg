#!/bin/bash

# Integration test: the fast search and mention (C-c f RET, C-c e RET),
# which complete titles. TAB completes
# "a" to "ax" and lists the longer titles, "n a" to "nj ax" and an
# alias like a title; RET on "AX" goes to the
# node ax; RET on a title no node has makes the node, in the skgrepo
# asked for, links to it, and goes there.
# Fixtures: the nodes ax, axb (alias "zebra crossing") and njax ("nj ax"). The node the test
# makes is deleted afterwards.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"
DATA="$TEST_DIR/data/owned/skg-data"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Title Completion Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

cleanup_test_data() {
  delete_skg_files_except --quiet "$DATA" ax axb njax
  cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"
}

trap 'cleanup_test_data; cleanup' EXIT
cleanup_test_data

make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$DATA"
EOF

run_server_and_client_test_then_exit
