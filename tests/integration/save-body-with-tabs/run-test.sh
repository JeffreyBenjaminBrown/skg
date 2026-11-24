#!/bin/bash

# Integration test: verify that saving a content view whose body
# contains both real newlines and tab characters produces a YAML
# block-literal (|-) on disk — not a double-quoted single line full
# of "\n" escape sequences.
#
# Bug before the fix: yaml_serde's default emitter falls back to
# a double-quoted scalar whenever the body contains any tab, so
# tab-bearing bodies landed on disk as unreadable one-liners.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Save-Body-With-Tabs Integration Test ==="
echo "Test directory: $TEST_DIR"

FIXTURES="bwt-root"

backup_and_reset_test_data() {
    echo "=== Backing up test data ==="
    back_up_skg_files --brief "$TEST_DIR/data/owned/skg-data" $FIXTURES
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"
    restore_skg_files_from_backups --brief "$TEST_DIR/data/owned/skg-data" $FIXTURES
}

enhanced_cleanup() { cleanup_test_data; cleanup; }
trap enhanced_cleanup EXIT

backup_and_reset_test_data

make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$TEST_DIR/data/owned/skg-data"
EOF

run_server_and_client_test_then_exit
