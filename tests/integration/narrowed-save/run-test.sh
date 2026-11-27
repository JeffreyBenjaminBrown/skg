#!/bin/bash

# Integration test for saving a narrowed Emacs view (Emacs only: Neovim
# has no narrowing). This script:
# - Backs up and resets the test data (r contains a and b; a, with a
#   body, contains a1) to a clean state
# - Starts an independent skg server with test config
# - Uses Emacs to narrow a view of r to a's subtree, edit and save it,
#   and checks that the whole view was saved and the narrowing kept;
#   then that a collateral redraw keeps it too
# - Cleans up test artifacts and restores original state

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Narrowed Save Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

SKG_DATA="$TEST_DIR/data/owned/skg-data"

backup_and_reset_test_data() {
    echo "=== Backing up and resetting test data ==="
    back_up_skg_files --brief "$SKG_DATA" r a a1 b
    printf 'title: r\npid: r\ncontains:\n  - a\n  - b\n' > "$SKG_DATA/r.skg"
    printf "title: a\npid: a\nbody: a's body\ncontains:\n  - a1\n" > "$SKG_DATA/a.skg"
    printf 'title: a1\npid: a1\ncontains: []\n' > "$SKG_DATA/a1.skg"
    printf 'title: b\npid: b\ncontains: []\n' > "$SKG_DATA/b.skg"
    echo "✓ Reset r, a, a1 and b to a clean state"
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"
    restore_skg_files_from_backups --brief "$SKG_DATA" r a a1 b
    delete_skg_files_except --quiet "$SKG_DATA" r a a1 b
}

enhanced_cleanup() {
    cleanup_test_data
    cleanup  # Call original cleanup from test-lib.sh
}

trap enhanced_cleanup EXIT

backup_and_reset_test_data

make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$SKG_DATA"
EOF

run_server_and_client_test_then_exit
