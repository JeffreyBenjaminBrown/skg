#!/bin/bash

# Integration test for focus and folded atoms functionality
# This script:
# - Backs up and resets test data to clean state (6 .skg files)
# - Starts an independent cargo run process with test config
# - Uses Emacs to test focus and folded atom addition during save
# - Cleans up any test artifacts and restores original state

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Focus and Folded Atoms Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

# Backup and reset functions
backup_and_reset_test_data() {
    echo "=== Backing up and resetting test data ==="

    back_up_skg_files "$TEST_DIR/data/owned/skg-data" 1 2 3 4 5 6

    for i in 1 2 3 4 5 6; do
        # Reset to clean state
        cat > "$TEST_DIR/data/owned/skg-data/$i.skg" << EOF
title: "$i"
pid: "$i"
contains: []
EOF
        echo "✓ Reset $i.skg to clean state"
    done
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="

    # Clean up Tantivy index contents but keep the directory
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

    restore_skg_files_from_backups "$TEST_DIR/data/owned/skg-data" 1 2 3 4 5 6
}

# Enhanced cleanup function
enhanced_cleanup() {
    cleanup_test_data
    cleanup  # Call original cleanup from test-lib.sh
}

trap enhanced_cleanup EXIT

# Setup test environment
backup_and_reset_test_data


make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$TEST_DIR/data/owned/skg-data"
EOF

run_server_and_client_test_then_exit
