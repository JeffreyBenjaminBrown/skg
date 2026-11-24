#!/bin/bash

# Integration test for containerward-view request functionality
# This script:
# - Starts an independent cargo run process with test config
# - Uses Emacs to test containerward-view request and integration
# - Cleans up test artifacts

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Containerward View Request Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

# Backup and reset functions
backup_and_reset_test_data() {
    echo "=== Backing up and resetting test data ==="

    back_up_skg_files "$TEST_DIR/data/owned/skg-data" 0 1 11 12 121 13 2

    for file in 0 1 11 12 121 13 2; do
        # Reset to clean state (no containment)
        cat > "$TEST_DIR/data/owned/skg-data/$file.skg" << EOF
title: '$file'
pid: '$file'
contains: []
EOF
        echo "✓ Reset $file.skg to clean state"
    done
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="

    # Clean up Tantivy index contents but keep the directory
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

    restore_skg_files_from_backups "$TEST_DIR/data/owned/skg-data" 0 1 11 12 121 13 2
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
