#!/bin/bash

# Integration test for aliases-view request functionality
# This script:
# - Starts an independent cargo run process with test config
# - Uses Emacs to test aliases-view request and integration
# - Cleans up test artifacts

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Aliases View Request Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

# Backup and reset functions
backup_and_reset_test_data() {
    echo "=== Backing up and resetting test data ==="

    # Create skg-data directory if it doesn't exist
    mkdir -p "$TEST_DIR/data/owned/skg-data"

    back_up_skg_files "$TEST_DIR/data/owned/skg-data" test-node

    # Create a test node with aliases
    cat > "$TEST_DIR/data/owned/skg-data/test-node.skg" << EOF
title: 'Test Node'
pid: 'test-node'
aliases:
- 'first alias'
- 'second alias'
EOF
    echo "✓ Created test-node.skg with test aliases"
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="

    # Clean up Tantivy index contents but keep the directory
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

    # The test made test-node.skg; put back the one it replaced, if any.
    rm -f "$TEST_DIR/data/owned/skg-data/test-node.skg"
    if [ -z "$(find "$TEST_DIR/data/owned/skg-data" -name "test-node.skg.backup.*" | head -1)" ]; then
        echo "✓ Removed test file test-node.skg"
    fi
    restore_skg_files_from_backups "$TEST_DIR/data/owned/skg-data" test-node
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
