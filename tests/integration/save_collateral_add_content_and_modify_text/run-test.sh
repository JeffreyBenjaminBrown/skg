#!/bin/bash

# Integration test for collateral buffer updates: title edit + add child
# This script:
# - Backs up and resets test data (a.skg and b.skg) to clean state
# - Starts an independent skg server with test config
# - Uses Emacs to test that editing a title and adding a child in one buffer
#   propagates to another open buffer via its collateral rerender
# - Cleans up test artifacts and restores original state

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Collateral Add Content Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

# Backup and reset functions
backup_and_reset_test_data() {
    echo "=== Backing up and resetting test data ==="

    # Clean up any UUID files from previous test runs
    delete_skg_files_except --quiet "$TEST_DIR/data/owned/skg-data" a b
    echo "✓ Cleaned up existing UUID files"

    back_up_skg_files "$TEST_DIR/data/owned/skg-data" a b

    # Reset a.skg to clean state
    cat > "$TEST_DIR/data/owned/skg-data/a.skg" << 'EOF'
title: a
pid: a
contains:
  - b
EOF
    echo "✓ Reset a.skg to clean state"

    # Reset b.skg to clean state
    cat > "$TEST_DIR/data/owned/skg-data/b.skg" << 'EOF'
title: b
pid: b
contains:
  - a
EOF
    echo "✓ Reset b.skg to clean state"
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="

    # Clean up any UUID files created during test
    delete_skg_files_except "$TEST_DIR/data/owned/skg-data" a b

    # Clean up Tantivy index contents but keep the directory
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

    restore_skg_files_from_backups "$TEST_DIR/data/owned/skg-data" a b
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
