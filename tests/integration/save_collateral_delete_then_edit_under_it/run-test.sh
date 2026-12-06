#!/bin/bash

# Integration test: a save deletes a node another buffer shows, and that
# buffer, now holding tombstones, is edited and saved (README/detail.org)
# This script:
# - Backs up and resets test data (five .skg fixtures) to clean state
# - Starts an independent skg server with test config
# - Uses a client to test node deletion via editRequest and the saves
#   of the buffer the deletion left holding tombstones
# - Cleans up test artifacts and restores original state

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Collateral Delete Then Edit Under It Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

FIXTURE_FILES=("1" "11" "subee" "subee-1" "also-hidden")

# Backup and reset functions
backup_and_reset_test_data() {
    echo "=== Backing up and resetting test data ==="

    # Clean up any UUID files from previous test runs
    delete_skg_files_except --quiet "$TEST_DIR/data/owned/skg-data" "${FIXTURE_FILES[@]}"
    echo "✓ Cleaned up existing UUID files"

    back_up_skg_files --brief "$TEST_DIR/data/owned/skg-data" "${FIXTURE_FILES[@]}"

    # Reset 1.skg
    cat > "$TEST_DIR/data/owned/skg-data/1.skg" << 'EOF'
title: "1"
pid: "1"
contains:
  - "11"
EOF

    # Reset 11.skg
    cat > "$TEST_DIR/data/owned/skg-data/11.skg" << 'EOF'
title: "11"
pid: "11"
aliases:
  - eleven
follows:
  - subee
hides:
  - subee-1
  - also-hidden
EOF

    # Reset subee.skg
    cat > "$TEST_DIR/data/owned/skg-data/subee.skg" << 'EOF'
title: subee
pid: subee
contains:
  - subee-1
EOF

    # Reset subee-1.skg
    cat > "$TEST_DIR/data/owned/skg-data/subee-1.skg" << 'EOF'
title: subee-1
pid: subee-1
EOF

    # Reset also-hidden.skg
    cat > "$TEST_DIR/data/owned/skg-data/also-hidden.skg" << 'EOF'
title: also-hidden
pid: also-hidden
EOF

    echo "✓ Reset all fixture files to clean state"
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="

    # Clean up any UUID files created during test
    delete_skg_files_except "$TEST_DIR/data/owned/skg-data" "${FIXTURE_FILES[@]}"

    # Clean up Tantivy index contents but keep the directory
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

    restore_skg_files_from_backups "$TEST_DIR/data/owned/skg-data" "${FIXTURE_FILES[@]}"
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
