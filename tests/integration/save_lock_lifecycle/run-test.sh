#!/bin/bash

# Integration test for the save-lock lifecycle.
# This script:
# - Backs up and resets test data (a.skg, b.skg, solo.skg) to a clean state
# - Starts an independent skg server with test config
# - Uses Emacs to open three overlapping views, save one, and verify that the
#   truly-non-collateral view becomes editable once the save stream settles
#   (the relax step narrowed the lock; the terminal save-result cleared the rest)
# - Cleans up test artifacts and restores original state

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Save-Lock Lifecycle Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

backup_and_reset_test_data() {
    echo "=== Backing up and resetting test data ==="
    back_up_skg_files "$TEST_DIR/data/owned/skg-data" a b solo

    # a contains b (so a view of b shows a as containerward -> b is collateral
    # to saving a). solo is standalone (truly non-collateral to saving a).
    cat > "$TEST_DIR/data/owned/skg-data/a.skg" << 'EOF'
title: a
pid: a
contains:
  - b
EOF
    echo "✓ Reset a.skg to clean state"

    cat > "$TEST_DIR/data/owned/skg-data/b.skg" << 'EOF'
title: b
pid: b
contains: []
EOF
    echo "✓ Reset b.skg to clean state"

    cat > "$TEST_DIR/data/owned/skg-data/solo.skg" << 'EOF'
title: solo
pid: solo
contains: []
EOF
    echo "✓ Reset solo.skg to clean state"
}

cleanup_test_data() {
    echo "=== Cleaning up test data ==="
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"
    restore_skg_files_from_backups "$TEST_DIR/data/owned/skg-data" a b solo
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
path = "$TEST_DIR/data/owned/skg-data"
EOF

run_server_and_client_test_then_exit
