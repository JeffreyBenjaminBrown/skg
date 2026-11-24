#!/bin/bash

# Integration test: skg-goto-in-magit-parent on a removed member.
#
# Graph at HEAD: a contains [b].
# Worktree:      a contains [].  (b removed from a's content)
# Both a.skg and b.skg still exist on disk.
#
# The test opens the diff view, verifies that its "all changes"
# buffer shows b under a as a removed member, calls
# skg-goto-in-magit-parent on b, and checks that magit navigates to
# a.skg (the parent) at the deletion line.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG View-Magit-Removed-Member Integration Test ==="

SKG_DATA="$TEST_DIR/data/owned/skg-data"
FIXTURES="a b"

backup_and_reset_test_data() {
    echo "=== Setting up git repo from fixture files ==="

    rm -rf "$SKG_DATA/.git"

    back_up_skg_files "$SKG_DATA" $FIXTURES

    cd "$SKG_DATA"
    git init -q
    git config user.email "test@test.com"
    git config user.name "Test"
    git add *.skg
    git commit -q -m "Initial commit"

    # Modify a.skg: remove b from its contains list.
    cat > "$SKG_DATA/a.skg" << 'EOF'
title: a
pid: a
EOF

    echo "✓ Git repo ready: a.skg modified (b removed from contains)"
}

cleanup_test_data() {
    rm -rf "$SKG_DATA/.git"
    restore_skg_files_from_backups "$SKG_DATA" $FIXTURES
    cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"
}

enhanced_cleanup() {
    cleanup_test_data
    cleanup
}

trap enhanced_cleanup EXIT

backup_and_reset_test_data


make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$SKG_DATA"
EOF

run_server_and_client_test_then_exit
