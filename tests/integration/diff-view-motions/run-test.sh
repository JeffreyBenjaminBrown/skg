#!/bin/bash

# Integration test: the diff view's motions between changes, end to
# end ('docs/diff-view.org', "Marking changes processed", the six
# motions). Jeff's requirement: in a diff view extended to every
# change, the plain motion (C-c r n c) reaches every change, though it
# skips a write-protected member of a folder of other files'
# relationships.
#
# One owned skgrepo, main. At HEAD m contains a; x contains a; r2, s
# and y stand alone. In the worktree:
#   - m is deleted (a's containers change, and m's ghost is a root);
#   - r2 contains a (a's containers change again);
#   - s follows a (a's followers change, on its followers' side);
#   - y is retitled and its body mentions a (a's mentioners change).
# So a, under m's ghost, shows its containers, mentioners and
# followed-and-followers folders. The first two each hold a write-protected member
# whose change is drawn where that member's node stands editable; in
# the followed-and-followers folder s itself stands editable, a follower of the user's own
# note being drawn under what it follows.
#
# The data is generated here, in data/, and removed afterward.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Diff View Motions Integration Test ==="

DATA="$TEST_DIR/data"
MAIN="$DATA/owned/main"

set_up_test_data () {
    echo "=== Generating the gitrepo ==="
    rm -rf "$DATA"
    mkdir -p "$MAIN"
    printf 'pid: x\ntitle: x\ncontains:\n- a\n' > "$MAIN/x.skg"
    printf 'pid: a\ntitle: a\n' > "$MAIN/a.skg"
    printf 'pid: m\ntitle: m\ncontains:\n- a\n' > "$MAIN/m.skg"
    printf 'pid: r2\ntitle: r2\n' > "$MAIN/r2.skg"
    printf 'pid: s\ntitle: s\n' > "$MAIN/s.skg"
    printf 'pid: y\ntitle: y\n' > "$MAIN/y.skg"
    commit_to_new_gitrepo "$MAIN" '*.skg'
    echo "=== Changing the worktree ==="
    rm "$MAIN/m.skg"
    printf 'pid: r2\ntitle: r2\ncontains:\n- a\n' > "$MAIN/r2.skg"
    printf 'pid: s\ntitle: s\nfollows:\n- a\n' > "$MAIN/s.skg"
    printf 'pid: y\ntitle: y2\nbody: |-\n  see [[id:a][a]]\n' > "$MAIN/y.skg"
    echo "✓ Test data ready"
}

enhanced_cleanup() {
    cleanup
    rm -rf "$DATA"
}

trap enhanced_cleanup EXIT

set_up_test_data

AVAILABLE_PORT=$(find_available_port)
echo "Using port $AVAILABLE_PORT for test server..."

TEMP_CONFIG="$DATA/skgconfig.toml"
write_test_config ".index.tantivy" << EOF
[[repos]]
name = "main"
path = "owned/main"
EOF

run_server_and_client_test_then_exit
