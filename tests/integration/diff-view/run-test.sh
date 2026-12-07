#!/bin/bash

# Integration test: the diff view, end to end
# ('docs/diff-view.org').
#
# Two owned skgrepos, alpha and beta, and one foreign skgrepo, gamma,
# each its own gitrepo. At HEAD, alpha's r contains t, m, d and x; y
# is a node of alpha too. In the worktree:
#   - t is retitled (a text edit);
#   - m moves from alpha to beta (a move);
#   - d is deleted, and r no longer contains it (a deletion);
#   - x acquires y (a nodeMerge: y's file is gone, and y is an extra
#     ID of x);
#   - gamma's g is retitled (a foreign change, which the total diff
#     view only counts);
#   - his example of a follower reached only through someone else's
#     notes: alpha's xm is followed by gamma's xt, which contains
#     gamma's yt; in the worktree alpha's new ym follows yt. The diff
#     view draws ym under xm, through the two followed-and-followers folders, and a
#     recursive mark from xm reaches it.
#
# The client opens the diff view, marks m, n, n2 and n3 processed
# through the gestures, and commits the processed (M-x skg-stage-and-commit): those
# four go in, and r keeps its mark on n. It marks everything, sees
# "Commit ready", unmarks t, commits everything (M-x skg-stage-and-commit-everything, typing
# "yes"), and sees the buffers keep their roots, which show no change
# any more. Then r's file is made to contain d again,
# by hand; the client opens a view of r, where d is an unknown node,
# and investigates it.
#
# The data is generated here, in data/, and removed afterward.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Diff View Integration Test ==="

DATA="$TEST_DIR/data"
ALPHA="$DATA/owned/alpha"
BETA="$DATA/owned/beta"
GAMMA="$DATA/foreign/gamma"

# Each file is written as skg writes it (its fields in the order
# 'GraphnodeOnDisk' declares them): a commit of the processed leaves
# out a node whose file is not ('docs/diff-view.org', "Changes no mark
# covers").
node () { # node FILE PID TITLE [CONTAINED...]
    local file="$1" pid="$2" title="$3"; shift 3
    { echo "title: $title"
      echo "pid: $pid"
      if [ $# -gt 0 ]; then
          echo "contains:"
          for c in "$@"; do echo "- $c"; done
      fi
    } > "$file"
}

set_up_test_data () {
    echo "=== Generating the gitrepos ==="
    rm -rf "$DATA"
    mkdir -p "$ALPHA" "$BETA" "$GAMMA"
    node "$ALPHA/r.skg" r "the root" t m d x
    node "$ALPHA/t.skg" t "a text node"
    node "$ALPHA/m.skg" m "a mover"
    node "$ALPHA/d.skg" d "doomed"
    node "$ALPHA/x.skg" x "the acquirer"
    node "$ALPHA/y.skg" y "the acquiree"
    node "$BETA/b.skg" b "beta's root"
    node "$GAMMA/g.skg" g "a foreign node"
    node "$ALPHA/xm.skg" xm "mine, followed by gamma"
    { echo "title: gamma's follower of xm"
      echo "pid: xt"
      echo "contains:"
      echo "- yt"
      echo "follows:"
      echo "- xm"
    } > "$GAMMA/xt.skg"
    node "$GAMMA/yt.skg" yt "gamma's, in its follower of xm"
    for repo in "$ALPHA" "$BETA" "$GAMMA"; do commit_to_new_gitrepo "$repo" '*.skg'; done
    echo "=== Changing the worktrees ==="
    node "$ALPHA/t.skg" t "a text node, edited"
    rm "$ALPHA/m.skg"
    node "$BETA/m.skg" m "a mover"
    rm "$ALPHA/d.skg"
    node "$ALPHA/r.skg" r "the root" t m x n
    # New content under r, which the recursive gesture at n hands to
    # the server ('newContent') instead of walking.
    node "$ALPHA/n.skg" n "new" n2 t
    node "$ALPHA/n2.skg" n2 "new child" n3
    node "$ALPHA/n3.skg" n3 "new grandchild"
    rm "$ALPHA/y.skg"
    { echo "title: the acquirer"
      echo "pid: x"
      echo "extra_ids:"
      echo "- y"
    } > "$ALPHA/x.skg"
    node "$GAMMA/g.skg" g "a foreign node, edited"
    { echo "title: my follower of yt"
      echo "pid: ym"
      echo "follows:"
      echo "- yt"
    } > "$ALPHA/ym.skg"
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
name = "gamma"
path = "foreign/gamma"
foreign = true

[[repos]]
name = "alpha"
path = "owned/alpha"

[[repos]]
name = "beta"
path = "owned/beta"
EOF

run_server_and_client_test_then_exit
