#!/bin/bash

# Integration test for the three gotos: most focused, least focused,
# and as root ("C-c g : going to a node" in docs/COMMANDS.org).
# The graph is a chain: a contains b, b contains c.
# This script:
# - Starts an independent skg server with test config
# - Opens views of a, b and c, and from the headline of c, and from a
#   link to c, goes to c where each goto says it should stand
# - Checks that a goto reuses an occurrence in an open view rather
#   than opening a view, that a line among a node's containers is no
#   occurrence to reuse, and that point lands on the headline

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Goto Focus Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

# Clean up Tantivy index to prevent bloat
cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

trap cleanup EXIT


make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$TEST_DIR/data/owned/skg-data"
EOF

run_server_and_client_test_then_exit
