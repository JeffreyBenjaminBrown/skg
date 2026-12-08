#!/bin/bash

# Integration test for the heralds a server serves and draws.
# This script:
# - Starts an independent skg server with test config
# - Has the client fetch the herald rules (Neovim: the rule table,
#   which it draws by; Emacs: the skgrepo labels served beside it) and
#   draw heralds (Emacs: by the server's herald script, through the
#   "draw metadata" and "herald schemes" requests, and the heralds the
#   server sends of a view, by the default scheme and by one that asks
#   about the graph)
# - Tests that a node's ☮ and its repo boundary's label "⌂:m" show

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

# Repo common test library
source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Herald Rules Integration Test ==="
echo "Test directory: $TEST_DIR"
echo "Project root: $PROJECT_ROOT"

# Clean up Tantivy index to prevent bloat
cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"

# Set up cleanup trap
trap cleanup EXIT


make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
abbreviation = "m"
path = "$TEST_DIR/data/owned/skg"
EOF

run_server_and_client_test_then_exit
