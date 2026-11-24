#!/bin/bash

# Integration test for pushing the ancestry of a headline under, or
# on, a mirror shown in place of its original
# ('elisp/skg-push-ancestry.el'). R, in owned skgrepo "main", contains
# P, in foreign skgrepo "theirs", which contains N, also in "theirs".
# N2, in "main", forks N and contains C. The view of R is drawn from
# main's perspective, which shows N2 in N's place under P, though no
# edge joins P to N2: P contains N, and N2 forks N. The ancestry of C
# then runs R / P / N ~ N2 / C. Neovim has no push of an ancestry; its
# test checks the drawing the push reads.

set -e  # Exit on any error

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Push-Ancestry-Through-A-Mirror Integration Test ==="

WORK_DIR=$(mktemp -d "${TMPDIR:-/tmp}/skg-push-ancestry-XXXXXX")
cp -r "$TEST_DIR/data/theirs" "$TEST_DIR/data/owned" "$WORK_DIR/"
trap 'cleanup; rm -rf "$WORK_DIR"' EXIT

AVAILABLE_PORT=$(find_available_port)
echo "Using port $AVAILABLE_PORT for test server..."

TEMP_CONFIG="$WORK_DIR/skgconfig.toml"
write_test_config "$WORK_DIR/.index.tantivy" << EOF2
[[repos]]
name = "main"
path = "$WORK_DIR/owned/main"

[[repos]]
name = "theirs"
path = "$WORK_DIR/theirs"
foreign = true
EOF2

run_server_and_client_test_then_exit
