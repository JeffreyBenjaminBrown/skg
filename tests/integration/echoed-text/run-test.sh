#!/bin/bash

# Integration test for an echoing follower: a note that follows its
# followee's title and body ('echoes: [title, body]') and stores neither.
# - Starts an independent skg server over one owned skgrepo holding an
#   original N and its echoing follower C, both written by hand.
# - The client opens a view of N and a view of C, which shows N's text
#   and the view fact '(echoed title body)'; retitles N and saves;
#   C's view, redrawn, shows the new title, with the herald "≡"; types
#   a child under C and saves.
# - Then this script checks that C's file still holds no 'title' key.

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"
DATA="$TEST_DIR/data/owned/skg-data"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Echoed Text Integration Test ==="
echo "Test directory: $TEST_DIR"

reset_test_data() {
  delete_skg_files_except --quiet "$DATA" N C
  back_up_skg_files --quiet "$DATA" N C
  cat > "$DATA/N.skg" << 'SKG'
title: The original title
pid: N
body: |2-
  The original body.
SKG
  cat > "$DATA/C.skg" << 'SKG'
echoes:
- title
- body
pid: C
follows:
- N
SKG
}

cleanup_test_data() {
  delete_skg_files_except --quiet "$DATA" N C
  restore_skg_files_from_backups --quiet "$DATA" N C
  cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"
}

trap 'cleanup_test_data; cleanup' EXIT
cleanup_tantivy_index "$TEST_DIR/data/.index.tantivy"
reset_test_data

make_temp_config_in_data_folder << EOF
[[repos]]
name = "main"
path = "$DATA"
EOF

start_skg_server
run_client_test

if [ "$TEST_RESULT" = "0" ]; then
  echo ""
  echo "C.skg after the saves:"
  cat "$DATA/C.skg"
  if grep -q '^title:' "$DATA/C.skg"; then
    echo "✗ C's file holds a title key"
    TEST_RESULT=1
  elif ! grep -q '^contains:' "$DATA/C.skg"; then
    echo "✗ C's file does not hold the child typed under it"
    TEST_RESULT=1
  else
    echo "✓ C's file holds no title, and the child"
  fi
fi

echo ""
echo "=== Test Complete ==="
exit $TEST_RESULT
