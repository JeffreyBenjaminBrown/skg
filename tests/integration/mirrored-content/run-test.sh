#!/bin/bash

# Integration test for the mirrored-content folder through each
# client: C-c l u ('skg-show-folderOf-mirroredContent'; Neovim
# '<localleader>lu'), then C-c i c C-c s e on the folder, a member
# integrated, a member deleted and so hidden, and a deletion of what
# you keep elsewhere refused ('docs/follows.org', "Mirrored
# content, in one folder").
# - Owned skgrepo "main" holds x, which follows N, contains a and hides
#   w, and p, which contains v. Foreign skgrepo "theirs" holds N, which
#   contains a, y, w and v; T, which follows N and contains z; y, with a
#   body and a child yc.
# - The client opens x and asks for the folder: the followed-and-followers folder lists
#   N and T write-protected, bare; the mirrored-content folder lists
#   first the folder of what x hides, with w, then the folder of what
#   you keep elsewhere, with v (p keeps it), then z and y,
#   write-protected, in reverse priority order (N's y last, next to a,
#   x's first child).
# - C-c i c C-c s e on the folder's headline, then a save: y and z
#   editable, y's body and yc drawn, the hidden subfolder unchanged.
# - y moved directly under x, then a save: x contains y.
# - The folder's headline deleted with everything under it, then a
#   save: the folder is dismissed, and the followed-and-followers folder beside it is
#   drawn afresh, N and T editable, z under T. C-c l u again draws the
#   folder again, z in it.
# - z's line deleted, then a save: x hides z, the save's report saying
#   so; z stands in the folder of what x hides.
# - v deleted with everything under it, then a save: refused, naming
#   it; x.skg as it was.
# The data is copied to a scratch folder first, so the saves write
# nothing tracked; SKG_TEST_MAIN_DIR names its copy of "main".

set -e

TEST_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$TEST_DIR/../../.." && pwd)"

source "$TEST_DIR/../test-lib.sh"

echo "=== SKG Mirrored-content Folder Integration Test ==="

WORK_DIR=$(mktemp -d "${TMPDIR:-/tmp}/skg-mirrored-content-XXXXXX")
cp -r "$TEST_DIR/data/main" "$TEST_DIR/data/theirs" "$WORK_DIR/"
trap 'cleanup; rm -rf "$WORK_DIR"' EXIT
export SKG_TEST_MAIN_DIR="$WORK_DIR/main"

AVAILABLE_PORT=$(find_available_port)
echo "Using port $AVAILABLE_PORT for test server..."

TEMP_CONFIG="$WORK_DIR/skgconfig.toml"
write_test_config "$WORK_DIR/.index.tantivy" << EOF
[[repos]]
name = "main"
path = "$WORK_DIR/main"

[[repos]]
name = "theirs"
path = "$WORK_DIR/theirs"
foreign = true
EOF

run_server_and_client_test_then_exit
