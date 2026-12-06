#!/bin/bash

# trim-target.sh — Keep cargo's 'target/' folder under a size limit
# (SKG_TARGET_LIMIT_GB, default 10), deleting what cargo rebuilds by
# itself. Jeff asked that 'target/' never exceed 10 GB.
#
# Usage: bash/trim-target.sh [TARGET_DIR]   (default: target/ beside this script's folder)
#
# Nothing is deleted while the folder is under the limit. Over it, in
# order, until it is under:
# 1. each profile's 'incremental/' folder: rustc's incremental-build
#    caches, the largest part, which the next build recreates (it is
#    slower once, not wrong);
# 2. each profile's executables in 'deps/' that no build has rewritten
#    in 14 days: mostly test binaries of tests renamed or deleted since,
#    which no build will ever rewrite.
# If it is still over the limit, it says so and suggests 'cargo clean'.
# It never deletes while cargo is building into the folder: a build
# holds 'target/<profile>/.cargo-lock', and a deletion under a build
# could break it.
#
# bash/start-servers.sh and bash/all-tests.sh run it before they build.

set -u
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
target="${1:-$here/../target}"
limit_gb="${SKG_TARGET_LIMIT_GB:-10}"
limit_kb=$(( limit_gb * 1024 * 1024 ))

[ -d "$target" ] || exit 0

size_kb() { du -sk "$target" 2>/dev/null | cut -f1; }

over_limit() { [ "$(size_kb)" -gt "$limit_kb" ]; }

cargo_is_building() {
  # 'flock -n' fails on a lock another process holds.
  local lock
  for lock in "$target"/*/.cargo-lock; do
    [ -e "$lock" ] || continue
    if command -v flock > /dev/null && ! flock -n "$lock" true 2> /dev/null; then
      return 0
    fi
  done
  return 1
}

over_limit || exit 0
if cargo_is_building; then
  echo "trim-target: $target is over ${limit_gb} GB, but cargo is building into it; not trimming now."
  exit 0
fi

before_kb=$(size_kb)
for incremental in "$target"/*/incremental; do
  [ -d "$incremental" ] && rm -rf "$incremental"
done
if over_limit; then
  find "$target"/*/deps -maxdepth 1 -type f -perm -u+x -mtime +14 -delete 2> /dev/null
fi
after_kb=$(size_kb)
echo "trim-target: $target was $(( before_kb / 1024 )) MB, over the ${limit_gb} GB limit; now $(( after_kb / 1024 )) MB."
if over_limit; then
  echo "trim-target: still over the limit; 'cargo clean' empties it (the next build is then a full one)."
fi
exit 0
