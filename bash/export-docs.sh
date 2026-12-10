#!/bin/bash
# USAGE: bash/export-docs.sh [OUTPUT-DIR]
#   Exports every document that 'skg-system/' marks for export into
#   OUTPUT-DIR, by default the top of this repository: so 'docs/' and
#   'coding-advice/' are written from the notes
#   ('coding-advice/generated-docs.org'). Needs no server. An existing
#   file is overwritten; one no longer exported is left alone.
#   It builds the debug binary first, unless SKG_BIN names one.
#
#   The documents may hold notes of other skgrepos. It reads them
#   from DATA, the 'data/' folder of the main checkout (so a worktree
#   reads the same data), or SKG_DOCS_DATA if set, through a config it
#   writes, whose privacy ladder, most public first, is
#     skg-system, public, claude-public | pers-i, claude-private
#   and exports under the restriction claude-public: what is right of
#   the bar is kept out, save the titles a marker's
#   'extend_titles_to' asks for ('docs/COMMANDS.org', "export
#   markers"). A skgrepo whose folder is missing is left out of the
#   config; the docs then lack what it holds. It reads the old keys
#   ('keys_before_december_2026') iff DATA/jeff/skgconfig.toml does. Only skg-system's
#   roots are exported (--roots-in): roots in the other skgrepos are
#   their owners' business, not this repository's.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUTPUT="$(mkdir -p "${1:-$ROOT}" && cd "${1:-$ROOT}" && pwd)"
cd "$ROOT"
DATA="${SKG_DOCS_DATA:-$(cd "$(git rev-parse --path-format=absolute --git-common-dir)/.." && pwd)/data}"
if [ -z "${SKG_BIN:-}" ]; then
  cargo build -q --bin skg
  SKG_BIN="$ROOT/target/debug/skg"
fi
CONFIG_DIR="$(mktemp -d)"
trap 'rm -rf "$CONFIG_DIR"' EXIT
{
  printf 'tantivy_folder = ".index.tantivy"\nport = 1798\ntiming_log = false\n'
  printf 'beep_when_server_becomes_available = false\n'
  # Until the skgrepos read are migrated to the keys of December 2026,
  # read them as Jeff's server does. skg-system holds neither key set's
  # retired keys, so it reads the same either way.
  if grep -q '^keys_before_december_2026 *= *true' \
       "$DATA/jeff/skgconfig.toml" 2>/dev/null; then
    printf 'keys_before_december_2026 = true\n'
  fi
  while read -r name path; do
    if [ -d "$path" ]; then
      printf '\n[[repos]]\nname = "%s"\npath = "%s"\n' "$name" "$path"
    fi
  done <<LADDER
skg-system     $ROOT/skg-system
public         $DATA/jeff/public
claude-public  $DATA/claude/public
pers-i         $DATA/jeff/personal-ish
claude-private $DATA/claude/private
LADDER
} > "$CONFIG_DIR/skgconfig.toml"
# The most public skgrepo present no more private than claude-public.
CEILING="$(grep -o 'name = "[a-z-]*"' "$CONFIG_DIR/skgconfig.toml" \
  | sed 's/name = "\(.*\)"/\1/' \
  | awk '/^(skg-system|public|claude-public)$/ {last=$0} END {print last}')"
"$SKG_BIN" export-org "$CONFIG_DIR/skgconfig.toml" "$CEILING" "$OUTPUT" \
  --roots-in skg-system
