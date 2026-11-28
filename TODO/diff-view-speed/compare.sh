#!/bin/bash
# Run several pairings interleaved, ROUNDS times each, and print, for
# each pairing, every step's fastest run: on a shared machine one run's
# numbers vary with the load, and the fastest is the least disturbed.
# Usage: compare.sh OUT_DIR ROUNDS LABEL=SERVER_BINARY:CLIENT_DIR...
# The environment of run-pairing.sh (SKGDV_TTY, SKGDV_CLIENT, SKGDV_SCALE,
# ...) applies to every pairing.
set -e
HERE="$(cd "$(dirname "$0")" && pwd)"
OUT="$1"; ROUNDS="$2"; shift 2
mkdir -p "$OUT"
for round in $(seq 1 "$ROUNDS"); do
  for pairing in "$@"; do
    label="${pairing%%=*}"; rest="${pairing#*=}"
    binary="${rest%%:*}"; client="${rest#*:}"
    rm -f "$OUT/$label.$round.txt"
    bash "$HERE/run-pairing.sh" "$binary" "$client" "$OUT/$label.$round.txt"
  done
done
for pairing in "$@"; do
  label="${pairing%%=*}"
  echo "* $label"
  python3 -I "$HERE/fastest-runs.py" "$OUT/$label".*.txt
done
