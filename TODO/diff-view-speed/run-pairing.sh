#!/bin/bash
# Time the diff view's gestures for one pairing of server and client,
# on freshly made-up data. Usage:
#   run-pairing.sh SERVER_BINARY ELISP_DIR OUT_FILE [PORT]
# With SKGDV_CLIENT=nvim, ELISP_DIR is a client's nvim/ folder, timed by
# 'time-gestures.lua' in headless Neovim.
# The data goes to target/dvdata of this worktree (rewritten each run);
# the server started is stopped by its PID at the end.
set -e
HERE="$(cd "$(dirname "$0")" && pwd)"
TOP="$(cd "$HERE/../.." && pwd)"
BINARY="$1"; ELISP="$2"; OUT="$3"; PORT="${4:-1777}"; SCALE="${SKGDV_SCALE:-1}"
DATA="$TOP/target/dvdata"
if [ -d "$DATA" ]; then rm -r "$DATA"; fi
mkdir -p "$DATA"
python3 -I "$HERE/make-data.py" "$DATA" "$PORT" "$SCALE" > "$OUT.manifest"
bash "$HERE/start-server.sh" "$BINARY" "$DATA"
trap 'kill "$(cat "$DATA/server.pid")" 2>/dev/null || true' EXIT
echo "server $BINARY, client $ELISP" >> "$OUT"
export SKGDV_HEAP_MB="${SKGDV_HEAP_MB:-0}" SKGDV_OPEN_VIEWS="${SKGDV_OPEN_VIEWS:-0}" SKGDV_PROFILE="${SKGDV_PROFILE:-}" SKGDV_ELISP="$ELISP" SKGDV_DATA="$DATA" SKGDV_OUT="$OUT"
if [ "${SKGDV_CLIENT:-emacs}" = nvim ]; then
  # ELISP_DIR is then the client's nvim/ folder.
  SKGDV_NVIM="$ELISP" timeout 1200 nvim --headless -i NONE -l "$HERE/time-gestures.lua" \
    > "$OUT.nvim-log" 2>&1
elif [ -n "$SKGDV_TTY" ]; then
  # A terminal Emacs of 60 rows and 200 columns, so that redisplay and
  # font-lock run as they do for a user.
  TERM=xterm-256color timeout 1200 script -qfec \
    "stty rows 60 cols 200; emacs -nw -Q -l '$HERE/time-gestures.el'" \
    "$OUT.emacs-log" > /dev/null 2>&1 < /dev/null
else
  timeout 1200 emacs --batch -l "$HERE/time-gestures.el" > "$OUT.emacs-log" 2>&1
fi
