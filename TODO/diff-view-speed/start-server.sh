#!/bin/bash
# Start a scratch skg server on made-up data, and wait until it is ready.
# Usage: start-server.sh BINARY DATA_ROOT
# Writes DATA_ROOT/server.pid and DATA_ROOT/server.log. Stop it with
# 'kill "$(cat DATA_ROOT/server.pid)"': never by name.
set -e
BINARY="$1"; DATA="$2"
cd "$DATA"
"$BINARY" skgconfig.toml > server.log 2>&1 &
echo $! > server.pid
for _ in $(seq 1 600); do
  if grep -q "Server ready." server.log; then exit 0; fi
  if ! kill -0 "$(cat server.pid)" 2>/dev/null; then
    echo "server exited:"; tail -20 server.log; exit 1; fi
  sleep 0.5
done
echo "server not ready after 300 s"; exit 1
