#!/bin/bash

# Common library for skg integration tests
# This file should be sourced by individual test runners

# Function to clean up background processes and temporary files
cleanup() {
  echo ""
  echo "Cleaning up..."
  rm -f "$TEMP_CONFIG"

  if [ -n "$CARGO_PID" ]; then
    # Check if process is still running
    if kill -0 $CARGO_PID 2>/dev/null; then
      echo "Stopping server process (PID: $CARGO_PID)"

      # Use SIGINT (not SIGTERM) for graceful shutdown. The Rust server
      # only handles SIGINT (Ctrl+C), not SIGTERM.
      kill -INT $CARGO_PID 2>/dev/null || true

      # Wait for graceful shutdown.
      local wait_count=0
      while [ $wait_count -lt 20 ] && kill -0 $CARGO_PID 2>/dev/null; do
        sleep 0.1
        wait_count=$((wait_count + 1))
      done

      # If still running after 2 seconds, force kill
      if kill -0 $CARGO_PID 2>/dev/null; then
        echo "Force killing server process (PID: $CARGO_PID)"
        kill -9 $CARGO_PID 2>/dev/null || true
      fi

      wait $CARGO_PID 2>/dev/null || true
    fi
  fi

  # The run folder, CONFIG.running/; the server's logs are in its
  # START/ subfolders ('SkgConfig::logs_dir'). Those logs repeat
  # server.log, and a temporary config's would otherwise pile up.
  if [ -n "$TEMP_CONFIG" ]; then
    rm -rf "$TEMP_CONFIG.running"
  fi
}

# Function to find available port by trying random ports in range.
# The range lies well away from the ports of long-lived servers on
# this machine (TypeDB on 1729 and 1730, skg servers on 1761 and 1770
# to 1799): those are restarted often, and a test that took a port
# while its server was down would keep that server from starting.
# It also lies below Linux's default ephemeral range (32768 and up),
# where the kernel hands out ports for outgoing connections.
find_available_port() {
  local attempts=0
  local max_attempts=100
  local min_port=20000
  local max_port=32000

  while [ $attempts -lt $max_attempts ]; do
    # Generate random port in the range min_port to max_port
    local port=$(( min_port + RANDOM % (max_port - min_port + 1) ))

    # Check if port is available using ss (socket statistics)
    if ! ss -tln 2>/dev/null | grep -q ":$port "; then
      echo $port
      return 0
    fi

    attempts=$(( attempts + 1 ))
  done

  echo "ERROR: No available ports found after $max_attempts attempts" >&2
  exit 1
}

# Write $TEMP_CONFIG: the lines every test config begins with (the
# Tantivy folder TANTIVY_FOLDER, the port $AVAILABLE_PORT, no beep),
# a blank line, then this function's standard input, which holds the
# test's own tables ('[[repos]]' and so on). Call it with a here-doc.
write_test_config() {
  local tantivy_folder="$1"
  {
    echo "tantivy_folder = \"$tantivy_folder\""
    echo "port = $AVAILABLE_PORT"
    echo "beep_when_server_becomes_available = false"
    echo ""
    cat
  } > "$TEMP_CONFIG"
}

# The usual config: set AVAILABLE_PORT to a free port, make TEMP_CONFIG
# a new file inside the test's data/ folder (the data root is the
# config file's folder, so it contains the skgrepos under data/), and
# write it as 'write_test_config' does, its Tantivy index in
# data/.index.tantivy and its tables read from standard input.
# 'cleanup' deletes it.
make_temp_config_in_data_folder() {
  AVAILABLE_PORT=$(find_available_port)
  echo ""
  echo "Using port $AVAILABLE_PORT for test server..."
  TEMP_CONFIG=$(mktemp "$TEST_DIR/data/skgconfig-tmp-XXXXXX.toml")
  write_test_config "$TEST_DIR/data/.index.tantivy"
}

# Function to start skg server with test config
start_skg_server() {
  echo ""
  echo "Starting skg server (direct binary) with test config..."
  cd "$PROJECT_ROOT"
  # Use the pre-built binary instead of cargo run to avoid lock contention
  target/debug/skg "$TEMP_CONFIG" > "$TEST_DIR/server.log" 2>&1 &
  CARGO_PID=$!
  echo "✓ Started skg server (PID: $CARGO_PID) with config: $TEMP_CONFIG"
  echo "  Server logs: $TEST_DIR/server.log"
  echo "Waiting for server to be ready..."

  # Wait for "Server ready." in the log, which is printed after graph
  # and Tantivy initialization completes. Checking the port alone
  # is not enough — the port is bound before init, for the busy signal.
  local max_attempts=300
  local attempt=0
  while [ $attempt -lt $max_attempts ]; do
    if grep -q "Server ready\." "$TEST_DIR/server.log" 2>/dev/null; then
      echo "✓ Server is ready on port $AVAILABLE_PORT"
      return 0
    fi
    if ! kill -0 $CARGO_PID 2>/dev/null; then
      echo "ERROR: Server process died during startup"
      echo "Server log:"
      cat "$TEST_DIR/server.log"
      return 1
    fi
    sleep 0.2
    attempt=$(( attempt + 1 ))
  done

  echo "ERROR: Server did not become ready after 60 seconds"
  echo "Last 30 lines of server log:"
  tail -30 "$TEST_DIR/server.log"
  return 1
}

# Function to clean up Tantivy index contents
cleanup_tantivy_index() {
  local tantivy_dir="$1"
  if [ -d "$tantivy_dir" ]; then
    rm -f "$tantivy_dir"/* 2>/dev/null || true
    echo "✓ Cleaned up Tantivy index contents"
  fi
}

# The three fixture helpers 'back_up_skg_files',
# 'restore_skg_files_from_backups' and 'delete_skg_files_except' take
# an optional first argument that chooses their progress lines, so
# that each test prints what it printed before it used them: '--quiet'
# prints none, and '--brief' (for the first two) names only the file
# ("✓ Backed up X.skg", "✓ Restored X.skg"). Without it they print
# the long form.

# Back up each NAME.skg in folder DIR that exists, to
# NAME.skg.backup.SECONDS, before the test overwrites it; the test's
# cleanup puts it back with 'restore_skg_files_from_backups'.
# Usage: back_up_skg_files [--quiet|--brief] DIR NAME...
back_up_skg_files() {
  local style=""
  case "$1" in --quiet|--brief) style="$1"; shift ;; esac
  local dir="$1"
  shift
  local name backup
  for name in "$@"; do
    if [ -f "$dir/$name.skg" ]; then
      backup="$dir/$name.skg.backup.$(date +%s)"
      cp "$dir/$name.skg" "$backup"
      case "$style" in
        --quiet) ;;
        --brief) echo "✓ Backed up $name.skg" ;;
        *) echo "✓ Backed up $name.skg to $(basename "$backup")" ;;
      esac
    fi
  done
}

# For each NAME, copy a backup that 'back_up_skg_files' made over
# NAME.skg in folder DIR, then delete every backup of it (stale ones
# from an interrupted run too). A NAME with no backup is left alone.
# Usage: restore_skg_files_from_backups [--quiet|--brief] DIR NAME...
restore_skg_files_from_backups() {
  local style=""
  case "$1" in --quiet|--brief) style="$1"; shift ;; esac
  local dir="$1"
  shift
  local name backup
  for name in "$@"; do
    backup=$(find "$dir" -name "$name.skg.backup.*" | head -1)
    if [ -n "$backup" ] && [ -f "$backup" ]; then
      cp "$backup" "$dir/$name.skg"
      case "$style" in
        --quiet) ;;
        --brief) echo "✓ Restored $name.skg" ;;
        *) echo "✓ Restored $name.skg from backup" ;;
      esac
    fi
    find "$dir" -name "$name.skg.backup.*" -delete 2>/dev/null || true
  done
}

# Make folder DIR a new gitrepo with one commit, "Initial commit", of
# what 'git add PATHSPEC...' adds there ('*.skg', or '-A'): the HEAD a
# diff-view or magit test compares the worktree against.
commit_to_new_gitrepo() {
  local dir="$1"
  shift
  ( cd "$dir"
    git init -q
    git config user.email "test@test.com"
    git config user.name "Test"
    git add "$@"
    git commit -q -m "Initial commit" )
}

# Delete every .skg file under folder DIR except NAME.skg for each
# NAME: the nodes a test's saves created (their file names are UUIDs),
# or an interrupted run left.
# Usage: delete_skg_files_except [--quiet] DIR NAME...
delete_skg_files_except() {
  local quiet=""
  if [ "$1" = "--quiet" ]; then quiet=1; shift; fi
  local dir="$1"
  shift
  local exceptions=() name file
  for name in "$@"; do
    exceptions+=(! -name "$name.skg")
  done
  find "$dir" -name "*.skg" "${exceptions[@]}" 2>/dev/null |
    while read -r file; do
      rm -f "$file"
      if [ -z "$quiet" ]; then
        echo "✓ Deleted UUID file: $(basename "$file")"
      fi
    done
}

# Run a client's integration test in TEST_DIR, with the test server's
# port in SKG_TEST_PORT: CLIENT_LABEL ('Emacs', 'Neovim') names the
# client in the output, and the rest of the arguments are the command.
# Sets TEST_RESULT to 0 if it passed, else 1.
run_client_command() {
  local client_label="$1"
  shift
  echo ""
  echo "Running $client_label integration test..."
  cd "$TEST_DIR"
  if SKG_TEST_PORT="$AVAILABLE_PORT" "$@"; then
    echo "✓ Integration test PASSED."
    TEST_RESULT=0
  else
    echo "✗ Integration test FAILED."
    TEST_RESULT=1
  fi
}

# Function to run Emacs integration test
run_emacs_test() {
  run_client_command Emacs emacs --batch -l "$1"
}

# Function to run an nvim-client integration test, the analog of
# run_emacs_test. The test file is a Lua script driven headless.
run_nvim_test() {
  SKG_CONFIG_FILE="$TEMP_CONFIG" \
    run_client_command Neovim nvim --headless -l "$1"
}

# Dispatch on SKG_TEST_CLIENT: each run-test.sh calls this instead of
# run_emacs_test directly, so the same test directory serves both
# clients (bash/all-tests.sh runs the directory once per client).
run_client_test() {
  if [ "${SKG_TEST_CLIENT:-emacs}" = "nvim" ]; then
    run_nvim_test "test-nvim.lua"
  else
    run_emacs_test "test-emacs.el"
  fi
}

# The end of a test that checks nothing after its client test: start
# the server, run the client test, and exit with its result.
run_server_and_client_test_then_exit() {
  start_skg_server
  run_client_test
  echo ""
  echo "=== Test Complete ==="
  exit $TEST_RESULT
}
