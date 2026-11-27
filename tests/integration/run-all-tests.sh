#!/bin/bash

# Master integration test runner for skg
# Runs all integration tests in parallel, once per client, and
# aggregates results

set -e  # Exit on any error

# Get the directory of the actual script (not the symlink)
SCRIPT_SOURCE="${BASH_SOURCE[0]}"
while [ -L "$SCRIPT_SOURCE" ]; do
  SCRIPT_DIR="$(cd -P "$(dirname "$SCRIPT_SOURCE")" && pwd)"
  SCRIPT_SOURCE="$(readlink "$SCRIPT_SOURCE")"
  [[ $SCRIPT_SOURCE != /* ]] && SCRIPT_SOURCE="$SCRIPT_DIR/$SCRIPT_SOURCE"
done
INTEGRATION_DIR="$(cd -P "$(dirname "$SCRIPT_SOURCE")" && pwd)"
TESTS_LOG="$INTEGRATION_DIR/tests.log"
PROJECT_ROOT="$(cd "$INTEGRATION_DIR/../.." && pwd)"
source "$PROJECT_ROOT/bash/test-runner-lib.sh"

echo "=== SKG Integration Test Suite ==="
echo "Integration directory: $INTEGRATION_DIR"
echo "Results will be written to: $TESTS_LOG"
echo ""

# Auto-discover test directories (any subdirectory with a run-test.sh)
TEST_DIRS=()
for dir in "$INTEGRATION_DIR"/*/; do
  if [ -f "$dir/run-test.sh" ]; then
    TEST_DIRS+=("$(basename "$dir")")
  fi
done

echo "Found ${#TEST_DIRS[@]} tests: ${TEST_DIRS[*]}"

# Each test directory runs once per client, as in 'bash/all-tests.sh':
# Emacs, then Neovim where the directory has a 'test-nvim.lua'. The
# clients run one after the other, since a directory's test resets its
# own data. Skip the Neovim pass with SKG_SKIP_NVIM_INTEGRATION=1.
CLIENTS=(emacs nvim)
if [ "${SKG_SKIP_NVIM_INTEGRATION:-0}" = "1" ]; then
  CLIENTS=(emacs)
fi

# Function to run a single test in its directory, for the client
# SKG_TEST_CLIENT names
run_single_test() {
  local test_dir="$1"
  local test_path="$INTEGRATION_DIR/$test_dir"
  local name="$SKG_TEST_CLIENT/$test_dir"

  if [ ! -d "$test_path" ]; then
    echo "ERROR: Test directory $test_path does not exist!"
    return 1
  fi

  if [ ! -f "$test_path/run-test.sh" ]; then
    echo "ERROR: Test runner $test_path/run-test.sh does not exist!"
    return 1
  fi

  echo "Starting test: $name"
  cd "$test_path"

  # Run the test and capture all output to test.log
  ./run-test.sh > test.log 2>&1
  local exit_code=$?

  if [ $exit_code -eq 0 ]; then
    echo "✓ Test $name PASSED"
  else
    echo "✗ Test $name FAILED (exit code: $exit_code)"
  fi

  return $exit_code
}

# Clear the master log file
> "$TESTS_LOG"
echo "# SKG Integration Test Results" >> "$TESTS_LOG"
echo "" >> "$TESTS_LOG"
echo "Generated on: $(date)" >> "$TESTS_LOG"
echo "" >> "$TESTS_LOG"

# Max parallel tests. Each test spins up a server (graph + Tantivy init),
# so too many at once can starve the system, especially under an RT kernel.
DEFAULT_PARALLEL="$(skg_default_jobs 2)"
MAX_PARALLEL="$(skg_positive_int_or_default "${SKG_TEST_PARALLEL:-}" "$DEFAULT_PARALLEL")"
echo "Running up to $MAX_PARALLEL integration test(s) at once. Override with SKG_TEST_PARALLEL."

declare -a all_names=()
declare -a all_results=()
overall_result=0

for client in "${CLIENTS[@]}"; do
  client_dirs=()
  for test_dir in "${TEST_DIRS[@]}"; do
    if [ "$client" = "nvim" ] \
       && [ ! -f "$INTEGRATION_DIR/$test_dir/test-nvim.lua" ]; then
      continue
    fi
    client_dirs+=("$test_dir")
  done

  echo ""
  echo "Running ${#client_dirs[@]} tests in parallel ($client client)..."

  # Start tests in batches, with nice/ionice to reduce system impact.
  pids=()
  for test_dir in "${client_dirs[@]}"; do
    skg_low_priority bash -c "$(declare -f run_single_test); INTEGRATION_DIR='$INTEGRATION_DIR' SKG_TEST_CLIENT='$client' run_single_test '$test_dir'" &
    pids+=($!)

    # Throttle: when we hit MAX_PARALLEL, wait for one to finish.
    while [ "$(jobs -rp | wc -l)" -ge "$MAX_PARALLEL" ]; do
      sleep 0.2
    done
  done

  # Wait for this client's tests, then aggregate their logs into the
  # master log before the next client's pass overwrites them.
  for i in "${!pids[@]}"; do
    # Capture the exit code
    # and prevent set -e from killing the script
    set +e  # Temporarily disable exit on error
    wait "${pids[$i]}"
    exit_code=$?
    set -e  # Re-enable exit on error
    test_dir="${client_dirs[$i]}"
    test_log="$INTEGRATION_DIR/$test_dir/test.log"
    all_names+=("$client/$test_dir")
    all_results+=($exit_code)
    if [ $exit_code -ne 0 ]; then
      overall_result=1
    fi

    echo "## Test: $client/$test_dir" >> "$TESTS_LOG"
    echo "" >> "$TESTS_LOG"
    if [ $exit_code -eq 0 ]; then
      echo "**Status: PASSED** ✓" >> "$TESTS_LOG"
    else
      echo "**Status: FAILED** ✗ (exit code: $exit_code)" >> "$TESTS_LOG"
    fi
    echo "" >> "$TESTS_LOG"
    echo "\`\`\`" >> "$TESTS_LOG"
    if [ -f "$test_log" ]; then
      cat "$test_log" >> "$TESTS_LOG"
    else
      echo "ERROR: Log file $test_log not found!" >> "$TESTS_LOG"
    fi
    echo "\`\`\`" >> "$TESTS_LOG"
    echo "" >> "$TESTS_LOG"
    echo "---" >> "$TESTS_LOG"
    echo "" >> "$TESTS_LOG"
  done
done

echo ""
echo "All tests completed."

# Print summary
echo ""
echo "=== Test Suite Summary ==="
for i in "${!all_names[@]}"; do
  if [ "${all_results[$i]}" -eq 0 ]; then
    echo "  ✓ ${all_names[$i]}: PASSED"
  else
    echo "  ✗ ${all_names[$i]}: FAILED (exit code: ${all_results[$i]})"
  fi
done

echo ""
if [ $overall_result -eq 0 ]; then
  echo "🎉 All tests PASSED!"
else
  echo "💥 Some tests FAILED!"
fi

echo ""
echo "Complete results available in: $TESTS_LOG"

exit $overall_result
