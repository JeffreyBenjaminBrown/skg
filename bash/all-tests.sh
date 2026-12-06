#!/bin/bash

# all-tests.sh — Run emacs, nvim, nextest, doctests, team tool, AI reader,
# generated docs and integration tests, at once, at low priority.
#
# Results are written here:
# - tests/results/ALL.org: a plain-text org-mode summary, whose first
#   lines name each failure and its log, and which quotes the failure
#   lines of each failed suite and integration test (and of a failed
#   build, after which nothing else runs)
# - tests/results/*.log: individual test results
# It clears tests/results/ at its start, except its subdirectories,
# which no suite writes: agents keep their own logs there
# (tests/results/<plan>/sliceN/, coding-advice/orchestration.org).
#
# After the build, the suites run at once in five lanes (the two that
# use cargo, one after the other; the two clients' unit tests; the
# team tools and the generated docs; the AI reader's groups, at once
# among themselves; the integration tests, several directories at a
# time), every command at low priority ('skg_low_priority'). An
# integration test that fails is run again, alone, after everything
# else: that tells a real failure from one that running beside others
# caused, and ALL.org lists each such retry.
#
# History: the suites ran at once until 2026-05-21, when they were
# bounded and then (2026-05-28) made sequential, because a run froze
# Jeff's machine. The load then was TypeDB and 52 quarter-GB test
# binaries linked at once; both are gone (2026-09-12, 2026-06-12).
# If a run kneels the machine again, SKG_TEST_SEQUENTIAL=1 runs
# everything one at a time, as from then until 2026-12-01.

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
RESULTS_DIR="$PROJECT_ROOT/tests/results"
BEEP="$PROJECT_ROOT/../sound/play-beep.sh beep-soothing"
SOUND=1
source "$SCRIPT_DIR/test-runner-lib.sh"

usage () {
  cat <<EOF
Usage: $0 [--no-sound]

Runs Emacs, Neovim, nextest, doctests, team tool, AI reader
(tools/skg-for-ai/), generated docs and integration tests, at once,
at low priority. Integration tests run once per client (emacs, then
nvim, never both at once in one directory), labeled CLIENT/DIRECTORY
in the output; one that fails is run again alone.

Options:
  --no-sound   Do not play the completion sound.
  -h, --help   Show this help.

Environment:
  SKG_TEST_SEQUENTIAL=1      Run everything one at a time: the
                             suites, nextest's tests, the AI
                             reader's groups, the integration tests.
  SKG_SKIP_NVIM_INTEGRATION=1
                             Skip the nvim-client integration pass.
  SKG_CARGO_BUILD_JOBS       Cargo build jobs. Default: half the
                             cores, capped at 8.
  SKG_NEXTEST_BUILD_JOBS     Build jobs for the nextest phase.
                             Default: half the cores, capped at 8.
  SKG_NEXTEST_JOBS           Nextest tests at once. Default: half the
                             cores, capped at 8.
  SKG_INTEGRATION_JOBS       Integration directories at once.
                             Default: half the cores, capped at 6.
  SKG_TEST_NICE              nice level for test commands. Default: 15.
  SKG_TEST_IONICE=0          Disable idle I/O priority.
  SKG_FOR_AI_TEST_PORT       Port of the AI reader's scratch servers.
                             Default: 1793, or in a linked git
                             worktree a port derived from its path
                             ('skg_port_for_this_checkout'). They
                             take the 23 ports after it too.
EOF
}

while [ $# -gt 0 ]; do
  case "$1" in
    --no-sound)
      SOUND=0
      shift
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      echo "Unknown option: $1" >&2
      usage >&2
      exit 2
      ;;
  esac
done

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BOLD='\033[1m'
DIM='\033[2m'
NC='\033[0m'

mkdir -p "$RESULTS_DIR"
find "$RESULTS_DIR" -mindepth 1 -maxdepth 1 ! -type d -exec rm -f {} +

# ── ALL.org ─────────────────────────────────────────────────

ORG="$RESULTS_DIR/ALL.org"
ORG_TITLE="* results from bash/all-tests.sh"

# The lines of a failed suite's log worth reading first: those that
# match PATTERN, without color codes or repeats, at most 30; or, if
# none match, the log's last 15 lines.
failure_lines_of_log () {
  local log_path="$1"
  local pattern="$2"
  local uncolored_log
  local lines
  uncolored_log="$(sed 's/\x1b\[[0-9;]*m//g' "$log_path" 2>/dev/null)"
  lines="$(printf '%s\n' "$uncolored_log" \
    | grep -E -- "$pattern" | awk '!seen[$0]++' | head -n 30)"
  if [ -z "$lines" ]; then
    lines="$(printf '%s\n' "$uncolored_log" | tail -n 15)"
  fi
  printf '%s\n' "$lines"; }

# Under ALL.org's title, when anything failed: each failure, by the
# log that holds its errors, so that ALL.org's first lines name them.
# Each argument is "WHAT [[file:LOG]]".
org_list_of_failures () {
  [ $# -gt 0 ] || return 0
  echo "  Failed (their failure lines are quoted below):"
  local failure
  for failure in "$@"; do
    echo "  - $failure"
  done; }

T_START=$SECONDS
SEQUENTIAL=0
if [ "${SKG_TEST_SEQUENTIAL:-0}" = "1" ]; then
  SEQUENTIAL=1
fi
BUILD_JOBS="$(skg_positive_int_or_default \
  "${SKG_CARGO_BUILD_JOBS:-}" "$(skg_default_jobs 8)")"
NEXTEST_BUILD_JOBS="$(skg_positive_int_or_default \
  "${SKG_NEXTEST_BUILD_JOBS:-}" "$(skg_default_jobs 8)")"
if [ "$SEQUENTIAL" -eq 1 ]; then
  NEXTEST_JOBS=1
  INTEGRATION_JOBS=1
else
  NEXTEST_JOBS="$(skg_positive_int_or_default \
    "${SKG_NEXTEST_JOBS:-}" "$(skg_default_jobs 8)")"
  INTEGRATION_JOBS="$(skg_positive_int_or_default \
    "${SKG_INTEGRATION_JOBS:-}" "$(skg_default_jobs 6)")"
fi
# Where each suite and each integration test leaves its exit status
# and its seconds, for this shell to read once they have all ended.
STATUS_DIR="$(mktemp -d)"
trap 'rm -rf "$STATUS_DIR"' EXIT
export SKG_FOR_AI_TEST_PORT="${SKG_FOR_AI_TEST_PORT:-$(
  skg_port_for_this_checkout 1793 "$PROJECT_ROOT")}"
echo -e "${BOLD}=== All Tests ===${NC}"
echo -e "${DIM}Build jobs: $BUILD_JOBS (nextest phase: $NEXTEST_BUILD_JOBS); nextest jobs: $NEXTEST_JOBS; integration directories at once: $INTEGRATION_JOBS$( [ "$SEQUENTIAL" -eq 1 ] && echo "; suites one at a time" )${NC}"
echo -e "${DIM}AI reader test port: $SKG_FOR_AI_TEST_PORT${NC}"
echo ""

# ── Phase 1: Build ──────────────────────────────────────────────

echo -n "Building... "
T_BUILD=$SECONDS
"$SCRIPT_DIR/trim-target.sh" "$PROJECT_ROOT/target"  # keep target/ under 10 GB
if skg_low_priority cargo build --jobs "$BUILD_JOBS" --bin skg \
     >"$RESULTS_DIR/build.log" 2>&1; then
  ELAPSED_BUILD=$((SECONDS - T_BUILD))
  echo -e "${GREEN}OK${NC} ${DIM}(${ELAPSED_BUILD}s)${NC}"
else
  ELAPSED_BUILD=$((SECONDS - T_BUILD))
  echo -e "${RED}FAILED${NC}"
  echo ""
  cat "$RESULTS_DIR/build.log"
  {
    echo "$ORG_TITLE"
    org_list_of_failures "Build [[file:build.log]]"
    echo "** FAIL : Build (${ELAPSED_BUILD}s) [[file:build.log]]"
    echo "   #+begin_example"
    failure_lines_of_log "$RESULTS_DIR/build.log" '^error|^ *--> ' \
      | sed 's/^/   /'
    echo "   #+end_example"
  } > "$ORG"
  exit 1
fi

echo ""

# ── Phase 2: Run the suites and the integration tests at once ───

# Each suite is a function, run from PROJECT_ROOT in a subshell by
# 'run_suite', which logs it to RESULTS_DIR. To add a suite, define
# its function and the pattern of its failure lines, add one line to
# SUITES below, and name it in a lane ('lane_*'); the summary and
# ALL.org list it from the SUITE_* arrays. Under a failed suite,
# ALL.org quotes the lines of its log that match that pattern
# ('failure_lines_of_log'). A suite must share nothing another lane
# writes: a folder, a port, the cargo build directory.

suite_emacs () {
  skg_low_priority "$SCRIPT_DIR/emacs-tests.sh"; }
EMACS_FAILURE_LINES='^Ran [0-9]+ tests|^[[:space:]]*FAILED[[:space:]]'

suite_nvim () {
  skg_low_priority "$SCRIPT_DIR/nvim-tests.sh"; }
NVIM_FAILURE_LINES='^(Fail[[:space:]]*\|\||Errors : [1-9])'

suite_nextest () {
  # --build-jobs: without it, cargo compiles/links with every core.
  # The test binaries are large (debug, ~quarter-GB each), so unbounded
  # parallel linking is the heaviest load a test run puts on the
  # machine; nice/ionice govern priority, not RAM.
  skg_low_priority cargo nextest run \
    --build-jobs "$NEXTEST_BUILD_JOBS" \
    --jobs "$NEXTEST_JOBS" --no-fail-fast; }
# 'panicked at' names the file and line of a failed assertion.
NEXTEST_FAILURE_LINES='^[[:space:]]*(Summary|FAIL|TIMEOUT|SIG[A-Z]+|ABORT) \[|panicked at '

suite_doctest () {
  # nextest structurally cannot run doctests, so they get their own
  # phase. --jobs caps build parallelism for politeness, matching the
  # build phase.
  skg_low_priority cargo test --doc --jobs "$BUILD_JOBS"; }
DOCTEST_FAILURE_LINES='\.\.\. FAILED$|^test result:'

suite_team_tools () {
  # The scripts in tools/team/ that the AI team runs, and those of
  # bash/ that have tests; each test makes its own data, and needs no
  # server.
  for test_script in tools/team/test_*.py bash/test_*.py; do
    echo "== $test_script"
    skg_low_priority python3 "$test_script" || exit 1
  done; }
TEAM_TOOLS_FAILURE_LINES='^== |^(FAIL|ERROR): '

suite_ai_reader () {
  # tools/skg-for-ai/: it runs target/debug/skg (built in phase 1)
  # on scratch servers at SKG_FOR_AI_TEST_PORT (set above) and the 23
  # ports after it, its groups at once. Nothing rebuilds the binary
  # under it: nextest and the doctests build other targets. The
  # integration tests' ports lie far from its ports
  # ('find_available_port'). A suite run at once from another
  # worktree uses another block of ports
  # ('skg_port_for_this_checkout').
  if [ "$SEQUENTIAL" -eq 1 ]; then
    skg_low_priority python3 tools/skg-for-ai/test_skg_for_ai.py --sequential
  else
    skg_low_priority python3 tools/skg-for-ai/test_skg_for_ai.py
  fi; }
AI_READER_FAILURE_LINES='^FAIL: '

suite_generated_docs () {
  # docs/ and coding-advice/ must be what skg-system/ exports
  # (coding-advice/generated-docs.org), with the binary of phase 1.
  SKG_BIN="$PROJECT_ROOT/target/debug/skg" \
    skg_low_priority bash/check-docs-exported.sh; }
GENERATED_DOCS_FAILURE_LINES='^(missing|differs from a fresh export|not exported from skg-system/): '

# The suites, in the order the summary and ALL.org list them. Each
# line: LABEL | LOG-FILE-NAME | FUNCTION | name of the variable that
# holds its failure-line pattern (an extended regex, 'grep -E').
SUITES=(
  "Emacs tests|emacs.log|suite_emacs|EMACS_FAILURE_LINES"
  "Neovim tests|nvim.log|suite_nvim|NVIM_FAILURE_LINES"
  "Nextest|nextest.log|suite_nextest|NEXTEST_FAILURE_LINES"
  "Doctests|doctest.log|suite_doctest|DOCTEST_FAILURE_LINES"
  "Team tool tests|team-tools.log|suite_team_tools|TEAM_TOOLS_FAILURE_LINES"
  "AI reader tests|ai-reader.log|suite_ai_reader|AI_READER_FAILURE_LINES"
  "Generated docs|generated-docs.log|suite_generated_docs|GENERATED_DOCS_FAILURE_LINES" )

# Usage: run_suite FUNCTION
# Runs the suite of SUITES whose function that is, into its log, and
# leaves "EXIT-STATUS SECONDS" in STATUS_DIR/FUNCTION. It prints the
# suite's line when it ends, so lines of suites run at once come in
# the order they end.
run_suite () {
  local suite_function="$1"
  local entry label log_name entry_function
  for entry in "${SUITES[@]}"; do
    IFS='|' read -r label log_name entry_function _ <<< "$entry"
    [ "$entry_function" = "$suite_function" ] && break
  done
  local t_suite=$SECONDS
  local rc
  if (
    cd "$PROJECT_ROOT"
    "$suite_function"
  ) >"$RESULTS_DIR/$log_name" 2>&1; then
    rc=0
    echo -e "  $label ... ${GREEN}PASS${NC} ${DIM}($((SECONDS - t_suite))s)${NC}"
  else
    rc=$?
    echo -e "  $label ... ${RED}FAIL${NC} ${DIM}($((SECONDS - t_suite))s)${NC}"
  fi
  echo "$rc $((SECONDS - t_suite))" > "$STATUS_DIR/$suite_function"; }

INTEGRATION_DIR="$PROJECT_ROOT/tests/integration"
INTEGRATION_NAMES=()   # each entry is "CLIENT/DIR-NAME"
INTEGRATION_EXITS=()
INTEGRATION_ELAPSED=()
INTEGRATION_FAILED=()  # entries are "CLIENT/DIR-NAME"

# The lines of an integration run's log that say what failed: the
# tests' own FAIL and TIMEOUT lines ('test-nvim-lib.lua',
# 'test-wait.el'), their last phase, and the harness's ERROR lines
# ('test-lib.sh').
INTEGRATION_FAILURE_LINES='FAIL|TIMEOUT|ERROR|Last phase:|panicked'

# The log of one integration run. PREFIX is 'integration' for the
# primary run and 'retry' for the retry; NAME is "CLIENT/DIR-NAME".
integration_log_name () {
  local prefix="$1"
  local name="$2"
  echo "${prefix}-${name%%/*}-${name#*/}.log"; }

# Run the integration test NAME ("CLIENT/DIR-NAME") in its directory,
# for the client CLIENT ('SKG_TEST_CLIENT'), into the log
# 'integration_log_name PREFIX NAME'. Returns the test's exit status.
run_integration_test () {
  local prefix="$1"
  local name="$2"
  (
    cd "$INTEGRATION_DIR/${name#*/}"
    SKG_TEST_CLIENT="${name%%/*}" skg_low_priority ./run-test.sh
  ) >"$RESULTS_DIR/$(integration_log_name "$prefix" "$name")" 2>&1; }

# ALL.org's lines for one pass of the integration tests, failures
# first: PREFIX as for 'integration_log_name', then the names of the
# pass's arrays of names, exit statuses and times. When QUOTE is
# 'quote', each failure's line is followed by the failure lines of its
# log ('INTEGRATION_FAILURE_LINES').
org_lines_of_integration_pass () {
  local prefix="$1"
  local -n pass_names="$2"
  local -n pass_exits="$3"
  local -n pass_elapsed="$4"
  local quote="$5"
  local i
  local name
  local log_name
  for i in "${!pass_names[@]}"; do
    [ ${pass_exits[$i]} -ne 0 ] || continue
    name="${pass_names[$i]}"
    log_name="$(integration_log_name "$prefix" "$name")"
    echo "**** FAIL  $name (${pass_elapsed[$i]}s) [[file:$log_name]]"
    if [ "$quote" = quote ]; then
      echo "     #+begin_example"
      failure_lines_of_log "$RESULTS_DIR/$log_name" \
                           "$INTEGRATION_FAILURE_LINES" \
        | sed 's/^/     /'
      echo "     #+end_example"
    fi
  done
  for i in "${!pass_names[@]}"; do
    [ ${pass_exits[$i]} -eq 0 ] || continue
    name="${pass_names[$i]}"
    echo "**** PASS  $name (${pass_elapsed[$i]}s) [[file:$(integration_log_name "$prefix" "$name")]]"
  done; }

# Every integration directory runs once per client; skip the nvim
# pass in a hurry with SKG_SKIP_NVIM_INTEGRATION=1.
INTEGRATION_CLIENTS=(emacs nvim)
if [ "${SKG_SKIP_NVIM_INTEGRATION:-0}" = "1" ]; then
  INTEGRATION_CLIENTS=(emacs)
fi

# Whether the integration directory DIR has a test for CLIENT.
integration_directory_serves_client () {
  local dir="$1"
  local client="$2"
  [ -f "$dir/run-test.sh" ] || return 1
  [ "$client" != "nvim" ] || [ -f "$dir/test-nvim.lua" ]; }

# Run the tests of one integration directory, one client after the
# other: both write its data/ folder and its server.log, so they
# never run at once. Each leaves "EXIT-STATUS SECONDS" in
# STATUS_DIR/integration-CLIENT-DIR-NAME, and prints its line.
run_integration_directory () {
  local dir="$1"
  local client name t_integration rc
  for client in "${INTEGRATION_CLIENTS[@]}"; do
    integration_directory_serves_client "$dir" "$client" || continue
    name="$client/$(basename "$dir")"
    t_integration=$SECONDS
    if run_integration_test integration "$name"; then
      rc=0
      echo -e "    $name ... ${GREEN}PASS${NC} ${DIM}($((SECONDS - t_integration))s)${NC}"
    else
      rc=$?
      echo -e "    $name ... ${RED}FAIL${NC} ${DIM}($((SECONDS - t_integration))s)${NC}"
    fi
    echo "$rc $((SECONDS - t_integration))" \
      > "$STATUS_DIR/integration-$client-$(basename "$dir")"
  done; }

# The lanes: what runs at once. Within a lane, one thing after
# another.
lane_cargo () { # Both take the lock on the cargo build directory.
  run_suite suite_nextest
  run_suite suite_doctest; }
lane_clients () {
  run_suite suite_emacs
  run_suite suite_nvim; }
lane_tools () {
  run_suite suite_team_tools
  run_suite suite_generated_docs; }
lane_ai_reader () {
  run_suite suite_ai_reader; }
lane_integration () { # INTEGRATION_JOBS directories at a time
  local dir
  for dir in "$INTEGRATION_DIR"/*/; do
    [ -f "$dir/run-test.sh" ] || continue
    while [ "$(jobs -rp | wc -l)" -ge "$INTEGRATION_JOBS" ]; do
      wait -n
    done
    run_integration_directory "$dir" &
  done
  wait; }

if [ "$SEQUENTIAL" -eq 1 ]; then
  echo -e "${YELLOW}Running the suites one at a time...${NC}"
  echo ""
  lane_clients; lane_cargo; lane_tools; lane_ai_reader
  echo "  Integration tests ..."
  lane_integration
else
  echo -e "${YELLOW}Running the suites and the integration tests at once...${NC}"
  echo ""
  # Each lane is a subshell, so 'lane_integration' counts and waits
  # for its own jobs only.
  ( lane_clients ) &
  ( lane_cargo ) &
  ( lane_tools ) &
  ( lane_ai_reader ) &
  ( lane_integration ) &
  wait
fi

# Parallel arrays, one entry per suite, in the order of SUITES:
#   SUITE_LABELS[k], SUITE_LOGS[k], SUITE_FAILURE_PATTERNS[k],
#   SUITE_EXITS[k], SUITE_ELAPSED[k]
# A suite that left no status (its lane was killed) counts as failed.
SUITE_LABELS=()
SUITE_LOGS=()
SUITE_FAILURE_PATTERNS=()
SUITE_EXITS=()
SUITE_ELAPSED=()
for entry in "${SUITES[@]}"; do
  IFS='|' read -r label log_name suite_function pattern_variable <<< "$entry"
  rc=1
  elapsed=0
  if [ -f "$STATUS_DIR/$suite_function" ]; then
    read -r rc elapsed < "$STATUS_DIR/$suite_function"
  fi
  SUITE_LABELS+=("$label")
  SUITE_LOGS+=("$log_name")
  SUITE_FAILURE_PATTERNS+=("${!pattern_variable}")
  SUITE_EXITS+=($rc)
  SUITE_ELAPSED+=($elapsed)
done

# The integration tests, every directory for the first client, then
# for the next: the order ALL.org lists them in.
for client in "${INTEGRATION_CLIENTS[@]}"; do
  for dir in "$INTEGRATION_DIR"/*/; do
    integration_directory_serves_client "$dir" "$client" || continue
    name="$client/$(basename "$dir")"
    rc=1
    elapsed=0
    if [ -f "$STATUS_DIR/integration-$client-$(basename "$dir")" ]; then
      read -r rc elapsed < "$STATUS_DIR/integration-$client-$(basename "$dir")"
    fi
    INTEGRATION_NAMES+=("$name")
    INTEGRATION_EXITS+=($rc)
    INTEGRATION_ELAPSED+=($elapsed)
    if [ $rc -ne 0 ]; then
      INTEGRATION_FAILED+=("$name")
    fi
  done
done

echo ""

# ── Phase 3: Retry failed integration tests once, alone ─────────

# Parallel arrays for retry results:
#   RETRY_NAMES[j], RETRY_EXITS[j], RETRY_ELAPSED[j]
RETRY_NAMES=()
RETRY_EXITS=()
RETRY_ELAPSED=()
RETRY_STILL_FAILING=()

if [ ${#INTEGRATION_FAILED[@]} -gt 0 ]; then
  echo ""
  echo -e "${YELLOW}Retrying ${#INTEGRATION_FAILED[@]} failed integration test(s) once, alone...${NC}"

  for name in "${INTEGRATION_FAILED[@]}"; do
    echo -n "  $name ... "
    T_RETRY=$SECONDS
    run_integration_test retry "$name"
    rc=$?
    elapsed=$((SECONDS - T_RETRY))

    RETRY_NAMES+=("$name")
    RETRY_EXITS+=($rc)
    RETRY_ELAPSED+=($elapsed)

    if [ $rc -eq 0 ]; then
      echo -e "${GREEN}PASS (recovered on retry)${NC}"
    else
      echo -e "${RED}FAIL (real failure)${NC}"
      RETRY_STILL_FAILING+=("$name")
    fi
  done
fi

# ── Phase 4: Summary ───────────────────────────────────────────

echo ""
echo -e "${BOLD}=== Summary ===${NC}"

overall=0

for k in "${!SUITE_LABELS[@]}"; do
  if [ ${SUITE_EXITS[$k]} -eq 0 ]; then
    echo -e "  ${GREEN}PASS${NC}  ${SUITE_LABELS[$k]}"
  else
    echo -e "  ${RED}FAIL${NC}  $(printf '%-14s' "${SUITE_LABELS[$k]}") (see ${SUITE_LOGS[$k]})"
    overall=1
  fi
done

n_total=${#INTEGRATION_NAMES[@]}
n_failed=${#INTEGRATION_FAILED[@]}
n_real=${#RETRY_STILL_FAILING[@]}

if [ $n_failed -eq 0 ]; then
  echo -e "  ${GREEN}PASS${NC}  Integration    ($n_total tests)"
elif [ $n_real -eq 0 ]; then
  echo -e "  ${GREEN}PASS${NC}  Integration    ($n_total tests, $n_failed recovered on retry)"
else
  echo -e "  ${RED}FAIL${NC}  Integration    ($n_real real failure(s))"
  for name in "${RETRY_STILL_FAILING[@]}"; do
    echo -e "         ${RED}-${NC} $name  (see $(integration_log_name retry "$name"))"
  done
  overall=1
fi

echo ""
echo -e "${DIM}Logs: $RESULTS_DIR/${NC}"

# Beep
if [ "$SOUND" -eq 1 ]; then
  [ -x "$BEEP" ] && "$BEEP" beep-harsh 2>/dev/null
fi

T_TOTAL=$((SECONDS - T_START))

if [ $overall -eq 0 ]; then
  echo -e "${GREEN}${BOLD}All tests passed.${NC}  ${DIM}(${T_TOTAL}s total)${NC}"
else
  echo -e "${RED}${BOLD}Some tests failed.${NC}  ${DIM}(${T_TOTAL}s total)${NC}"
fi

# ── Write ALL.org ─────────────────────────────────────────────

FAILURES_WITH_LOGS=()   # each "WHAT [[file:LOG]]"
for k in "${!SUITE_LABELS[@]}"; do
  [ ${SUITE_EXITS[$k]} -eq 0 ] && continue
  FAILURES_WITH_LOGS+=("${SUITE_LABELS[$k]} [[file:${SUITE_LOGS[$k]}]]")
done
for name in "${RETRY_STILL_FAILING[@]}"; do
  FAILURES_WITH_LOGS+=("integration test $name [[file:$(integration_log_name retry "$name")]]")
done

{
  echo "$ORG_TITLE"
  if [ "$SEQUENTIAL" -eq 1 ]; then
    echo "  The run took ${T_TOTAL}s, everything one at a time (SKG_TEST_SEQUENTIAL=1)."
  else
    echo "  The run took ${T_TOTAL}s. The suites ran at once, so their times sum to more."
  fi
  org_list_of_failures "${FAILURES_WITH_LOGS[@]}"

  # Build
  if [ $ELAPSED_BUILD -ge 0 ]; then
    echo "** PASS : Build (${ELAPSED_BUILD}s) [[file:build.log]]"
  fi

  # The suites, in run order
  for k in "${!SUITE_LABELS[@]}"; do
    if [ ${SUITE_EXITS[$k]} -eq 0 ]; then
      verdict=PASS
    else
      verdict=FAIL
    fi
    echo "** $verdict : ${SUITE_LABELS[$k]} (${SUITE_ELAPSED[$k]}s) [[file:${SUITE_LOGS[$k]}]]"
    if [ "$verdict" = FAIL ]; then
      echo "   #+begin_example"
      failure_lines_of_log "$RESULTS_DIR/${SUITE_LOGS[$k]}" \
                           "${SUITE_FAILURE_PATTERNS[$k]}" \
        | sed 's/^/   /'
      echo "   #+end_example"
    fi
  done

  # Integration
  if [ $n_real -eq 0 ]; then
    echo "** PASS ($n_total of $n_total) : Integration tests"
  else
    echo "** FAIL ($n_real of $n_total) : Integration tests"
  fi

  # *** primary run — failures first, then passes
  echo "*** primary run"
  echo "    Failures are listed first."
  echo "    Names are CLIENT/DIRECTORY; every directory runs once per client."
  org_lines_of_integration_pass integration \
    INTEGRATION_NAMES INTEGRATION_EXITS INTEGRATION_ELAPSED no-quote

  # *** retry — only if there were primary-run failures
  if [ ${#RETRY_NAMES[@]} -eq 0 ]; then
    echo "*** SKIPPED : retry"
  else
    echo "*** retry"
    echo "    Failures are listed first."
    org_lines_of_integration_pass retry \
      RETRY_NAMES RETRY_EXITS RETRY_ELAPSED quote
  fi

} > "$ORG"

exit $overall
