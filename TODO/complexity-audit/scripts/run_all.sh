#!/usr/bin/env bash
# Reproduce every number in ../audit.org.
# Usage: bash TODO/complexity-audit/scripts/run_all.sh [WORKDIR]
# Run from the repo root. Reads git history only (git archive, ls-tree,
# cat-file, blame, diff); writes WORKDIR (default: a temp dir) and
# TODO/complexity-audit/csv/. Needs python3 and an offline cargo registry
# holding syn 2.0.119, proc-macro2 1.0.107, quote 1.0.47.
# The commit labels (csv/commit_labels.csv) come from label_commits.py with
# csv/commit_label_overrides.csv; this script reruns that too.
set -euo pipefail
END=e72bc07525c1adbbf6b1a8c73efeeb186e7da26b      # the commit measured (2026-11-27 17:25 UTC)
START=fe332811081c750e9fa02356b8f60a8f3a950c96    # last first-parent commit of 2026-10-27
CUTOFF=2026-10-27T23:59:59
A=TODO/complexity-audit
W=${1:-$(mktemp -d)}
mkdir -p "$W/snap1" "$W/snap0" "$A/csv"

# 1. growth over time
python3 $A/scripts/history.py daily 2026-06-01 $END > $A/csv/daily.csv
python3 $A/scripts/summarize_daily.py $A/csv/daily.csv 2026-06-01 > $A/csv/daily_summary.csv
python3 $A/scripts/history.py commits 2026-09-01 $END > $A/csv/commits.csv

# 2. growth by plan
python3 $A/scripts/label_commits.py
python3 $A/scripts/plans.py 2026-10-28 > $A/csv/plans_month.csv
python3 $A/scripts/plans.py 2026-09-18 > $A/csv/plans_tenweeks.csv

# 3. call graph and functionalities, at both ends of the month
git archive $END server tests | tar -x -C "$W/snap1"
git archive $START server tests | tar -x -C "$W/snap0"
CARGO_TARGET_DIR="$W/target" cargo build --release --offline \
  --manifest-path $A/scripts/skgscan/Cargo.toml
SCAN="$W/target/release/skgscan"
ROOT=$(pwd)
for s in 0 1; do
  (cd "$W/snap$s" && "$SCAN" server > "$W/items$s.tsv" && "$SCAN" tests > "$W/tests_items$s.tsv"
   python3 "$ROOT/$A/scripts/callgraph.py" "$W/items$s.tsv" "$W/tests_items$s.tsv" "$W/cg$s"
   python3 "$ROOT/$A/scripts/functionalities.py" "$W/cg$s" "$W/fx$s")
done
for f in functionalities entries_reach shared_cores domtree_roots unreached; do
  cp "$W/fx1/$f.csv" "$A/csv/fx_end_$f.csv"; cp "$W/fx0/$f.csv" "$A/csv/fx_start_$f.csv"; done
cp "$W/fx1/domtree.txt" "$A/csv/fx_end_domtree.txt"; cp "$W/fx0/domtree.txt" "$A/csv/fx_start_domtree.txt"
gzip -c "$W/cg1/nodes.csv" > "$A/csv/cg_end_nodes.csv.gz"
for m in 1 3; do
  (cd "$W/snap1" && METHOD_MAX=$m python3 "$ROOT/$A/scripts/callgraph.py" "$W/items1.tsv" "$W/tests_items1.tsv" "$W/cg1_m$m" 2>/dev/null
   python3 "$ROOT/$A/scripts/functionalities.py" "$W/cg1_m$m" "$W/fx1_m$m")
  cp "$W/fx1_m$m/functionalities.csv" "$A/csv/fx_end_functionalities_methodmax$m.csv"
done
python3 $A/scripts/modules.py $START $END > $A/csv/modules_growth.csv

# 4. kinds of work
(cd "$W/snap0" && python3 "$ROOT/$A/scripts/kinds.py" "$W/items0.tsv" "$W/lines0.csv")
(cd "$W/snap1" && python3 "$ROOT/$A/scripts/kinds.py" "$W/items1.tsv" "$W/lines1.csv" "$ROOT" $END $CUTOFF)
gzip -c "$W/lines0.csv" > $A/csv/lines_start.csv.gz
gzip -c "$W/lines1.csv" > $A/csv/lines_end.csv.gz
python3 $A/scripts/kind_tables.py "$W/lines0.csv" "$W/lines1.csv" > $A/csv/kind_tables.txt
(cd "$W/snap1" && python3 "$ROOT/$A/scripts/style.py" "$W/lines1.csv" "$(ls -d ~/.cargo/registry/src/*/ | head -1)") > $A/csv/style.txt
(cd "$W/snap1" && for w in 4 6 10; do python3 "$ROOT/$A/scripts/clones.py" "$W/lines1.csv" "$W/clones_w$w" $w exact; done
                  python3 "$ROOT/$A/scripts/clones.py" "$W/lines1.csv" "$W/clones_r6" 6 renamed) 2> $A/csv/clones_summary.txt
cp "$W/clones_w6_families.csv" $A/csv/clones_exact_w6.csv
cp "$W/clones_r6_families.csv" $A/csv/clones_renamed_w6.csv
# the sample: drawn by sample.py (sheets already labelled in sample/); redrawing
# with the same seed gives the same ids
(cd "$W/snap1" && python3 "$ROOT/$A/scripts/sample.py" "$W/lines1.csv" "$W/sample")
cmp "$W/sample/sample.csv" $A/sample/sample.csv && echo "sample ids reproduced"
(cd $A && python3 scripts/sample_summary.py "$W/lines1.csv") > $A/csv/sample_summary.txt
echo "done; work files in $W"
