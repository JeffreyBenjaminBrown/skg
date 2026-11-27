"""Server growth by plan and phase, from csv/commits.csv and csv/commit_labels.csv.

Usage (repo root): python3 plans.py SINCE_DATE > csv/plans_SINCE.csv
Counts non-merge commits only (a merge's delta repeats its branch's commits),
dated on or after SINCE_DATE (committer date). For each: prod and test net
from commits.csv (test = cfg(test) items + test-support files), and lines
added and removed in server/*.rs from 'git diff --numstat PARENT COMMIT'.
Also writes the phase totals (all plans) after the plan rows.
"""
import csv, subprocess, sys
from collections import defaultdict
since = sys.argv[1]
C = {r['commit']: r for r in csv.DictReader(open('TODO/complexity-audit/csv/commits.csv'))}
L = {r['commit']: r for r in csv.DictReader(open('TODO/complexity-audit/csv/commit_labels.csv'))}
P = ['prod_code', 'prod_comment', 'prod_doc', 'prod_blank']
T = ['test_code', 'test_comment', 'test_doc', 'test_blank', 'support_code', 'support_comment', 'support_doc', 'support_blank']
agg = defaultdict(lambda: defaultdict(int))
dates = defaultdict(list)
missing = 0
for c, r in C.items():
  if r['is_merge'] == '1' or r['date'][:10] < since:
    continue
  prod = sum(int(r['d_' + k]) for k in P)
  test = sum(int(r['d_' + k]) for k in T)
  if prod == 0 and test == 0:
    continue
  lab = L.get(c)
  if lab is None:
    missing += 1
    plan, phase = 'unlabelled', 'unlabelled'
  else:
    plan, phase = lab['plan'], lab['phase']
  ns = subprocess.run(['git', 'diff', '--numstat', r['parent'], c, '--', 'server'], capture_output=True, text=True).stdout
  add = rem = 0
  for l in ns.splitlines():
    a, d, p = l.split('\t', 2)
    if p.endswith('.rs') and a != '-':
      add += int(a); rem += int(d)
  for key in (('plan', plan), ('phase', phase), ('planphase', plan + '|' + phase)):
    g = agg[key]
    g['commits'] += 1; g['added'] += add; g['removed'] += rem
    g['prod_net'] += prod; g['test_net'] += test
    g['prod_doc_net'] += int(r['d_prod_doc']); g['prod_code_net'] += int(r['d_prod_code'])
    g['prod_tokens_net'] += int(r['d_prod_tokens'])
  dates[plan].append(r['date'][:10])
w = csv.writer(sys.stdout)
w.writerow(['kind', 'name', 'commits', 'first', 'last', 'added', 'removed', 'net', 'prod_net', 'test_net',
            'prod_code_net', 'prod_doc_net', 'prod_tokens_net', 'build_prod_net', 'repair_prod_net', 'simplify_prod_net', 'other_prod_net'])
for (kind, name), g in sorted(agg.items(), key=lambda x: (x[0][0], -(x[1]['prod_net'] + x[1]['test_net']))):
  if kind == 'planphase':
    continue
  ph = lambda p: agg.get(('planphase', name + '|' + p), {}).get('prod_net', 0) if kind == 'plan' else ''
  oth = (g['prod_net'] - ph('build') - ph('repair') - ph('simplify')) if kind == 'plan' else ''
  w.writerow([kind, name, g['commits'], min(dates[name]) if kind == 'plan' else '', max(dates[name]) if kind == 'plan' else '',
              g['added'], g['removed'], g['prod_net'] + g['test_net'], g['prod_net'], g['test_net'],
              g['prod_code_net'], g['prod_doc_net'], g['prod_tokens_net'], ph('build'), ph('repair'), ph('simplify'), oth])
print('unlabelled commits:', missing, file=sys.stderr)
