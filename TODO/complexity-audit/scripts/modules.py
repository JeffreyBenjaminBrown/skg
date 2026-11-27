"""Production and test lines of server/ per module, at two commits.

Usage (repo root): python3 modules.py OLD_COMMIT NEW_COMMIT > csv/modules_growth.csv
A module is the first two path components under server/ (e.g. 'from_text/
local_fieldintent_collection'), or the file for top-level files; a file
'X.rs' beside a directory 'X/' joins the module 'X'. Counts by rsclass
(prod = outside #[cfg(test)]/#[test] items; support = test_utils*,
metadata_canon.rs).
"""
import csv, os, subprocess, sys
from collections import defaultdict
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from rsclass import summarize

SUPPORT = ('server/test_utils.rs', 'server/test_utils/', 'server/metadata_canon.rs')

def module(path):
  parts = path.split('/')[1:]
  parts[-1] = parts[-1].replace('.rs', '')
  if parts[-1] == 'mod':
    parts = parts[:-1]
  return '/'.join(parts[:2]) if parts else 'lib'

def counts(commit):
  out = defaultdict(lambda: defaultdict(int))
  ls = subprocess.run(['git', 'ls-tree', '-r', '--name-only', commit, 'server'],
                      capture_output=True, text=True, check=True).stdout.split()
  for p in ls:
    if not p.endswith('.rs'):
      continue
    text = subprocess.run(['git', 'show', f'{commit}:{p}'], capture_output=True,
                          check=True).stdout.decode('utf-8', 'replace')
    s = summarize(text)
    m = module(p)
    if p.startswith(SUPPORT):
      out[m]['support'] += sum(s[k] for k in s if not k.endswith('tokens'))
      continue
    out[m]['prod_code'] += s['prod_code']
    out[m]['prod_comment'] += s['prod_comment'] + s['prod_doc']
    out[m]['prod_blank'] += s['prod_blank']
    out[m]['prod_tokens'] += s['prod_tokens']
    out[m]['test'] += s['test_code'] + s['test_comment'] + s['test_doc'] + s['test_blank']
  return out

old, new = sys.argv[1:3]
a, b = counts(old), counts(new)
w = csv.writer(sys.stdout)
K = ['prod_code', 'prod_comment', 'prod_blank', 'prod_tokens', 'test', 'support']
w.writerow(['module'] + ['old_' + k for k in K] + ['new_' + k for k in K] + ['d_prod_lines', 'd_prod_tokens'])
for m in sorted(set(a) | set(b), key=lambda m: -(sum(b[m][k] for k in K[:3]) - sum(a[m][k] for k in K[:3]))):
  w.writerow([m] + [a[m][k] for k in K] + [b[m][k] for k in K]
             + [sum(b[m][k] for k in K[:3]) - sum(a[m][k] for k in K[:3]), b[m]['prod_tokens'] - a[m]['prod_tokens']])
