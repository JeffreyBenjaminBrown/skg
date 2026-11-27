"""Near-duplicate code in server/ production lines: a normalized-line-window clone detector.

Usage (from the snapshot dir): python3 clones.py LINES_CSV OUT_PREFIX [W] [MODE]
  W    : window, in code lines (default 6).
  MODE : 'exact' (default): a line is its tokens joined by single spaces, so
         only whitespace and comments may differ;
         'renamed': identifiers become 'I' and literals 'L' too (type-2 clones).
Lines: production code lines of kinds body, signature, text, error_plumbing,
logging, types (kinds.py), in file order; blank, comment and import lines are
skipped, so a clone may span them. A window counts only if it holds >= 30
tokens (so runs of closing braces do not match). Two places whose windows match
at consecutive offsets form one clone pair; overlapping places join a family
(union-find). Output:
  OUT_PREFIX_families.csv : family, copies, lines per copy (max), excess lines
                            (all copies' lines minus the largest copy), places.
Excess is what merging the family into one copy would remove, before the
cost of parameterizing it.
"""
import csv, os, sys
from collections import defaultdict
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from rsclass import _lex

KW = set('as break const continue crate else enum extern false fn for if impl in let loop match mod move mut pub ref return self Self static struct super trait true type unsafe use where while async await dyn Some None Ok Err'.split())
KEEP = {'body', 'signature', 'text', 'error_plumbing', 'logging', 'types'}
lines_csv, prefix = sys.argv[1:3]
W = int(sys.argv[3]) if len(sys.argv) > 3 else 6
MODE = sys.argv[4] if len(sys.argv) > 4 else 'exact'
keep = defaultdict(set)
for r in csv.DictReader(open(lines_csv)):
  if r['kind'] in KEEP:
    keep[r['file']].add(int(r['line']))
seqs = {}
for f, ls in keep.items():
  text = open(f, encoding='utf-8', errors='replace').read().split('\n')
  seq = []
  for l in sorted(ls):
    toks = [(t, v) for t, s, e, v in _lex(text[l - 1]) if t not in ('doc', 'comment')]
    if MODE == 'renamed':
      norm = ' '.join('L' if t == 'lit' else 'I' if t == 'ident' and v not in KW else v
                      for t, v in toks)
    else:
      norm = ' '.join(v for t, v in toks)
    seq.append((l, norm, len(toks)))
  seqs[f] = seq
win = defaultdict(list)
for f, seq in seqs.items():
  for i in range(len(seq) - W + 1):
    w = seq[i:i + W]
    if sum(x[2] for x in w) < 30:
      continue
    win[tuple(x[1] for x in w)].append((f, i))
diag = defaultdict(list)
for k, occ in win.items():
  if len(occ) < 2 or len(occ) > 50:
    continue
  for a in range(len(occ)):
    for b in range(a + 1, len(occ)):
      (fa, ia), (fb, ib) = occ[a], occ[b]
      if fa == fb and abs(ia - ib) < W:
        continue
      diag[(fa, fb, ia - ib)].append((ia, ib))
regions = []  # (file, start_idx, end_idx_exclusive)
for (fa, fb, _), ps in diag.items():
  ps.sort()
  run = [ps[0]]
  for p in ps[1:] + [None]:
    if p is not None and p[0] == run[-1][0] + 1:
      run.append(p)
      continue
    a0, b0 = run[0]
    n = run[-1][0] - a0 + W
    regions.append((fa, a0, a0 + n))
    regions.append((fb, b0, b0 + n))
    if p is not None:
      run = [p]
# union-find: regions in the same file that overlap are one place; pairs link places
parent = list(range(len(regions)))
def find(x):
  while parent[x] != x:
    parent[x] = parent[parent[x]]
    x = parent[x]
  return x
def union(a, b):
  ra, rb = find(a), find(b)
  if ra != rb:
    parent[ra] = rb
for k in range(0, len(regions), 2):
  union(k, k + 1)
byfile = defaultdict(list)
for k, (f, s, e) in enumerate(regions):
  byfile[f].append((s, e, k))
for f, rs in byfile.items():
  rs.sort()
  cur_end, cur_k = -1, None
  for s, e, k in rs:
    if s < cur_end:
      union(k, cur_k)
      cur_end = max(cur_end, e)
    else:
      cur_end, cur_k = e, k
fam = defaultdict(list)
for k in range(len(regions)):
  fam[find(k)].append(regions[k])
out = []
for k, rs in fam.items():
  # merge overlapping regions per file into places
  places = []
  per = defaultdict(list)
  for f, s, e in rs:
    per[f].append((s, e))
  for f, iv in per.items():
    iv.sort()
    cs, ce = iv[0]
    for s, e in iv[1:]:
      if s <= ce:
        ce = max(ce, e)
      else:
        places.append((f, cs, ce)); cs, ce = s, e
    places.append((f, cs, ce))
  sizes = [e - s for f, s, e in places]
  desc = ' ; '.join(f"{f}:{seqs[f][s][0]}-{seqs[f][e - 1][0]}" for f, s, e in sorted(places))
  out.append((len(places), max(sizes), sum(sizes) - max(sizes), sum(sizes), desc))
out.sort(key=lambda x: -x[2])
with open(prefix + '_families.csv', 'w', newline='') as fh:
  w = csv.writer(fh)
  w.writerow(['family', 'copies', 'max_copy_code_lines', 'excess_code_lines', 'all_copies_code_lines', 'places'])
  for i, r in enumerate(out):
    w.writerow([i] + list(r))
covered = sum(r[3] for r in out)
print(f'W={W} mode={MODE}: {len(out)} families, code lines in clones {covered}, excess {sum(r[2] for r in out)}',
      file=sys.stderr)
