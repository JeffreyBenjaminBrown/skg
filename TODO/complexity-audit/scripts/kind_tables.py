"""Tables of kinds of work: pattern kinds at both ends of the period, items
named for validation, and function shape, old vs new.
Usage: python3 kind_tables.py LINES_START_CSV LINES_END_CSV
- kinds: lines per kinds.py kind at start and end, and the difference.
- validation by name: lines of items (fns, methods, types) whose name says
  they check or refuse: the regex VALID below, matched on the item's last
  path segment (and, for methods, on the type's name too), at start and end.
- function shape: for fns and methods at the end, split by whether most of
  their lines were last written in the period (blame), the mean lines per fn
  by kind.
"""
import csv, re, sys
from collections import Counter, defaultdict
VALID = re.compile(r'valid|error|refus|reject|forbid|check|verify|invariant|conflict|stale|warning|violation|illegal|problem|guard|gate|approv|deny|allowed|permit', re.I)
a = list(csv.DictReader(open(sys.argv[1])))
b = list(csv.DictReader(open(sys.argv[2])))
ka, kb = Counter(r['kind'] for r in a), Counter(r['kind'] for r in b)
print('kind,start,end,diff,share_end,share_of_growth')
growth = len(b) - len(a)
for k in sorted(set(ka) | set(kb), key=lambda k: -kb[k]):
  print(f"{k},{ka[k]},{kb[k]},{kb[k]-ka[k]},{kb[k]/len(b):.3f},{(kb[k]-ka[k])/growth:.3f}")
print(f"total,{len(a)},{len(b)},{growth},1,1")
def vlines(rows):
  c = Counter()
  for r in rows:
    segs = r['owner'].split('::')
    name = segs[-1] if segs else ''
    tname = segs[-2] if len(segs) > 1 else ''
    hit = bool(VALID.search(name)) or (r['owner_kind'] == 'method' and bool(VALID.search(tname))) \
          or ('errors' in r['file'] and r['owner_kind'] in ('enum', 'struct', 'impl', 'method'))
    if r['owner_kind'] in ('use', 'mod'):
      hit = False
    c['valid' if hit else 'other'] += 1
    if hit:
      c['valid_' + r['kind']] += 1
  return c
va, vb = vlines(a), vlines(b)
print('\nvalidation-named items: start', va['valid'], 'end', vb['valid'], 'diff', vb['valid'] - va['valid'],
      f"share end {vb['valid']/len(b):.3f} share of growth {(vb['valid']-va['valid'])/growth:.3f}")
print('  by kind at end:', {k[6:]: v for k, v in vb.items() if k.startswith('valid_')})
fn = defaultdict(lambda: Counter())
for r in b:
  if r['owner_kind'] in ('fn', 'method'):
    key = (r['file'], r['owner'])
    fn[key][r['kind']] += 1
    fn[key]['_new'] += int(r['new'])
    fn[key]['_n'] += 1
    fn[key]['_tokens'] += int(r['tokens'])
grp = defaultdict(lambda: Counter())
for key, c in fn.items():
  g = 'new' if c['_new'] * 2 > c['_n'] else 'old'
  grp[g]['fns'] += 1
  for k, v in c.items():
    grp[g][k] += v
print('\nfunction shape (fns and methods, mean lines per fn), by whether most lines are from the period:')
ks = ['_n', 'signature', 'doc', 'comment', 'body', 'text', 'error_plumbing', 'blank', '_tokens']
print('group,fns,' + ','.join(k.strip('_') for k in ks))
for g in ('old', 'new'):
  print(g + ',' + str(grp[g]['fns']) + ',' + ','.join(f"{grp[g][k]/grp[g]['fns']:.1f}" for k in ks))
