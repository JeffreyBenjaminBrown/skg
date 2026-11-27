"""Aggregate the labelled sample (sample/labels_A.csv, labels_B.csv).
Usage: python3 sample_summary.py LINES_CSV
Ids 180-219 were labelled by both labellers: their agreement is printed, and
for the estimate each shared id counts once, with sheet A's label (a fixed
choice). Shares are estimated separately for new (period) and old body
lines, then scaled to the body-line counts of lines.csv; 95% intervals by
the normal approximation, per stratum.
"""
import csv, math, sys
from collections import Counter
lines = list(csv.DictReader(open(sys.argv[1])))
nbody = Counter(r['new'] for r in lines if r['kind'] == 'body')
S = {r['id']: r for r in csv.DictReader(open('sample/sample.csv'))}
A = {r['id']: r for r in csv.DictReader(open('sample/labels_A.csv'))}
B = {r['id']: r for r in csv.DictReader(open('sample/labels_B.csv'))}
shared = [i for i in A if i in B]
agree = sum(A[i]['label'] == B[i]['label'] for i in shared)
print(f'shared ids {len(shared)}, agreement {agree} ({100*agree/len(shared):.0f}%)')
for i in shared:
  if A[i]['label'] != B[i]['label']:
    print('  disagree', i, A[i]['label'], B[i]['label'])
lab = {**B, **A}
w = csv.writer(sys.stdout)
labels = sorted({r['label'] for r in lab.values()})
print('label, old n, new n, old share, new share, est old lines, est new lines (+-95%)')
for L in labels:
  row = [L]
  est = []
  for stratum in ('0', '1'):
    ids = [i for i in lab if S[i]['new'] == stratum]
    k = sum(lab[i]['label'] == L for i in ids)
    p = k / len(ids)
    se = math.sqrt(p * (1 - p) / len(ids))
    est.append((k, p, p * nbody[stratum], 1.96 * se * nbody[stratum]))
  print(f"{L:13s} {est[0][0]:4d} {est[1][0]:4d}  {est[0][1]:.2f}  {est[1][1]:.2f}  {est[0][2]:7.0f} +-{est[0][3]:5.0f}  {est[1][2]:7.0f} +-{est[1][3]:5.0f}")
print('body lines old/new', nbody['0'], nbody['1'])
