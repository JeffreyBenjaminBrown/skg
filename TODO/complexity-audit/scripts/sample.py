"""Draw the labelled sample of 'body' lines (kinds.py) and write labelling sheets.

Usage (from the snapshot dir): python3 sample.py LINES_CSV OUTDIR
Draws 200 'body' lines blamed to the period (new=1) and 200 older ones
(new=0), with random.seed(20261127), shuffles them together, and writes
sample.csv (id, file, line, owner, new) and two sheets for labellers:
sheet_A.txt = ids 0-219, sheet_B.txt = ids 180-399 (40 shared ids, to
measure agreement). A sheet shows each line with 8 lines of context and
its enclosing item; it does not show whether the line is new.
"""
import csv, os, random, sys
lines_csv, out = sys.argv[1:3]
rows = [r for r in csv.DictReader(open(lines_csv)) if r['kind'] == 'body']
new = [r for r in rows if r['new'] == '1']
old = [r for r in rows if r['new'] == '0']
random.seed(20261127)
s = random.sample(new, 200) + random.sample(old, 200)
random.shuffle(s)
os.makedirs(out, exist_ok=True)
with open(os.path.join(out, 'sample.csv'), 'w', newline='') as f:
  w = csv.writer(f)
  w.writerow(['id', 'file', 'line', 'owner', 'new'])
  for i, r in enumerate(s):
    w.writerow([i, r['file'], r['line'], r['owner'], r['new']])
cache = {}
def sheet(name, ids):
  with open(os.path.join(out, name), 'w') as f:
    for i in ids:
      r = s[i]
      if r['file'] not in cache:
        cache[r['file']] = open(r['file'], encoding='utf-8', errors='replace').read().split('\n')
      t = cache[r['file']]
      l = int(r['line'])
      f.write(f"=== id {i}  {r['file']}:{l}  in {r['owner'].replace('crate::', '')}\n")
      for k in range(max(1, l - 8), min(len(t), l + 8) + 1):
        f.write(('>>> ' if k == l else '    ') + t[k - 1] + '\n')
      f.write('\n')
sheet('sheet_A.txt', range(0, 220))
sheet('sheet_B.txt', range(180, 400))
