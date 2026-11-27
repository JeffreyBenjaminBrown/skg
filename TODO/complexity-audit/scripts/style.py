"""How many lines the code style spends, two ways.

1. tokens per code line in server/ production code, against crates in the
   local cargo registry that are formatted by rustfmt's defaults
   (src/ only, outside #[cfg(test)] items).
2. signatures: each fn signature of server/ (from 'fn' to the body's '{',
   per kinds.py's lines.csv) re-laid as rustfmt would roughly lay it: one
   line if it fits in 100 columns with single spaces, else one line per
   parameter plus two.
Usage (from the snapshot dir): python3 style.py LINES_CSV REGISTRY_SRC_DIR
"""
import csv, glob, os, re, sys
from collections import defaultdict
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from rsclass import classify

lines_csv, reg = sys.argv[1:3]
def tpl(paths):
  code = toks = 0
  for p in paths:
    for li in classify(open(p, encoding='utf-8', errors='replace').read()):
      if not li.test and li.kind == 'code':
        code += 1; toks += li.tokens
  return code, toks
c, t = tpl(glob.glob('server/**/*.rs', recursive=True))
print(f'skg server: {c} code lines, {t} tokens, {t/c:.2f} tokens per code line')
for crate in ['syn-2.0.119', 'serde-1.*', 'regex-automata-*', 'tokio-1.*', 'tantivy-0.*', 'clap_builder-*', 'toml_edit-*', 'git2-*']:
  ds = sorted(glob.glob(os.path.join(reg, crate)))
  if not ds: continue
  d = ds[-1]
  c2, t2 = tpl(glob.glob(os.path.join(d, 'src/**/*.rs'), recursive=True))
  if c2: print(f'{os.path.basename(d)}: {c2} code lines, {t2/c2:.2f} tokens per code line')
# signatures
rows = list(csv.DictReader(open(lines_csv)))
sig = defaultdict(list)
for r in rows:
  if r['kind'] == 'signature':
    sig[(r['file'], r['owner'])].append(int(r['line']))
texts = {}
total_sig = compact = 0
for (f, o), ls in sig.items():
  if f not in texts:
    texts[f] = open(f, encoding='utf-8', errors='replace').read().split('\n')
  s = ' '.join(texts[f][l - 1].strip() for l in sorted(ls))
  s = re.sub(r'\s+', ' ', s)
  s = re.sub(r' ?([(),:<>&]) ?', r'\1', s)
  depth = 0; params = 1 if '()' not in s else 0
  for ch in s[s.find('('):] if '(' in s else '':
    if ch in '(<[': depth += 1
    elif ch in ')>]': depth -= 1
    elif ch == ',' and depth == 1: params += 1
  n = 1 if len(s) + 2 <= 100 else params + 2
  total_sig += len(ls); compact += n
print(f'signatures: {len(sig)} fns, {total_sig} lines as written, about {compact} lines as rustfmt would lay them; style spends {total_sig - compact}')
