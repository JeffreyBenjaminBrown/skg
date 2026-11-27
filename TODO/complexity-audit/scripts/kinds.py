"""Classify each production line of server/ by kind of work, by pattern and AST.

Usage (from a snapshot directory holding server/):
  python3 kinds.py ITEMS_TSV OUT_CSV [REPO COMMIT CUTOFF_ISO]
With REPO, COMMIT and CUTOFF, each line is also blamed ('git blame -w -M
COMMIT', run in REPO) and marked new=1 if the commit that last wrote it was
committed after CUTOFF.

Production line: a line of a server/*.rs file outside #[cfg(test)]/#[test]
items and outside the test-support files (test_utils*, metadata_canon.rs).

Kinds, first match wins:
  blank          : whitespace only.
  doc            : only doc comments (///, //!, /** */).
  comment        : only other comments.
  imports        : code lines owned by a 'use' or 'mod' item.
  types          : code lines owned by a struct, enum, union, type alias,
                   trait, const or static item, or by an impl block's own
                   lines (its header and closing brace, not its methods).
  attributes     : code lines in a fn's span before its 'fn' keyword
                   (#[...] lines).
  signature      : a fn's lines from the 'fn' keyword to the '{' that opens
                   its body (the code style puts each argument and the
                   return type on its own line).
  logging        : lines spanned by a tracing macro (trace/debug/info/warn/
                   error/event/span, *_span, with or without 'tracing::'),
                   or naming Instant::now / .elapsed() (timing).
  text           : lines that hold or continue a string literal of three or
                   more words (two or more spaces): messages, refusals,
                   warnings, descriptions, usage text.
  error_plumbing : remaining lines naming Err, map_err, ok_or, ok_or_else,
                   Error::new or io::Error (building or converting errors).
  body           : the rest: function-body code. A labelled sample divides it.
"""
import csv
import os
import subprocess
import sys
from collections import defaultdict
from datetime import datetime, timezone

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from rsclass import classify, _lex

SUPPORT = ('server/test_utils.rs', 'server/test_utils/', 'server/metadata_canon.rs')
LOG_MACROS = {'trace', 'debug', 'info', 'warn', 'error', 'event', 'span', 'trace_span',
              'debug_span', 'info_span', 'warn_span', 'error_span'}
ERR_WORDS = {'Err', 'map_err', 'ok_or', 'ok_or_else', 'Error'}
TYPE_ITEM = {'struct', 'enum', 'union', 'type', 'trait', 'const', 'static', 'impl'}


def load_items(path):
  by_file = defaultdict(list)
  for line in open(path):
    p = line.rstrip('\n').split('\t')
    if p[0] == 'ITEM':
      by_file[p[1]].append(dict(start=int(p[2]), end=int(p[3]), kind=p[4], qual=p[5],
                                test=p[6] == '1'))
  return by_file


def blame(repo, commit, path, cutoff):
  out = subprocess.run(['git', '-C', repo, 'blame', '-w', '-M', '--line-porcelain', commit,
                        '--', path], capture_output=True, text=True).stdout
  res, cur_time, cur_sha = [], None, None
  for l in out.split('\n'):
    if len(l) >= 40 and ' ' in l and all(c in '0123456789abcdef' for c in l[:40]):
      cur_sha = l[:40]
    elif l.startswith('committer-time '):
      cur_time = int(l.split()[1])
    elif l.startswith('\t'):
      res.append((cur_sha[:10], int(cur_time > cutoff)))
  return res


def main():
  items_tsv, out_csv = sys.argv[1:3]
  repo = commit = None
  cutoff = None
  if len(sys.argv) > 3:
    repo, commit, cutoff_iso = sys.argv[3:6]
    cutoff = datetime.fromisoformat(cutoff_iso).replace(tzinfo=timezone.utc).timestamp()
  items = load_items(items_tsv)
  rows = []
  for fpath in sorted(items):
    if fpath.startswith(SUPPORT):
      continue
    text = open(fpath, encoding='utf-8', errors='replace').read()
    if text and not text.endswith('\n'):
      text += '\n'
    lis = classify(text)
    n = len(lis)
    its = sorted(items[fpath], key=lambda x: (x['start'], -x['end']))
    owner = [None] * n
    for it in its:
      for l in range(it['start'] - 1, min(it['end'], n)):
        o = owner[l]
        if o is None or (o['end'] - o['start']) >= (it['end'] - it['start']):
          owner[l] = it
    # token-level facts per line
    line_starts = [0]
    for i, ch in enumerate(text):
      if ch == '\n':
        line_starts.append(i + 1)
    import bisect
    def line_of(off):
      return bisect.bisect_right(line_starts, off) - 1
    toks = [(t, line_of(s), line_of(max(s, e - 1)), v) for t, s, e, v in _lex(text)
            if t not in ('doc', 'comment')]
    is_text = [False] * n
    is_log = [False] * n
    is_err = [False] * n
    sig = [False] * n
    attr_line = [False] * n
    for k, (t, l0, l1, v) in enumerate(toks):
      if t == 'lit' and v.count(' ') >= 2 and (v.startswith('"') or v.startswith('r') or v.startswith('b')):
        for l in range(l0, l1 + 1):
          is_text[l] = True
      if t == 'ident' and v in ERR_WORDS:
        is_err[l0] = True
      if t == 'ident' and v == 'Instant' and k + 2 < len(toks) and toks[k + 2][3] == 'now':
        is_log[l0] = True
      if t == 'ident' and v == 'elapsed':
        is_log[l0] = True
      if t == 'ident' and v in LOG_MACROS and k + 1 < len(toks) and toks[k + 1][3] == '!' \
         and (k == 0 or toks[k - 1][3] in ('::', ';', '{', '}', ',', '(', '=>') or toks[k - 1][1] < l0):
        # span the macro's delimited body
        j = k + 2
        if j < len(toks) and toks[j][3] in ('(', '[', '{'):
          depth = 0
          while j < len(toks):
            if toks[j][3] in ('(', '[', '{'):
              depth += 1
            elif toks[j][3] in (')', ']', '}'):
              depth -= 1
              if depth == 0:
                break
            j += 1
          start_l = toks[k - 2][1] if k >= 2 and toks[k - 1][3] == '::' else l0
          for l in range(start_l, toks[min(j, len(toks) - 1)][2] + 1):
            is_log[l] = True
    # signatures: for each fn item, from 'fn' to the body's '{'
    for it in its:
      if it['kind'] not in ('fn', 'method'):
        continue
      s0, e0 = it['start'] - 1, it['end'] - 1
      ks = [k for k, x in enumerate(toks) if s0 <= x[1] <= e0]
      fnk = next((k for k in ks if toks[k][3] == 'fn' and toks[k][0] == 'ident'), None)
      if fnk is None:
        continue
      depth = 0
      bodyk = None
      for k in range(fnk, ks[-1] + 1):
        v = toks[k][3]
        if v in ('(', '['):
          depth += 1
        elif v in (')', ']'):
          depth -= 1
        elif v == '{' and depth == 0:
          bodyk = k
          break
        elif v == ';' and depth == 0:
          bodyk = k
          break
      fl = toks[fnk][1]
      bl = toks[bodyk][1] if bodyk is not None else fl
      for l in range(fl, bl + 1):
        sig[l] = True
      for l in range(s0, fl):
        attr_line[l] = True
    bl_info = blame(repo, commit, fpath, cutoff) if repo else [('', 0)] * n
    for l in range(n):
      li = lis[l]
      o = owner[l]
      if li.test or (o is not None and o['test']):
        continue
      if li.kind == 'blank':
        k = 'blank'
      elif li.kind == 'doc':
        k = 'doc'
      elif li.kind == 'comment':
        k = 'comment'
      elif o is not None and o['kind'] in ('use', 'mod'):
        k = 'imports'
      elif o is not None and o['kind'] in TYPE_ITEM:
        k = 'types'
      elif attr_line[l]:
        k = 'attributes'
      elif sig[l]:
        k = 'signature'
      elif is_log[l]:
        k = 'logging'
      elif is_text[l]:
        k = 'text'
      elif is_err[l]:
        k = 'error_plumbing'
      else:
        k = 'body'
      sha, new = bl_info[l] if l < len(bl_info) else ('', 0)
      rows.append([fpath, l + 1, k, li.tokens, o['qual'] if o else '', o['kind'] if o else '',
                   sha, new])
  with open(out_csv, 'w', newline='') as f:
    w = csv.writer(f)
    w.writerow(['file', 'line', 'kind', 'tokens', 'owner', 'owner_kind', 'blame_commit', 'new'])
    w.writerows(rows)
  tot = defaultdict(int)
  for r in rows:
    tot[r[2]] += 1
  print(len(rows), dict(tot), file=sys.stderr)


if __name__ == '__main__':
  main()
