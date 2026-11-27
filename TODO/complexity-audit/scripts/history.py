"""Line counts of the repo's code directories over history.

Usage:
  python3 history.py daily  FIRST_DATE END_COMMIT > csv/daily.csv
  python3 history.py commits SINCE_DATE END_COMMIT > csv/commits.csv

'daily': for each day from FIRST_DATE to END_COMMIT's date, the last
first-parent commit of END_COMMIT committed on or before that day
(23:59:59 UTC); one row per (day, group).
'commits': every commit in 'git rev-list END_COMMIT --since=SINCE_DATE'
(merges included, flagged), with the server counts of the commit and of
its first parent, so that delta = commit - parent.

Groups: server, tests, elisp, nvim, tools, docs (= docs/ + skg-system/).
Within a group each file is counted by extension:
  .rs   : rsclass.summarize (code / comment / doc / blank lines, tokens;
          'test' = inside #[cfg(test)] or #[test] items).
          In server/, the files test_utils.rs, test_utils/*, metadata_canon.rs
          (lib.rs: "for tests only") count as 'support'.
  .el ';' / .lua '--' / .py .sh .toml '#' : line comments; blank; else code.
  .org .md .txt : 'prose' lines (blank counted as blank).
  anything else : 'other'.
Run from the repo root (git commands read the repo, never the work tree).
"""
import csv
import subprocess
import sys
import os
from datetime import date, timedelta

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from rsclass import summarize

GROUPS = {'server': ['server'], 'tests': ['tests'], 'elisp': ['elisp'],
          'nvim': ['nvim'], 'tools': ['tools'],
          'docs': ['docs', 'skg-system']}
PREFIX = {'.el': ';', '.lua': '--', '.py': '#', '.sh': '#', '.toml': '#'}
PROSE = {'.org', '.md', '.txt'}
SUPPORT = ('server/test_utils.rs', 'server/test_utils/', 'server/metadata_canon.rs')

FIELDS = ['prod_code', 'prod_comment', 'prod_doc', 'prod_blank', 'prod_tokens',
          'test_code', 'test_comment', 'test_doc', 'test_blank', 'test_tokens',
          'support_code', 'support_comment', 'support_doc', 'support_blank', 'support_tokens',
          'other_code', 'other_comment', 'other_blank', 'prose', 'prose_blank', 'other']


def git(*args):
  return subprocess.run(['git'] + list(args), capture_output=True, text=True,
                        check=True).stdout


class BlobReader:
  def __init__(self):
    self.p = subprocess.Popen(['git', 'cat-file', '--batch'], stdin=subprocess.PIPE,
                              stdout=subprocess.PIPE)
    self.cache = {}

  def read(self, sha):
    self.p.stdin.write((sha + '\n').encode())
    self.p.stdin.flush()
    header = self.p.stdout.readline().split()
    size = int(header[2])
    data = self.p.stdout.read(size)
    self.p.stdout.read(1)
    return data.decode('utf-8', errors='replace')

  def count(self, sha, path):
    ext = os.path.splitext(path)[1]
    key = (sha, ext, path.startswith(SUPPORT))
    if key in self.cache:
      return self.cache[key]
    text = self.read(sha)
    c = dict.fromkeys(FIELDS, 0)
    if ext == '.rs':
      s = summarize(text)
      if path.startswith(SUPPORT):
        for k in ('code', 'comment', 'doc', 'blank', 'tokens'):
          c['support_' + k] = s['prod_' + k] + s['test_' + k]
      else:
        for k, v in s.items():
          c[k] = v
    else:
      lines = text.split('\n')
      if text.endswith('\n'):
        lines = lines[:-1]
      for l in lines:
        st = l.strip()
        if ext in PREFIX:
          if not st:
            c['other_blank'] += 1
          elif st.startswith(PREFIX[ext]):
            c['other_comment'] += 1
          else:
            c['other_code'] += 1
        elif ext in PROSE:
          if st:
            c['prose'] += 1
          else:
            c['prose_blank'] += 1
        else:
          c['other'] += 1
    self.cache[key] = c
    return c


def counts_at(reader, commit, groups):
  out = {}
  for g in groups:
    tot = dict.fromkeys(FIELDS, 0)
    tot['files_rs'] = 0
    ls = git('ls-tree', '-r', commit, '--', *GROUPS[g])
    for line in ls.splitlines():
      meta, path = line.split('\t', 1)
      mode, typ, sha = meta.split()
      if typ != 'blob' or mode == '120000':
        continue
      c = reader.count(sha, path)
      for k in FIELDS:
        tot[k] += c[k]
      if path.endswith('.rs'):
        tot['files_rs'] += 1
    out[g] = tot
  return out


def main():
  mode, first, end = sys.argv[1:4]
  reader = BlobReader()
  w = csv.writer(sys.stdout)
  if mode == 'daily':
    w.writerow(['date', 'commit', 'group', 'files_rs'] + FIELDS)
    endday = date.fromisoformat(git('log', '-1', '--format=%cd', '--date=short', end).strip())
    d = date.fromisoformat(first)
    while d <= endday:
      c = git('rev-list', '-1', '--first-parent', f'--before={d} 23:59:59 +0000', end).strip()
      res = counts_at(reader, c, list(GROUPS))
      for g, tot in res.items():
        w.writerow([d.isoformat(), c[:10], g, tot['files_rs']] + [tot[k] for k in FIELDS])
      d += timedelta(days=1)
  elif mode == 'commits':
    w.writerow(['commit', 'parent', 'date', 'is_merge', 'first_parent_chain', 'subject']
               + ['c_' + k for k in FIELDS] + ['d_' + k for k in FIELDS])
    fp = set(git('rev-list', '--first-parent', f'--since={first}', end).split())
    for line in git('rev-list', '--parents', f'--since={first}', end).splitlines():
      parts = line.split()
      c, parents = parts[0], parts[1:]
      p = parents[0] if parents else None
      info = git('log', '-1', '--format=%cd%x09%s', '--date=iso-strict', c).rstrip('\n')
      dt, subj = info.split('\t', 1)
      cc = counts_at(reader, c, ['server'])['server']
      pc = counts_at(reader, p, ['server'])['server'] if p else dict.fromkeys(FIELDS, 0)
      w.writerow([c[:10], (p or '')[:10], dt, int(len(parents) > 1), int(c in fp), subj]
                 + [cc[k] for k in FIELDS] + [cc[k] - pc[k] for k in FIELDS])


if __name__ == '__main__':
  main()
