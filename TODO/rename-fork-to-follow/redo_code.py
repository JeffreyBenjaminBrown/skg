#!/usr/bin/env python3
"""Second pass, after hand fixes: redo each code file with string
literals read as prose, by a three-way merge (base: the first run's
output; ours: the file now, with hand fixes; theirs: the second run's
output). Run from the top of the repository."""
import importlib.util, os, subprocess, sys, tempfile
spec = importlib.util.spec_from_file_location('r', 'TODO/rename-fork-to-follow/rename.py')
r = importlib.util.module_from_spec(spec); spec.loader.exec_module(r)
files = subprocess.run(['git','ls-files','--with-tree=HEAD','-c'], capture_output=True, text=True).stdout.split('\n')
head = subprocess.run(['git','ls-tree','-r','--name-only','HEAD'], capture_output=True, text=True).stdout.split('\n')
conflicts = []; redone = 0
for f in head:
  if not f or f.startswith(r.SKIP_PREFIXES) or f in r.SKIP_FILES: continue
  ext = os.path.splitext(f)[1]
  if ext not in r.CODE_EXT: continue
  nf = r.transform_path(f)
  if not os.path.isfile(nf): continue
  text = subprocess.run(['git','show','HEAD:' + f], capture_output=True).stdout.decode('utf-8', 'replace')
  r.STRICT_PREV, r.STRINGS_AS_PROSE = False, False
  base = r.transform(text, ext, False)
  r.STRICT_PREV, r.STRINGS_AS_PROSE = True, True
  theirs = r.transform(text, ext, False)
  if base == theirs: continue
  cur = open(nf, encoding='utf-8').read()
  if cur == base:
    open(nf, 'w', encoding='utf-8').write(theirs); redone += 1; continue
  with tempfile.TemporaryDirectory() as d:
    b = os.path.join(d, 'b'); t = os.path.join(d, 't')
    open(b, 'w').write(base); open(t, 'w').write(theirs)
    rc = subprocess.run(['git','merge-file', nf, b, t]).returncode
    redone += 1
    if rc != 0: conflicts.append(nf)
print('redone', redone, 'conflicts', conflicts)
