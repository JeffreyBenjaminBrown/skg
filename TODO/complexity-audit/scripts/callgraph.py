"""A name-resolved call graph of server/, and the lines each entry point reaches.

Usage (from a directory holding a snapshot with server/ and tests/):
  python3 callgraph.py ITEMS_TSV TESTS_ITEMS_TSV OUTDIR

ITEMS_TSV is skgscan's output on server/; TESTS_ITEMS_TSV on tests/ (used
only to tell test-reachable code from code nothing reaches).

Nodes: every item skgscan lists (fn, method, struct, enum, impl, const,
use, mod, ...). Each line of a production file belongs to the innermost
item whose span holds it; a line outside every item (a comment or blank
between items) belongs to the next item below it in the file, else to the
item above. Test items (#[cfg(test)], #[test]) are excluded from all counts.

Edges (caller -> callee), resolved by name, with this imprecision:
  - 'f(..)' and 'f' as a value: the item 'f' of the caller's module, else
    what a 'use' of the file imports as 'f', else 'f' in a glob-imported
    module. Single-segment names that resolve to nothing are taken to be
    locals or std and dropped.
  - 'a::b::f': 'crate'/'self'/'super'/imported prefixes are expanded and
    the full path looked up; 'Self::f' uses the caller's impl type; 'T::f'
    for a type T defined in the crate takes T's associated item 'f' (any
    module), else T itself (an enum variant). Unresolved: suffix match
    on '::a::b::f' over all items, kept if at most 3 match.
  - '.f(..)': every crate method named 'f' (over-approximates: one call
    reaches all same-named methods; under-approximates trait calls made
    implicitly, e.g. Display through format!, From through .into()).
  - type paths: the crate types of that name (prefer same module/imports).
  - reaching a type reaches its trait impls ('impl Tr for T' and their
    methods), since those are called implicitly; reaching a method reaches
    its impl block's header; reaching anything in a file reaches the
    file's 'use' and 'mod' lines (these are counted as the file's glue).
Entry points: each 'handle_*' fn of server/serve/handlers and serve.rs,
the subcommand runners and run_server of main.rs, the repo watcher.
Paths into another handler's entry are not cut: a handler that calls
another handler's code shares it.
"""
import csv
import os
import re
import sys
from collections import defaultdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from rsclass import classify

# METHOD_MAX: a '.f(..)' call with more crate methods named 'f' than this
# resolves to none of them (a sensitivity check on the over-approximation).
METHOD_MAX = int(os.environ.get('METHOD_MAX', '1000000'))
SUPPORT = ('server/test_utils.rs', 'server/test_utils/', 'server/metadata_canon.rs')
TYPE_KINDS = {'struct', 'enum', 'union', 'type', 'trait'}
FN_KINDS = {'fn', 'method'}


def load(path):
  files, items, refs, uses = {}, [], [], []
  with open(path) as f:
    for line in f:
      p = line.rstrip('\n').split('\t')
      if p[0] == 'FILE':
        files[p[1]] = p[2]
      elif p[0] == 'ITEM':
        items.append(dict(file=p[1], start=int(p[2]), end=int(p[3]), kind=p[4],
                          qual=p[5], test=p[6] == '1', parent=p[7], stmts=int(p[8])))
      elif p[0] == 'REF':
        refs.append((p[1], p[2], p[3]))
      elif p[0] == 'USE':
        uses.append((p[1], p[2], p[3], p[4]))
  return files, items, refs, uses


def module_of(qual, kind, parent_is_impl):
  parts = qual.split('::')
  if parent_is_impl:  # module::Type::name
    return '::'.join(parts[:-2])
  return '::'.join(parts[:-1])


def main():
  items_tsv, tests_tsv, outdir = sys.argv[1:4]
  files, items, refs, uses = load(items_tsv)
  os.makedirs(outdir, exist_ok=True)
  # --- node ids
  for i, it in enumerate(items):
    it['id'] = i
    if it['file'].startswith(SUPPORT):
      it['test'] = True  # test support code (lib.rs: "for tests only")
  by_qual = defaultdict(list)
  for it in items:
    by_qual[it['qual']].append(it['id'])
  qual_of_parent_kind = {}
  for it in items:
    qual_of_parent_kind.setdefault(it['qual'], it['kind'])
  for it in items:
    pk = qual_of_parent_kind.get(it['parent'], '')
    it['in_impl'] = pk in ('impl', 'trait')
    it['module'] = files[it['file']] if not it['parent'] or pk not in ('mod',) else it['parent']
    if pk == 'mod':
      it['module'] = it['parent']
    elif it['parent'] and pk in ('impl', 'trait', 'fn', 'method'):
      # inherit the parent's module
      it['module'] = None
  # resolve modules of nested items
  parent_ids = {}
  for it in items:
    if it['parent']:
      cands = [j for j in by_qual[it['parent']] if items[j]['file'] == it['file']
               and items[j]['start'] <= it['start'] and items[j]['end'] >= it['end']]
      parent_ids[it['id']] = cands[0] if cands else None
  def mod_of(i):
    it = items[i]
    while it['module'] is None:
      pi = parent_ids.get(it['id'])
      if pi is None:
        return files[it['file']]
      it = items[pi]
    return it['module']
  for it in items:
    it['mod'] = mod_of(it['id'])
  # simple name of an item
  for it in items:
    it['name'] = it['qual'].split('::')[-1]
  # --- line ownership and line counts (production only)
  root = os.getcwd()
  file_lines = {}
  line_owner = {}
  for fpath in files:
    text = open(os.path.join(root, fpath), encoding='utf-8', errors='replace').read()
    lis = classify(text)
    file_lines[fpath] = lis
    its = sorted([it for it in items if it['file'] == fpath], key=lambda x: (x['start'], -x['end']))
    owner = [None] * len(lis)
    for it in its:  # later (inner) items overwrite outer ones
      for l in range(it['start'] - 1, min(it['end'], len(lis))):
        if owner[l] is None or (items[owner[l]]['end'] - items[owner[l]]['start']) >= (it['end'] - it['start']):
          owner[l] = it['id']
    # gaps -> next item below, else above
    nxt = None
    for l in range(len(lis) - 1, -1, -1):
      if owner[l] is None:
        owner[l] = nxt
      else:
        nxt = owner[l] if items[owner[l]]['start'] - 1 == l else nxt
    prev = None
    for l in range(len(lis)):
      if owner[l] is None:
        owner[l] = prev
      else:
        prev = owner[l]
    line_owner[fpath] = owner
  for it in items:
    it.update(lines=0, code=0, comment=0, blank=0, tokens=0, test_lines=0)
  disagree = 0
  for fpath, owner in line_owner.items():
    for l, li in enumerate(file_lines[fpath]):
      o = owner[l]
      if o is None:
        continue
      it = items[o]
      if it['test'] != li.test and li.kind == 'code':
        disagree += 1
      if it['test'] or li.test:
        it['test_lines'] += 1
        continue
      it['lines'] += 1
      it['tokens'] += li.tokens
      if li.kind == 'code':
        it['code'] += 1
      elif li.kind in ('comment', 'doc'):
        it['comment'] += 1
      else:
        it['blank'] += 1
  # --- name tables
  uses_by_file = defaultdict(dict)
  globs_by_file = defaultdict(list)
  known_mods = set(files.values()) | {it['qual'] for it in items if it['kind'] == 'mod'}
  for fpath, mod, alias, full in uses:
    absf = absolutize(full, mod)
    if not absf.startswith('crate'):
      # a 2018-edition relative path: 'use child::f;' names the caller's child module
      first = absf.split('::')[0]
      if f'{mod}::{first}' in known_mods:
        absf = f'{mod}::{absf}'
    if alias == '*':
      globs_by_file[fpath].append(absf[:-3])
    else:
      uses_by_file[fpath][alias] = absf
  prod = [it for it in items if not it['test']]
  methods_by_name = defaultdict(list)
  types_by_name = defaultdict(list)
  assoc_by_type_and_name = defaultdict(list)
  items_by_name = defaultdict(list)
  for it in prod:
    items_by_name[it['name']].append(it['id'])
    if it['kind'] == 'method' or (it['in_impl'] and it['kind'] == 'const'):
      methods_by_name[it['name']].append(it['id'])
      tname = it['qual'].split('::')[-2]
      assoc_by_type_and_name[(tname, it['name'])].append(it['id'])
    if it['kind'] in TYPE_KINDS:
      types_by_name[it['name']].append(it['id'])
  prod_by_qual = defaultdict(list)
  for it in prod:
    prod_by_qual[it['qual']].append(it['id'])
  macros_by_name = defaultdict(list)
  for it in prod:
    if it['kind'] == 'macro_rules':
      macros_by_name[it['name']].append(it['id'])

  def lookup_abs(path):
    if path in prod_by_qual:
      return prod_by_qual[path]
    # Type::assoc with the type in that module
    parts = path.split('::')
    if len(parts) >= 2 and (parts[-2], parts[-1]) in assoc_by_type_and_name:
      return assoc_by_type_and_name[(parts[-2], parts[-1])]
    # enum variant: path to an enum + variant
    if '::'.join(parts[:-1]) in prod_by_qual:
      return [j for j in prod_by_qual['::'.join(parts[:-1])] if items[j]['kind'] in TYPE_KINDS]
    return []

  def resolve(caller, kind, text):
    r = resolve1(caller, kind, text)
    return [j for j in r if items[j]['kind'] not in ('mod', 'use')]

  def resolve1(caller, kind, text):
    fpath = caller['file']
    mod = caller['mod']
    segs = text.split('::')
    if kind == 'method':
      r = methods_by_name.get(text, [])
      return r if len(r) <= METHOD_MAX else []
    if kind == 'macro':
      return macros_by_name.get(segs[-1], [])
    if kind == 'type':
      name = segs[-1]
      if len(segs) == 1:
        if f'{mod}::{name}' in prod_by_qual:
          return [j for j in prod_by_qual[f'{mod}::{name}'] if items[j]['kind'] in TYPE_KINDS]
        u = uses_by_file[fpath].get(name)
        if u:
          r = [j for j in lookup_abs(u) if items[j]['kind'] in TYPE_KINDS]
          if r:
            return r
        for g in globs_by_file[fpath]:
          r = [j for j in prod_by_qual.get(f'{g}::{name}', []) if items[j]['kind'] in TYPE_KINDS]
          if r:
            return r
      if name == 'Self':
        return []
      return types_by_name.get(name, [])
    # call or path
    def nomod(r):
      return [j for j in (r or []) if items[j]['kind'] not in ('mod', 'use')]
    if len(segs) == 1:
      name = segs[0]
      r = nomod(prod_by_qual.get(f'{mod}::{name}'))
      if r:
        return r
      u = uses_by_file[fpath].get(name)
      if u:
        return nomod(lookup_abs(u))
      for g in globs_by_file[fpath]:
        r = nomod(prod_by_qual.get(f'{g}::{name}'))
        if r:
          return r
      return []
    first = segs[0]
    if first == 'Self':
      parts = caller['qual'].split('::')
      tname = parts[-2] if caller['in_impl'] else None
      if tname:
        return assoc_by_type_and_name.get((tname, segs[-1]), []) if len(segs) == 2 else []
      return []
    if first in ('crate', 'self', 'super'):
      return lookup_abs(absolutize(text, mod))
    u = uses_by_file[fpath].get(first)
    if u:
      r = lookup_abs(u + '::' + '::'.join(segs[1:]))
      if r:
        return r
    if f'{mod}::{first}' in prod_by_qual or any(m == f'{mod}::{first}' for m in set(files.values())):
      r = lookup_abs(f'{mod}::{text}')
      if r:
        return r
    if first[:1].isupper():
      if len(segs) == 2 and (first, segs[1]) in assoc_by_type_and_name:
        return assoc_by_type_and_name[(first, segs[1])]
      return types_by_name.get(first, [])
    suf = '::' + text
    cands = [j for q, js in prod_by_qual.items() if q.endswith(suf) for j in js]
    return cands if len(cands) <= 3 else []

  # --- edges
  edges = defaultdict(set)
  unresolved = defaultdict(int)
  callers_by_qual = defaultdict(list)
  for it in items:
    callers_by_qual[it['qual']].append(it['id'])
  n_refs = 0
  for cq, kind, text in refs:
    for ci in callers_by_qual.get(cq, []):
      caller = items[ci]
      if caller['test']:
        continue
      n_refs += 1
      r = resolve(caller, kind, text)
      if not r and kind in ('call', 'method'):
        unresolved[(kind, text)] += 1
      for j in r:
        if j != ci:
          edges[ci].add(j)
  # structural edges
  impls_of_type = defaultdict(list)
  for it in prod:
    if it['kind'] == 'impl':
      m = re.match(r'.*::impl (?:(.+) for )?(\S+)$', it['qual'])
      if m:
        impls_of_type[m.group(2)].append((it['id'], bool(m.group(1))))
  children = defaultdict(list)
  for i, pi in parent_ids.items():
    if pi is not None:
      children[pi].append(i)
  mod_decl = defaultdict(list)
  for it in prod:
    if it['kind'] == 'mod':
      mod_decl[it['qual']].append(it['id'])
  file_glue = defaultdict(list)
  for it in prod:
    if it['kind'] in ('use', 'mod', 'macro_call') and not it['parent']:
      file_glue[it['file']].append(it['id'])
    if it['kind'] == 'mod' and it['parent'] == '' and False:
      pass
  for it in prod:
    i = it['id']
    pi = parent_ids.get(i)
    if pi is not None and items[pi]['kind'] in ('impl', 'trait', 'mod'):
      edges[i].add(pi)  # a method reaches its impl header
    if it['kind'] in TYPE_KINDS:
      for (ii, is_trait) in impls_of_type.get(it['name'], []):
        if is_trait:
          edges[i].add(ii)
          for c in children[ii]:
            edges[i].add(c)
    if it['mod'] in mod_decl:
      edges[i].update(mod_decl[it['mod']])  # an item reaches its module's declaration
    for g in file_glue[it['file']]:
      if g != i:
        edges[i].add(g)
    if it['kind'] in ('impl',):
      # an impl reached through its type reaches its trait-method children
      pass
  # --- entry points
  entries = {}
  for it in prod:
    f = it['file']
    if it['kind'] == 'fn' and (f.startswith('server/serve/handlers/') or f == 'server/serve.rs') \
       and re.match(r'handle_.*request', it['name']):
      name = it['name']
      if f.startswith('server/serve/handlers/'):
        key = 'handler:' + f[len('server/serve/handlers/'):].split('/')[0].replace('.rs', '')
      else:
        key = 'handler:' + name.replace('handle_', '').replace('_request', '')
      entries.setdefault(key, []).append(it['id'])
  SUBCMDS = {'run_import': 'subcmd:import-org-roam', 'run_export_org': 'subcmd:export-org',
             'run_export_obsidian': 'subcmd:export-obsidian',
             'run_import_obsidian': 'subcmd:import-obsidian',
             'run_check_obsidian_vault': 'subcmd:check-obsidian-vault',
             'run_attribution_command': 'subcmd:attributions',
             'run_check_config': 'subcmd:check-config'}
  for it in prod:
    if it['file'] == 'server/main.rs' and it['kind'] == 'fn':
      if it['name'] in SUBCMDS:
        entries.setdefault(SUBCMDS[it['name']], []).append(it['id'])
      elif it['name'] in ('main', 'run_server'):
        entries.setdefault('startup', []).append(it['id'])
    if it['file'] == 'server/serve.rs' and it['name'] in ('serve', 'handle_emacs', 'dispatch_request'):
      entries.setdefault('serve-loop', []).append(it['id'])
    if it['qual'] == 'crate::repo_watch::watcher::start_repo_watcher':
      entries.setdefault('repo-watcher', []).append(it['id'])
  # each entry's code is its own: a path into another entry's root is cut
  all_entry_ids = {j for v in entries.values() for j in v}
  def reach(starts):
    starts = set(starts)
    seen = set(starts)
    stack = list(starts)
    while stack:
      x = stack.pop()
      for y in edges.get(x, ()):
        if y in seen or (y in all_entry_ids and y not in starts) or items[y]['test']:
          continue
        seen.add(y)
        stack.append(y)
    return seen
  reached = {k: reach(v) for k, v in entries.items()}
  # --- write outputs
  with open(os.path.join(outdir, 'nodes.csv'), 'w', newline='') as f:
    w = csv.writer(f)
    w.writerow(['id', 'file', 'start', 'end', 'kind', 'qual', 'test', 'lines', 'code', 'comment',
                'blank', 'tokens', 'stmts', 'n_entries', 'entries'])
    reached_by = defaultdict(list)
    for k, s in reached.items():
      for j in s:
        reached_by[j].append(k)
    for it in items:
      ks = sorted(reached_by.get(it['id'], []))
      w.writerow([it['id'], it['file'], it['start'], it['end'], it['kind'], it['qual'],
                  int(it['test']), it['lines'], it['code'], it['comment'], it['blank'],
                  it['tokens'], it['stmts'], len(ks), ';'.join(ks)])
  with open(os.path.join(outdir, 'edges.csv'), 'w', newline='') as f:
    w = csv.writer(f)
    w.writerow(['from', 'to'])
    for a, bs in edges.items():
      for b in bs:
        w.writerow([a, b])
  with open(os.path.join(outdir, 'entries.csv'), 'w', newline='') as f:
    w = csv.writer(f)
    w.writerow(['entry', 'ids', 'quals'])
    for k, v in sorted(entries.items()):
      w.writerow([k, ';'.join(map(str, v)), ';'.join(items[j]['qual'] for j in v)])
  with open(os.path.join(outdir, 'unresolved.csv'), 'w', newline='') as f:
    w = csv.writer(f)
    w.writerow(['kind', 'text', 'count'])
    for (k, t), c in sorted(unresolved.items(), key=lambda x: -x[1]):
      w.writerow([k, t, c])
  # test reachability: names referenced from tests (server test items + tests/)
  test_names = set()
  for cq, kind, text in refs:
    for ci in callers_by_qual.get(cq, []):
      if items[ci]['test']:
        test_names.add(text.split('::')[-1])
  if os.path.exists(tests_tsv):
    _, titems, trefs, _ = load(tests_tsv)
    for cq, kind, text in trefs:
      test_names.add(text.split('::')[-1])
  with open(os.path.join(outdir, 'test_names.txt'), 'w') as f:
    for n in sorted(test_names):
      f.write(n + '\n')
  tot = sum(it['lines'] for it in prod)
  print('production lines owned by items:', tot, ' code/test disagreements:', disagree,
        ' refs:', n_refs, ' edges:', sum(len(v) for v in edges.values()), file=sys.stderr)


def absolutize(path, mod):
  segs = path.split('::')
  base = mod.split('::')
  if segs[0] == 'crate':
    return path
  if segs[0] == 'self':
    return '::'.join(base + segs[1:])
  if segs[0] == 'super':
    b = base[:]
    while segs and segs[0] == 'super':
      b = b[:-1]
      segs = segs[1:]
    return '::'.join(b + segs)
  if segs[0] == 'skg':
    return '::'.join(['crate'] + segs[1:])
  return path


if __name__ == '__main__':
  main()
