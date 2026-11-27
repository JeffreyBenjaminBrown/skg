"""Per-functionality line counts from callgraph.py's output.

Usage: python3 functionalities.py CGDIR OUTDIR

Groups the entry points into functionalities (FUNCTIONALITY below), then:
  - functionalities.csv: per functionality, production lines reached,
    exclusive (reached by no other functionality), shared.
  - entries_reach.csv: the same per entry point.
  - shared_cores.csv: production lines by module directory, split into
    exclusive-to-one-functionality, shared by 2-4, shared by 5+, unreached.
  - domtree.txt: the dominator tree of the call graph under a virtual
    root that calls each functionality, which calls its entries. A node's
    'retained' lines are the lines of every node reachable only through
    it (its dominated subtree): what would go if it went. Printed down to
    nodes retaining >= 500 lines (children under that are summed into
    one line). Nodes the root dominates directly are shared by two or
    more functionalities: the shared cores.
  - unreached.csv: production items no entry reaches; with 'test_named'
    = 1 if tests (server/ test items or tests/) name the item.
Lines are production lines (code + comment + blank) owned by the item;
see callgraph.py for ownership and for the resolver's imprecision.
"""
import csv
import os
import sys
from collections import defaultdict

FUNCTIONALITY = {
  'save': ['handler:save_buffer'],
  'views (draw, refresh, close)': ['handler:single_root_view', 'handler:rerender_views',
      'handler:rerender_all_views', 'handler:close_view', 'handler:perspective',
      'handler:titles_by_gnids'],
  'text search': ['handler:text_search'],
  'diff view and git': ['handler:diff_view', 'handler:extend_diff_view', 'handler:stage_and_commit',
      'handler:integrate_unshown_changes'],
  'node queries and heralds': ['handler:link_statuses', 'handler:flag_state', 'handler:relRepo_info',
      'handler:get_file_path', 'handler:investigate_unknown_node', 'handler:describe_heralds',
      'handler:herald_rules'],
  'repos, config, server state': ['handler:repos', 'handler:skgrepo_sets', 'handler:server_warnings',
      'handler:rebuild_session_lifetime_stores', 'handler:verify_connection', 'handler:shutdown',
      'subcmd:check-config'],
  'bulk edits, receipts, empty forks': ['handler:delete_references_to_absent_node',
      'handler:strip_body_whitespace', 'handler:receipt', 'handler:fork_empty'],
  'import/export': ['handler:export_to_org', 'handler:import_md_and_org', 'subcmd:import-org-roam',
      'subcmd:export-org', 'subcmd:export-obsidian', 'subcmd:import-obsidian',
      'subcmd:check-obsidian-vault'],
  'attribution subcommands': ['subcmd:attributions'],
  'startup and serve loop': ['startup', 'serve-loop'],
  'repo watcher': ['repo-watcher', 'handler:repo_files_reloaded'],
}


def main():
  cg, out = sys.argv[1:3]
  os.makedirs(out, exist_ok=True)
  nodes = {}
  for r in csv.DictReader(open(os.path.join(cg, 'nodes.csv'))):
    r['id'] = int(r['id'])
    r['lines'] = int(r['lines'])
    r['tokens'] = int(r['tokens'])
    r['stmts'] = int(r['stmts'])
    r['entries'] = [e for e in r['entries'].split(';') if e]
    nodes[r['id']] = r
  edges = defaultdict(set)
  for r in csv.DictReader(open(os.path.join(cg, 'edges.csv'))):
    edges[int(r['from'])].add(int(r['to']))
  entries = {}
  for r in csv.DictReader(open(os.path.join(cg, 'entries.csv'))):
    entries[r['entry']] = [int(x) for x in r['ids'].split(';')]
  e2f = {}
  for f, es in FUNCTIONALITY.items():
    for e in es:
      e2f[e] = f
  missing = [e for e in entries if e not in e2f]
  for e in missing:
    e2f[e] = 'other: ' + e
    FUNCTIONALITY.setdefault('other: ' + e, []).append(e)
  prod = {i: n for i, n in nodes.items() if n['test'] == '0'}
  total = sum(n['lines'] for n in prod.values())
  funcs_of = {i: sorted({e2f[e] for e in n['entries']}) for i, n in prod.items()}
  # per functionality
  rows = []
  for f in FUNCTIONALITY:
    reach = [i for i in prod if f in funcs_of[i]]
    excl = sum(prod[i]['lines'] for i in reach if len(funcs_of[i]) == 1)
    tot = sum(prod[i]['lines'] for i in reach)
    rows.append([f, ' '.join(FUNCTIONALITY[f]), tot, excl, tot - excl,
                 sum(prod[i]['stmts'] for i in reach if len(funcs_of[i]) == 1 and nodes[i]['kind'] in ('fn', 'method'))])
  with open(os.path.join(out, 'functionalities.csv'), 'w', newline='') as fh:
    w = csv.writer(fh)
    w.writerow(['functionality', 'entries', 'reached_lines', 'exclusive_lines', 'shared_lines', 'exclusive_fn_stmts'])
    for r in sorted(rows, key=lambda r: -r[3]):
      w.writerow(r)
  # per entry
  with open(os.path.join(out, 'entries_reach.csv'), 'w', newline='') as fh:
    w = csv.writer(fh)
    w.writerow(['entry', 'functionality', 'reached_lines', 'exclusive_to_entry_lines'])
    for e in sorted(entries):
      reach = [i for i in prod if e in prod[i]['entries']]
      w.writerow([e, e2f[e], sum(prod[i]['lines'] for i in reach),
                  sum(prod[i]['lines'] for i in reach if prod[i]['entries'] == [e])])
  # sharing summary
  share = defaultdict(int)
  for i, n in prod.items():
    k = len(funcs_of[i])
    b = 'unreached' if k == 0 else 'exclusive' if k == 1 else 'shared 2-4' if k <= 4 else 'shared 5+'
    share[b] += n['lines']
  # by module dir
  bydir = defaultdict(lambda: defaultdict(int))
  for i, n in prod.items():
    d = os.path.dirname(n['file'])
    d = d if d != 'server' else n['file']
    k = len(funcs_of[i])
    b = 'unreached' if k == 0 else 'exclusive' if k == 1 else 'shared_2_4' if k <= 4 else 'shared_5plus'
    bydir[d][b] += n['lines']
    bydir[d]['total'] += n['lines']
    if k == 1:
      bydir[d]['excl_' + funcs_of[i][0]] += n['lines']
  with open(os.path.join(out, 'shared_cores.csv'), 'w', newline='') as fh:
    w = csv.writer(fh)
    w.writerow(['module', 'total', 'exclusive', 'shared_2_4', 'shared_5plus', 'unreached', 'exclusive_to'])
    for d, c in sorted(bydir.items(), key=lambda x: -x[1]['total']):
      ex = ' | '.join(f"{k[5:]}={v}" for k, v in sorted(c.items(), key=lambda x: -x[1]) if k.startswith('excl_'))
      w.writerow([d, c['total'], c['exclusive'], c['shared_2_4'], c['shared_5plus'], c['unreached'], ex])
  # unreached
  names = set(open(os.path.join(cg, 'test_names.txt')).read().split())
  with open(os.path.join(out, 'unreached.csv'), 'w', newline='') as fh:
    w = csv.writer(fh)
    w.writerow(['id', 'file', 'start', 'kind', 'qual', 'lines', 'test_named'])
    for i, n in sorted(prod.items(), key=lambda x: (x[1]['file'], int(x[1]['start']))):
      if not funcs_of[i] and n['lines'] > 0:
        w.writerow([i, n['file'], n['start'], n['kind'], n['qual'], n['lines'],
                    int(n['qual'].split('::')[-1] in names)])
  # dominator tree
  ROOT = -1
  fnode = {f: -2 - k for k, f in enumerate(FUNCTIONALITY)}
  succ = defaultdict(set)
  all_entry = {j for v in entries.values() for j in v}
  for f, es in FUNCTIONALITY.items():
    succ[ROOT].add(fnode[f])
    for e in es:
      for j in entries.get(e, []):
        succ[fnode[f]].add(j)
  for a, bs in edges.items():
    if a not in prod:
      continue
    for b in bs:
      if b in prod and b not in all_entry:
        succ[a].add(b)
  idom = dominators(ROOT, succ)
  kids = defaultdict(list)
  for v, d in idom.items():
    if v != ROOT:
      kids[d].append(v)
  size = {}
  def lines_of(v):
    return prod[v]['lines'] if v in prod else 0
  order = postorder(ROOT, kids)
  for v in order:
    size[v] = lines_of(v) + sum(size[c] for c in kids[v])
  fname = {v: f for f, v in fnode.items()}
  def label(v):
    if v == ROOT:
      return 'ROOT (all functionalities)'
    if v in fname:
      return 'functionality: ' + fname[v]
    n = prod[v]
    return f"{n['qual'].replace('crate::', '')} [{n['kind']}, {n['file']}:{n['start']}]"
  with open(os.path.join(out, 'domtree.txt'), 'w') as fh:
    fh.write(f'total production lines {total}; reached {size[ROOT]}; unreached {total - size[ROOT]}\n')
    def show(v, depth):
      cs = sorted(kids[v], key=lambda c: -size[c])
      fh.write('  ' * depth + f'{size[v]:6d} (own {lines_of(v)}) {label(v)}\n')
      small = [c for c in cs if size[c] < 500]
      for c in cs:
        if size[c] >= 500:
          show(c, depth + 1)
      if small:
        fh.write('  ' * (depth + 1) + f'{sum(size[c] for c in small):6d} in {len(small)} smaller subtrees\n')
    show(ROOT, 0)
  with open(os.path.join(out, 'domtree_roots.csv'), 'w', newline='') as fh:
    w = csv.writer(fh)
    w.writerow(['node', 'retained_lines', 'own_lines', 'functionalities_reaching', 'n'])
    for c in sorted(kids[ROOT], key=lambda c: -size[c]):
      if c in fname:
        continue
      w.writerow([label(c), size[c], lines_of(c), ';'.join(funcs_of[c]), len(funcs_of[c])])
    for f, v in fnode.items():
      w.writerow(['functionality: ' + f, size[v], 0, f, 1])
  print('total', total, dict(share), file=sys.stderr)


def postorder(root, kids):
  out, stack = [], [(root, 0)]
  while stack:
    v, i = stack.pop()
    if i < len(kids[v]):
      stack.append((v, i + 1))
      stack.append((kids[v][i], 0))
    else:
      out.append(v)
  return out


def dominators(root, succ):
  """Cooper, Harvey, Kennedy: 'A simple, fast dominance algorithm'."""
  order, seen, stack = [], {root}, [(root, iter(succ[root]))]
  while stack:
    v, it = stack[-1]
    nxt = next(it, None)
    if nxt is None:
      order.append(v)
      stack.pop()
    elif nxt not in seen:
      seen.add(nxt)
      stack.append((nxt, iter(succ[nxt])))
  rpo = list(reversed(order))
  num = {v: i for i, v in enumerate(rpo)}
  preds = defaultdict(list)
  for v in rpo:
    for w in succ[v]:
      if w in num:
        preds[w].append(v)
  idom = {root: root}
  changed = True
  while changed:
    changed = False
    for v in rpo[1:]:
      ps = [p for p in preds[v] if p in idom]
      new = ps[0]
      for p in ps[1:]:
        a, b = p, new
        while a != b:
          while num[a] > num[b]:
            a = idom[a]
          while num[b] > num[a]:
            b = idom[b]
        new = a
      if idom.get(v) != new:
        idom[v] = new
        changed = True
  return idom


if __name__ == '__main__':
  main()
