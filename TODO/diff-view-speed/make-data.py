#!/usr/bin/env python3
"""Made-up skg data at the scale of Jeff's diff view of 2026-11-27.

Usage: python3 -I make-data.py DATA_ROOT PORT [SCALE]

SCALE (default 1) multiplies the unchanged notes; the changes stay
the same. With SKGDV_FORKS=1 in the environment, 30 notes of the big
subtree change too: 15 newly fork a foreign note (an "its forks
changed" folder under each, the foreign note and its chain in it) and
15 newly contain one, so that foreign notes and forks folders stand
between the owned ones a recursive mark there walks.

Writes DATA_ROOT/skgconfig.toml and four skgrepos, each its own
gitrepo: 'fred' (foreign), 'pub' (owned, public), 'priv' (owned,
private), 'ed' (foreign). About 3,000 notes are committed; then about
500 owned notes are changed without committing: titles and bodies
edited, children moved between parents, notes deleted, new notes
(among them one new tree of a few hundred), and new forks of foreign
notes. Every choice is drawn from a seeded generator, so a run
always writes the same data. DATA_ROOT/manifest.json names the notes
the timing script starts its gestures from.
"""

import json
import os
import random
import subprocess
import sys
import uuid

RNG = random.Random (20261128)

def new_id ():
  return str (uuid.UUID (int = RNG.getrandbits (128), version = 4))

WORDS = ( "apple river stone cloud lamp ember quiet north field garden "
          "copper violet thread signal harbor meadow lantern orbit pillar "
          "summit tide velvet willow zephyr anchor basil cedar delta "
          "fable glacier hollow ivory juniper kettle lumen marble nectar" ) . split ()

def phrase (n):
  return " " . join (RNG.choice (WORDS) for _ in range (n))

class Node:
  def __init__ (self, repo, title = None, body = None):
    self.pid      = new_id ()
    self.repo     = repo
    self.title    = title or phrase (RNG.randint (2, 6))
    self.body     = body
    self.contains = []   # pids
    self.forks    = []   # pids

NODES = {}  # pid -> Node

def make (repo, **kw):
  node = Node (repo, **kw)
  if node.body is None and RNG.random () < 0.3:
    node.body = "\n" . join (phrase (RNG.randint (4, 12))
                             for _ in range (RNG.randint (1, 4)))
  NODES [node.pid] = node
  return node

def subtree (repo, depth, branching, budget):
  """A node and a subtree under it of at most budget nodes in all."""
  node = make (repo)
  budget [0] -= 1
  if depth > 0:
    for _ in range (RNG.randint (1, branching)):
      if budget [0] <= 0: break
      node.contains . append (subtree (repo, depth - 1, branching, budget) . pid)
  return node

def tree_of (repo, n, depth, branching):
  root = make (repo, title = repo + " root")
  budget = [n - 1]
  while budget [0] > 0:
    root.contains . append (subtree (repo, depth, branching, budget) . pid)
  return root

def yaml_string (s):
  return json.dumps (s, ensure_ascii = False)

def file_text (node):
  lines = [ "title: " + yaml_string (node.title),
            "pid: " + node.pid ]
  if node.body is not None:
    lines . append ("body: " + yaml_string (node.body))
  if node.contains:
    lines . append ("contains:")
    lines += [ "- " + pid for pid in node.contains ]
  if node.forks:
    lines . append ("forks:")
    lines += [ "- " + pid for pid in node.forks ]
  return "\n" . join (lines) + "\n"

REPOS = [ ("fred", "foreign/fred", True),
          ("pub",  "me/pub",       False),
          ("priv", "me/priv",      False),
          ("ed",   "foreign/ed",   True) ]

def repo_dir (root, repo):
  return os.path.join (root, dict ((r, p) for r, p, _ in REPOS) [repo])

def write_all (root):
  for node in NODES.values ():
    with open (os.path.join (repo_dir (root, node.repo), node.pid + ".skg"), "w") as f:
      f.write (file_text (node))

def git (cwd, *args):
  subprocess.run (
    [ "git", "-c", "user.email=test@test.com", "-c", "user.name=Test" ] + list (args),
    cwd = cwd, check = True, stdout = subprocess.DEVNULL )

def owned (repo):
  return repo in ("pub", "priv")

def descendants (pid):
  out, stack = [], list (NODES [pid] . contains)
  while stack:
    p = stack . pop ()
    out . append (p)
    stack += NODES [p] . contains
  return out

def parent_of ():
  parents = {}
  for node in NODES.values ():
    for child in node.contains:
      parents . setdefault (child, []) . append (node.pid)
  return parents

def main ():
  root, port = sys.argv [1], sys.argv [2]
  scale = int (sys.argv [3]) if len (sys.argv) > 3 else 1
  for _, path, _ in REPOS:
    os.makedirs (os.path.join (root, path), exist_ok = True)
  # The committed graph.
  fred_root = tree_of ("fred", 400 * scale, 3, 6)
  ed_root   = tree_of ("ed",   300 * scale, 3, 6)
  pub_root  = tree_of ("pub",  800 * scale, 3, 6)
  big       = make ("pub", title = "the big topic")
  pub_root.contains . insert (0, big.pid)
  budget = [600]
  while budget [0] > 0:
    big.contains . append (subtree ("pub", 4, 5, budget) . pid)
  priv_root = tree_of ("priv", 900 * scale, 3, 6)
  # Cross-skgrepo containment: some private notes contain public ones,
  # and some contain foreign ones.
  pub_nodes  = [ n for n in NODES.values () if n.repo == "pub" and n is not pub_root ]
  priv_nodes = [ n for n in NODES.values () if n.repo == "priv" and n is not priv_root ]
  fred_nodes = [ n for n in NODES.values () if n.repo == "fred" and n is not fred_root ]
  ed_nodes   = [ n for n in NODES.values () if n.repo == "ed" and n is not ed_root ]
  for n in RNG.sample (priv_nodes, 40):
    n.contains . append (RNG.choice (pub_nodes) . pid)
  for n in RNG.sample (priv_nodes + pub_nodes, 20):
    n.contains . append (RNG.choice (fred_nodes + ed_nodes) . pid)
  # Committed forks: an owned note forking a foreign one contains its members.
  def fork_of (forkee, repo):
    clone = make (repo, title = forkee.title)
    clone.forks = [ forkee.pid ]
    clone.contains = list (forkee.contains)
    return clone
  forkees = [ n for n in RNG.sample (fred_nodes + ed_nodes, 30) if n.contains ]
  for forkee in forkees [:15]:
    clone = fork_of (forkee, RNG.choice (["pub", "priv"]))
    RNG.choice ([ n for n in NODES.values () if n.repo == clone.repo
                  and n is not clone ]) . contains . append (clone.pid)
  write_all (root)
  for name, path, _ in REPOS:
    d = os.path.join (root, path)
    git (d, "init", "-q")
    git (d, "add", ".")
    git (d, "commit", "-q", "-m", "Initial commit")
  committed = len (NODES)
  # The changes, in the worktrees only.
  changed = set ()
  big_desc = descendants (big.pid)
  for pid in RNG.sample (big_desc, 150):
    NODES [pid] . title = NODES [pid] . title + " (edited)"; changed . add (pid)
  for pid in RNG.sample (big_desc, 80):
    NODES [pid] . body = (NODES [pid] . body or "") + "\nan added line"
    changed . add (pid)
  parents = parent_of ()
  movable = [ p for p in big_desc if len (parents . get (p, [])) == 1 ]
  inner = [ p for p in big_desc if NODES [p] . contains ]
  for pid in RNG.sample (movable, 30):
    old = parents [pid] [0]
    new = RNG.choice (inner)
    if new == pid or new in descendants (pid) or pid not in NODES [old] . contains:
      continue
    NODES [old] . contains . remove (pid)
    NODES [new] . contains . append (pid)
    changed |= { old, new }
  deletable = [ p for p in big_desc if not NODES [p] . contains
                and len (parents . get (p, [])) == 1 and p not in changed ]
  deleted = []
  for pid in RNG.sample (deletable, 20):
    parent = parents [pid] [0]
    if pid in NODES [parent] . contains:
      NODES [parent] . contains . remove (pid)
      changed . add (parent)
    deleted . append (pid)
  if os.environ.get ("SKGDV_FORKS") == "1":
    foreign = fred_nodes + ed_nodes
    untouched = [ p for p in big_desc if p not in changed and p not in deleted ]
    for pid in RNG.sample (untouched, 30) [:15]:
      NODES [pid] . forks . append (RNG.choice (foreign) . pid); changed . add (pid)
    untouched = [ p for p in big_desc if p not in changed and p not in deleted ]
    for pid in RNG.sample (untouched, 15):
      NODES [pid] . contains . append (RNG.choice (foreign) . pid); changed . add (pid)
  # A new tree of a few hundred notes, under a public topic.
  topic = NODES [pub_root.contains [1]]
  budget = [250]
  new_tree = subtree ("pub", 4, 5, budget)
  while budget [0] > 0:
    new_tree.contains . append (subtree ("pub", 3, 5, budget) . pid)
  topic.contains . append (new_tree.pid); changed . add (topic.pid)
  # Edits spread over the rest of the owned notes.
  rest = [ n.pid for n in NODES.values () if owned (n.repo)
           and n.pid not in big_desc and n.pid not in changed
           and n.pid != new_tree.pid and n.pid not in descendants (new_tree.pid) ]
  for pid in RNG.sample (rest, 60):
    NODES [pid] . title = NODES [pid] . title + " (retitled)"; changed . add (pid)
  # New forks of foreign notes.
  for forkee in forkees [15:25]:
    clone = fork_of (forkee, "pub")
    host = NODES [RNG.choice (rest)]
    host.contains . append (clone.pid); changed |= { clone.pid, host.pid }
  # Foreign edits, which the diff view only counts.
  for n in RNG.sample (fred_nodes, 20):
    n.title = n.title + " (fred edited)"
  for pid in deleted:
    os.remove (os.path.join (repo_dir (root, NODES [pid] . repo), pid + ".skg"))
    del NODES [pid]
  write_all (root)
  with open (os.path.join (root, "skgconfig.toml"), "w") as f:
    f.write ('tantivy_folder = ".index.tantivy"\nport = %s\ntiming_log = true\n' % port)
    for name, path, foreign in REPOS:
      f.write ('\n[[repos]]\nname = "%s"\npath = "%s"\n' % (name, path))
      if foreign: f.write ("foreign = true\n")
  manifest = { "committed" : committed,
               "changed_owned_existing" : len (changed),
               "new_tree_size" : 1 + len (descendants (new_tree.pid)),
               "deleted" : len (deleted),
               "big" : big.pid, "new_tree" : new_tree.pid,
               "pub_root" : pub_root.pid, "priv_root" : priv_root.pid,
               "topics" : [ pid for pid in pub_root.contains + priv_root.contains
                            if pid in NODES ] }
  with open (os.path.join (root, "manifest.json"), "w") as f:
    json.dump (manifest, f, indent = 1)
  print (json.dumps (manifest))

main ()
