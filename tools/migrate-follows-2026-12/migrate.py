#!/usr/bin/env python3
"""One-time: rewrite the '.skg' files of the skgrepos named on the
command line from the keys of before December 2026 to those after:
'follows' (the fields a note echoes) becomes 'echoes', and then 'forks'
becomes 'follows'. Only top-level keys change, a whole line each; no
other byte of a file changes. A section whose 'follows' lists only
'title' and 'body' is also of before (its 'forks' stood in another
section). A file holding 'echoes' already, or 'forks' and a 'follows'
listing IDs, mixes the formats: it is left alone and reported. See
README.org.

Usage: migrate.py [--dry-run] SKGREPO...
"""
import os, sys

def top_level_list (lines, key):
  """The items of top-level KEY's list in LINES, or None."""
  for i, line in enumerate (lines):
    if line == key + ':' or line . startswith (key + ': '):
      items = []
      for item in lines [ i + 1 : ]:
        if item . startswith ('- '): items . append (item [2:] . strip () . strip ('"\''))
        else: break
      return items
  return None

def migrated (text):
  """TEXT with its top-level keys renamed, or None when it needs no
  change. Raises ValueError for a file that mixes the two formats.
  A file is of before December 2026 if it holds 'forks', or if its
  'follows' lists only 'title' and 'body' (a section that echoed,
  whose 'forks' stood in another skgrepo's section)."""
  lines = text . split ('\n')
  keys = { line . split (':') [0] for line in lines
           if line and not line [0] . isspace () and ':' in line and not line . startswith ('- ') }
  follows = top_level_list (lines, 'follows')
  old_follows = bool (follows) and all ( item in ('title', 'body') for item in follows )
  if 'forks' not in keys and not old_follows:
    return None
  if 'echoes' in keys:
    raise ValueError ("holds both the keys of before December 2026 and 'echoes', of after")
  if 'follows' in keys and not old_follows:
    raise ValueError ("holds 'forks' and a 'follows' listing IDs")
  out = []
  for line in lines:
    if line . startswith ('follows:'):
      out . append ('echoes:' + line [ len ('follows:') : ])
    elif line . startswith ('forks:'):
      out . append ('follows:' + line [ len ('forks:') : ])
    else:
      out . append (line)
  return '\n' . join (out)

def main (argv):
  dry_run = '--dry-run' in argv
  skgrepos = [ a for a in argv if a != '--dry-run' ]
  if not skgrepos:
    print (__doc__); return 2
  changed, refused = 0, 0
  for skgrepo in skgrepos:
    for folder, dirs, files in os . walk (skgrepo):
      dirs [:] = [ d for d in dirs if d != '.git' ]
      for name in files:
        if not name . endswith ('.skg'): continue
        path = os . path . join (folder, name)
        with open (path, encoding = 'utf-8') as f: text = f . read ()
        try: new = migrated (text)
        except ValueError as e:
          refused += 1; print (f"left alone: {path}: {e}"); continue
        if new is None: continue
        changed += 1
        if not dry_run:
          with open (path, 'w', encoding = 'utf-8') as f: f . write (new)
  print (f"{'would change' if dry_run else 'changed'} {changed} file(s); left {refused} alone")
  if not dry_run and changed:
    for skgrepo in skgrepos:
      if os . path . isdir ( os . path . join (skgrepo, '.git') ):
        print (f"  git -C {skgrepo} commit -am 'Migrate to follows'")
  return 1 if refused else 0

if __name__ == '__main__':
  sys . exit ( main ( sys . argv [ 1 : ] ))
