#!/usr/bin/env python3
"""Usage: python3 -I fastest-runs.py RESULT_FILE...

Of the timing rows the harness wrote to each RESULT_FILE, print for
each step the least value of each column over the runs, each column
on its own, in the order of the first file: on a shared machine a
run's numbers grow with the load, and the least is the least
disturbed.
"""

import sys

def rows (path):
  for line in open (path):
    cells = [ c . strip () for c in line . strip () . strip ('|') . split ('|') ]
    if line . startswith ('| ') and cells [0] != 'step':
      yield cells

def main ():
  order, least, header = [], {}, None
  for path in sys.argv [1:]:
    for line in open (path):
      if line . startswith ('| step'): header = line . rstrip ()
    for cells in rows (path):
      step = cells [0]
      if step not in least:
        order . append (step); least [step] = cells
      else:
        least [step] = [ least [step] [0] ] + [
          str (min (int (a), int (b))) if a . isdigit () and b . isdigit () else a
          for a, b in zip (least [step] [1:], cells [1:]) ]
  print (header)
  for step in order:
    print ('| ' + ' | ' . join (least [step]) + ' |')

main ()
