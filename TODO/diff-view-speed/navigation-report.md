# The diff view's motions between changes: Jeff's report of 2026-11-28

Jeff's report: "C-c r n u should jump from above to the last line, but it
goes past it." The last line was a new empty fork of his (C-c m e),
`(diff (node added) (rel added) (leaves 3 node rel))`, standing ☮ in its
original's forks folder with `(birth (forks out 2))`.

## Cause

The plain motions (C-c r n c/u/p, C-c r p c/u/p) skip a ☮ occurrence that
mentions a relationship its own file records: a member of an "(other
files)" folder (containers, mentioners, hiders), or a forker born only of
forking its forks folder's viewparent. They have done so since
2026-11-14 (e1596fbe0) and 2026-11-16 (2bfefa916), so Jeff's build had
it. The redraw after an empty fork kept the buffer's roots, so the new
fork stood only as that mention, which only the capitals (C-c r n U and
its like) reached, though C-c r c held it back as unprocessed.

## Settled rule

- The plain motions skip such a mention by what it is, whatever else the
  buffer holds. The capitals visit every headline with change facts.
- Every redraw of an unrestricted buffer of the diff view draws each
  changed note the commit counts as exactly one occurrence of its own
  (the roots change: 07e4c2788, f99fdbea7, b8bede013, 747d0c566); a new
  empty fork becomes the last root at once. So the plain motions reach
  every change there.
- Under a skgrepo restriction a redraw does not extend (C-c r u is
  refused there), so a changed note can stand only as a mention. The
  plain motions skip it there too; the capitals reach it, and so do the
  plain motions once the restriction is lifted (C-c v l).

## The contains and forks facts (code on main, tested on a scratch server)

| Where the headline stands | Whose relationship | Plain motions | Capitals | A mark there |
|---|---|---|---|---|
| Child y under x (content) | x's (x contains y) | visit, ☮ or not | visit | accepted; rel marks x's contains change |
| ☮ container c in x's containers folder | c's (c contains x) | skip | visit | accepted; rel marks c's change, node the rest of c's file |
| ☮ mentioner or hider in x's folder | the member's | skip | visit | accepted, as above |
| ☮ member of x's hidden folder | x's | visit | visit | accepted |
| ☮ forkee in x's forks folder, `(birth (forks in 2))`, Jeff's "bF" | x's (x forks it) | visit | visit | accepted; rel marks x's forks change |
| ☮ forker in x's forks folder, `(birth (forks out 2))` only, Jeff's "Fb" | the forker's | skip | visit | accepted; node and rel together mark the forker's whole file |
| Mutual fork partner (both births) | both | visit | visit | rel marks both sides |
| Ghost, restricted member, or member made editable (C-c s e) in any folder | - | visit | visit | accepted |

- The rule is the same for contains and forks: a ☮ mention of a
  relationship the member's own file records is skipped. For contains
  the folder kind fixes the direction; the forks folder holds both
  directions, so the member's birth fact decides.
- Marks work by change, so marking a relationship from either end marks
  the same change. Every gesture works on write-protected occurrences.
  On a member in a folder, node and rel together name that member's
  whole file: C-c m b p on a ☮ "Fb" forker marked its fork and its
  unrelated new child too.
- For the commit ("N of M changed nodes are processed") each
  relationship change counts only on the node whose file records it (the
  forker, the container). A node is processed when every change it
  records is marked.

## Commits

First mend, since replaced: 302f4cd0d, bcffbb98b, cedd4ec62, a73b5350d,
1987416f2 (the plain motions visited a mention whose node stood editable
nowhere in the buffer). The integration test's walk (phase 1) and the
zippy tests stay.

Settled rule, on the roots change:

- Clients (Emacs and Neovim): the plain motions skip a ☮ mention by what
  it is; the tests of Jeff's buffer and of the walk over every kind of
  change draw each changed note once as its own occurrence.
- Clients' tests: under a skgrepo restriction a mention alone is reached
  by the capitals.
- docs (two commits): the rule, the redraw that roots every changed note,
  and the restriction caveat, in COMMANDS.org, COMMANDS-nvim.org and
  diff-view.org.
- The integration test's empty-fork phase is the roots change's phase 7
  (the fork is the last root, editable, visited; its mention skipped).

## For Jeff

Reload Emacs (`M-x load-file elisp/skg-reload.el`, then `M-x
skg-reload`) for the client rule, and rebuild and restart the server for
the roots change. Until then, C-c r n U reaches a change that stands
only as a mention, and C-c r u gives such a change a root.
