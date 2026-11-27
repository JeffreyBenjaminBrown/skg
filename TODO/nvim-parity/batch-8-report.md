# Batch 8, new surfaces: report

Each difference is named by its catalog note's title (Claude's fork of
"client irregularities", 3631f3a5, port 1761). Files: keymaps.lua,
plugin/skg.lua, and two new modules, zippy.lua and dired_goto.lua.

## The differences

- zippy mode: mended (0db53b104). A new 'skg.zippy': '<localleader>z'
  (':SkgZippyMode') turns it on in every view, report and .skg file
  buffer, and in those opened later; there K runs what
  '<localleader>K' runs, read from the buffer's own key table as each
  key is typed, so a key added later is a zippy key; 'z'
  (':SkgZippyExit') leaves it everywhere; an unbound printable key says
  "Zippy: x is unbound here (z leaves zippy)", a sequence that begins
  none "dw is undefined"; a prefix waits with no timeout; Escape or
  Ctrl-C there runs nothing; Ctrl-O runs '<localleader><C-o>'.
  Nearest equivalents, in the deviations doc: the digits stay Neovim's
  count, which the command finds in 'v:count' (Emacs's prefix
  argument); '-' is unbound (no negative count); ':', the leader and
  the local leader stay Neovim's (M-x, C-x, C-c). An iteration in zippy
  reads its command's keys without the leader too ('icse'), as Emacs's
  reads zippy's. A reload leaves zippy first, as Emacs's unload does.
- tests missing: zippy mode: done (0db53b104): tests/nvim/zippy_spec.lua
  mirrors the eight cases of test-skg-zippy-mode.el, plus one for "is
  undefined"; one more in iterate_spec.lua and one in reload_spec.lua.
- a cursor colour per frame: nearest equivalent (0db53b104). Neovim has
  one cursor: zippy appends ',a:SkgZippyCursor' to 'guicursor' while
  the current window shows an skg buffer, so the shape and blinking
  stay; restores exactly what it found, takes a 'guicursor' something
  else set meanwhile as the one to restore, and redefines its group
  after a colorscheme. An empty 'guicursor' is left alone, as Emacs
  leaves a terminal frame alone. The colour is
  'require('skg.zippy').cursor_color' (default "green").
- no mode-line marks (the " Zippy" part batch 4 left): mended
  (0db53b104): 'skg.mode_line' shows " Zippy" in a buffer in zippy.
- going to a node from dired: nearest equivalent (21cab7ffe): a new
  'skg.dired_goto'; in netrw's and oil's listings '<localleader>gg'
  (':SkgDiredGoto') opens the node of the ID.skg file on the line,
  wherever the cursor is on it (netrw's word, oil's entry), else says
  "Not a .skg file"; '<localleader>GG' also closes the listing. The
  dired part of "IDs, links and headings" (tests missing) is
  tests/nvim/dired_goto_spec.lua.
- no global keys: mended (21cab7ffe), as global '<localleader>' keys
  (ff, fi, fl, fd, gi, vl), which another plugin's buffer-local keys
  can shadow (in the deviations doc). '<localleader>fd' left the .skg
  file table, which Emacs's skg-file-minor-mode-map does not hold
  either; the global key gives it there.
- no keys in the git buffers: mended (21cab7ffe): gg, GG, in, ip in
  every buffer whose filetype begins 'Neogit'.
- no 'C-c C-o' twin: mended (e10fb9993, ebcdb8da2): '<localleader><C-o>'
  in views and reports, and there nvim-orgmode's open-at-point key
  ('<leader>oo' by default) runs Goto too, as C-c C-o shadows org's.
  Goto follows id:, file: and web links only (e877d5718, batch 5).
  Messages still name '<localleader>gg', as Emacs's name C-c g RET.
- no list key in the skgrepo prompt: nearest equivalent (35d0bfba3):
  '<C-x>?' in the skgrepo-change prompt shows the list while the prompt
  waits, and the prompt says so in Emacs's words; C-? itself is not
  taken (few terminals deliver it; many send it for Backspace).
- no command to open a typed ID: mended (556ef56f1):
  ':SkgRequestSingleRootContentViewFromId' asks "Node ID: "; Esc
  sends nothing.
- no commands to send or cancel a commit message: batch 7's (landed).
- no outward key for home-skgrepo moves: batch 7's (landed).
- iterate passes no prefix argument: not a difference, as batch 6 found:
  each prefix form is a command with a key of its own, which the
  iteration (and zippy) runs.
- reload misses new commands and keys: batch 1 mended it; the new
  commands and keys here come with it (reload reruns plugin/skg.lua).
- COMMANDS-nvim.org lacks some sections: the zippy, dired-keys and
  single-root-command parts mended (e40079326);
  ':SkgViewNewEmpty' no longer described as asking a skgrepo
  (c85594005, its description in keymaps.lua). The org-roam import and
  Obsidian export sections are not this batch's.

## Suites

'bash/all-tests.sh' green in the worktree (rebased on main at
56d86a9fd): nextest 1480, Emacs 671, Neovim specs all passing,
integration 91/91, generated docs, AI reader, team tools, doctests.
After the last rebase onto 8ab1df061 (batch 10, Emacs only and docs),
the docs check and the Neovim specs (860) again green.

## What a Neovim user notices at once

- '<localleader>ff', 'fi', 'fl', 'fd', 'gi' and 'vl' work in every
  buffer.
- '<localleader>z' turns on zippy; while it is on, the letter keys of
  Neovim (motions, operators, 'i', '/') are zippy's in skg buffers:
  move with the arrows and control keys, ':' works, 'z' leaves.
- In views and reports, nvim-orgmode's '<leader>oo' runs skg's Goto.
- netrw, oil and neogit buffers get '<localleader>gg' and 'GG'.

## Lines touched in other batches' files

- nvim/lua/skg/iterate.lua (batch 6): 'read_command_name' accepts keys
  without the leader in zippy (six lines).
- nvim/lua/skg/reload.lua (batch 1): leaves zippy before unloading
  (five lines).
- nvim/lua/skg/mode_line.lua (batch 4): the " Zippy" lighter (one row).
- nvim/lua/skg/picker.lua (batch 5): the list key of the skgrepo-change
  prompt.
- nvim/lua/skg/single_root_content_view.lua (batch 1): the prompting
  function behind the typed-ID command.
- nvim/README.org: the two new modules.
- Specs of other batches: define_spec.lua (fd's tables),
  iterate_spec.lua and reload_spec.lua (one case each),
  view_repo_list_spec.lua and single_root_content_view_spec.lua (one
  case each).

## Run against a server, and only unit-tested

Against a real server, headless (a throwaway copy of the
content-view-and-save Neovim test, not committed): the typed-ID
command opened a view; zippy came on with '<localleader>z', 'vh'
toggled heralds, Ctrl-O ran Goto (the server answered "Already
viewing this node"), 'z' left it; '<localleader>gg' on 1.skg in a netrw
listing visited the node. Only unit-tested: the cursor colour (no UI
in headless Neovim), oil (not installed; a stub module), neogit's keys
(a buffer given a Neogit filetype), nvim-orgmode's open-at-point
route, the global keys, the repo list key during a real 'input()'.
None was tried by a person.
