# Batch 10 report: the Emacs side

Branch nvp10. Each difference is named by the title of its catalog
note. Here Emacs changed and Neovim did not.

## What Jeff would notice in Emacs

- **New views, searches and diff views open folded where the server
  says.** A folder the server draws folded is folded when the buffer
  opens, and point starts on a 'focused' headline, if there is one.
  Before, those atoms stayed in the text and took effect only at the
  first save. A search hit now opens collapsed, its containers and
  forks folders hidden. With 'org-startup-folded' set to t, as in
  Jeff's config (per tests/integration/root-folded-save), org's
  overview already folds all that, so he may see no change on screen.
  His first save of a fresh view should now be patched by the redraw
  delta rather than redrawn whole, so it should be quicker. I did not
  measure this.
- **Broken links in a search buffer are underlined**, as in every
  other view, without C-c v L first.
- **TODO cycling from a body line** (C-c C-t, S-left/right) now writes
  'TODO' after the headline's metadata. Before, it went before the
  metadata, which then became part of the title.
- **C-c C-c in the metadata editor after closing its source view** now
  refuses: "The buffer this metadata came from is no longer open". The
  edit buffer and its edits are kept. Before, the edit buffer was
  killed and the edits were lost.
- **C-c m f on a folder** (or on any headline that is not a node's
  occurrence) refuses: "Only a node's occurrence can be forked; this
  headline's kind is folder". Before, it wrote a fork request and
  saved.
- **Any request before skg-client-init** says "skg: not initialized;
  run (skg-client-init "<skgconfig.toml>")". Before, it was a
  connection error ending "Wrong type argument: stringp, nil".
- Two he will probably never meet. With no owned skgrepo, the
  owned-repo prompt refuses: "No owned skg repos found". And a repo
  path beginning '~' is listed (C-? in a skgrepo prompt) where the
  server keeps it, not under the home folder.
- No key moved. The keymap change only moves where a progn closes; the
  bindings were checked before and after.

## The differences

- **a new view's fold atoms act at once**: mended (d31587110). Jeff's
  own TODO/problems.org called this a defect ("An opened view keeps the
  server's fold atoms as text"); that entry is removed. The search
  buffer had the same fault and is mended too. The opener inserts the
  stripped text, enters the modes, folds by the atoms and goes to the
  focused headline, as a whole redraw does
  ('skg-insert-acting-on-fold-and-focus-atoms'). It calls no
  'org-fold-show-all', so whatever 'org-startup-folded' folds stays
  folded. That is Emacs's known deviation (tests/integration/root-folded-save/test-nvim.lua).
- **search buffers: link marks on**: mended (881eccca0).
  'skg-link-annotations.el' says every view has them, and C-c v L
  turned them on in a search buffer anyway, so leaving them off looked
  like an oversight, not a choice.
- **TODO cycling: one route wrapped** (the Emacs half, the body-line
  fault): mended (803f9975c). The deviations doc said Emacs corrupts
  the metadata here. That sentence is corrected (0f6940d47).
- **applying after the source is gone**: mended (b0cc273e8), with
  Neovim's words.
- **fork on a folder**: mended (0d6fc16bb). The wording differs from
  Neovim's. Emacs says "Only a node's occurrence can be forked; ...".
  Neovim's fork goes through 'request_view_and_save', so it says "...
  can show a folder; ...", which is wrong for a fork. The Neovim fix is
  one argument in nvim/lua/skg/views.lua (batch 6's file), which I did
  not touch.
- **no owned skgrepos**: mended (7fbc70dae), with Neovim's words, in
  'skg--prompt-for-owned-repo', which every caller (set-repo on a bare
  headline, import) goes through.
- **connection messages are worded differently** (its "not
  initialized" part): mended (4787cd307). The wording is Neovim's,
  with Emacs's way to initialize in place of ':SkgInit'. Emacs has no
  interactive init command; 'skg-client-init' is called from init.el.
- **'~' in a skgrepo path**: mended (2732b9142). I checked that the
  server joins '~/x' to the config's folder: a scratch server made a
  folder named '~' there and listed the path as "~/x". Neovim already
  does the same.

Also, from the builders' reports:
- dead code 'skg-replace-linkstack-from-buffer': removed (42e713cdd).
  Its three tests covered parser cases (an empty stack, extra spaces,
  no final newline) that no other test covered, so those cases now
  test 'skg-validate-linkstack-buffer' directly.
- the misleading progn in 'skg-content-view-mode-map': fixed (3c09989c2).
- the typo "Othewrise": fixed (526d95296).

None was left for Jeff to choose. Each mended item was a fault: lost
edits, corrupted metadata, a missing refusal, an accidental error, a
path the server does not use, or a defect Jeff had already logged
(fold atoms). For link marks in search, Emacs's own module said they
were on.

Not covered: batch 8 had not landed when I finished. Batches 5 and 7
landed while I worked. Batch 5's only Emacs item is "no owned
skgrepos", which is mended above. Batch 7 names no Emacs fault.

## Found, not mine to change

- tests/nvim/todo_cycle_spec.lua, line 6: its comment still says
  Emacs is wrong from a body line.
- Neovim does not resolve '..' in a skgrepo path. Its repo list shows
  "DIR/a/../b" where the server and Emacs show "DIR/b". This is
  'config.repo_paths_from_toml' in batch 1's file.
- Neovim's fork refusal wording (above).

## Suite

'bash/all-tests.sh' green in the worktree: nextest 1480, Emacs 677
(nine tests added, three removed with the dead code), Neovim 785
specs, integration 91/91.

## What ran where

- Run in batch Emacs (with 'load-prefer-newer') against a real
  scratch server on port 2500:
  - a search and a single-root view, with 'org-startup-folded' nil and
    t, checking the text, the folds, point and the baseline, before
    and after the mend;
  - the broken-link underline in a search buffer;
  - the not-initialized message.
- The Emacs integration tests touched by the fold change, each run
  alone, all passed: search-buffer (updated: the folder is now hidden
  and its atom gone), focus-and-folded-metadata, fold-preservation,
  body-fold-preservation, root-folded-save, mirrored-content,
  forks-meet, valid_and_invalid_saves, diff-view, diff-view-motions,
  content-view-and-save and link-annotations.
- Only unit-tested, though each fault was first reproduced in batch
  Emacs: TODO from a body line, apply after the source is gone
  (reproduced as "Attempt to display deleted buffer", with the edit
  buffer killed), fork on a folder, '(nodeRepo ##)' with no owned
  repo, and the '~' path. Each has an ERT test that fails without its
  mend.
- Neovim, headless: the todo_cycle spec (body line), fork on a folder
  (refuses, buffer unchanged), and 'repo_paths_from_toml' on a '~'
  path. No Neovim file changed.
