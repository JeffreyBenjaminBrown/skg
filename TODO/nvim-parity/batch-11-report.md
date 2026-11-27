# Batch 11 report: tests, docs, and tidying after the others

Each catalogued difference is named by the title of its catalog note
(Claude's fork of "client irregularities", 3631f3a5, port 1761).
Commits are named by the start of their subject.

## Left-overs the builders named

- **fork on a folder** (the Neovim wording batch 10 found): mended
  ("Neovim's fork on a folder says it cannot be forked"). Neovim now
  says "Only a node's occurrence can be forked; this headline's kind is
  folder", as Emacs does.
- **'..' in a skgrepo path** (batch 10's find, in config.lua): mended
  ("Neovim removes '..' from a skgrepo path"). Reproduced first:
  "DIR/a/../b" was listed as it is.
- **TODO cycling: one route wrapped** (the stale comment in
  todo_cycle_spec.lua): mended ("tests: the Neovim TODO-cycling spec
  names its body-line twin").
- **a trailing space after a redraw** (the view-opening half batch 3
  left): mended ("Neovim opens a view as a whole redraw draws one").
  Reproduced first: '** (skg folded forksFolder)' opened as
  '** (skg forksFolder) '. The opener now strips the text first and
  shares 'redraw_whole_view.fold_and_focus_by_atom_headlines' with the
  whole redraw, the twin of 'skg--fold-and-focus-by-atom-headlines'.
  The old atom functions of folds.lua ('add_folded_metadata',
  'fold_marked_headlines', 'remove_folded_metadata' and their
  predicates) and of focus.lua went with it.
- **logging is set and named differently** (perspective.lua's category,
  batch 1's find): mended ("Neovim's perspective handler says its error
  as Emacs's does"): it logs nothing, as Emacs's handler, and says
  "skg-cycle-perspective: ERR".
- **receipt choices cancel instead of resending**: not a difference
  (batch 6 found so; checked again: Escape is C-g, which sends nothing
  in Emacs either).
- **buffers named 'skg://'** (the buffers batch 2 left): mended ("Neovim
  names every skg buffer by Emacs's name"). The 'skg://messages/...'
  buffers, unknown node, fork confirmation, linkstack, skgrepo list,
  relationship kinds and metadata editor now take Emacs's names; a
  second metadata editor is numbered, as 'generate-new-buffer' numbers
  Emacs's. Left as they are, and recorded: 'skg://diff-view: NAME'
  (Emacs's 'diff-view: NAME' has no stars) and 'skg://git-diff/FILE'
  (Emacs has no such buffer; magit shows it).
- **the reader and printer differ on rare input** (its "'(leaves)'
  without a count" part, in change_facts.lua, which batch 6 left to
  batch 7 and batch 7 did not take): mended, checked against
  'skg--processed-leaves', whose cdr of a bare '(leaves)' is nil ("Neovim reads a bare '(leaves)' as naming no
  leaf").
- **a wrong answer closes the prompt** (the metadata editor's one-of
  arguments, which batches 5 and 6 each left to the other): not a
  difference any more: 'sexpr_cycling' passes 'require_match' to the
  picker, which says "[No match]" and asks again.
- Everything else a report left to another batch was taken by a later
  one: the handler errors (batches 3, 5), the cursor after a save
  (batch 3), view colours (batch 4), '~' and "not initialized" (batch
  10), the commit-message window (batch 7), the " Zippy" mark (batch 8).

## Near-duplicates merged

- 'messages.display_buffer' and 'save/confirmations.display_without_selecting':
  one 'display_buffer', which marks a window it makes; and one
  'messages.quit_window', in place of 'stage_and_commit.hide' and the
  fork confirmation's own close ("Neovim: one display-buffer and one
  quit-window"). The fork confirmation and the strandeds listing now
  show where Emacs's 'display-buffer' shows them (the 80-line rule,
  and another window when none can be split), as the message buffers
  already did.
- 'buffer.first_window_showing' and 'redraw_whole_view.window_showing':
  one, 'window_showing'.
- The two ways of stripping atoms: one (above).
- Five places that searched the buffer list for a name and made the
  buffer when absent: one 'buffer.get_buffer_create' ("Neovim: one
  get-buffer-create").
- nvim/ is 269 lines shorter than on main (20553 against 20822): 154
  added, 423 removed.

## Tests missing

- **narrowed save**: not built: Neovim has no narrowing (batch 9, a
  design question for Jeff). tests/integration/narrowed-save keeps its
  Emacs test alone.
- **zippy mode**: done by batch 8.
- **sexp search and overlays**: not applicable. Neovim has none of the
  functions test-skg-sexpr-search.el tests ('first-sexpr-on-line',
  'sexp-at-or-after-point', 'strip-heralds-from-sexp'; in Emacs only
  the magit goto uses them), and test-skg-overlays.el tests an Emacs
  overlay helper; Neovim clears extmark namespaces. A stale comment in
  sexpr_parse_spec.lua that claimed to mirror it now names
  test-skg-metadata.el.
- **view names and IDs**: batch 2 tested '<2>', the skgrepo in a
  clashing name and sparing an unrelated buffer. Added: the view ID
  survives its text being replaced, a rename by the user and skg's
  revert to the clean baseline, and a buffer made anew under a dead
  view's name has none (buffer_spec.lua). Emacs's cases of org-mode
  resetting its modes do not apply.
- **fork confirmation**: batch 3 tested the messages, the window, the clone's
  suggestion, approval after the source is gone and the retry. Added:
  the hoist retry with its exact PIDs, a clone already placed asks
  nothing, the confirmation records its source and declines on
  '<localleader>ck', '(view repoBoundary)' survives the placeholder's
  replacement, and approved forks without skgrepos send no fork-repos
  (save_spec.lua).
- **reload and the warning channel**: batch 1 tested the session kept, the modules,
  the commands and the missing-view retry. Added: a clobbered view key
  bound again by a reload, the skgrepo labels kept by a failed one,
  one server-warnings request per connection, a content view's and a
  rerender's errors and warnings shown together, the absent-reference
  cleanup's error.
- **folds and the save snapshot**: batch 3 tested the save leaving the buffer
  untouched, the redraw changing it once and a folded top headline;
  the folds_spec cases now go through the redraw and the save's
  snapshot, as Emacs's do. Added: the fork-dedup fold cases that apply
  (a folded member's placeholder ends in its cover and "...", the next
  headline on a line of its own); the others pin org's invisibility
  and one-line body folds, which Neovim does not have.
- **IDs, links and headings**: the nearest ID in a .skg file (batch 5) and
  dired (batch 8) were done. Added: a '.pdf' link and a '::search' link
  only visit the file; 'elisp:' and 'mailto:' links are refused, asking
  nothing; the owned skgrepos cycle and wrap on S-Right and S-Left; the
  skgrepo-change prompt starts from the current skgrepo; the empty-node
  text and view, with and without a title; a field set in the empty
  node's editor survives its apply; no owned skgrepo refuses. The last
  found a difference, mended ("Neovim refuses a skgrepo prompt when no
  skgrepo is owned"): Neovim said so and went on as after an Esc.
- **smaller gaps**: surveyed afresh, ERT test by ERT test, over every
  Emacs test file (the survey's scratch list was not to be had):
  of 748 ERT tests in the files compared, about
  40 had no Neovim twin where the behaviour exists in Neovim, and 53
  were only partly twinned; about 40 pin an Emacs-only mechanism (org's modes and
  invisibility, overlays, advice, 'commandp', the sexp-search helpers
  Neovim lacks). Every missing and partial one now has its Neovim
  spec, mirrored by name ("-- Mirrors ERT-NAME."), in the spec files
  of the code it tests. They found one difference (no owned skgrepo,
  above) and two that both clients share, not differences: the
  link-to-content command refuses a write-protected container with
  "Cannot replace this branch with a link: ...", the words of the
  opposite command, in Emacs and Neovim alike; and Neovim's link
  annotations scan the buffer again when the server's reply comes,
  where Emacs paints what its request found (the same marks unless
  the buffer changed meanwhile, and an edit repaints anyway).
- **Emacs lacks Neovim's own specs**: the log's tests now have Emacs
  twins (tests/elisp/test-skg-log.el); the reader and printer share a
  case file since batch 6; buffer naming is in
  test-skg-view-id-persistence.el. Left: Emacs has no tests of its
  key table as a table, nor of reading the port and the
  '[[repos]]'/'[[repo_sets]]' tables of a config; each would be a
  small ERT file, on the Emacs side.
- **twelve integration folders run nothing**: not done, a decision for
  Jeff, though a small one. The twelve folders are untracked and
  ignored, in the main checkout only (none is in Git), holding test
  data and logs from 2025-11 to 2026-10 of tests since renamed or
  removed (focus-and-folded-markers is now focus-and-folded-metadata,
  say). Deleting them is plainly right, but they lie outside my
  worktree, and my rules forbid an 'rm -rf' there. From the top of
  the main checkout:
  'cd tests/integration && rm -rf containerward-on-phantom
  experiment-repeated-detection focus-and-folded-markers fork-source
  git-diff-view-updates override-menu save-when-narrowed
  search-enrichment source-cycling sourceward-view-request
  view-magit-phantom view-magit-phantom-deleted-file'.
- **integration runs Emacs by default**: mended for the suite runner
  ("bash/integration-tests.sh runs each integration test once per
  client"), as 'bash/all-tests.sh' already did. A single 'run-test.sh'
  still runs Emacs unless 'SKG_TEST_CLIENT=nvim': running both from one
  script would run the second client against the data the first left,
  which some tests check afterwards. tests/USAGE.md says so.

## The docs

- **the deviations doc claims too much**: mended. Its header now says
  it lists every known difference, and that any other is a fault; it
  no longer says the clients differ only where Neovim cannot do what
  Emacs does. Every sentence was read against the code and the
  reports. Removed or corrected: the 'skg: ' lowercase remark (every
  such message now has Emacs's words), the list of buffers not yet
  named by the rule, the fork confirmation's "commit-time validation"
  (Emacs's buffer has no read-only text either), and a search's
  notices (a notification shows in the echo area, as Emacs's
  message does). Added: no narrowing of views, relative file links
  from the working folder, ':w' in the commit-message buffer, messages
  naming Neovim's commands and ':messages', a refusal after a prompt
  without "Error running timer:". nvim/README.org no longer calls the
  clients interchangeable.
- **setup names Emacs only**: mended: setup.org's "start the client"
  gives the Neovim setup too and points to the deviations, and
  "Now you can use it" to COMMANDS-nvim.org; the store rebuild and
  the import name their Neovim commands.
- **COMMANDS-nvim.org lacks some sections**: mended with batch 8's
  part: a section on the skg binary's own commands (the Org-roam
  import and the Obsidian export), which no client runs, pointing to
  COMMANDS.org for their arguments; the buffer names it gave are
  Emacs's now.

## Every difference that I believe still stands

From docs/nvim-client-deviations.org as I left it, one line each:

1. Emacs's 'C-c' chords are '<localleader>' and the same letters; C-x C-s is ':w'.
2. In the metadata editor and the commit-message buffer ':w' refuses (E382), where Emacs's C-x C-s offers to write a file.
3. No prefix argument: each 'C-u' form is a command with a key of its own.
4. Keys Neovim adds: ']i' / '[i', '^', '<Tab>' / '<S-Tab>'.
5. TODO cycling is 'cit' / 'ciT'; tags are not re-aligned; fold cycling has two states, not three.
6. The minibuffer linkstack keys are '<C-x>i' and kin; the shell-mode ones are a terminal buffer's '<localleader>oi' and kin.
7. No narrowing: a view is never narrowed (nor narrowed again after a save); folds alone hide part of a view or the linkstack.
8. Emacs's global keys are global '<localleader>' keys, which another plugin's buffer-local keys can shadow; magit's keys are neogit's buffers', dired's netrw's and oil's.
9. 'C-c C-o' is '<localleader><C-o>', and nvim-orgmode's open-at-point key in views and reports.
10. The skgrepo-change prompt's list key is '<C-x>?' for 'C-?'.
11. Zippy takes Neovim's printable keys; digits stay a count, '-' is unbound; ':', the leaders and Escape are spared; its cursor colour goes through 'guicursor' and is a module field.
12. A buffer locked during a save refuses edits with E21, not "skg: buffer locked -- save in progress".
13. The metadata editor's title group can be typed into (the edit is dropped at apply), where Emacs makes it read-only.
14. A closed fold shows a placeholder line; a folded body shows "..." on a line of its own.
15. A one-line body cannot be body-folded, and the body toggle leaves it shown, saying so.
16. Folds live on windows: a redraw sets one window's folds and cursor; a view redrawn while hidden gets the server's folds when next shown.
17. Views fold by skg's own foldexpr, not nvim-orgmode's.
18. The git jumps use neogit and a plain 'skg://git-diff/FILE' buffer, and say "neogit:" where Emacs says "magit:".
19. Heralds and readable IDs are concealed text and virtual text, not overlays; readable IDs re-annotate each Neogit buffer after its refresh.
20. A view's faces and 'wrap' are window options, set when the view enters a window.
21. The heralds' colon rule reads Neovim's 'charclass', which leaves out letter-like numbers such as 'Ⅻ'.
22. Server messages' Emacs chords and commands are rewritten only where Neovim has a twin.
23. Emacs's mode-line marks are not drawn unless the user's statusline calls 'mode_line.marks()'.
24. Buffers are 'skg://NAME' for Emacs's '*NAME*'; a diff-view buffer is 'skg://diff-view: NAME'.
25. Emacs's header line is the window's winbar.
26. Editing a second dirty view asks after the edit, and undoes it on no, where Emacs asks before.
27. The printer writes the empty list '()', not 'nil'.
28. The reader does not read "'x", '`x', ',x', '#...' or '[...]'.
29. View-without-metadata takes the visual selection, not the region.
30. After '<localleader>ic' or 'is' only '<localleader>' keys, or ':' and a name, are read.
31. Search's 'h' option opens COMMANDS-nvim.org.
32. Define offers the terms of COMMANDS-nvim.org besides COMMANDS.org's.
33. Escape plays C-g; "[No match]" shows in the prompt, not after the input; 'read-multiple-choice' is 'confirm'.
34. No 'M-x' aliases or completion predicates; the ':Skg*' commands are the names.
35. The log's settings are fields of 'skg.log', not variables.
36. Going to an open view selects a window of this tab page showing it, else uses this window; Emacs's 'pop-to-buffer' may split.
37. The rebuild's bell needs Neovim 0.12.
38. A command removed since startup stays defined after ':SkgReload'.
39. A relative 'file:' link in a view, or another buffer visiting no file, is followed from the working folder, not 'default-directory'.
40. Messages name Neovim's commands and ':messages' ("SkgSetRepo: ... See :messages").
41. A refusal after a prompt's answer shows as any refusal; Emacs's begins "Error running timer:".
42. A failed connection's message ends with libuv's name for the cause ("ECONNREFUSED"), not the error Emacs's network process raised.

## Suite

'bash/all-tests.sh' in the worktree, rebased onto main at c3b2d47f0
(all nine batches landed, and the flat-fork-view slices after them):
nextest 1481, Emacs 683, Neovim 946 specs, integration 91/91 (46
Emacs, 45 Neovim), doctests, team tools and generated docs all green.
This is the one run that vouches for all the batches together. The
AI reader suite failed in it on one check, "port 2511 is taken": my
own docs server held the port the suite takes beside its own. With
the docs server stopped, the AI reader suite alone passed. Nothing
failed that was another batch's.

## What a Neovim user notices at once

- The fork confirmation, the strandeds listing and the commit-message
  buffer open where message buffers open: below the view on a tall
  screen, beside it on a wide one, or in another window when none can
  be split.
- Buffers have Emacs's names: 'skg://SKG Save Warnings',
  'skg://skg-linkstack', 'skg://SKG Fork Confirmation', and so on.
- A view opened with an untitled folder headline has no trailing space
  on it.

## Lines touched in other batches' files

All of them, by design: this batch tidies after the others.
nvim/lua/skg: buffer, change_facts, config, focus, folds, goto_git,
linkstack, messages, perspective, picker (one name), redraw_whole_view,
relRepo_info (one name), rerender_all_views, save,
save/confirmations, sexpr_edit, single_root_content_view,
stage_and_commit, text_search, views, export_org,
import_md_and_org, investigate_unknown_node. Not keymaps.lua or
plugin/skg.lua. Specs and Neovim integration tests that named the old
buffer names; tests/integration/run-all-tests.sh; tests/USAGE.md;
nvim/README.org; the docs notes.

## What ran where

- Against a real server, headless Neovim: the whole integration
  suite (above), and before it, alone, the Neovim halves the renames
  and the window changes reach: focus-and-folded-metadata (whose debug
  step had called the removed 'folds.add_folded_metadata' and now
  prints the save's snapshot), fork, fork-repo, fork-chain, fork-owned,
  diff-view, valid_and_invalid_saves, import-md-and-org and
  mirrored-content.
- bash/integration-tests.sh's new client loop: on a scratch tree of
  dummy tests (emacs then nvim, the nvim pass only where a
  test-nvim.lua stands, the failure counted), not the real suite.
- Only unit-tested: every new spec (headless Neovim, a fake loopback
  server or direct calls), the window choices of display_buffer and
  quit_window, the no-owned-skgrepo refusal, the perspective handler's
  error. The Emacs log tests ran in Emacs batch with
  'load-prefer-newer'. Nothing was tried by a person.
- The surveys of the tests and the spec writing were done by
  subagents, each confined to named spec files; I read their reports
  and spot-checked their specs, and every new spec passes in the
  suite.
