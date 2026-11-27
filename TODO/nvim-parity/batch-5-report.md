# Batch 5 report: search, going places, prompts

Builder of batch 5, 2026-11-27. Commits are named by their short hash
on branch nvp5 as rebased onto main before landing; the titles below are
the catalog notes' titles.

## Per difference

### search and going places
- empty search terms send nothing — mended (f2f00055f): ':SkgSearch',
  ':SkgSearchInteractive' and ':SkgSearchMakeLink' send empty terms (the
  server answers "No matches found."); Esc at their prompts sends nothing.
- a search with no hits drops its notices — mended (f2f00055f): a
  'search-results' without content opens no buffer and still shows its
  warnings and notices. (The server answers a search with no hits with
  the content "No matches found.", so this path is only reached by an
  answer without content.)
- a search hook's error is swallowed — mended (f2f00055f): no pcall.
- a bare ID in a .skg file counts only under the cursor — mended
  (b7085f372): 'nearest_uuid_on_line_by_proximity', and "Point sits
  between IDs; move onto (or nearer to) one."
- id-prev stops at the link it is in — mended (b7085f372). Confirmed in
  Emacs first: its backward search from point-1 finds only a link ending
  there.
- file links followed anywhere, from the cwd — mended (b7085f372): only
  in Org buffers; a relative path from the folder of the file the buffer
  visits (the cwd for a buffer visiting none, the nearest Neovim has to a
  view's 'default-directory'); 'a.skg-x' and 'a.skg_x' name a.skg, as
  Org's word boundary has it (checked: '-' and '_' are symbol
  constituents in org-mode).
- goto-viewnode-id on nothing is silent — mended (b7085f372): an empty ID
  says "No headline here carries viewnode ID "; Esc says nothing.
- the close-this gotos ask differently — mended (b7085f372): asks only
  about a modified view or file, as 'yes-or-no-p'; goto-by-id reads the
  ID first; Esc does nothing; "Kept NAME" names a file by its name alone.
- search-make-link: Enter also picks — mended (f2f00055f): only
  '<localleader>cc'; the hint says so.
- define reads the Neovim command list — nearest equivalent (b2aa6b4c9):
  it offers the terms of COMMANDS.org, as Emacs's does, and those of
  COMMANDS-nvim.org too (server messages name Emacs keys); the no-match
  message is Emacs's; a wrong pick among several asks again. Recorded in
  docs/nvim-client-deviations.org.
- the search help option — nearest equivalent (f2f00055f): opens
  COMMANDS-nvim.org, Neovim's twin of COMMANDS.org, now searched from its
  top. Recorded in the deviations doc.
- the git jumps use neogit — inherent, recorded, not built (the
  deviations doc, "The git jumps", says neogit and the plain buffer).
- the git jumps say different things — mended (8583a8eda): sections from
  'git status' (an untracked file is a section, without hunks); Emacs's
  messages, said at once, "neogit:" where Emacs says "magit:"; the parent
  jump shows the first section and counts the ID in its hunks only; a
  folder parent "has no node metadata"; a path beginning "File " is a
  path.
- the absent-reference result is a notice — mended by batch 2
  (c80110b3c), in its own file; nothing left here.
- investigating no ID is a warning — mended (58549a363): refused "No ID
  to investigate"; Esc at the prompt does nothing.
- import with no folder or repo is silent — mended (c1849b19e): an empty
  folder is sent; Esc at the folder or skgrepo prompt sends nothing. With
  no owned skgrepo Neovim still says "No owned skg repos found": the
  catalog's "no owned skgrepos" finds Emacs in the wrong there (for the
  Emacs batch).
- handler errors reach the dispatcher (investigate-unknown-node and
  export-to-org, named for this batch) — mended (58549a363): each says
  "skg: NAME handler error: ERR"; the skgrepo-restriction handlers say
  "skg-list-repo-sets: ERR" and the like, as Emacs's do.

### prompts and questions
- Esc at a prompt goes on — mended where this batch's files ask: the
  search options and threshold (f2f00055f), export's folder (58549a363),
  import's host root (c1849b19e), with 'picker.read_string'. Receipt and
  merge are batch 6's (done on its branch); replace-link
  (modify_graph.lua) is batch 6's; the clone-skgrepo prompt was batch 3's
  (Esc leaves the confirmation open).
- an empty threshold abandons the search — mended (f2f00055f): asks
  again; Esc abandons. Its deviation note is removed.
- Esc at the fork question declines it — mended by batch 3 (2bfd62018);
  the question is now 'yes_or_no' (1b15f1a71), Esc still deciding
  nothing.
- yes-or-no questions are dialogs — mended (1b15f1a71, and in this
  batch's files f2f00055f, b7085f372, 58549a363, c1849b19e):
  'picker.yes_or_no' wants "yes" or "no" typed and asks again
  ("Please answer yes or no."), 'picker.y_or_n' reads one key, as Emacs's
  do; the fork, hoist, text release, dirty view, recovery overwrite,
  absent-reference, linkstack, restriction switch, close-this, import and
  wide-unmark questions are typed; overPrivateText and each stranded
  relationship take one key; "y" at the wide unmark now asks again. The
  restriction switch asks in headless runs too, as Emacs does (its
  integration test answers as Emacs's does). Nearest equivalent: the
  delete-from and strandeds choices (Emacs's 'read-multiple-choice')
  stay Neovim's 'confirm', which reads the same one key; recorded.
  After batch 6 landed, modify_graph.lua's link-title-into-link
  question ('y-or-n-p' in Emacs) takes one key too (031bee04a).
- a wrong answer closes the prompt — mended in the picker (156ff6c9d):
  a prompt that needs a match says "[No match]" and asks again, keeping
  the answer, and completes an answer that begins exactly one choice;
  the skgrepo pickers, define and, after batch 6 landed, fork-empty's
  skgrepo prompt (031bee04a) use it. The metadata editor's one-of
  arguments (sexpr_cycling.lua) and the relRepo role menu
  (relRepo_info.lua) are batch 6's, mended there.
- default prompts start filled in — mended: the restriction prompt
  (156ff6c9d, 'opts.default' apart from 'initial_input'), the clone
  skgrepo (1ba5fe4ac). Fork-empty's was mended by batch 6 (faad7f71d);
  it now passes 'default' and 'require_match' to the picker
  (031bee04a).
- receipt choices cancel instead of resending — not touched: receipt.lua
  is batch 6's.

## Suites
'bash/all-tests.sh' green in the worktree, on main at 07ee54c44
(batches 1, 2, 3 landed): nextest 1480, Emacs 662, Neovim 783 specs,
integration 91/91 (45 Neovim). If main moved before landing, see the
landing note in the final commit.

## What a Neovim user notices at once
- Yes/no questions are typed ("yes"/"no", Enter), as in Emacs, not
  dialogs; y/n questions take one key; Esc at any prompt cancels.
- Enter in a make-link search buffer moves down a line; only
  '<localleader>cc' picks.
- A wrong skgrepo name keeps the prompt open with "[No match]".
- The restriction prompt starts empty; Enter takes "no restriction".
- ':SkgGotoInGit' says which section lists the file at once.

## Lines touched in other batches' files
- picker.lua's new prompts used, one call each, in: buffer.lua,
  recovery.lua, delete_references_to_absent_node.lua (batch 2);
  save/confirmations.lua (batch 3: the fork, hoist, text-release and
  per-stranded questions, and the clone prompt's default);
  length_prefix.lua (batch 1: the overPrivateText question);
  processed.lua (batch 7: the wide-unmark question's wording and
  prompt); linkstack.lua (its discard question).
- Specs of those: buffer, save, recovery, delete_references,
  perspective, readable_ids, linkstack, processed, keymaps (the
  restriction refusal's wording), config, stream_consumers; the
  integration tests link-annotations (answers the switch's question)
  and import-md-and-org.
- modify_graph.lua and fork_empty.lua (batch 6), with
  command_families_spec and fork_empty_spec, after batch 6 landed.

## Run against a real server, and only unit-tested
- Headless Neovim against a scratch server: an empty search (buffer "No
  matches found."), make-link's keys (no <CR>), investigate's refusal,
  goto-by-id, id-prev from inside a link, goto-viewnode-id on an empty
  ID.
- Integration, Neovim, real server: view-magit, view-magit-ghost-deleted-
  file and view-magit-removed-member now run the jumps themselves,
  neogit included (the cursor lands on "modified x.skg", on "deleted
  b.skg", and on b's deletion line '-- b', as Emacs's do);
  import-md-and-org; link-annotations; and the whole integration suite.
- Only unit-tested: the prompt helpers' key handling (getcharstr and
  input are faked), Esc paths, the .skg-file nearest ID, file links.
