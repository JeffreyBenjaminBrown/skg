# Batch 1 report: reload, connection, init

Landed on main as `99ea2eba0..15981205b` (fast-forward, not pushed).
Each difference is named by the title of its catalog note.

## The differences

- **reload forgets the session**: mended (e9c901774). ':SkgReload' carries
  the port, the config path, the linkstack and the herald tables across a
  reload, even a failed one. It never unloads 'skg.log', so the log
  settings survive.
- **ending the connection cleans up nothing**: mended (5f941cfc5).
  ':SkgConnectionEnd', a switch to another port, and a reload run the
  sentinel: locked buffers unlock, the stream ends, the handlers go.
- **reload misses new commands and keys**: mended (e9c901774). Reload runs
  plugin/skg.lua again and binds the keys of open views and .skg files
  again. The catalog's batch 8 also names "reload of commands".
- **load errors show late, disguised**: mended (e9c901774). Reload loads
  every module, so a broken one fails at once with its own error. A
  command whose module cannot load shows that error, not "is not
  available yet".
- **a failed connect leaves a handler waiting**: mended (4bcd4eb16,
  066bbfdc9, 07483a06c). Verify, rebuild, strip, the herald-rule fetch
  and single-root views connect before they register.
- **a refused init still changes the config**: mended (87e88e0ed).
- **init says less, and fetches rules late**: mended (87e88e0ed). Init
  clears the rule table, waits for the new one, and says "skg ready on
  port N -- K herald rules loaded." or that it came back empty.
- **a rule table without labels installs no rules**: mended (066bbfdc9).
  Rules before labels; a table whose head is not 'skg' is refused.
- **connecting times out after three seconds**: mended (5f941cfc5). The
  connect waits as long as the system's does; Ctrl-C quits.
- **a missing view is not closed and retried**: mended (07483a06c).
- **switching to an open view takes this window**: nearest equivalent
  (07483a06c). Selects a window of this tab page showing the view, else
  uses the current window; Emacs's 'pop-to-buffer' may split instead.
  Recorded in docs/nvim-client-deviations.org.
- **'~' in a skgrepo path**: Emacs is wrong; for the Emacs batch.
- **logging is set and named differently**: mended (5e7ad37ee) for the
  "file:nil" caller and the categories in this batch's files ('heralds',
  'tcp' dropped). Settings stay fields of 'skg.log': nearest equivalent,
  recorded in the deviations doc. 'perspective.lua' still logs a category
  Emacs never writes; it is in no batch.
- **connection messages are worded differently**: a missing config now
  says "Opening input file: ..." (87e88e0ed); the rebuild's answer is an
  ordinary message after a bell (4bcd4eb16; the bell needs Neovim 0.12,
  recorded in the deviations doc). Busy server: not a difference
  ('vim.notify' is Neovim's echo area). Not initialized: Emacs is wrong
  (a connect error ending "Wrong type argument: stringp, nil"); Neovim's
  "skg: not initialized; run :SkgInit" stays; for the Emacs batch.
- **refusals begin 'skg: '**: mended in this batch's files but "not
  initialized" (Emacs is wrong there). The rest lie in every batch's own
  messages.
- **server messages name Neovim's keys**: not a difference; the brief asks
  for Neovim's key names.
- **handler errors reach the dispatcher**: mended (56ba4a830) for the five
  named: server-warnings, repo-files-reloaded, stage-and-commit and
  extend-diff-view say "skg: NAME handler error: ...", and the save's
  text-release confirmation tells its failure. Three more Emacs handlers
  do the same and are left to their batches: investigate-unknown-node and
  export-to-org (batch 5), rerender-done (batch 3).
- **errors show Lua file paths**: mended in length_prefix.lua (56ba4a830,
  5f941cfc5); a malformed header is one red line. The heralds.lua part
  is batch 4's.
- **reload and the warning channel** (tests missing): done; Neovim specs
  for reload keeping the session, loading every module, commands and
  keys, and the missing-view retry.

## Lines touched in other batches' files

- keymaps.lua (batch 8): the error branch of 'invoke', 2 lines.
- plugin/skg.lua (batch 8): an autocmd group, so running it twice adds no
  duplicates.
- buffer.lua (batch 2): 'send_close_view_id' split out of 'send_close_view'.
- One-line wrappers ('length_prefix.handler_telling_its_error') in
  server_warnings.lua (batch 2), repo_files_reloaded.lua (batch 3),
  stage_and_commit.lua and extend_diff_view.lua (batch 7).
- save/confirmations.lua (batch 3): the text-release handler catches its
  own error.

## Left for the Emacs batch

- '~' in a skgrepo path: Emacs expands it; the server and Neovim do not.
- Not initialized: Emacs's request without 'skg-client-init' fails with a
  connect error ending "Wrong type argument: stringp, nil".

## Suite and runs

'bash/all-tests.sh' green in the worktree: nextest 1480, Emacs 662, Neovim
694 specs, integration 91/91. A headless Neovim against a real server ran
':SkgInit', a view, a redirect to a window showing it, a stale-view retry,
':SkgReload' and ':SkgConnectionEnd'; the rest was unit-tested against the
fake loopback server.
