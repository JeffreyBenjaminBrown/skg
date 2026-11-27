# Batch 3: saving and confirmations -- report

Commits are named by the start of their subject (hashes change at landing).

## The differences

### saving
- **the save snapshot edits the buffer**: mended ("A Neovim save writes its fold and focus atoms into a copy of the view's text"). The atoms go into a scratch-buffer copy, as Emacs's temp buffer; buffer, undo history, changedtick, folds and cursor untouched.
- **saving above the first headline**: mended ("A Neovim save from above the first headline saves as from the first headline").
- **the other views come in another order**: not a difference. The server reads the other views as a set: it sorts the collateral view IDs, the relaxed lock's view IDs and the conflict listing by view ID ('save_dependencies/mod.rs', 'send_relaxed_lock_and_log_collateral_views'), so the order never reaches the user.
- **the repo-change rerender is named differently**: mended ("Neovim's rerender streams have Emacs's names"); also the import's rerender is "import rerender", and the give-up message names ':SkgRerenderAllViews'.
- **a second save during a save**: not a difference in behaviour. ':w' needs no modifiable buffer, so the stream guard already refused with Emacs's words, "skg: save blocked -- save already in progress". The deviations doc said E21; corrected ("docs: the Neovim save, redraw and fork confirmation"), and the spec now pins the message ("The Neovim spec of a second save during a save pins Emacs's refusal").
- **the cursor column is in bytes**: mended ("Neovim's save sends and restores the point column in characters"); deviation removed from the doc.

### display
- **a trailing space after a redraw**: mended ("A Neovim whole redraw puts the stripped form of the server's text in the buffer, in one change"). The whole redraw now strips the atoms from the text first, in one change, and folds by the atoms it stripped (new 'folds.fold_headlines_by_atoms', twin of skg-fold-headlines-by-atoms). The view-opening path ('buffer.act_on_fold_and_focus_atoms', batch 2's file) still strips by rewriting metadata, so a view opened with an atom on an untitled headline can still get the space there.
- **where the cursor lands after a save**: mended ("A Neovim redraw sets the cursor and folds of the current window when it shows the view"). The current window is preferred, as get-buffer-window prefers the selected one; a view redrawn while hidden gets its cursor (from its '"' mark, by viewnode) and its folds when next shown (BufWinEnter). Nearest equivalent left: a hidden view's folds are then the server's (its last save's), where Emacs keeps the buffer's own; in the deviations doc.
- **save messages are worded differently**: mended ("Neovim's save messages read as Emacs's"): "Save reported warnings"; the hides one notification under the message shown before; the nil-view-ID refusal names the variable and the mode, as "Cannot save: skg_view_id is nil in buffer 'X' (skg_content_view=on|off). Re-open the view." Buffer names stay 'skg://messages/...' (known, "buffers named 'skg://'").

### fork and save confirmations
- **no word on how a fork went**: mended ("Neovim's save confirmations behave as Emacs's"): "Fork approved; saving N nodes into skgrepo(s) A...", then "Forked ..." (with warnings, with hides below) or "Forking ... failed; ...", and 'skg://messages/fork-result' for an unreadable result; the confirmation's window closes.
- **the fork question comes at once**: not a difference. Emacs asks at once too ('skg--fork-confirmation-handler', yes-or-no-p, elisp/skg-request-save/skg-save-confirmations.el:192-202); the deviations doc entry claiming otherwise is removed. (The Esc behaviour there, below, was a real difference.)
- **approve does not ask again for placeholders**: mended (same commit); cancelling that prompt approves nothing.
- **the fork confirmation takes the window**: mended (same commit): shown beside the view (right if the window is 160 columns or wider, as split-width-threshold, else below), the view stays current; approving closes the window made for it, or gives a borrowed window its earlier buffer; after a decline the user stays in the view; ':w' there is a refusal: "This is the fork-confirmation buffer; use <localleader>cc to approve or <localleader>ck to decline". Not done: the mode name "skg-fork-ask" (statusline marks are batch 4's "no mode-line marks").
- **a retried save takes the window**: mended (same commit): every retry runs in the saved buffer by 'nvim_buf_call', changing no window.
- **strandeds are listed in the dialog**: mended (same commit): listed in 'skg://messages/stranded-relationships', shown beside and left there; the question is the prompt alone.
- **handler errors reach the dispatcher**: batch 1 mended repo-files-reloaded and the text release (my duplicate commit dropped at rebase); rerender-done mended here ("Neovim's rerender-done handler says its own error without the Lua path"). Server-warnings, stage-and-commit and extend were batch 1's.

### validation
- **no newline guard on streaming requests**: mended ("Neovim's rerender streams have Emacs's names ... and a streaming request that would print a newline is refused"): "skg: LABEL: the request holds a newline, so it was not sent", before the stream begins.

### prompts (in this batch's file)
- **Esc at the fork question declines it**: mended (the confirmations commit): Esc at the question, or at a clone's skgrepo prompt, leaves the confirmation open and decides nothing, as C-g does. (The skgrepo prompt's empty answer still takes the default.)

### tests missing
- **fork confirmation**: now tested: approved, forked and failed messages, the window closing, the clone skgrepo's suggestion, approval after the source is gone, the retry in the saved buffer.
- **folds and the save snapshot**: now tested: the save leaves the buffer untouched, the whole redraw changes the buffer once, a folded top headline stays visible. The fork-dedup fold cases are not.

## Suites
bash/all-tests.sh green in the worktree before landing (counts in the final message of the builder).

## What a Neovim user notices at once
- The fork confirmation opens beside the view instead of replacing it, and closes itself on approval; the forked result is announced.
- The stranded relationships appear in a buffer beside the view.
- ':w' leaves no undo step of its own; an untitled folder headline no longer gains a trailing space at a redraw.
- After ':w' from a second window on the same view, the cursor and folds restore in that window.

## Lines in other batches' files
- nvim/lua/skg/folds.lua (batch 4): one new function, 'fold_headlines_by_atoms' (about 30 lines), purely additive.
- None in keymaps.lua.

## Run against a real server, and only unit-tested
- Run headless against a real server (Neovim halves of the integration tests): fork, fork-repo, fork-chain, fork-owned, save_lock_lifecycle, focus-and-folded-metadata, fold-preservation, body-fold-preservation, root-folded-save, content-view-and-save, empty-content-save, set-relRepo, valid_and_invalid_saves: all pass; then the whole integration suite in bash/all-tests.sh.
- Only unit-tested (fake server or direct calls): the interactive fork prompts and the Esc paths (they need a UI), the strandeds listing, the hidden view's cursor and folds, the window choice with two windows, the rerender labels and the newline guard, the hides message.

## Quasi-duplicates left
- 'buffer.act_on_fold_and_focus_atoms' (view opening; strips by rewriting metadata) and 'redraw_whole_view.replace_buffer_with_new_content' (strips the text first). The opening path could take the second's way.
- 'buffer.first_window_showing' and 'redraw_whole_view.window_showing' (prefers the current window).
- 'save.confirmations.display_without_selecting' and 'messages.show_without_stealing_focus_and_notify' (batch 2 is changing the latter to split side by side on a wide frame); one could serve both.
- 'folds.add_folded_metadata', 'folds.fold_marked_headlines' and 'folds.remove_folded_metadata' now serve only the view-opening path and their own specs.

## Jeff's question: "after an undo past a redraw, saves are refused"
Undo behaviour is unchanged. A warning in Neovim would be small: about 30 lines and a spec, in save.lua and redraw_whole_view.lua.
Sketch (prototyped headless; it tells the cases apart, including an undo followed by a new edit on another branch):
- After each redraw (the whole one in 'replace_buffer_with_new_content', and the delta patch in 'save.redraw_saved_buffer'), record 'vim.b[buf].skg_redraw_undo_seq = vim.fn.undotree(buf).seq_cur'.
- Before 'request_save_buffer' begins the stream, the buffer is behind its last redraw when that redraw's undo block is no longer applied:
  ```lua
  local function undone_past_last_redraw (buf)
    local redraw_seq = vim.b[buf].skg_redraw_undo_seq
    if not redraw_seq or redraw_seq == 0 then return false end
    local tree = vim.fn.undotree(buf)
    -- History dropped past 'undolevels': the redraw is an ancestor.
    if #tree.entries > 0 and tree.entries[1].seq > redraw_seq then
      return false end
    for _, entry in ipairs(tree.entries) do -- the current branch only
      if entry.seq == redraw_seq then return tree.seq_cur < redraw_seq end end
    return true -- undone, then replaced: it hangs in an 'alt' branch
  end
  ```
- Then warn, or ask ("This view was undone past its last redraw; the server will refuse the save. Redo (<C-r>) or reopen it. Save anyway?"). Which of the two is Jeff's choice; Emacs would need the same with a marker in 'buffer-undo-list'.
