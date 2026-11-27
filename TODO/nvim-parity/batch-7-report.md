# Batch 7 (the diff view and committing): report

Commits are named by the start of their subject (hashes change at landing).
Each difference is named by the title of its catalog note.

## The differences

- **a level-1 home-skgrepo move breaks recursion**: mended ("Neovim's recursive home-skgrepo mark on a top-level move walks the move's own subtree"). Reproduced on main: "attempt to perform arithmetic on local 'line_number'".
- **the commit-message buffer**: mended ("Neovim's commit-message buffer behaves as Emacs's"). One window, reused, as pop-to-buffer does; the window is placed by 'messages.display_buffer' (batch 2's display-buffer) and selected. Emacs's header line is the window's winbar: "Commit message: <localleader>cc commits the processed nodes, <localleader>ck cancels" (nearest equivalent, recorded in the deviations doc). The buffer is 'nofile', so ':w' sends nothing (E382), as 'C-x C-s' sends nothing in Emacs. Sending or cancelling gives the window back as quit-window does: a window opened for it closes, a borrowed one shows its earlier buffer. A moot message's buffer is killed by 'buffer.kill_buffer', keeping the layout. The notification on opening is gone (Emacs shows none). The buffer is renamed 'skg://skg commit message' by batch 2's rule, and its refusals have Emacs's words ("Save or revert every skg view before staging and committing", "A commit message is required").
- **a commit answer without a summary breaks**: mended ("Neovim reads a commit answer without a processed summary as one counting nothing"). Checked against Emacs in batch: "Commit ready. All 0 of 0 changed nodes are processed. Type yes to commit anyway: ".
- **a folder member without metadata**: mended ("A Neovim folder member without metadata counts by its relRepo moves"). Checked against Emacs in batch ('unprocessed' for such a folder; Neovim read it as unchanged).
- **marking an unmarked headline: wording**: mended ("Neovim's one-level mark on a headline without metadata says \"Headline has no skg metadata\""). The recursive forms still say "Its node has no change to mark here", as Emacs's do (they read metadata with skg--metadata-sexp-at-point-or-nil).
- **no commands to send or cancel a commit message**: mended (in the commit-message buffer commit). ':SkgCommitMessageSend' and ':SkgCommitMessageCancel' refuse outside the buffer with "Not in the skg commit-message buffer"; the buffer's '<localleader>cc' and 'ck' run them.
- **no outward key for home-skgrepo moves**: mended ("Neovim binds '<localleader>Mhp' and 'Mhu'").
- **yes-or-no questions are dialogs** (the wide-unmark part, in processed.lua): mended twice over; batch 5 landed first ("Neovim asks Emacs's yes-or-no and y-or-n questions as Emacs asks them"), with 'picker.yes_or_no', and at the rebase my own helper gave way to theirs. What remains of mine is a spec ("The Neovim spec of the wide-unmark question covers a yes after wrong answers, in any case, and Esc"). Checked against Emacs 31 in batch: "y" asks again, "Yes" answers yes.
- **closing a buffer closes its windows** (cancelling a commit message): mended (in the commit-message buffer commit), as above.
- **handler errors reach the dispatcher** (stage-and-commit, extend): not a difference any more; batch 1 mended both.
- **refusals begin 'skg: '** (in this batch's files): mended. stage_and_commit.lua (above) and extend_diff_view.lua ("Not in a skg view", in "Neovim's diff view shows its problems in 'skg://SKG Diff View Messages'") now use Emacs's words. No other refusal in these files began "skg: ".
- **buffers named 'skg://'** (this batch's buffers): mended. 'skg://skg commit message' and 'skg://SKG Diff View Messages' follow batch 2's rule; the deviations doc's list of buffers not yet following it no longer names them.
- **smaller gaps** (tests missing; diff view, extend, processed, stage and commit): filled where Neovim lacked Emacs's case: a refusal ends the diff view's sequence; extend's errors and its refusal outside a view; the commit-message buffer's window, header line, commands and ':w'; the answer without a summary; the wide-unmark question's yes after wrong answers, and Esc; a top-level home-skgrepo move. Emacs's "a buffer names itself on save" was already in tests/nvim/save_spec.lua.

## Docs

COMMANDS-nvim.org: the commit-message buffer (name, window, keys and commands, winbar, ':w'), the "Not committed" message's buffer name, the wide-unmark question, 'Mhp'/'Mhu'. nvim-client-deviations.org: the buffer-name list, and the winbar as Emacs's header line. Edited through the notes and exported.

## Suite

'bash/all-tests.sh' green in the worktree, rebased onto 8c8e76874 (batches 1 to 6): nextest 1480, Emacs 671, Neovim 839 specs, integration 91/91.

## What a Neovim user notices at once

- '<localleader>rc' moves the cursor into the commit-message buffer, beside the view on a wide screen; a second '<localleader>rc' does not split again. The winbar says what '<localleader>cc' commits.
- ':w' in the commit-message buffer no longer commits (E382); '<localleader>cc' or ':SkgCommitMessageSend' does.
- '<localleader>Mhp' and 'Mhu' work.

## Lines touched in other batches' files

- nvim/lua/skg/keymaps.lua (batch 8): two bindings ('Mhp', 'Mhu') and two commands ('CommitMessageSend', 'CommitMessageCancel'); purely additive.
- tests/integration/diff-view/test-nvim.lua: sends the commit message by 'commit_message_send' instead of ':w'.

## What ran where

- Real headless Neovim against a real server: tests/integration/diff-view (the Neovim half: diff view, marks, both commits through the commit-message buffer and its send command, the window given back), then the whole integration suite in bash/all-tests.sh.
- Unit-tested only (headless Neovim, fake loopback server or direct calls): the winbar, ':w' sending nothing, the refusals, cancel giving back a borrowed window, the wide-unmark question, the folder member without metadata, the top-level home-skgrepo move, the answer without a summary.
- Emacs behaviours compared in Emacs batch ('load-prefer-newer'): the answer without a summary, the folder member without metadata, yes-or-no-p's re-ask and case.

## Quasi-duplicates

- 'stage_and_commit.hide' (quit-window) and 'save/confirmations.close_fork_confirmation' both give back a window: close one made for the buffer, else show the earlier buffer. 'messages.display_buffer' (batch 2) and 'save/confirmations.display_without_selecting' (batch 3) both play display-buffer, as batch 2 reported; one 'display_buffer' that marks the windows it makes, and one 'quit_window', would serve all three.
