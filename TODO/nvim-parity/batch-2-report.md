# Batch 2 (buffers and views): report

Each difference by its catalog note's title.

## The differences

- **a taken name overwrites that buffer**: mended. A view always gets a new buffer; a taken name gets `<2>`, or both views are named by their skgrepos (`generate_contentView_buffer` in `nvim/lua/skg/buffer.lua`, the twin of `skg--generate-contentView-buffer`). A search run again still refills its own buffer, as Emacs's does. Commit "Neovim: a view opens in a buffer of its own...".
- **view-ancestry twice on one headline fails**: mended. The second gets `<2>`. Commit "Neovim's view-ancestry opens a new buffer each time...".
- **the absent-reference preview fails the second time**: mended. One warning buffer, refilled, shown and selected as by `pop-to-buffer`. Commit "Neovim's absent-reference cleanup refills one warning buffer...".
- **closing a buffer closes its windows**: mended for close-all, the `-and-close-this` gotos (`id_search.close_buffer`) and picking a link in search-make-link: `buffer.kill_buffer` gives each window another buffer, as Emacs's `kill-buffer` does. Not changed here: cancelling a commit message (`stage_and_commit.lua`, batch 7) and approving a fork (`save/confirmations.lua`, batch 3). Emacs uses `quit-window` and `quit-restore-window` there, not `kill-buffer`: it deletes a window made for the buffer and gives a borrowed one back its old buffer. Batch 3 has since landed quit-restore semantics for the fork confirmation (2bfd62018). The commit-message buffer is still batch 7's. Commit "Neovim closes a buffer as Emacs kills one...".
- **close-all spares the fork confirmation**: mended. The confirmation buffer is marked as skg's, as Emacs's mode marks it. This needed one line in `save/confirmations.lua`. Same commit.
- **a new view's fold atoms act at once**: Emacs is wrong (the note says so, and the server's docs side with Neovim). Neovim is unchanged. Listed for the Emacs batch.
- **long names are cut by bytes**: mended. Names are now cut by characters. Commit "Neovim: a view opens in a buffer of its own...".
- **editing a second dirty view is asked after**: nearest equivalent. Neovim has no hook that can refuse an edit, so it still asks right after the edit and restores the clean text on no. The question now has Emacs's words ("... Edit anyway?") and yes/no choices. The deviation is now in `docs/nvim-client-deviations.org`. The approval's lifetime needed no change: in both clients it lasts until the view is clean again. Commit "Neovim asks Emacs's question, yes or no...".
- **view-ancestry keeps tags and TODO words**: mended. Each line is rebuilt as `org-get-heading` gives it: no tags, and no TODO keyword, priority or COMMENT right after the stars (a keyword after skg's metadata stays, as in Emacs). Metadata that does not close no longer fails. Checked against Emacs in batch. Commit "Neovim's view-ancestry...".
- **describe-at-point opens a split each time**: mended. There is one buffer, `skg://skg describe`, reused and filled to 70 columns. It is shown as a help window is and the cursor stays in the view. An error is a plain message. Commit "Neovim's describe-at-point shows a long description as Emacs's help window...".
- **view-without-metadata copies whole lines**: mended. It copies the selection exactly, charwise or linewise, into `skg://skg-without-metadata` (numbered when taken). It still uses the selection where Emacs uses the region; the deviations doc already says so. `metadata.lua` is batch 6's file. Commit "Neovim's view-without-metadata copies the selection exactly...".
- **message buffers open as splits**: mended. A message buffer is shown where Emacs's `display-buffer` would show it: in a window already showing it; else split off the largest window, below if it is at least 80 lines tall, beside it if at least 160 columns wide, below if it is the only window; else in another window. The cursor stays where it was. An appended buffer (startup warnings, repo changes) has its window's cursor on the new text. Commit "Neovim shows a message buffer where Emacs's display-buffer would...".
- **the recovery diff has no header**: mended. The diff is headed `--- clean baseline` / `+++ current text` and now matches Emacs's byte for byte. The prompt starts from the current folder, and the message names the resolved path. An empty answer (Esc) still cancels, as `C-g` does in Emacs. Commit "Neovim's recovery document heads its diff...".
- **buffers named 'skg://'**: nearest equivalent. Neovim reads a buffer name without a scheme as a file path in the working folder (tried: `*title*` became `$PWD/*title*`). The rule is now Emacs's `*NAME*` becomes `skg://NAME`, recorded in the deviations doc. This batch's buffers follow it: views, ancestry, describe, absent-reference warning and cleanup, without-metadata, `skg://SKG Server Warnings` and `skg://skg-empty`. The other batches' buffers do not follow it yet, and the deviations doc lists them: `skg://messages/...` (save.lua, rerender_all_views.lua, single_root_content_view.lua, text_search.lua, export_org.lua, import_md_and_org.lua, diff_view.lua), `skg://unknown-node`, `skg://fork-confirmation`, `skg://commit-message`, `skg://linkstack`, `skg://repos`, `skg://git-diff/FILE`, `skg://metadata-edit/...`. Batch 11 or their owners should rename them.
- **the absent-reference result is a notice** (in this batch's files, not in the batch list): mended. The report goes to `skg://skg absent-reference cleanup` with "Absent-reference cleanup complete". The refusals now use Emacs's words. Same commit as the absent-reference preview.

Left to other batches:
- **where the cursor lands after a save**: belongs with redraw_whole_view (batch 3).
- **view colours spill into other buffers**: the ancestry part belongs to `heralds.enable` (batch 4).
- **search buffers: link marks on**: Emacs is the side in the wrong (batch 10).

## Quasi-duplicate to report

`messages.display_buffer` (this batch, in `nvim/lua/skg/messages.lua`) and `save/confirmations.lua`'s `display_without_selecting` (batch 3) both play Emacs's `display-buffer`.
- Mine follows `split-window-sensibly` more fully: the 80-line rule, and borrowing a window when none can be split.
- Batch 3's marks the windows it makes, so that `quit-restore` can close them.

They should become one function in `messages.lua` that keeps both behaviours. I did not merge them because the second is in another batch's file and had just landed.

## Suite

After the rebase onto d08d535d3 (batches 1 and 3): nextest 1480, Emacs 662, Neovim 738 specs, integration 91/91 (45 of them Neovim), all passing.

## What a Neovim user notices at once

- Opening a second view of the same title gives a new buffer, `skg://TITLE<2>`, instead of overwriting the first.
- Message buffers open beside the view on a wide screen.
- Close-all leaves the window layout as it was.
- The dirty-view question is now yes/no.
- These buffers have new names: server warnings, the blank view, ancestry, describe.

## Lines touched in other batches' files

- `nvim/lua/skg/id_search.lua`: `close_buffer` calls `buffer.kill_buffer` (one line).
- `nvim/lua/skg/search_make_link.lua`: uses `id_search.close_buffer` (two lines became one).
- `nvim/lua/skg/save/confirmations.lua`: one added line, `skg_content_view = true`.
- `nvim/lua/skg/metadata.lua`: `view_without_metadata` rewritten (batch 6's file; the difference was given to this batch).
- `nvim/lua/skg/view_new_empty.lua`: in no batch; its own unique-name code was replaced by buffer.lua's.
- `tests/integration/empty-content-save/test-nvim.lua`: the buffer's new name.

## What ran where

- Every mend has a spec that fails without it. I confirmed each by running it against the old file.
- The specs run in headless Neovim. The absent-reference specs run against a fake loopback server.
- A real headless Neovim against a real server ran only the integration suite (45 nvim runs, all passing). Among them, `empty-content-save` exercises the renamed blank view, and every view-opening test exercises the new naming.
- Only unit-tested, never by a person: window layouts at real terminal sizes, the describe help window, the recovery prompt.
- The Emacs behaviours compared (ancestry lines and names, the recovery diff) were run in Emacs batch with `load-prefer-newer`.
