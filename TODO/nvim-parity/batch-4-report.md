# Batch 4: display — report

Files: `nvim/lua/skg/heralds.lua`, `folds.lua`, `readable_ids.lua`,
`link_annotations.lua` (`heralds_relationships.lua` needed no change),
and a new `nvim/lua/skg/mode_line.lua`.

## The differences, by their catalog titles

- **long headlines wrap at the hidden width** — mended (commit a0a74c0da): a window
  showing a view gets 'wrap' off, as org truncates its lines; the
  wrap no longer counts the concealed metadata because the line no
  longer wraps.
- **a closed fold shows raw metadata** — mended (commit fd6162913): 'foldtext' draws
  the headline as the window shows it (heralds, title, any conceal or
  inline virtual text), then "..." in org's ellipsis face; the fill is
  blank. A closed *body* fold shows "..." alone on its own line — the
  nearest equivalent (vim's placeholder is a line; org ends the
  headline's line with it), in `docs/nvim-client-deviations.org`.
- **a colorscheme wipes skg's colours** — mended (commit f4cddf924): every module
  that defines highlight groups defines them again on 'ColorScheme'.
- **view colours come with heralds** — mended (commit a0a74c0da): the view faces
  follow the view (`vim.b.skg_content_view`, or the fork confirmation
  buffer's `skg_fork_source`), heralds on, off, or without a rule
  table, in every window, through one 'BufWinEnter' autocmd
  (`set_up_window`).
- **view colours spill into other buffers** — mended (commit a0a74c0da): heralds and
  readable IDs no longer set 'winhighlight'; the linkstack, ancestry
  and `.skg` buffers keep the user's colours.
- **raw metadata shows on the cursor line** — mended (commit a0a74c0da):
  'concealcursor' is 'nvic', for heralds and readable IDs alike.
- **typing after an ID splits it from its title** — mended (commit 62152765e): the
  title extmark has left gravity.
- **readable IDs change the window** — mended (commit a0a74c0da), with a nearest
  equivalent: readable IDs turn 'wrap' on (Emacs turns truncation off)
  and set no colours; they still need 'conceallevel' (Neovim's conceal
  is window-local). A neogit refresh re-annotates only neogit buffers
  (filetype beginning "Neogit"), the nearest to magit's buffer-local
  hook; recorded in the deviations doc.
- **hidden stars have no colour** — mended (commit 5d03401a6): `@org.leading_stars`
  (nvim-orgmode's group) maps to the hidden-stars view face in
  `shared/herald-styles.json`.
- **link marks during an edit** — mended (commit 406df9f0a): an edit (any change,
  the server's redraw among them, via `nvim_buf_attach`) wipes the
  buffer's annotations at once; they are painted again 150 ms after
  the edits pause; a refresh cancels a pending debounced one, as in
  Emacs.
- **the colon rule is ASCII only** — mended (commit 629a041f3), nearest equivalent:
  Neovim has no Unicode categories; `alphanumeric_p` reads ASCII and
  Latin-1 exactly and Neovim's `charclass` beyond, which agrees with
  Emacs's `[[:alnum:]]` on letters and digits of other scripts but
  leaves out letter-like numbers such as 'Ⅻ' (recorded in the
  deviations doc).
- **folders are found by a word** — mended (commit 35e2cb92f): the folders among the
  two nearest ancestors, read from metadata
  (`metadata.folder_ancestor_indices_in_lines`, the twin of
  `skg--folder-ancestor-starts-on-line`), in both `heralds.lua` and
  `redraw_delta.lua`.
- **no mode-line marks** — nearest equivalent (commit fc95e0978): `skg.mode_line`'s
  `marks()` gives a statusline the mode names ("SKG", with the
  perspective; "skg-fork-ask"; "skg-commit-message") and the lighters
  (" ⟪Y⟫", " skg-titles", " Linkstack", " skg-link", " SExp-Edit",
  " skg-file", " skg-report"); the client still draws no statusline
  of its own (it would override the user's). Zippy has no Neovim
  mode yet, so no " Zippy" (batch 8).
- **errors show Lua file paths** — mended for `heralds.lua` (commit 3efce9138): the
  herald-table failure goes through `keymaps.refusal_line`. The
  `length_prefix.lua` parts were batch 1's.

Not in this batch, though listed under "display": "search buffers:
link marks on" (Emacs side, batch 10), "a trailing space after a
redraw" (metadata.lua), "where the cursor lands after a save", "message
buffers open as splits", "save messages are worded differently", "the
recovery diff has no header", "buffers named 'skg://'" (batches 2, 3,
6).

From "tests missing": `tests/nvim/view_faces_spec.lua` now mirrors
`tests/elisp/test-skg-view-faces.el` (the "view faces" gap of
"smaller gaps").

## Suite

`bash/all-tests.sh` green in the worktree after rebasing onto main at
7d3f7209c: nextest 1480, Emacs 671, Neovim 785 specs, integration 91/91.
The docs commit is "docs: the Neovim display mends of batch 4" (94db2e1e3).

## What a Neovim user would notice at once

- View lines no longer wrap; long titles run off the window's edge, as
  in Emacs (scroll sideways, or `:set wrap` in that window).
- The metadata never shows, in insert or visual mode either; editing
  inside it means turning heralds off (`<localleader>vh`), as in
  Emacs.
- A folded headline reads "** HERALDS title..." instead of
  "+--- 3 lines: ** (skg ...".
- Linkstack, ancestry and `.skg` buffers keep the user's colours;
  views keep skg's after `:colorscheme`.

## Lines touched in other batches' files

- `nvim/lua/skg/metadata.lua` (batch 6): one added function,
  `folder_ancestor_indices_in_lines`.
- `nvim/lua/skg/redraw_delta.lua` (batch 3): three lines in
  `reherald_after_rewrites` call it in place of the word test.
- `nvim/lua/skg/keymaps.lua` (batch 8): one line each in
  `attach_file_buffer` and `attach_report`, marking the buffer for
  `mode_line`.
- `nvim/plugin/skg.lua` (batch 8): the 'NeogitStatusRefreshed'
  callback calls `readable_ids.annotate_neogit_buffers`.
- `shared/herald-styles.json`: the Neovim groups of the default,
  ellipsis and hidden-stars view faces.
- `tests/integration/fold-preservation/test-nvim.lua`: one check of the
  folded headline's placeholder.

## Run against a server, and only unit-tested

Run in real headless Neovim against a real server: the
fold-preservation integration test (Neovim half), whose new check
reads the placeholder of a folded headline after a save ("** aC2
d..."); and an ad hoc session (not committed) that opened a content
view from the server and checked the view faces, 'wrap' off,
'concealcursor' 'nvic', `mode_line.marks()` ("SKG ⟪Y⟫"), the
placeholder of the folded root, the faces in a new window with
heralds off, the colours after `:colorscheme default`, and the
linkstack buffer's unchanged colours. Only unit-tested: typing after
a readable ID, the neogit refresh (no neogit session was run), the
link-mark wipe, the colon rule, the folder re-heralding, the
herald-table error, the hidden stars' colour (nvim-orgmode draws
`@org.leading_stars` only with `org_hide_leading_stars` on), and the
other mode-line marks.
