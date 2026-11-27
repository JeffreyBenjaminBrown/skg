-- PURPOSE: Folding in a view: what a view's folds are, the body
-- toggle, and how the folds survive a save. 'org_body_toggle'
-- (':SkgOrgBodyToggle', '<localleader>vb') hides or shows the body of
-- the headline at point. 'set_up_window', which skg.buffer calls on
-- each window showing a view, gives the window the fold model below
-- ('foldexpr'). To take the buffer's text, skg.save writes the folds
-- into 'folded' / 'bodyFolded' atoms ('add_folded_metadata') and
-- strips them again ('remove_folded_metadata'); when the server's
-- text comes back, 'fold_marked_headlines' folds what they mark and
-- 'remove_folded_metadata' strips them (skg.buffer's
-- 'act_on_fold_and_focus_atoms').
-- 'fold_state_of_headline_at_line' reads one headline's folds for
-- skg.redraw_whole_view. The '<Tab>' and '<S-Tab>' fold keys are
-- skg.keymaps's; the 'focused' atom, its sibling, is skg.focus's.
-- The Lua port of elisp/skg-org-fold.el.
--
-- THE FOLD MODEL. org-fold does not exist here; skg buffers use vim
-- folds with a buffer-local foldexpr: a headline of level n starts a
-- fold at level n, and a body (the non-headline lines directly under
-- a headline) starts its own nested fold at level n+1. Closing a
-- headline's fold hides body and children (org's subtree fold);
-- closing just the body's fold hides only the body (org's entry
-- fold, what 'bodyFolded' records). Three consequences worth naming:
-- - a closed vim fold always displays a one-line placeholder, where
--   org hides the text entirely -- cosmetic, recorded as a deviation.
--   A headline's placeholder ('foldtext') shows the headline as org
--   does, its heralds and title, then org's "..."; a body's shows the
--   "..." alone;
-- - vim cannot close a single-line fold, so a one-line body cannot be
--   body-folded here (a 'bodyFolded' atom on one degrades
--   gracefully: the body stays visible and the atom is not
--   re-recorded at the next save) -- recorded as a deviation;
-- - fold state is per-window in vim, so the atom readers/writers
--   here operate on the current window, which is where saves happen.
--
-- The atoms mean what they mean to the Emacs client: 'folded' on
-- each headline hidden inside a folded ancestor, 'bodyFolded' on each
-- visible headline whose body is hidden; both round-trip through the
-- server, are acted on after each rerender, and are stripped from the
-- buffer the user edits.

local compare = require('skg.sexpr.compare')
local focus = require('skg.focus')
local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')

local M = {}

-- ── the body toggle ────────────────────────────────────────────────

---Toggle the visibility of the body of the headline at point. If the
---headline's subtree is folded, show its body and immediate children
---without opening the children's entries. Otherwise, hide or show the
---body without changing the children's visibility. Works from the
---headline or from inside its body; from the body, the cursor moves to
---the start of the headline. A bodyless headline is left alone, with a
---message, unless its children need to be revealed. A one-line body
---cannot be hidden (vim cannot close a one-line fold), so it is left
---alone too, with a message. Mirrors skg-org-body-toggle.
function M.org_body_toggle ()
  local headline = focus.owning_headline_line()
  if not headline then error('Before the first headline', 0) end
  if headline ~= metadata.current_line_number() then
    vim.api.nvim_win_set_cursor(0, { headline, 0 }) end
  local body_state = M.body_state_at_line(headline)
  local first_child = M.first_child_line(headline)
  if first_child and M.line_invisible_p(first_child) then
    M.show_entry(headline)
    M.show_children(headline)
  elseif body_state == 'absent' then
    vim.notify('This headline has no body.')
  elseif body_state == 'hidden' then
    M.show_entry(headline)
  elseif M.body_line_count(headline) == 1 then
    vim.notify('A one-line body cannot be hidden: vim cannot close a'
               .. ' one-line fold.')
  else
    M.hide_entry(headline)
  end
end

---'absent' when the headline at LNUM has no body, 'hidden' when its
---first body line is inside a closed fold, else 'visible'.
---@param lnum integer
---@return string
function M.body_state_at_line (lnum)
  local body_line = lnum + 1
  if body_line > vim.api.nvim_buf_line_count(0)
     or metadata.at_headline_p(body_line) then
    return 'absent' end
  if vim.fn.foldclosed(body_line) ~= -1 then return 'hidden' end
  return 'visible'
end

---The number of body lines of the headline at LNUM.
---@param lnum integer
---@return integer
function M.body_line_count (lnum)
  local next_headline = metadata.next_headline_line(lnum)
                        or vim.api.nvim_buf_line_count(0) + 1
  return next_headline - lnum - 1
end

---The line of the first child of the headline at LNUM, or nil. The
---stand-in for org-goto-first-child.
---@param lnum integer
---@return integer|nil
function M.first_child_line (lnum)
  local next_headline = metadata.next_headline_line(lnum)
  if next_headline
     and metadata.outline_level(next_headline) > metadata.outline_level(lnum)
  then return next_headline end
  return nil
end

---Show the headline at LNUM and its body: open every closed fold that
---holds its first body line, the headline's own subtree fold among
---them. (Opening the subtree fold leaves the body's fold as it was.)
---The stand-in for org-fold-show-entry.
---@param lnum integer
function M.show_entry (lnum)
  local last = vim.api.nvim_buf_line_count(0)
  local line = lnum + 1 <= last and not metadata.at_headline_p(lnum + 1)
               and lnum + 1 or lnum
  for _ = 1, metadata.outline_level(lnum) + 1 do
    if vim.fn.foldclosed(line) == -1 then return end
    pcall(vim.cmd, string.format('%dfoldopen', line))
  end
end

---Show each immediate child headline of the headline at LNUM, with its
---own subtree folded. A child of one line is left open, since closing
---a one-line fold hides nothing and makes the next close close its
---parent. The stand-in for org-fold-show-children.
---@param lnum integer
function M.show_children (lnum)
  local level = metadata.outline_level(lnum)
  local child = M.first_child_line(lnum)
  while child and metadata.outline_level(child) > level do
    local after = metadata.next_headline_after_subtree(child)
    local subtree_end = (after or vim.api.nvim_buf_line_count(0) + 1) - 1
    if vim.fn.foldclosed(child) == -1 and subtree_end > child then
      M.close_fold_at(child) end
    child = after
  end
end

-- ── the fold expression ────────────────────────────────────────────

---The foldexpr for skg view buffers. Referenced by name from
---set_up_window, evaluated per line by vim.
---@param lnum integer
---@return string
function M.foldexpr (lnum)
  local level = metadata.headline_level_on_line(vim.fn.getline(lnum))
  if level then return '>' .. level end
  local previous_level =
    metadata.headline_level_on_line(vim.fn.getline(lnum - 1))
  if previous_level then
    -- The first body line after a headline opens the body's own fold,
    -- one level deeper than the headline's.
    return '>' .. (previous_level + 1) end
  return '='
end

---Give WINDOW (default current) the skg fold model for its buffer.
---@param window integer|nil
function M.set_up_window (window)
  window = window or vim.api.nvim_get_current_win()
  vim.wo[window][0].foldmethod = 'expr'
  vim.wo[window][0].foldexpr =
    'v:lua.require\'skg.folds\'.foldexpr(v:lnum)'
  vim.wo[window][0].foldlevel = 99
  vim.wo[window][0].foldenable = true
  vim.wo[window][0].foldtext = 'v:lua.require\'skg.folds\'.foldtext()'
  vim.wo[window][0].fillchars = M.with_blank_fold_filler(
    vim.wo[window][0].fillchars)
end

---FILLCHARS, a 'fillchars' value, with a blank as the fold filler.
---@param fillchars string
---@return string
function M.with_blank_fold_filler (fillchars)
  local items = vim.tbl_filter(
    function (item) return item ~= '' and not item:find('^fold:') end,
    vim.split(fillchars, ',', { plain = true }))
  table.insert(items, 'fold: ')
  return table.concat(items, ',')
end

-- ── the placeholder of a closed fold ───────────────────────────────

---The placeholder Neovim shows for the closed fold starting at
---'v:foldstart', as virtual-text chunks: for a headline's fold, the
---headline as the window shows it (M.line_as_shown_chunks), its
---heralds and title in its level's face, then "..." in org's ellipsis
---face; for a body's fold, which org hides after the headline's
---"...", the "..." alone. Referenced by name from set_up_window.
---@return table[]
function M.foldtext ()
  local ellipsis = { '...', 'SkgViewEllipsis' }
  local level = metadata.headline_level_on_line(
    vim.fn.getline(vim.v.foldstart))
  if not level then return { ellipsis } end
  local chunks = M.line_as_shown_chunks(
    vim.api.nvim_get_current_buf(), vim.v.foldstart - 1,
    '@org.headline.level' .. level)
  table.insert(chunks, ellipsis)
  return chunks
end

---0-based ROW of BUF as a window shows it, as virtual-text chunks:
---its text in the highlight group TEXT_GROUP, but where the extmarks
---of any namespace conceal a range (shown as its conceal character,
---if it has one), highlight one (in their group), or put virtual text
---inline (there).
---@param buf integer
---@param row integer
---@param text_group string
---@return table[]
function M.line_as_shown_chunks (buf, row, text_group)
  local line = vim.api.nvim_buf_get_lines(buf, row, row + 1, false)[1]
               or ''
  local concealed, replacements, groups, insertions = {}, {}, {}, {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(
      buf, -1, { row, 0 }, { row, -1 }, { details = true })) do
    local start, details = mark[3] + 1, mark[4] -- START is 1-based
    local finish = details.end_col
    if details.end_row and details.end_row > row then finish = #line end
    if details.virt_text and details.virt_text_pos == 'inline' then
      insertions[start] = insertions[start] or {}
      vim.list_extend(insertions[start], details.virt_text) end
    if finish and details.conceal ~= nil then
      for byte = start, finish do concealed[byte] = true end
      if details.conceal ~= '' then
        replacements[start] = details.conceal end end
    if finish and details.hl_group then
      for byte = start, finish do groups[byte] = details.hl_group end end
  end
  local chunks = {} -- each { TEXT, GROUP, of_line = whether TEXT is the line's }
  local function add_text_of_line (text, group)
    local last = chunks[#chunks]
    if last and last.of_line and last[2] == group then
      last[1] = last[1] .. text
    else
      table.insert(chunks, { text, group, of_line = true }) end
  end
  for byte = 1, #line + 1 do
    for _, chunk in ipairs(insertions[byte] or {}) do
      table.insert(chunks, { chunk[1], chunk[2] }) end
    if replacements[byte] then
      add_text_of_line(replacements[byte], groups[byte] or text_group) end
    if byte <= #line and not concealed[byte] then
      add_text_of_line(line:sub(byte, byte), groups[byte] or text_group) end
  end
  return vim.tbl_map(function (chunk) return { chunk[1], chunk[2] } end,
                     chunks)
end

---Unfold everything (the stand-in for org-show-all). Also forces the
---fold expression to re-evaluate ('zx'): after a whole-buffer
---replacement vim recomputes expr folds lazily, and a fold that has
---not materialized yet cannot be closed.
function M.show_all ()
  vim.cmd('silent! normal! zx')
  vim.cmd('silent! %foldopen!')
end

---@param lnum integer
---@return boolean is the line hidden inside a closed fold?
---(A closed fold's own first line still displays, so it does not
---count as hidden -- matching org, where a folded subtree's headline
---stays visible.)
function M.line_invisible_p (lnum)
  local fold_start = vim.fn.foldclosed(lnum)
  return fold_start ~= -1 and fold_start ~= lnum
end

---Is the headline at LNUM visible with its body hidden by an entry
---(body) fold rather than by a subtree fold above it? True when the
---first body line is inside a closed fold while the next headline (if
---any) is visible.
---@param lnum integer
---@return boolean
function M.headline_body_hidden_p (lnum)
  local next_line = lnum + 1
  if next_line > vim.api.nvim_buf_line_count(0) then return false end
  if metadata.at_headline_p(next_line) then return false end
  if vim.fn.foldclosed(next_line) == -1 then return false end
  local next_headline = metadata.next_headline_line(lnum)
  return next_headline == nil
         or not M.line_invisible_p(next_headline)
end

---The fold state of the headline at LNUM in the current window:
---'hidden' inside a closed ancestor fold; 'collapsed', its children
---hidden by its own fold; 'bodyHidden', only its body hidden; else
---'open'. A childless headline whose fold hides its body is
---'bodyHidden'. A hidden headline's own fold is not looked for, as a
---save does not. Mirrors skg--fold-state-of-headline-at-point.
---@param lnum integer
---@return string
function M.fold_state_of_headline_at_line (lnum)
  if M.line_invisible_p(lnum) then return 'hidden' end
  local first_child = M.first_child_line(lnum)
  if first_child and M.line_invisible_p(first_child) then
    return 'collapsed' end
  if M.headline_body_hidden_p(lnum) then return 'bodyHidden' end
  return 'open'
end

-- ── atom predicates ──────────────────────────────────────────────

---@param line_number integer
---@param atom string 'folded' or 'bodyFolded'
---@return boolean
function M.headline_has_bare_atom_p (line_number, atom)
  if not metadata.at_headline_p(line_number) then return false end
  local sexp = metadata.metadata_sexp_at_line_or_nil(line_number)
  return sexp ~= nil
         and compare.subtree_p(sexp, { sexpr.symbol('skg'),
                                       sexpr.symbol(atom) })
end

---@param line_number integer
---@return boolean does the headline carry the bare 'folded' atom?
---Mirrors the stripped form's test for 'folded' (skg--stripped-line-and-atoms).
function M.headline_has_folded_in_view_p (line_number)
  return M.headline_has_bare_atom_p(line_number, 'folded')
end

---@param line_number integer
---@return boolean does the headline carry the bare 'bodyFolded' atom?
---Mirrors the stripped form's test for 'bodyFolded' (skg--stripped-line-and-atoms).
function M.headline_has_bodyfolded_in_view_p (line_number)
  return M.headline_has_bare_atom_p(line_number, 'bodyFolded')
end

-- ── serialize: fold state -> atoms ───────────────────────────────

---Annotate the headline at each fold-relevant position: each
---invisible headline gains '(skg folded)'; each visible headline
---whose body is hidden gains '(skg bodyFolded)'. Mutually exclusive:
---a hidden headline's body state is already covered by the ancestor's
---subtree fold.
function M.add_folded_metadata ()
  local last = vim.api.nvim_buf_line_count(0)
  for line = 1, last do
    if metadata.at_headline_p(line) then
      if M.line_invisible_p(line) then
        metadata.edit_metadata_at_line(line,
                                       sexpr.read('(skg folded)'))
      elseif M.headline_body_hidden_p(line) then
        metadata.edit_metadata_at_line(line,
                                       sexpr.read('(skg bodyFolded)'))
      end
    end
  end
end

-- ── restore: atoms -> fold state ─────────────────────────────────

---Restore the user's fold state from the atoms: unfold everything,
---hide every bodyFolded entry, then iteratively fold the parent of
---each still-visible folded-marked headline (looping because folding
---one parent hides more atoms).
function M.fold_marked_headlines ()
  M.show_all()
  M.fold_bodies_of_bodyfolded_headlines()
  local previous_found = nil
  while true do
    local found = nil
    local last = vim.api.nvim_buf_line_count(0)
    for line = 1, last do
      if metadata.at_headline_p(line)
         and not M.line_invisible_p(line)
         and M.headline_has_folded_in_view_p(line) then
        found = line
        break end
    end
    if not found then return end
    if found == previous_found then
      -- Closing the parent did not hide this headline (it can happen
      -- when the window lacks the skg fold model); stop rather than
      -- spin.
      return end
    previous_found = found
    local level = metadata.outline_level(found)
    local parent = metadata.parent_headline_line(found, level)
    if not parent then return end
    M.close_fold_at(parent)
  end
end

---Restore the user's fold state in the current window from the fold
---atoms the server drew, which are no longer in the text.
---ATOM_HEADLINES lists, in buffer order, each headline that had atoms,
---as { line, atoms } ('redraw_delta.stripped_lines_and_atom_headlines').
---A 'folded' headline is hidden inside a folded ancestor: its parent's
---subtree is folded. A 'bodyFolded' one is visible, its body hidden:
---its body is folded. Unfolds everything, hides the bodies, the last in
---the buffer first, and then the parents' subtrees, each parent once,
---the last in the buffer first: vim does not close a fold inside one
---already closed, and a headline's descendants follow it. A top-level
---'folded' headline has no parent to fold, and stays visible. Mirrors
---skg-fold-headlines-by-atoms.
---@param atom_headlines table[]
function M.fold_headlines_by_atoms (atom_headlines)
  M.show_all()
  local parent_lines = {}
  local parent_seen = {}
  for _, headline in ipairs(atom_headlines) do
    if vim.tbl_contains(headline.atoms, 'folded') then
      local parent = metadata.parent_headline_line(
        headline.line, metadata.outline_level(headline.line))
      if parent and not parent_seen[parent] then
        parent_seen[parent] = true
        table.insert(parent_lines, parent) end end end
  table.sort(parent_lines, function (a, b) return a > b end)
  for index = #atom_headlines, 1, -1 do
    if vim.tbl_contains(atom_headlines[index].atoms, 'bodyFolded') then
      M.hide_entry(atom_headlines[index].line) end end
  for _, parent in ipairs(parent_lines) do M.close_fold_at(parent) end
end

---Hide the body of every headline tagged bodyFolded. Assumes the
---buffer is fully shown.
function M.fold_bodies_of_bodyfolded_headlines ()
  local last = vim.api.nvim_buf_line_count(0)
  for line = 1, last do
    if metadata.at_headline_p(line)
       and M.headline_has_bodyfolded_in_view_p(line) then
      M.hide_entry(line)
    end
  end
end

---Close the body fold of the headline at LNUM, if it has a body.
---(The stand-in for org-fold-hide-entry.)
---@param lnum integer
function M.hide_entry (lnum)
  local body_line = lnum + 1
  if body_line <= vim.api.nvim_buf_line_count(0)
     and not metadata.at_headline_p(body_line) then
    M.close_fold_at(body_line)
  end
end

---Close the innermost fold at LNUM (the subtree fold when LNUM is a
---headline, the body fold when it is a first body line).
---@param lnum integer
function M.close_fold_at (lnum)
  pcall(vim.cmd, string.format('%dfoldclose', lnum))
end

-- ── strip atoms, re-applying the folds they encode ───────────────

---Remove all 'folded'/'bodyFolded' atoms, re-folding what they
---described: collect the fold positions, unfold all (so edits behave),
---delete the atoms, then re-hide the bodyFolded entries and re-fold
---the parents of folded headlines. (Positions are line numbers; the
---marker edits stay within their lines, so no marker objects are
---needed where elisp needed them.)
function M.remove_folded_metadata ()
  local parent_lines = {}
  local parent_seen = {}
  local bodyfolded_lines = {}
  local last = vim.api.nvim_buf_line_count(0)
  for line = 1, last do
    if metadata.at_headline_p(line) then
      if M.headline_has_folded_in_view_p(line) then
        local level = metadata.outline_level(line)
        local parent = metadata.parent_headline_line(line, level)
        if parent and not parent_seen[parent] then
          parent_seen[parent] = true
          table.insert(parent_lines, parent) end
      end
      if M.headline_has_bodyfolded_in_view_p(line) then
        table.insert(bodyfolded_lines, line) end
    end
  end
  M.show_all()
  for line = 1, last do
    if metadata.at_headline_p(line) then
      if M.headline_has_folded_in_view_p(line) then
        metadata.edit_metadata_at_line(line,
          sexpr.read('(skg (DELETE folded))')) end
      if M.headline_has_bodyfolded_in_view_p(line) then
        metadata.edit_metadata_at_line(line,
          sexpr.read('(skg (DELETE bodyFolded))')) end
    end
  end
  for _, line in ipairs(bodyfolded_lines) do
    if metadata.at_headline_p(line) then M.hide_entry(line) end
  end
  for _, line in ipairs(parent_lines) do
    if metadata.at_headline_p(line) then M.close_fold_at(line) end
  end
end

return M
