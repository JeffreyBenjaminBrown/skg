-- PURPOSE: Open the node whose .skg file is on the line of a directory
-- listing: 'dired_goto' (':SkgDiredGoto', '<localleader>gg' in netrw
-- and oil buffers, bound by plugin/skg.lua) and
-- 'dired_goto_and_close_this' (':SkgDiredGotoAndCloseThis',
-- '<localleader>GG'), which also closes the listing once the goto has
-- sent a request. The Lua port of 'skg-dired-goto' and
-- 'skg-dired-goto-and-close-this' (elisp/skg-id-search.el); netrw and
-- oil are Neovim's nearest to dired. Opening the view is skg.id_search's
-- 'goto_by_id'.

local id_search = require('skg.id_search')

local M = {}

---A .skg file's name, ID.skg; the capture is the ID.
M.skg_filename_pattern = '^([%w_%-]+)%.skg$'

---The name of the file on the cursor's line of the directory listing
---in the current buffer, wherever the cursor is on the line: netrw's
---word there, or oil's entry; nil elsewhere.
---@return string|nil
function M.filename_on_line ()
  local filetype = vim.bo.filetype
  if filetype == 'netrw' then
    local ok, word = pcall(vim.fn['netrw#Call'], 'NetrwGetWord')
    return ok and word ~= '' and word or nil end
  if filetype == 'oil' then
    local ok, oil = pcall(require, 'oil')
    local entry = ok and oil.get_cursor_entry() or nil
    return entry and entry.name or nil end
  return nil
end

---Open a content view of the node whose .skg file is on this line; on
---any other line, say "Not a .skg file".
---@return boolean sent whether it sent a request
function M.dired_goto ()
  local name = M.filename_on_line()
  local id = name and vim.fs.basename(name):match(M.skg_filename_pattern)
  if not id then
    vim.notify('Not a .skg file')
    return false end
  return id_search.goto_by_id(id)
end

---Like M.dired_goto, but also close the listing once the goto has sent
---a request (skg.id_search's 'goto_then_close').
function M.dired_goto_and_close_this ()
  id_search.goto_then_close(M.dired_goto)
end

return M
