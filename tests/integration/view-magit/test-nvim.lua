-- Integration test for skg-goto-in-magit, nvim client. The Lua
-- mirror of test-emacs.el in this directory.
--
-- DEVIATION: the nvim client has no magit; goto_git.goto_in_git
-- opens neogit, the nearest Neovim has, and lands on the file's line
-- in the first section that lists it, as magit's status does.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(30)

local goto_git = require('skg.goto_git')

local captured_notifications = {}
do
  local original_notify = vim.notify
  vim.notify = function (message, ...)
    table.insert(captured_notifications, message)
    return original_notify(message, ...)
  end
end

---@param needle string
---@return boolean was NEEDLE reported via vim.notify since the test began?
local function notified_containing (needle)
  for _, message in ipairs(captured_notifications) do
    if tostring(message):find(needle, 1, true) then return true end
  end
  return false
end

---The open content-view buffer whose text contains NEEDLE, waiting up
---to TIMEOUT_SECS. Port of the elisp tests' repeated
---(cl-find-if (derived-mode-p 'skg-content-view-mode) ...) idiom,
---using the skg_content_view buffer-local flag as the mode analog.
---@param needle string
---@param timeout_secs number|nil
---@return integer|nil bufnr
local function find_content_view_buffer_matching (needle, timeout_secs)
  return T.wait_for(function ()
    return T.first_buffer_where(function (buf)
      return vim.b[buf].skg_content_view
             and T.buffer_text(buf):find(needle, 1, true)
    end)
  end, timeout_secs)
end

print('=== SKG View-Magit Integration Test ===')

-- PHASE 0: connect and request a content view of x.
print('=== PHASE 0: Init and request content view ===')
require('skg.single_root_content_view').request_single_root_content_view_from_id('x')
local content_view = find_content_view_buffer_matching('(gnid x)')
if not content_view then T.fail('Timeout waiting for content view of x') end
T.check(true, 'Content view of x loaded')

-- PHASE 1: from line 1 (node x, modified file), neogit's status
-- should open with the cursor on x.skg's line among the unstaged
-- changes.
print('=== PHASE 1: goto_in_git from x (modified file) ===')
vim.api.nvim_set_current_buf(content_view)
vim.api.nvim_win_set_cursor(0, { 1, 0 })
print('Buffer content: ' .. T.buffer_text(content_view))
goto_git.goto_in_git()
T.check(T.wait_for_response(10), 'file path response for x arrived')
T.check(notified_containing('Point is on unstaged changes.'),
        "x's file is said to be among the unstaged changes")
local landed = T.wait_for(function ()
  return vim.bo.filetype:lower():find('neogit')
         and vim.api.nvim_get_current_line():find('x.skg', 1, true)
end, 10)
print('Neogit line at point: ' .. vim.api.nvim_get_current_line())
T.check(landed, "neogit's status opened with the cursor on x.skg's line")
T.check(vim.api.nvim_get_current_line():lower():find('modified', 1, true),
        "the line says x.skg is modified")

-- PHASE 2: from line 2 (node y, unchanged file), the client should
-- say the file has not changed.
print('=== PHASE 2: goto_in_git from y (unchanged file) ===')
vim.api.nvim_set_current_buf(content_view)
vim.api.nvim_win_set_cursor(0, { 2, 0 })
print('Line 2: ' .. vim.api.nvim_get_current_line())
goto_git.goto_in_git()
T.check(T.wait_for_response(10), 'file path response for y arrived')
T.check(notified_containing('neogit: y.skg has not changed.'),
        'y.skg is said to have not changed')

print('')
print('All view-magit tests passed!')
T.pass()
