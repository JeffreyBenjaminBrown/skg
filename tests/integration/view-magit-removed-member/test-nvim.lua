-- Integration test: skg.goto_git.goto_in_git_parent on a removed
-- member, nvim client. The Lua mirror of test-emacs.el in this
-- directory.
--
-- Graph at HEAD: a contains [b].
-- Worktree:      a contains [].
--
-- Phase 1: Open the diff view.
-- Phase 2: In its "all changes" buffer, b appears under a as a
--          removed member: write-protected, tagged (diff (rel removed)).
-- Phase 3: Call goto_git.goto_in_git_parent on b.
-- Phase 4: Verify a plain-diff buffer opened on a.skg (the parent)
--          and that b's removal is present in it.
--
-- DEVIATION: the nvim client has no magit; goto_in_git_parent shows
-- the parent file's first section in a plain diff buffer
-- (skg://git-diff/a.skg) instead of a magit-status buffer, and lands
-- on the first hunk line holding the child's ID, as magit's does.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(45)

local goto_git = require('skg.goto_git')

---@param timeout_secs number|nil
---@return integer|nil bufnr of the "all changes" buffer, once it shows a
local function find_all_changes_buffer (timeout_secs)
  return T.wait_for(function ()
    return T.first_buffer_where(function (buf)
      return vim.api.nvim_buf_get_name(buf):find(
               'diff-view: all changes', 1, true)
             and T.buffer_text(buf):find('(gnid a)', 1, true)
    end)
  end, timeout_secs)
end

---@param line string
---@return boolean does LINE show b as a removed member?
local function is_removed_member_line (line)
  return line:find('(gnid b)', 1, true) ~= nil
     and line:find('(diff (rel removed)', 1, true) ~= nil
end

print('=== SKG View-Magit-Removed-Member Integration Test ===')

-- PHASE 1: open the diff view.
print('=== PHASE 1: Open the diff view ===')
require('skg.diff_view').diffView_open()
local all_changes = find_all_changes_buffer()
if not all_changes then
  T.fail('Timeout waiting for the "all changes" buffer') end
T.check(true, 'The "all changes" buffer loaded')

-- PHASE 2: verify the removed member b.
print('=== PHASE 2: Verify removed member b ===')
do
  local found = false
  for _, line in ipairs(vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)) do
    if is_removed_member_line(line) then found = true break end
  end
  T.check(found, string.format('removed member b present. Buffer: %s',
                               T.buffer_text(all_changes)))
end

-- PHASE 3: call goto_in_git_parent on b.
print('=== PHASE 3: goto_in_git_parent on removed member b ===')
vim.api.nvim_set_current_buf(all_changes)
do
  local lines = vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)
  local member_line = nil
  for lnum, line in ipairs(lines) do
    if is_removed_member_line(line) then member_line = lnum break end
  end
  if not member_line then T.fail("Could not find the removed member's line") end
  vim.api.nvim_win_set_cursor(0, { member_line, 0 })
  print('  Positioned on: ' .. lines[member_line])
end
goto_git.goto_in_git_parent()
T.check(T.wait_for_response(20),
        'Timeout waiting for goto_in_git_parent response')

-- PHASE 4: verify the plain-diff buffer opened on a.skg, and that
-- b's removal is present in it.
print("=== PHASE 4: Verify diff on a.skg shows b's deletion ===")
local diff_buf = T.wait_for_buffer('skg://git-diff/a.skg', 5)
T.check(diff_buf ~= nil, "diff buffer opened for a.skg (the parent)")
if diff_buf then
  local cursor = vim.api.nvim_win_get_cursor(0)
  local cursor_line = vim.api.nvim_get_current_line()
  print(string.format('  Cursor at row %d: %s', cursor[1], cursor_line))
  T.check(cursor_line == '-- b',
          "cursor is on b's deletion line ('-- b')")
end

print('')
print('All view-magit-removed-member tests passed!')
T.pass()
