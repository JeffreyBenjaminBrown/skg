-- Integration test for '<localleader>ic' (skg.iterate), nvim client.
-- The Lua mirror of test-emacs.el in this directory; run-test.sh
-- describes the fixtures and the steps.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(60)

local lock = require('skg.lock')

local leader = vim.api.nvim_replace_termcodes(
  vim.g.maplocalleader or '\\', true, false, true)

local notified = {}
local real_notify = vim.notify
vim.notify = function (message, level)
  table.insert(notified, message)
  real_notify(message, level)
end

---The line of BUF at LEVEL stars titled TITLE, or nil.
local function child_line (buf, level, title)
  local pattern = '^' .. string.rep('%*', level) .. ' %(skg .*%) '
    .. vim.pesc(title) .. '$'
  for _, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    if line:match(pattern) then return line end
  end
  return nil
end

---Check that each of Child a, b and c at LEVEL stars does (PRESENT)
---or does not carry NEEDLE.
local function check_each_child (buf, level, needle, present, what)
  for _, title in ipairs({ 'Child a', 'Child b', 'Child c' }) do
    local line = child_line(buf, level, title)
    if not line then
      T.fail(string.format('no %s at level %d in:\n%s',
                           title, level, T.buffer_text(buf))) end
    T.check((line:find(needle, 1, true) ~= nil) == present,
            string.format('%s %s %s', title,
                          present and 'has' or 'lacks', what))
  end
end

local function wait_for_saves ()
  T.check(T.wait_for(function ()
    return lock.stream_in_progress == nil
           and T.state.lp_pending_count == 0 end, 30),
          'the saves ended')
end

require('skg.single_root_content_view')
  .request_single_root_content_view_from_id('top')
local buf = T.wait_for_buffer('skg://Top')
if not buf then T.fail('no view of Top') end
T.wait_for_response()
vim.api.nvim_set_current_buf(buf)
print('The view:\n' .. T.buffer_text(buf))
check_each_child(buf, 2, 'writeProtected', false, 'writeProtected under Top')
check_each_child(buf, 3, 'writeProtected', true, 'writeProtected under Mirror')

T.goto_line_containing(') Mirror', 'no Mirror headline')
vim.api.nvim_feedkeys(leader .. 'ic' .. leader .. 'se', 'x', false)
check_each_child(buf, 3, '(viewRequests editableView)', true,
                 'an editable-view request')
T.check(vim.api.nvim_get_current_line():find('(gnid mirror)', 1, true),
        'the cursor is back on Mirror')
T.check(notified[#notified] == 'Ran RequestEditable on 3 children',
        'it said it ran RequestEditable on 3 children')

require('skg.save').request_save_buffer()
wait_for_saves()
print('After the save:\n' .. T.buffer_text(buf))
check_each_child(buf, 3, 'writeProtected', false, 'writeProtected under Mirror')
check_each_child(buf, 2, 'writeProtected', true, 'writeProtected under Top')

T.goto_line_containing(') Mirror', 'no Mirror headline')
vim.api.nvim_feedkeys(leader .. 'ic' .. leader .. 'la', 'x', false)
T.check(notified[#notified] == 'Ran ShowFolderOfAliases on 3 children',
        'it said it ran ShowFolderOfAliases on 3 children')
T.check(vim.bo[buf].modified, 'the folder requests left the view unsaved')
require('skg.save').request_save_buffer()
wait_for_saves()
print('After the folder requests:\n' .. T.buffer_text(buf))
local folders = 0
for _, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
  if line:match('^%*%*%*%* %(skg %(vnid [%l%d]+%) aliasFolder') then
    folders = folders + 1 end
end
T.check(folders == 3, 'an alias folder under each of the three children')
T.check(not vim.bo[buf].modified, 'the view is saved')
T.pass('PASS: <localleader>ic made each child editable, then asked for'
       .. ' three folders, which one save drew')
