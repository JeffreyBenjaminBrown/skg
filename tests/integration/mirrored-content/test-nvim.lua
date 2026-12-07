-- Integration test for the mirrored-content folder ('<localleader>lf'),
-- nvim client. The Lua mirror of test-emacs.el in this directory;
-- run-test.sh describes the data and the steps.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(90)

local lock = require('skg.lock')

local leader = vim.api.nvim_replace_termcodes(
  vim.g.maplocalleader or '\\', true, false, true)

local notified = {}
local real_notify = vim.notify
vim.notify = function (message, level)
  table.insert(notified, message)
  real_notify(message, level)
end

-- A space may follow: the redraw that moves the focus off an untitled
-- headline leaves one there ('format_headline'; the final review's F10).
local FOLDER = '%(skg %(vnid [%l%d]+%) mirroredContentFolder%) ?$'
local HIDDEN = '%(skg %(vnid [%l%d]+%) hiddenMirroredContentFolder.*'
local KEPT = '%(skg %(vnid [%l%d]+%) integratedMirroredContentFolder.*'

---The numbers and texts of BUF's headline lines of LEVEL stars whose
---rest (after the stars and a space) matches the Lua pattern PATTERN.
local function lines_matching (buf, level, pattern)
  local found = {}
  local prefix = string.rep('*', level) .. ' '
  for number, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    if line:sub(1, #prefix) == prefix
       and line:sub(#prefix + 1, #prefix + 1) ~= '*'
       and line:sub(#prefix + 1):match('^' .. pattern) then
      table.insert(found, { number = number, text = line })
    end
  end
  return found
end

---The one such line, or nil; fails when there are several.
local function line_matching (buf, level, pattern)
  local found = lines_matching(buf, level, pattern)
  if #found > 1 then
    T.fail(string.format('%d lines match %s in:\n%s', #found, pattern,
                         T.buffer_text(buf))) end
  return found[1]
end

local function require_line (buf, level, pattern)
  local found = line_matching(buf, level, pattern)
  if not found then
    T.fail(string.format('no line of %d stars matches %s in:\n%s', level,
                         pattern, T.buffer_text(buf))) end
  return found
end

---The headline of the node titled TITLE at LEVEL stars.
local function node_line (buf, level, title)
  return require_line(buf, level, '%(skg .*%) ' .. vim.pesc(title) .. '$')
end

local function wait_for_saves ()
  T.check(T.wait_for(function ()
    return lock.stream_in_progress == nil
           and T.state.lp_pending_count == 0 end, 30),
          'the saves ended')
end

local function x_file ()
  local handle = assert(io.open(os.getenv('SKG_TEST_MAIN_DIR') .. '/x.skg'))
  local text = handle:read('*a')
  handle:close()
  return text
end

require('skg.single_root_content_view')
  .request_single_root_content_view_from_id('x')
local buf = T.wait_for_buffer('skg://x')
if not buf then T.fail('no view of x') end
T.wait_for_response()
vim.api.nvim_set_current_buf(buf)
print('The view:\n' .. T.buffer_text(buf))
T.check(line_matching(buf, 2, FOLDER) == nil,
        'a fresh view draws no mirrored-content folder')

-- <localleader>lf on x
vim.api.nvim_win_set_cursor(0, { 1, 0 })
vim.api.nvim_feedkeys(leader .. 'lf', 'x', false)
require('skg.save').request_save_buffer()
wait_for_saves()
print('After <localleader>lf:\n' .. T.buffer_text(buf))
T.check(not vim.bo[buf].modified, 'the view is saved')
require_line(buf, 2, '%(skg %(vnid [%l%d]+%) followsFolder%)$')
require_line(buf, 2, FOLDER)
for _, title in ipairs({ 'N', 'T', 'y', 'z' }) do
  T.check(node_line(buf, 3, title).text:find('writeProtected', 1, true),
          title .. ' is write-protected') end
T.check(line_matching(buf, 4, '%(skg .*%) yc$') == nil,
        'nothing is drawn under the write-protected y')
local hidden = require_line(buf, 3, HIDDEN)
T.check(node_line(buf, 4, 'w').number == hidden.number + 1,
        'w stands in the hidden subfolder')
T.check(hidden.number == require_line(buf, 2, FOLDER).number + 1,
        'the hidden subfolder stands first in the folder')
local kept = require_line(buf, 3, KEPT)
T.check(kept.number == node_line(buf, 4, 'w').number + 1,
        'the folder of what you keep elsewhere follows the hidden subfolder')
T.check(node_line(buf, 4, 'v').number == kept.number + 1
          and node_line(buf, 4, 'v').text:find('writeProtected', 1, true),
        'v, write-protected, stands in the folder of what you keep elsewhere')
T.check(line_matching(buf, 3, '%(skg .*%) v$') == nil,
        'v stands among the novel members no more')
T.check(node_line(buf, 3, 'y').number == node_line(buf, 3, 'z').number + 1,
        "y follows z (reverse priority: T's z, then N's y)")
T.check(node_line(buf, 2, 'a').number == node_line(buf, 3, 'y').number + 1,
        "a, x's first child, follows y, the folder's last line")

-- <localleader>ic<localleader>se on the folder, then a save
local hidden_before = hidden.text
vim.api.nvim_win_set_cursor(0, { require_line(buf, 2, FOLDER).number, 0 })
vim.api.nvim_feedkeys(leader .. 'ic' .. leader .. 'se', 'x', false)
T.check(notified[#notified] == 'Ran RequestEditable on 2 children',
        'it said it ran RequestEditable on 2 children (it said: '
        .. tostring(notified[#notified]) .. ')')
for _, title in ipairs({ 'y', 'z' }) do
  T.check(node_line(buf, 3, title).text:find('(viewRequests editableView)', 1, true),
          title .. ' carries an editable-view request') end
T.check(require_line(buf, 3, HIDDEN).text == hidden_before,
        "the hidden subfolder's headline is unchanged")
require('skg.save').request_save_buffer()
wait_for_saves()
print('After the save:\n' .. T.buffer_text(buf))
T.check(not vim.bo[buf].modified, 'the view is saved')
for _, title in ipairs({ 'y', 'z' }) do
  T.check(not node_line(buf, 3, title).text:find('writeProtected', 1, true),
          title .. ' is editable') end
node_line(buf, 4, 'yc')
T.check(vim.api.nvim_buf_get_lines(buf, node_line(buf, 3, 'y').number,
                                   node_line(buf, 3, 'y').number + 1, false)[1]
          == 'A reply of theirs.',
        "y's body is drawn under it")
T.check(require_line(buf, 3, HIDDEN).text == hidden_before,
        "the hidden subfolder's headline is unchanged after the save")

-- y, with what stands under it, moved directly under x, then a save
do
  -- y is the folder's last member: its subtree ends where a, x's
  -- first child, begins.
  local y_start = node_line(buf, 3, 'y').number
  local a_start = node_line(buf, 2, 'a').number
  local subtree = vim.api.nvim_buf_get_lines(buf, y_start - 1, a_start - 1, false)
  for index, line in ipairs(subtree) do
    if line:match('^%*') then subtree[index] = line:sub(2) end
  end
  vim.api.nvim_buf_set_lines(buf, y_start - 1, a_start - 1, false, {})
  vim.api.nvim_buf_set_lines(buf, -1, -1, false, subtree)
end
print('Before the save:\n' .. T.buffer_text(buf))
require('skg.save').request_save_buffer()
wait_for_saves()
print('After the save:\n' .. T.buffer_text(buf))
T.check(not vim.bo[buf].modified, 'the view is saved')
T.check(x_file():find('\ncontains:\n%- a\n%- y\n') ~= nil,
        'x.skg contains y:\n' .. x_file())
node_line(buf, 2, 'y')
T.check(line_matching(buf, 3, '%(skg .*%) y$') == nil,
        'the folder no longer lists y')

-- The folder's headline deleted with everything under it, then a save:
-- dismissed, the followed-and-followers folder beside it drawn afresh
do
  local folder_start = require_line(buf, 2, FOLDER).number
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local folder_end = #lines
  for number = folder_start + 1, #lines do
    if lines[number]:match('^%*%* ') or lines[number]:match('^%* ') then
      folder_end = number - 1
      break
    end
  end
  vim.api.nvim_buf_set_lines(buf, folder_start - 1, folder_end, false, {})
end
print('Before the save:\n' .. T.buffer_text(buf))
require('skg.save').request_save_buffer()
wait_for_saves()
print('After the save:\n' .. T.buffer_text(buf))
T.check(not vim.bo[buf].modified, 'the view is saved')
T.check(line_matching(buf, 2, FOLDER) == nil, 'the folder is dismissed')
for _, title in ipairs({ 'N', 'T' }) do
  T.check(not node_line(buf, 3, title).text:find('writeProtected', 1, true),
          title .. ' is drawn afresh, editable') end
T.check(node_line(buf, 4, 'z').number == node_line(buf, 3, 'T').number + 1,
        'z, T\'s content, stands under T')

-- <localleader>lf on x again: the folder lists z again
vim.api.nvim_win_set_cursor(0, { 1, 0 })
vim.api.nvim_feedkeys(leader .. 'lf', 'x', false)
require('skg.save').request_save_buffer()
wait_for_saves()
print('After <localleader>lf:\n' .. T.buffer_text(buf))
require_line(buf, 2, FOLDER)
T.check(node_line(buf, 3, 'z').text:find('writeProtected', 1, true),
        'the folder lists z, write-protected')

-- z's line deleted ('dd' on its folded line), then a save: x hides z,
-- and the save says so
vim.api.nvim_win_set_cursor(0, { node_line(buf, 3, 'z').number, 0 })
vim.cmd('normal! dd')
print('Before the save:\n' .. T.buffer_text(buf))
local notified_before = #notified
require('skg.save').request_save_buffer()
wait_for_saves()
print('After the save:\n' .. T.buffer_text(buf))
T.check(not vim.bo[buf].modified, 'the view is saved')
T.check(x_file():find('\nhides:\n%- w\n%- z\n') ~= nil, 'x.skg hides z:\n' .. x_file())
local reported = false
for index = notified_before + 1, #notified do
  if notified[index]:find("Hides 'z' from 'x', as content of 'T'. If you moved 'z'"
                          .. " into another view rather than deleting it, unhide it:"
                          .. " open a mirror holding it in the followed-and-followers folder of 'x' for"
                          .. " editing, and move 'z' out of the folder of what 'x'"
                          .. " hides in that mirror.", 1, true) then
    reported = true end
end
T.check(reported, 'the save reported the hide; it said: '
        .. table.concat(vim.list_slice(notified, notified_before + 1), '\n'))
node_line(buf, 4, 'z')
T.check(line_matching(buf, 3, '%(skg .*%) z$') == nil,
        'z stands among the novel members no more')

-- v with what stands under it deleted from the folder of what you keep
-- elsewhere, then a save: refused, naming it
local x_before = x_file()
do
  local v_start = node_line(buf, 4, 'v').number
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local v_end = #lines
  for number = v_start + 1, #lines do
    local stars = lines[number]:match('^(%*+) ')
    if stars and #stars <= 4 then
      v_end = number - 1
      break
    end
  end
  vim.api.nvim_buf_set_lines(buf, v_start - 1, v_end, false, {})
end
print('Before the save:\n' .. T.buffer_text(buf))
require('skg.save').request_save_buffer()
T.wait_for_response()
local error_buf = T.wait_for_buffer(
  'skg://SKG Save Errors - Inconsistencies Found', 10)
if not error_buf then T.fail('no error buffer') end
local errors = T.buffer_text(error_buf)
print('The errors:\n' .. errors)
T.check(errors:find('NOTHING WAS SAVED', 1, true) ~= nil,
        'the errors say nothing was saved')
T.check(errors:find("'v' left the folder of the mirrored content of 'x' you keep elsewhere",
                    1, true) ~= nil,
        'the errors name v')
T.check(x_file() == x_before, 'x.skg is as it was')
T.pass('PASS: <localleader>lf drew the folders; <localleader>ic<localleader>se'
       .. ' and a save made every member editable; a member moved under x was'
       .. ' integrated; the folder dismissed drew the followed-and-followers folder afresh;'
       .. ' a member deleted was hidden, the save saying so; a deletion of'
       .. ' what you keep elsewhere was refused, writing nothing')
