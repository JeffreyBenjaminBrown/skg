-- Integration test for ':SkgGotoMostFocused', ':SkgGotoLeastFocused'
-- and ':SkgGotoAsRoot', nvim client. The Lua mirror of test-emacs.el
-- in this directory. The graph is a chain: a contains b, b contains
-- c, and b's body links to c.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(60)

local id_search = require('skg.id_search')

local said = nil -- what the client last said through vim.notify
vim.notify = function (message) said = tostring(message) end

---@return integer[] the view buffers now open
local function views ()
  local found = {}
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(buf)
       and vim.b[buf].skg_view_id ~= nil then
      table.insert(found, buf) end
  end
  return found
end

---Show BUF with the cursor at the start of the first TEXT in it.
---@param buf integer
---@param text string
local function put_cursor (buf, text)
  vim.api.nvim_set_current_buf(buf)
  for i, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    local start = line:find(text, 1, true)
    if start then
      vim.api.nvim_win_set_cursor(0, { i, start - 1 })
      return
    end
  end
  T.fail('No ' .. text .. ' in buffer:\n' .. T.buffer_text(buf))
end

---@return string the line the cursor is on, in the current buffer
local function cursor_line ()
  return vim.api.nvim_get_current_line()
end

---Whether BUF is shown, with the cursor on a headline of the node GNID.
---@param buf integer
---@param gnid string
---@return boolean
local function on_headline_of (buf, gnid)
  return vim.api.nvim_get_current_buf() == buf
         and cursor_line():match(
               '^%*+ %(skg %(vnid [%l%d]+%) node %(gnid ' .. gnid .. '%)')
             ~= nil
end

---Call GOTO, which must open one view more than VIEWS_BEFORE.
---@param where string
---@param goto_fn fun()
---@param views_before integer[]
---@return integer the view opened
local function opens_view (where, goto_fn, views_before)
  local known = {}
  for _, buf in ipairs(views_before) do known[buf] = true end
  goto_fn()
  local opened = T.wait_for(function ()
    for _, buf in ipairs(views()) do
      if not known[buf] then return buf end
    end
    return nil
  end, 10)
  if not opened then
    T.fail('[' .. where .. '] no view opened; the client said: '
           .. tostring(said)) end
  T.wait_for_response(10)
  return opened
end

---Call GOTO, which must show BUF with the cursor on the headline of
---GNID and open no view beyond VIEWS_BEFORE.
---@param where string
---@param goto_fn fun()
---@param buf integer
---@param gnid string
---@param views_before integer[]
local function lands (where, goto_fn, buf, gnid, views_before)
  goto_fn()
  if not T.wait_for(function () return on_headline_of(buf, gnid) end, 10) then
    T.fail('[' .. where .. '] expected the cursor on the headline of '
           .. gnid .. ' in ' .. vim.api.nvim_buf_get_name(buf)
           .. ', but ' .. vim.api.nvim_buf_get_name(0)
           .. ' shows, at: ' .. cursor_line()
           .. '\nThe client said: ' .. tostring(said)) end
  T.wait_for_response(10)
  if #views() ~= #views_before then
    T.fail('[' .. where .. '] a view opened') end
end

print('Starting goto-focus integration test...')

-- 1. As root, a node no view shows gets a view.
local view_a = opens_view('1',
  function () id_search.goto_by_id('a', true) end, {})
print('ok 1: a view of a opened')

-- 2. From c's own headline, its most focused occurrence is that
-- headline: nothing moves, nothing opens, and a message says so.
put_cursor(view_a, '*** (skg')
said = nil
id_search.goto_most_focused()
if not T.wait_for(function ()
     return said and said:find('Already at its most focused', 1, true)
   end, 10) then
  T.fail('[2] expected "Already at ...", heard: ' .. tostring(said)) end
if not (on_headline_of(view_a, 'c') and #views() == 1) then
  T.fail('[2] the cursor moved, or a view opened') end
print('ok 2: most focused, from the only occurrence, stays put')

-- 3. As root, from b's headline in the view of a: b is a root of no
-- view, so a view of b opens, though a view shows b.
put_cursor(view_a, '** (skg')
local view_b = opens_view('3', id_search.goto_as_root, { view_a })
print('ok 3: as root opened a view of b')

-- 4. Most focused, from c's headline in the view of a: c stands two
-- levels below a and one below b, so the view of b is shown.
put_cursor(view_a, '*** (skg')
lands('4', id_search.goto_most_focused, view_b, 'c', { view_a, view_b })
print('ok 4: most focused went to c under b')

-- 5. Least focused, from the link to c in b's body, in the view of
-- b: the view of a is shown.
put_cursor(view_b, '[[id:c]')
lands('5', id_search.goto_least_focused, view_a, 'c', { view_a, view_b })
print('ok 5: least focused went to c under a, from a link')

-- 6. As root, from c's headline: a view of c opens. From then on, as
-- root and most focused both go to that root.
local view_c = opens_view('6', id_search.goto_as_root, { view_a, view_b })
put_cursor(view_a, '*** (skg')
lands('6, as root', id_search.goto_as_root, view_c, 'c',
      { view_a, view_b, view_c })
put_cursor(view_b, '[[id:c]')
lands('6, most focused', id_search.goto_most_focused, view_c, 'c',
      { view_a, view_b, view_c })
print('ok 6: a root is the most focused occurrence')

-- 7. With only the view of c open, b stands there among c's
-- containers alone, which is no occurrence to reuse: most focused,
-- from that line, opens a view of b.
vim.api.nvim_set_current_buf(view_c)
vim.api.nvim_buf_delete(view_a, { force = true })
vim.api.nvim_buf_delete(view_b, { force = true })
put_cursor(view_c, '(gnid b)')
local view_b_again = opens_view('7', id_search.goto_most_focused, { view_c })
local first_line = vim.api.nvim_buf_get_lines(view_b_again, 0, 1, false)[1]
if not first_line:match('^%* %(skg %(vnid [%l%d]+%) node %(gnid b%)') then
  T.fail('[7] the view opened is not rooted at b:\n'
         .. T.buffer_text(view_b_again)) end
print("ok 7: a line among c's containers was not reused")

-- 8. Most focused and close this, from the root of the view of b,
-- the one occurrence of b to reuse: the view is closed, so the goto
-- cannot land in it, and a view of b opens anew.
put_cursor(view_b_again, '* (skg')
local reopened = opens_view('8', id_search.goto_most_focused_and_close_this,
                            { view_c, view_b_again })
if vim.api.nvim_buf_is_valid(view_b_again) then
  T.fail('[8] the view it was called from stayed open') end
first_line = vim.api.nvim_buf_get_lines(reopened, 0, 1, false)[1]
if not first_line:match('^%* %(skg %(vnid [%l%d]+%) node %(gnid b%)') then
  T.fail('[8] the view opened is not rooted at b:\n'
         .. T.buffer_text(reopened)) end
print('ok 8: closing the view it would land in, the goto opened another')

T.pass()
