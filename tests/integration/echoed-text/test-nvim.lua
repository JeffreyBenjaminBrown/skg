-- Integration test for an echoing follower, nvim client. The Lua mirror
-- of test-emacs.el in this directory.
-- N is an original; C follows N and echoes its title and body, storing neither.
--  - A view of C shows N's title and body, and the view fact
--    '(echoed title body)'.
--  - Retitling N in N's view and saving redraws C's view, which shows
--    the new title, with the herald "≡".
--  - A child typed under C saves; run-test.sh then checks that C's
--    file holds no title.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(60)

local herald_rules = require('skg.herald_rules')
local heralds = require('skg.heralds')
local metadata = require('skg.metadata')

---The view buffer whose first headline is (gnid GNID), or nil.
local function view_rooted_at (gnid)
  local needle = '(gnid ' .. gnid .. ')'
  return T.first_buffer_where(function (buf)
    local first = vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or ''
    return vim.b[buf].skg_view_id ~= nil and first:find(needle, 1, true) ~= nil
  end)
end

local function first_line (buf)
  return vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or ''
end

local function ends_with (text, suffix)
  return text:sub(-#suffix) == suffix
end

local function open (gnid)
  require('skg.single_root_content_view').request_single_root_content_view_from_id(gnid)
  local buf = T.wait_for(function () return view_rooted_at(gnid) end, 10)
  T.check(buf, 'a view of ' .. gnid .. ' appeared')
  return view_rooted_at(gnid)
end

print('=== the herald rules ===')
herald_rules.request_herald_rules()
T.check(T.wait_for_response(10), 'the herald rule table arrived')

print('=== the views of N and C ===')
local n_buf = open('N')
-- C shows N's title, so its view's buffer name would be N's
-- ('content_view_buffer_name'), and skg.buffer reuses a buffer of the
-- same name ('open_org_buffer_from_text'): C's view would take N's
-- buffer. N's buffer is renamed first, so that both views stay open.
vim.api.nvim_buf_set_name(n_buf, 'skg://N, renamed by the test')
local c_buf = open('C')
T.check(c_buf ~= n_buf, "C's view has a buffer of its own")
do
  local line = first_line(c_buf)
  T.check(ends_with(line, ' The original title')
          and line:find('(echoed title body)', 1, true),
          "C's view shows N's title and the view fact: " .. T.buffer_text(c_buf))
  T.check(T.buffer_text(c_buf):find('\nThe original body.\n', 1, true),
          "C's view shows N's body")
end

print('=== retitling N ===')
vim.api.nvim_set_current_buf(n_buf)
do
  local line = first_line(n_buf)
  vim.api.nvim_buf_set_lines(n_buf, 0, 1, false,
    { line:sub(1, #line - #'The original title') .. 'A new title' })
end
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'the save of N was answered')
T.check(T.wait_for(function ()
          return ends_with(first_line(c_buf), ' A new title') end, 10),
        "C's view was redrawn with N's new title: " .. T.buffer_text(c_buf))
do
  local split = metadata.split_as_stars_metadata_title(first_line(c_buf))
  local herald = heralds.chunks_text(heralds.chunks_from_metadata(split.metadata))
  T.check(herald and herald:find('≡', 1, true) and not herald:find('≡?', 1, true),
          "C's herald shows ≡: " .. tostring(herald))
end

print('=== a child under C ===')
vim.api.nvim_set_current_buf(c_buf)
do
  local lines = vim.api.nvim_buf_get_lines(c_buf, 0, -1, false)
  local at = 2 -- past C's headline
  while at <= #lines and lines[at]:sub(1, 1) ~= '*' do at = at + 1 end -- past its body
  vim.api.nvim_buf_set_lines(c_buf, at - 1, at - 1, false,
                             { '** A reply typed under C' })
end
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'the save of C was answered')
T.check(T.wait_for(function ()
          return T.buffer_text(c_buf):find('A reply typed under C', 1, true) end, 10),
        "C's view keeps the child")
T.check(ends_with(first_line(c_buf), ' A new title'),
        "C still shows N's title: " .. T.buffer_text(c_buf))

T.pass('PASS: echoed-text integration test')
