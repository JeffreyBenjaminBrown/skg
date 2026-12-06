-- Integration test: pushing the ancestry of a headline under, or on, a
-- mirror shown in place of its original ('push_ancestry'), the Neovim
-- half of test-emacs.el. See run-test.sh for the data. N2 stands in
-- N's place under P, and N, in N2's followed-and-followers folder, below it. From C and
-- N2 the push runs through N, which P contains and N2 follows, and the
-- chain from C pastes with that follow shown by N alone, 'N ~/ C'. From
-- that N it would reach N twice, which is no line: the push is refused.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(60)

print('=== SKG Push-Ancestry-Through-A-Mirror Integration Test ===')

local linkstack = require('skg.linkstack')
local push_ancestry = require('skg.push_ancestry')

---Put the cursor on the last line of BUF showing GNID.
local function cursor_on_last (buf, gnid)
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  for index = #lines, 1, -1 do
    if lines[index]:find('(gnid ' .. gnid .. ')', 1, true) then
      vim.api.nvim_win_set_cursor(0, { index, 0 })
      return end
  end
  T.fail('no headline shows ' .. gnid .. ':\n' .. T.buffer_text(buf))
end

---Push the ancestry of the last headline showing GNID; the pushed
---tree's text, pasted, its leaf keeping its label.
local function chain_pushed_from (buf, gnid)
  cursor_on_last(buf, gnid)
  T.state.linkstack = {}
  local ok, err = pcall(push_ancestry.push_ancestry)
  T.check(ok, 'the push from ' .. gnid .. ' is taken' .. (ok and '' or ', not refused: ' .. tostring(err)))
  local tree = T.state.linkstack[1]
  return linkstack.tree_text(tree, linkstack.tree_leaf(tree)[2])
end

require('skg.single_root_content_view')
  .request_single_root_content_view_from_id('R')
local buf = T.wait_for(function ()
  return T.first_buffer_where(function (candidate)
    return vim.b[candidate].skg_view_id
           and T.buffer_text(candidate):find('(gnid C)', 1, true)
  end)
end, 10)
T.check(buf, 'the view of R opened, showing C')
vim.api.nvim_set_current_buf(buf)
T.check(T.buffer_text(buf):find('%(gnid N2%) .*%(inPlaceOf N%)'),
        "N2 stands in N's place:\n" .. T.buffer_text(buf))
for _, case in ipairs({
    { 'C', '[[id:R][R]] / [[id:P][P]] / [[id:N][N]] ~/ [[id:C][C]]' },
    { 'N2', '[[id:R][R]] / [[id:P][P]] / [[id:N][N]] ~ [[id:N2][N]]' } }) do
  local pasted = chain_pushed_from(buf, case[1])
  T.check(pasted == case[2], string.format(
    'the chain pushed from %s pastes as %s (it pastes as %s)', case[1], case[2], pasted))
end
do -- From N, in N2's followed-and-followers folder, the chain reaches N twice.
  cursor_on_last(buf, 'N')
  T.state.linkstack = {}
  local ok, err = pcall(push_ancestry.push_ancestry)
  T.check(not ok and err == 'Cannot push this ancestry: it is not a line: it reaches N ("N") twice',
          'the push from N, which reaches N twice, is refused as no line'
          .. ' (it was ' .. (ok and 'taken' or 'refused as ' .. tostring(err)) .. ')')
  T.check(#T.state.linkstack == 0, 'the refused push from N pushes nothing')
end
cursor_on_last(buf, 'C')
T.state.linkstack = {}
push_ancestry.push_ancestry()
T.check(vim.deep_equal(T.state.linkstack[1],
  { 'R', 'R', nil,
    { { 'P', 'P', { 'contains', 'in' },
        { { 'N', 'N', { 'contains', 'in' },
            { { 'N2', 'N', { 'follows', 'out' },
                { { 'C', 'C', { 'contains', 'in' } } } } } } } } } }),
  'the tree pushed from C runs through N, which P contains and N2 follows:\n'
  .. vim.inspect(T.state.linkstack[1]))
T.pass()
