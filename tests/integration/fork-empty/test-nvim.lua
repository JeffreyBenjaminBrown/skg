-- Integration test for the empty fork, nvim client. The Lua mirror of
-- test-emacs.el in this directory: open P, in owned2, whose content is
-- foreign N (holding N1 and N2); on N, run fork_empty, which asks for
-- the skgrepo, suggesting owned2, P's; take the suggestion. The fork F
-- lands in owned2: it forks N, has N's title and body, contains and
-- hides nothing, and is attributed. Neovim then shows F's view, where
-- N stands in F's forks folder with N1 and N2 under it, and F has no
-- other child.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(40)

local content_view = require('skg.single_root_content_view')
local fork_empty = require('skg.fork_empty')
local picker = require('skg.picker')

---The .skg files of owned2 but P's.
local function forks_in_owned2 ()
  local names = {}
  for _, path in ipairs(vim.fn.glob('data/owned/owned2/*.skg', false, true)) do
    local name = vim.fn.fnamemodify(path, ':t')
    if name ~= 'P.skg' then table.insert(names, name) end
  end
  return names
end

---A skg view buffer whose first line is GNID's headline, or nil.
local function buffer_rooted_at (gnid)
  return T.first_buffer_where(function (buf)
    local first = vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or ''
    return vim.b[buf].skg_view_id ~= nil
           and first:find('^%* ') ~= nil
           and first:find('(gnid ' .. gnid .. ')', 1, true) ~= nil
  end)
end

---The line number and level of BUF's headline of GNID, or nil.
local function line_of (buf, gnid)
  for number, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    local stars = line:match('^(%*+) ')
    if stars and line:find('(gnid ' .. gnid .. ')', 1, true) then
      return number, #stars end
  end
  return nil
end

print('Starting empty-fork integration test...')

-- 1. Open P; its content is the foreign node N.
content_view.request_single_root_content_view_from_id('P')
local p_buf = T.wait_for(function () return buffer_rooted_at('P') end, 10)
T.check(p_buf, "P's view never appeared")
vim.api.nvim_set_current_buf(p_buf)
T.goto_line_containing('(gnid N)', "could not find N's headline")

-- 2. The command; the skgrepo prompt takes its default.
local prompts = {}
picker.completing_read_with_cycle = function (prompt, _choices, _opts)
  table.insert(prompts, prompt)
  return '' -- Enter, which takes the default
end
fork_empty.fork_empty()

-- 3. The fork lands in owned2, the suggestion.
T.check(T.wait_for(function () return #forks_in_owned2() == 1 end, 15),
        'no fork appeared in owned2; prompts ' .. vim.inspect(prompts))
T.check(#prompts == 1
        and prompts[1] == 'Repo for the clone "N-original" (default owned2): ',
        'the prompts were ' .. vim.inspect(prompts))
print("asked once, suggesting owned2, P's skgrepo")

-- 4. What the fork is, on disk.
local fork_file = forks_in_owned2()[1]
local fork_id = vim.fn.fnamemodify(fork_file, ':r')
local content = table.concat(
  vim.fn.readfile('data/owned/owned2/' .. fork_file), '\n')
for _, expected in ipairs({ 'title: N-original', "N's own words.",
                            'forks:\n- N', 'attribution:' }) do
  T.check(content:find(expected, 1, true),
          "the fork's file lacks " .. expected .. ':\n' .. content)
end
for _, absent in ipairs({ 'contains:', 'hides:' }) do
  T.check(not content:find(absent, 1, true),
          "the fork's file has " .. absent .. ':\n' .. content)
end
print('the fork forks N, with its title and body, containing and hiding nothing')

-- 5. Neovim shows the fork's view: N in its forks folder, N1 and N2
--    under N, nothing else under the fork.
local f_buf = T.wait_for(function () return buffer_rooted_at(fork_id) end, 10)
T.check(f_buf, "the fork's view never appeared")
T.check(vim.api.nvim_get_current_buf() == f_buf,
        "the fork's view is not the one shown")
local text = T.buffer_text(f_buf)
local n_at, n_level = line_of(f_buf, 'N')
local folder_line = n_at and vim.api.nvim_buf_get_lines(
  f_buf, n_at - 2, n_at - 1, false)[1] or ''
T.check(n_level == 3 and folder_line:find('^%*%* %(skg.*forksFolder') ~= nil,
        "N should stand in the fork's forks folder:\n" .. text)
local n1_at, n1_level = line_of(f_buf, 'N1')
local n2_at, n2_level = line_of(f_buf, 'N2')
T.check(n1_level == 4 and n2_level == 4 and n1_at > n_at and n2_at > n_at,
        'N1 and N2 should stand under N:\n' .. text)
local level_two = 0
for _, line in ipairs(vim.api.nvim_buf_get_lines(f_buf, 0, -1, false)) do
  if line:find('^%*%* ') then level_two = level_two + 1 end
end
T.check(level_two == 1,
        "the fork's one child should be its forks folder:\n" .. text)
print("the fork's view shows N's children under N in its forks folder")

T.pass('PASS: Empty-fork integration test successful!')
