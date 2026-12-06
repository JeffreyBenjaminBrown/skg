-- Integration test for the empty follower, nvim client. The Lua mirror of
-- test-emacs.el in this directory: open P, in owned2, whose content is
-- foreign N (holding N1 and N2); on N, run follow_empty, which asks for
-- the skgrepo, suggesting owned2, P's; take the suggestion. The follower F
-- lands in owned2: it follows N, has N's title and body, contains and
-- hides nothing, and is attributed. Neovim then shows F's view, where
-- N stands in F's followed-and-followers folder with N1 and N2 under it, and F has no
-- other child.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(40)

local content_view = require('skg.single_root_content_view')
local follow_empty = require('skg.follow_empty')

---The .skg files of owned2 but P's.
local function follows_in_owned2 ()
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

print('Starting empty-follow integration test...')

-- 1. Open P; its content is the foreign node N.
content_view.request_single_root_content_view_from_id('P')
local p_buf = T.wait_for(function () return buffer_rooted_at('P') end, 10)
T.check(p_buf, "P's view never appeared")
vim.api.nvim_set_current_buf(p_buf)
T.goto_line_containing('(gnid N)', "could not find N's headline")

-- 2. The command; the skgrepo prompt takes its default.
local prompts = {}
vim.fn.input = function (opts)
  table.insert(prompts, opts.prompt)
  return '' -- Enter, which takes the default
end
follow_empty.follow_empty()

-- 3. The follower lands in owned2, the suggestion.
T.check(T.wait_for(function () return #follows_in_owned2() == 1 end, 15),
        'no follower appeared in owned2; prompts ' .. vim.inspect(prompts))
T.check(#prompts == 1
        and prompts[1] == 'Repo for the clone "N-original" (default owned2): ',
        'the prompts were ' .. vim.inspect(prompts))
print("asked once, suggesting owned2, P's skgrepo")

-- 4. What the follower is, on disk.
local follow_file = follows_in_owned2()[1]
local follow_id = vim.fn.fnamemodify(follow_file, ':r')
local content = table.concat(
  vim.fn.readfile('data/owned/owned2/' .. follow_file), '\n')
for _, expected in ipairs({ 'title: N-original', "N's own words.",
                            'follows:\n- N', 'attribution:' }) do
  T.check(content:find(expected, 1, true),
          "the follower's file lacks " .. expected .. ':\n' .. content)
end
for _, absent in ipairs({ 'contains:', 'hides:' }) do
  T.check(not content:find(absent, 1, true),
          "the follower's file has " .. absent .. ':\n' .. content)
end
print('the follower follows N, with its title and body, containing and hiding nothing')

-- 5. Neovim shows the follower's view: N in its followed-and-followers folder, N1 and N2
--    under N, nothing else under the follower.
local f_buf = T.wait_for(function () return buffer_rooted_at(follow_id) end, 10)
T.check(f_buf, "the follower's view never appeared")
T.check(vim.api.nvim_get_current_buf() == f_buf,
        "the follower's view is not the one shown")
local text = T.buffer_text(f_buf)
local n_at, n_level = line_of(f_buf, 'N')
local folder_line = n_at and vim.api.nvim_buf_get_lines(
  f_buf, n_at - 2, n_at - 1, false)[1] or ''
T.check(n_level == 3 and folder_line:find('^%*%* %(skg.*followsFolder') ~= nil,
        "N should stand in the follower's followed-and-followers folder:\n" .. text)
local n1_at, n1_level = line_of(f_buf, 'N1')
local n2_at, n2_level = line_of(f_buf, 'N2')
T.check(n1_level == 4 and n2_level == 4 and n1_at > n_at and n2_at > n_at,
        'N1 and N2 should stand under N:\n' .. text)
local level_two = 0
for _, line in ipairs(vim.api.nvim_buf_get_lines(f_buf, 0, -1, false)) do
  if line:find('^%*%* ') then level_two = level_two + 1 end
end
T.check(level_two == 1,
        "the follower's one child should be its followed-and-followers folder:\n" .. text)
print("the follower's view shows N's children under N in its followed-and-followers folder")

T.pass('PASS: Empty-follow integration test successful!')
