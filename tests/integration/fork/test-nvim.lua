-- Integration test for the fork gesture and its confirmation stage,
-- nvim client. The Lua mirror of test-emacs.el in this directory:
-- open owned P (whose content is foreign N, drawn editable); edit N's
-- title; save -> a fork-confirmation buffer appears and nothing
-- commits; approve -> the clone is created (forking N), with N's
-- content N1 and N2, and immediately shown in N's place when P
-- re-renders.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(40)

local content_view = require('skg.single_root_content_view')
local set_repo = require('skg.set_repo')
local save = require('skg.save')
local save_confirmations = require('skg.save.confirmations')

print('Starting fork integration test...')

-- 1. Open the owned container P; its content is the foreign node N.
content_view.request_single_root_content_view_from_id('P')
local p_buf = T.wait_for(function () return T.view_buffer_showing('P') end, 10)
T.check(p_buf, "P's view never appeared")
vim.api.nvim_set_current_buf(p_buf)
T.check(T.buffer_text(p_buf):find('(gnid N)', 1, true),
        "P's view does not show its foreign content N")

-- 2. Edit the title of N, which P's view draws editable -- the fork
--    gesture.
local n_line = T.goto_line_containing('(gnid N) (skgRepos (nodeRepo foreign))',
  "could not find N's headline")
local n_line_text =
  vim.api.nvim_buf_get_lines(p_buf, n_line - 1, n_line, false)[1]
T.check(not n_line_text:find('writeProtected', 1, true),
        "N, P's content, is drawn editable: " .. n_line_text)
local n_line_edited = n_line_text:gsub('N%-original', 'N-edited')
vim.api.nvim_buf_set_lines(p_buf, n_line - 1, n_line, false,
                           { n_line_edited })

-- 3. Save -> fork-confirmation (nothing committed).
save.request_save_buffer()

-- 4. The confirmation buffer appears and lists N.
local confirm_buf = T.wait_for_buffer('skg://SKG Fork Confirmation', 10)
T.check(confirm_buf, 'no fork-confirmation buffer appeared')
vim.api.nvim_set_current_buf(confirm_buf)
local confirm_text = T.buffer_text(confirm_buf)
T.check(confirm_text:find('(gnid N)', 1, true),
        'confirmation buffer does not list N')
T.check(confirm_text:find('Fork confirmation', 1, true),
        'confirmation buffer lacks its header')
print('fork-confirmation buffer lists N')

-- 5. Pick the clone's skgrepo (required), then approve.
local clone_line = T.goto_line_starting_with('* (skg node (skgRepos (nodeRepo ',
  'could not find the clone-to-be headline')
set_repo.change_repo_at_line(clone_line, 'owned')
save_confirmations.approve_fork()

-- 6. The fork commits and P immediately replaces N with the clone.
-- The clone itself now carries its outbound fork. Match the
-- commit-signal facts as substrings, not the whole rels form.
local committed = T.wait_for(function ()
  local buf = T.view_buffer_showing('P')
  if not buf then return false end
  local s = T.buffer_text(buf)
  return s:find('(forks (out 1))', 1, true)
     and s:find('(inPlaceOf N)', 1, true)
     and s:find('N-edited', 1, true)
end, 10)
T.check(committed, 'the fork did not commit after approval')
local p_text = T.buffer_text(T.view_buffer_showing('P'))
T.check(p_text:find('(gnid N1)', 1, true) and p_text:find('(gnid N2)', 1, true),
        "the clone keeps N's content N1 and N2:\n" .. p_text)
print('fork committed and immediately replaced N with its clone')

T.pass('PASS: Fork integration test successful!')
