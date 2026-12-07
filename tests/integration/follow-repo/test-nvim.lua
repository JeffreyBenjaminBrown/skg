-- Integration test for the follow-confirmation buffer's editable clone
-- skgrepo, nvim client. The Lua mirror of test-emacs.el in this
-- directory: open owned P (whose content is foreign N); make N
-- editable and edit its title; save -> a follow-confirmation buffer.
-- The clone's skgrepo is inferred as "owned"; rotate it to "owned2" in
-- the confirmation buffer, then approve. The clone must land in
-- "owned2" (the rotated skgrepo), not in "owned".

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(40)

local content_view = require('skg.single_root_content_view')
local request_repo = require('skg.request_repo')
local save = require('skg.save')
local save_confirmations = require('skg.save.confirmations')

---Names of the .skg files directly inside DIR (relative to the test's
---working directory), or {} if DIR does not exist.
local function skg_files_in (dir)
  if vim.fn.isdirectory(dir) == 0 then return {} end
  local names = {}
  for _, path in ipairs(vim.fn.glob(dir .. '/*.skg', false, true)) do
    table.insert(names, vim.fn.fnamemodify(path, ':t'))
  end
  return names
end

print('Starting follow repo-rotation integration test...')

-- 1. Open owned P; its content is the foreign node N.
content_view.request_single_root_content_view_from_id('P')
local p_buf = T.wait_for(function () return T.view_buffer_showing('P') end, 10)
T.check(p_buf, "P's view never appeared")
vim.api.nvim_set_current_buf(p_buf)

-- 2. Edit the title of N, which P's view draws editable -- the follow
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

-- 3. Save -> follow-confirmation (nothing committed).
save.request_save_buffer()

-- 4. The confirmation buffer appears. Rotate the clone-to-be's skgrepo
--    from the inferred "owned" to "owned2", then approve.
local confirm_buf = T.wait_for_buffer('skg://SKG Follow Confirmation', 10)
T.check(confirm_buf, 'no follow-confirmation buffer appeared')
vim.api.nvim_set_current_buf(confirm_buf)
-- The server always pre-fills the PICK-A-REPO placeholder and only
-- suggests the inferred skgrepo in a comment line (follow.rs; documented
-- in COMMANDS.org and glossary.org), as the elisp original asserts too.
local confirmation_text = T.buffer_text(confirm_buf)
T.check(confirmation_text:find('(skgRepos (nodeRepo PICK-A-REPO))', 1, true),
        'clone-to-be carries the PICK-A-REPO placeholder')
T.check(confirmation_text:find('Suggested repo for the clone'
                               .. ' below: owned', 1, true),
        "the inferred repo 'owned' is suggested in the comment")
-- Move to the clone-to-be parent (the first, level-1 headline) and
-- rotate its skgrepo -- what <localleader>ss does interactively.
local clone_line = T.goto_line_starting_with('* (skg',
  'could not find the clone-to-be headline')
request_repo.change_repo_at_line(clone_line, 'owned2')
T.check(T.buffer_text(confirm_buf):find('(skgRepos (nodeRepo owned2))', 1, true),
        'rotation did not set repo owned2')
print("rotated the clone's repo to owned2")

-- 5. Approve: re-save the source buffer with the chosen skgrepo.
save_confirmations.approve_follow()

-- 6. The clone must land in owned2 (rotated), not owned (inferred).
local committed = T.wait_for(function ()
  return #skg_files_in('data/owned/owned2') == 1
end, 10)
T.check(committed, string.format(
  'no clone appeared in owned2; owned2=%s owned=%s',
  vim.inspect(skg_files_in('data/owned/owned2')),
  vim.inspect(skg_files_in('data/owned/owned'))))

local owned_files = skg_files_in('data/owned/owned')
T.check(#owned_files == 1 and owned_files[1] == 'P.skg', string.format(
  'owned should still hold only P.skg (the clone went to owned2), got %s',
  vim.inspect(owned_files)))

local clone_full_path = vim.fn.glob('data/owned/owned2/*.skg', false, true)[1]
local clone_content = table.concat(vim.fn.readfile(clone_full_path), '\n')
T.check(clone_content:find('\nfollows:', 1, true),
        'the clone in owned2 should follow N')
T.check(clone_content:find('\n- N1\n', 1, true) and clone_content:find('\n- N2', 1, true),
        "the clone keeps N's content N1 and N2:\n" .. clone_content)
print('the clone landed in the rotated repo owned2 and follows N')

T.pass('PASS: Follow repo-rotation integration test successful!')
