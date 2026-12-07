-- Integration test for the explicit follow gesture
-- (skg.views.follow_node), nvim client. The Lua mirror of
-- test-emacs.el in this directory: open owned container Q (whose
-- content is the owned M):
--  - follow_node on M only writes the request: no confirmation
--    appears until the buffer is saved;
--  - the save -> a follow-confirmation buffer; APPROVE -> the
--    clone is created (follows M) and, M standing as itself in the one
--    skgrepo that holds both, shown in M's followed-and-followers folder on reopen;
--  - on a second node M2, follow_node and a save -> DECLINE strips the lingering
--    (viewRequests follow) atom and commits nothing.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(60)

local content_view = require('skg.single_root_content_view')
local request_repo = require('skg.request_repo')
local save_confirmations = require('skg.save.confirmations')
local view_requests = require('skg.views')

---The live buffer named NAME, or nil. No polling -- for asserting the
---absence of a buffer that should never appear.
local function find_buffer_named (name)
  return T.first_buffer_where(function (buf)
    return vim.api.nvim_buf_get_name(buf) == name end)
end

---Move the cursor onto the headline carrying (gnid ID) (skgRepos (nodeRepo owned)) in
---the current buffer. Fails the test if it is not found.
local function goto_owned_headline (gnid)
  return T.goto_line_containing(
    string.format('(gnid %s) (skgRepos (nodeRepo owned))', gnid),
    string.format("could not find %s's headline", gnid))
end

print('Starting explicit-follow integration test...')

-- 1. Open the owned container Q; its content is the owned node M.
content_view.request_single_root_content_view_from_id('Q')
local q_buf = T.wait_for(function () return T.view_buffer_showing('Q') end, 10)
T.check(q_buf, "Q's view never appeared")
vim.api.nvim_set_current_buf(q_buf)
T.check(T.buffer_text(q_buf):find('(gnid M)', 1, true),
        "Q's view does not show its content M")

-- 2. follow_node only writes the request, leaving the buffer modified:
-- no confirmation appears.
goto_owned_headline('M')
view_requests.follow_node()
T.check(vim.bo[q_buf].modified
        and T.buffer_text(q_buf):find('(viewRequests follow)', 1, true),
        'follow_node left its request in a modified buffer')
vim.wait(500)
T.check(not find_buffer_named('skg://SKG Follow Confirmation'),
        'follow_node must not save: no follow confirmation appears')
print('follow_node wrote its request and saved nothing')

-- 3. The save sends the request -> follow-confirmation.
require('skg.save').request_save_buffer()

-- 4. The confirmation buffer appears and lists M; APPROVE it.
local confirm_buf = T.wait_for_buffer('skg://SKG Follow Confirmation', 10)
T.check(confirm_buf, 'no follow-confirmation buffer appeared')
vim.api.nvim_set_current_buf(confirm_buf)
T.check(T.buffer_text(confirm_buf):find('(gnid M)', 1, true),
        'confirmation buffer does not list M')
print('follow_node produced a follow-confirmation listing M')
-- Approving before picking a skgrepo is refused.
local approved_early_ok = pcall(save_confirmations.approve_follow)
T.check(not approved_early_ok,
        'approve must be refused until a repo is picked')
print('approve refused until a repo is picked')
-- Pick the clone's skgrepo, then approve.
local clone_line = T.goto_line_starting_with('* (skg node (skgRepos (nodeRepo ',
  'could not find the clone-to-be headline')
request_repo.change_repo_at_line(clone_line, 'owned')
save_confirmations.approve_follow()

-- 5. Reopen Q fresh: the clone, in M's skgrepo, where M stands as
--    itself, is shown in M's followed-and-followers folder, following it.
do
  local live_q_buf = T.view_buffer_showing('Q')
  if live_q_buf then
    vim.api.nvim_buf_delete(live_q_buf, { force = true }) end
end
content_view.request_single_root_content_view_from_id('Q')
local shown = T.wait_for(function ()
  local buf = T.view_buffer_showing('Q')
  return buf and T.buffer_text(buf):find('(birth (follows out 2))', 1, true)
         and not T.buffer_text(buf):find('(inPlaceOf M)', 1, true)
end, 10)
T.check(shown, "the clone was not shown in M's followed-and-followers folder on reopen")
print("approve: M stands as itself, the clone in its followed-and-followers folder")

-- 6. DECLINE on a second node M2 (in Q2): the lingering follow atom is
--    stripped and nothing is committed.
content_view.request_single_root_content_view_from_id('Q2')
local q2_buf = T.wait_for(function () return T.view_buffer_showing('Q2') end, 10)
T.check(q2_buf, "Q2's view never appeared")
vim.api.nvim_set_current_buf(q2_buf)
goto_owned_headline('M2')
view_requests.follow_node()
require('skg.save').request_save_buffer()

local decline_confirm_buf = T.wait_for_buffer('skg://SKG Follow Confirmation', 10)
T.check(decline_confirm_buf, 'no follow-confirmation buffer for M2 appeared')
vim.api.nvim_set_current_buf(decline_confirm_buf)
save_confirmations.decline_follow()

-- The source buffer's M2 headline no longer carries a follow request.
T.check(vim.api.nvim_buf_is_valid(q2_buf),
        "Q2's buffer vanished after decline")
T.check(not T.buffer_text(q2_buf):find('(viewRequests', 1, true),
        'decline must strip the (viewRequests follow) atom')
print('decline stripped the lingering follow atom')

-- Reopen Q2 fresh: no clone follows M2 (decline committed nothing).
vim.api.nvim_buf_delete(q2_buf, { force = true })
content_view.request_single_root_content_view_from_id('Q2')
q2_buf = T.wait_for(function () return T.view_buffer_showing('Q2') end, 10)
T.check(q2_buf, "Q2's view never reappeared")
-- Give the view a beat, then assert no follower of M2 is drawn.
T.wait_for(function () return false end, 1)
T.check(not T.buffer_text(q2_buf):find('(birth (follows out 2))', 1, true),
        'decline must not commit a clone following M2')
print('decline committed nothing (no clone follows M2)')

-- 7. Killing the confirmation buffer directly (not via approve/decline)
--    must also strip the lingering follow atom from the source buffer.
content_view.request_single_root_content_view_from_id('Q3')
local q3_buf = T.wait_for(function () return T.view_buffer_showing('Q3') end, 10)
T.check(q3_buf, "Q3's view never appeared")
vim.api.nvim_set_current_buf(q3_buf)
goto_owned_headline('M3')
view_requests.follow_node()
require('skg.save').request_save_buffer()

-- The M2 decline left a confirmation buffer open (it reuses one name),
-- so wait until it actually shows M3 before dismissing it.
local m3_confirm_buf = T.wait_for(function ()
  local buf = find_buffer_named('skg://SKG Follow Confirmation')
  return buf and T.buffer_text(buf):find('(gnid M3)', 1, true) and buf
end, 10)
T.check(m3_confirm_buf, 'no follow-confirmation for M3 appeared')
-- Dismiss by killing the buffer directly -- no approve, no decline.
vim.api.nvim_buf_delete(m3_confirm_buf, { force = true })

T.check(vim.api.nvim_buf_is_valid(q3_buf), "Q3's buffer vanished after kill")
T.check(not T.buffer_text(q3_buf):find('(viewRequests', 1, true),
        'killing the confirmation must strip the follower atom')
print('killing the confirmation buffer stripped the follower atom')

T.pass('PASS: Explicit-follow integration test successful!')
