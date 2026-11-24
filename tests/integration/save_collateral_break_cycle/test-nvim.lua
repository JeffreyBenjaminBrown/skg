-- Integration test for collateral buffer updates via save pipeline,
-- nvim client. The Lua mirror of test-emacs.el in this directory.
--
-- Opens two buffers over a containment cycle (a contains b, b
-- contains a), removes 'a' from b's children and saves. In the
-- collateral a-view the now-unwarranted 'a' underneath 'b', which
-- claimed membership of b, vanishes.
--
-- This test does not exercise DeletedNode -- no nodes are deleted
-- from disk, only a containment relationship is modified.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(20)

local H = dofile('test-helpers.lua')(T)
local assert_headline_structure = H.assert_headline_structure

-- ── phases ────────────────────────────────────────────────────────

print('=== SKG Save Collateral Buffers Integration Test ===')

print('=== PHASE 1: Open buffer A ===')
require('skg.single_root_content_view').request_single_root_content_view_from_id('a')
local buf_a = T.wait_for_buffer('skg://a')
T.check(buf_a, 'Buffer skg://a was created')
assert_headline_structure(buf_a,
  { { 1, 'member', 'a' },
    { 3, 'member', 'b' },     -- in a's containers folder
    { 4, 'container', 'a' },  -- its chain
    { 5, 'container', 'b' },
    { 2, 'member', 'b' },
    { 3, 'member', 'a' } },
  'phase 1: buffer A initial')

print('=== PHASE 2: Open buffer B ===')
require('skg.single_root_content_view').request_single_root_content_view_from_id('b')
local buf_b = T.wait_for_buffer('skg://b')
T.check(buf_b, 'Buffer skg://b was created')
assert_headline_structure(buf_b,
  { { 1, 'member', 'b' },
    { 3, 'member', 'a' },     -- in b's containers folder
    { 4, 'container', 'b' },  -- its chain
    { 5, 'container', 'a' },
    { 2, 'member', 'a' },
    { 3, 'member', 'b' } },
  'phase 2: buffer B initial')

print("=== PHASE 3: Remove a from b's children, save ===")
vim.api.nvim_set_current_buf(buf_b)
do -- Keep only the root headline (line 1); drop everything else.
  local first_line = vim.api.nvim_buf_get_lines(buf_b, 0, 1, false)
  vim.api.nvim_buf_set_lines(buf_b, 0, -1, false, first_line)
end
print('Buffer B after edit: ' .. T.buffer_text(buf_b))
vim.api.nvim_win_set_cursor(0, { 1, 0 })
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 3: save response arrived')

print('=== PHASE 4: Verify collateral buffer A ===')
T.check(vim.api.nvim_buf_is_valid(buf_a), 'Buffer A still exists')
print('Buffer A content after collateral update: '
      .. T.buffer_text(buf_a))
assert_headline_structure(buf_a,
  { { 1, 'member', 'a' },
    -- b no longer contains a. b stays in a's containers folder,
    -- unwarranted, with its chain (a, then b, which no longer contains
    -- a), since that folder reads no claims; the a under b claimed
    -- membership of b, and vanishes.
    { 3, 'member', 'b' },
    { 4, 'container', 'a' },
    { 5, 'noClaim', 'b' },
    { 2, 'member', 'b' } },
  'phase 4: buffer A after collateral update')

T.pass('PASS: All phases completed successfully!')
