-- Integration test for collateral buffer updates: title edit + add
-- child, nvim client. The Lua mirror of test-emacs.el in this
-- directory.
--
-- Opens two buffers over a containment cycle (a contains b, b
-- contains a). From buffer B, edits a's title and adds a new child
-- "c" of a (no metadata -- the server reads it as an occurrence with
-- a random UUID). Verifies that buffer B's save response reflects the
-- changes (title, new node with UUID). Then checks collateral buffer
-- A, which the refresh of its collateral rerender gives the new title
-- and the new child c.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(20)

local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')

local H = dofile('../save_collateral_break_cycle/test-helpers.lua')(T)
local assert_headline_structure = H.assert_headline_structure
local assert_headline_titles = H.assert_headline_titles

-- ── phases ────────────────────────────────────────────────────────

print('=== SKG Collateral Add Content Integration Test ===')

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

print("=== PHASE 3: Edit a's title, add child c, save ===")
assert_headline_titles(buf_b,
  { { 1, 'member', 'b' },
    { 2, 'member', '' },      -- b's containers folder
    { 3, 'member', 'a' },
    { 4, 'container', 'b' },
    { 5, 'container', 'a' },
    { 2, 'member', 'a' },
    { 3, 'member', 'b' } },
  'phase 3: buffer B before edit')
vim.api.nvim_set_current_buf(buf_b)
do -- Change a's title on line 6 (the editable a): replace the
   -- trailing "a" with a longer title.
  local line6 = vim.api.nvim_buf_get_lines(buf_b, 5, 6, false)[1]
  local new_line6 = line6:sub(1, #line6 - 1)
                    .. 'Node a was given this longer title'
  vim.api.nvim_buf_set_lines(buf_b, 5, 6, false, { new_line6 })
end
-- Add a new child of a with no metadata.
vim.api.nvim_buf_set_lines(buf_b, -1, -1, false, { '*** c' })
print('Buffer B after edit: ' .. T.buffer_text(buf_b))
assert_headline_titles(buf_b,
  { { 1, 'member', 'b' },
    { 2, 'member', '' },
    { 3, 'member', 'a' },
    { 4, 'container', 'b' },
    { 5, 'container', 'a' },
    { 2, 'member', 'Node a was given this longer title' },
    { 3, 'member', 'b' },
    { 3, 'member', 'c' } },
  'phase 3: buffer B after edit')
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 3: save response arrived')

print('=== PHASE 4: Verify buffer B after save ===')
T.check(vim.api.nvim_buf_is_valid(buf_b), 'Buffer B still exists')
assert_headline_titles(buf_b,
  { { 1, 'member', 'b' },
    { 2, 'member', '' },
    { 3, 'member', 'Node a was given this longer title' },
    { 4, 'container', 'b' },
    { 5, 'container', 'Node a was given this longer title' },
    { 2, 'member', 'Node a was given this longer title' },
    { 3, 'member', 'b' },
    { 3, 'member', 'c' } },
  'phase 4: buffer B after save')
do -- The line for c should now have its title and a server id.
  local line8 = vim.api.nvim_buf_get_lines(buf_b, 7, 8, false)[1]
  local split = metadata.split_as_stars_metadata_title(line8 or '')
  T.check(split and split.title == 'c', string.format(
    'phase 4: line for c had title %s, expected "c"',
    split and split.title or 'nil'))
  local sexp = nil
  if split.metadata ~= '' then
    local ok, parsed = pcall(sexpr.read, split.metadata)
    if ok then sexp = parsed end
  end
  local gnid = sexp and metadata.node_id(sexp) or nil
  T.check(gnid, 'phase 4: line for c has no node id in metadata')
  print('phase 4: c was assigned id ' .. tostring(gnid))
end

print('=== PHASE 5: Verify collateral buffer A ===')
T.check(vim.api.nvim_buf_is_valid(buf_a), 'Buffer A still exists')
print('Buffer A content: ' .. T.buffer_text(buf_a))
assert_headline_titles(buf_a,
  { { 1, 'member', 'Node a was given this longer title' },
    { 2, 'member', '' },
    { 3, 'member', 'b' },
    { 4, 'container', 'Node a was given this longer title' },
    { 5, 'container', 'b' },
    { 2, 'member', 'b' },
    { 3, 'member', 'Node a was given this longer title' },
    { 2, 'member', 'c' } },
  'phase 5: buffer A after collateral update')

T.pass('PASS: All phases completed successfully!')
