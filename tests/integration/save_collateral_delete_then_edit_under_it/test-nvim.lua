-- Integration test, nvim client: a save deletes a node another buffer
-- shows, and that buffer, from which the node vanished, is edited and
-- saved.
-- The Lua mirror of test-emacs.el in this directory.
--
-- Buffer 1: a view of node 1, plus a second root, subee.
-- Buffer 2: written by hand (write-protected 11, subee, subee-1).
--
-- Phase 4: delete 11 from buffer 2; in buffer 1 its occurrence
--   vanishes, with its folders and what stood under them.
-- Phase 6: add subee-2 under buffer 1's root subee; buffer 2 shows it
--   too.
-- Phase 8: add a root, new-root, to buffer 1; the rest of it
--   round-trips through the save unchanged.
--
-- README/detail.org says what each phase checks.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(40)

local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')

-- ── helpers ───────────────────────────────────────────────────────

---(depth type title) triples for every headline in BUF that carries
---skg metadata; headlines without metadata are skipped. Type is the
---kind atom among the top-level elements of the (skg ...) form, bare
---or heading a list: node, ghost, tombstone, aliasFolder, etc. The
---port of save_collateral_break_cycle/test-helpers.el's
---headline-types-and-titles.
---@param buf integer
---@return table[]
local function headline_types_and_titles (buf)
  local result = {}
  for _, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    local split = metadata.split_as_stars_metadata_title(line)
    if split and split.metadata ~= '' then
      local ok, sexp = pcall(sexpr.read, split.metadata)
      if ok and sexpr.is_list(sexp) and #sexp >= 2 then
        local type_sym = nil
        for i = 2, #sexp do
          local element = sexp[i]
          local head = sexpr.is_list(element) and element[1] or element
          if type_sym == nil and sexpr.is_symbol(head)
             and shared.metadata_kind(sexpr.atom_text(head)) then
            type_sym = sexpr.atom_text(head) end
        end
        if type_sym then
          table.insert(result,
            { #(split.stars:match('^%*+')), type_sym, split.title })
        end
      end
    end
  end
  return result
end

---@param triples table[]
---@return string
local function format_types_and_titles (triples)
  local parts = {}
  for _, triple in ipairs(triples) do
    table.insert(parts,
      string.format('(%d %s %q)', triple[1], triple[2], triple[3]))
  end
  return table.concat(parts, ', ')
end

---@param buf integer
---@param expected table[]
---@param phase_label string
local function assert_headline_types_and_titles (buf, expected,
                                                 phase_label)
  local actual = headline_types_and_titles(buf)
  local ok = vim.deep_equal(actual, expected)
  if not ok then
    print(phase_label .. ': expected: '
          .. format_types_and_titles(expected))
    print(phase_label .. ': got:      '
          .. format_types_and_titles(actual))
    print(phase_label .. ': buffer content: ' .. T.buffer_text(buf))
  end
  T.check(ok, phase_label .. ': headline-types-and-titles match')
end

---The 1-based line of the Nth (1-based) headline in BUF whose title
---is TITLE, or nil. The port of goto-nth-headline-with-title.
---@param buf integer
---@param title string
---@param n integer
---@return integer|nil
local function nth_line_with_title (buf, title, n)
  local count = 0
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  for line_number, line in ipairs(lines) do
    local split = metadata.split_as_stars_metadata_title(line)
    if split and split.title == title then
      count = count + 1
      if count == n then return line_number end
    end
  end
  return nil
end

---The outline depth (star count) of the headline at ROW in BUF.
---@param buf integer
---@param row integer
---@return integer
local function headline_depth_at (buf, row)
  local line = vim.api.nvim_buf_get_lines(buf, row - 1, row, false)[1]
  local split = metadata.split_as_stars_metadata_title(line)
  return #(split.stars:match('^%*+'))
end

---The 1-based line just past the subtree rooted at START_ROW in
---BUF (skipping headlines deeper than START_ROW's), or one past the
---buffer's last line. Mirrors the elisp phases' inline
---"forward-line 1 while deeper" loops.
---@param buf integer
---@param start_row integer
---@return integer
local function end_of_subtree_row (buf, start_row)
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local start_depth = headline_depth_at(buf, start_row)
  local row = start_row + 1
  while row <= #lines do
    local split = metadata.split_as_stars_metadata_title(lines[row])
    if not split then break end
    if #(split.stars:match('^%*+')) <= start_depth then break end
    row = row + 1
  end
  return row
end

---Insert NEW_LINES into BUF immediately before 1-based line ROW
---(which may be one past the buffer's last line, meaning "append").
---@param buf integer
---@param row integer
---@param new_lines string[]
local function insert_lines_before (buf, row, new_lines)
  local total = vim.api.nvim_buf_line_count(buf)
  local at = math.min(row, total + 1)
  vim.api.nvim_buf_set_lines(buf, at - 1, at - 1, false, new_lines)
end

-- ── phases ────────────────────────────────────────────────────────

print('=== SKG Collateral Delete Then Edit Under It Integration Test ===')

print('=== PHASE 1: Open buffer 1 (content view of node 1) ===')
require('skg.single_root_content_view').request_single_root_content_view_from_id('1')
local buf1 = T.wait_for_buffer('skg://1')
T.check(buf1, 'Buffer skg://1 was created')
print('Buffer 1 initial content:\n' .. T.buffer_text(buf1))

print('=== PHASE 2: Extend buffer 1 with second root and alias ===')
-- Add an aliases view request to node 11, append a standalone subee
-- root with its child subee-1, and save. The child must be supplied
-- explicitly: the standalone subee root is editable, so the save
-- pipeline generates a save instruction for it. Without subee-1 in
-- the buffer, that instruction would set contains to [], overwriting
-- subee.skg on disk.
vim.api.nvim_set_current_buf(buf1)
do
  local line_11 = nth_line_with_title(buf1, '11', 1)
  T.check(line_11, "phase 2: found node '11' in buffer 1")
  metadata.edit_metadata_at_line(line_11,
    sexpr.read('(skg node (viewRequests (folder aliases)))'))
end
-- subee stands in 11's followed-and-followers folder editable, as a followee as such is
-- drawn. The root appended below takes its editability (a node has
-- one editable occurrence in a buffer), so the folder's subee becomes
-- write-protected, without what it showed.
do
  local line_subee = nth_line_with_title(buf1, 'subee', 1)
  T.check(line_subee, "phase 2: found node 'subee' in buffer 1")
  metadata.edit_metadata_at_line(line_subee,
    sexpr.read('(skg node writeProtected)'))
  local depth = headline_depth_at(buf1, line_subee)
  local lines = vim.api.nvim_buf_get_lines(buf1, 0, -1, false)
  local last = line_subee
  while lines[last + 1] do
    local split = metadata.split_as_stars_metadata_title(lines[last + 1])
    if split and #(split.stars:match('^%*+')) <= depth then break end
    last = last + 1
  end
  vim.api.nvim_buf_set_lines(buf1, line_subee, last, false, {})
end
vim.api.nvim_buf_set_lines(buf1, -1, -1, false, {
  '* (skg node (gnid subee) (skgRepos (nodeRepo main))) subee',
  '** (skg node (gnid subee-1) (skgRepos (nodeRepo main))) subee-1' })
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 2: save response arrived')
print('Buffer 1 after multi-root save:\n' .. T.buffer_text(buf1))
assert_headline_types_and_titles(buf1,
  { { 1, 'node', '1' },
    { 2, 'node', '11' },
    { 3, 'aliasFolder', '' },
    { 4, 'alias', 'eleven' },
    { 3, 'followsFolder', '' },
    { 4, 'node', 'subee' },
    { 4, 'hiddenOutsideOfFollowPartnersFolder', '' },
    { 5, 'node', 'also-hidden' },
    { 1, 'node', 'subee' },
    { 2, 'node', 'subee-1' } },
  'phase 2: buffer 1 after multi-root save')

print('=== PHASE 3: Create and save buffer 2 ===')
-- Create buffer 2 manually with two roots: write-protected 11 and subee.
-- subee-1 must be supplied explicitly: the save pipeline's in-memory
-- node map (built from nodeInstructions) gives subee empty contains,
-- which takes priority over subee.skg on disk.
local buf2 = vim.api.nvim_create_buf(true, false)
vim.api.nvim_buf_set_name(buf2, 'skg://skg-test-buf2')
vim.bo[buf2].filetype = 'org'
vim.b[buf2].skg_view_id = require('skg.buffer').generate_uuid()
vim.b[buf2].skg_clean_baseline = '' -- the baseline of a new empty view, which a hand-built view stands in for
vim.api.nvim_buf_set_lines(buf2, 0, -1, false, {
  '* (skg node (gnid 11) (skgRepos (nodeRepo main)) writeProtected) 11',
  '* (skg node (gnid subee) (skgRepos (nodeRepo main))) subee',
  '** (skg node (gnid subee-1) (skgRepos (nodeRepo main))) subee-1' })
vim.api.nvim_set_current_buf(buf2)
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 3: save response arrived')
print('Buffer 2 after save:\n' .. T.buffer_text(buf2))
assert_headline_types_and_titles(buf2,
  { { 1, 'node', '11' },
    { 1, 'node', 'subee' },
    { 2, 'node', 'subee-1' } },
  'phase 3: buffer 2 initial')

print('=== PHASE 4: Delete 11 from buffer 2 ===')
-- Ask for an editable view of 11 (<localleader>se) and save buffer 2;
-- then mark 11 for deletion and save. Removing its writeProtected mark
-- by hand instead is refused, since the view drew it write-protected.
vim.api.nvim_set_current_buf(buf2)
vim.api.nvim_win_set_cursor(0, { 1, 0 })
require('skg.views').request_editable_view()
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 4: editable-view save response arrived')
local line_11 = vim.api.nvim_buf_get_lines(buf2, 0, 1, false)[1]
T.check(line_11:find('(gnid 11)', 1, true) and not line_11:find('writeProtected', 1, true),
        'phase 4: 11 is drawn editable: ' .. T.buffer_text(buf2))
metadata.edit_metadata_at_line(1, sexpr.read('(skg node (editRequest delete))'))
print('Buffer 2 after metadata edit:\n' .. T.buffer_text(buf2))
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 4: save response arrived')

print('=== PHASE 5: Verify both buffers after delete ===')
-- Buffer 2: '11', a root the save deleted, vanished; 'subee' is
-- unchanged.
T.check(vim.api.nvim_buf_is_valid(buf2), 'Buffer 2 still exists')
print('Buffer 2 after delete:\n' .. T.buffer_text(buf2))
assert_headline_types_and_titles(buf2,
  { { 1, 'node', 'subee' },
    { 2, 'node', 'subee-1' } },
  'phase 5: buffer 2 after delete')
-- Buffer 1 (collateral): the delete of 11 propagates to node 1
-- (which contained it). 1.skg's contains has had 11 stripped, so on
-- rerender 11's occurrence vanishes, with what stood under it: its
-- folders, and the subee and also-hidden drawn there.
T.check(vim.api.nvim_buf_is_valid(buf1), 'Buffer 1 still exists')
print('Buffer 1 after collateral delete:\n' .. T.buffer_text(buf1))
assert_headline_types_and_titles(buf1,
  { { 1, 'node', '1' },
    { 1, 'node', 'subee' },
    { 2, 'node', 'subee-1' } },
  'phase 5: buffer 1 after collateral delete')

print('=== PHASE 6: Add subee-2 in buffer 1 ===')
-- Add subee-2 as a child of the standalone subee root in buffer 1
-- and save: the only headline titled "subee".
vim.api.nvim_set_current_buf(buf1)
do
  local subee_row = nth_line_with_title(buf1, 'subee', 1)
  T.check(subee_row, 'phase 6: found the standalone subee root')
  local subee_depth = headline_depth_at(buf1, subee_row)
  local insertion_row = end_of_subtree_row(buf1, subee_row)
  insert_lines_before(buf1, insertion_row,
    { string.rep('*', subee_depth + 1) .. ' subee-2' })
end
print('Buffer 1 after inserting subee-2:\n' .. T.buffer_text(buf1))
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 6: save response arrived')

print('=== PHASE 7: Verify both buffers after adding subee-2 ===')
-- Buffer 1: subee-2 appears under the standalone subee root.
T.check(vim.api.nvim_buf_is_valid(buf1), 'Buffer 1 still exists')
print('Buffer 1 after adding subee-2:\n' .. T.buffer_text(buf1))
assert_headline_types_and_titles(buf1,
  { { 1, 'node', '1' },
    { 1, 'node', 'subee' },
    { 2, 'node', 'subee-1' },
    { 2, 'node', 'subee-2' } },
  'phase 7: buffer 1 after adding subee-2')
-- Buffer 2: gains subee-2 from collateral update.
T.check(vim.api.nvim_buf_is_valid(buf2), 'Buffer 2 still exists')
print('Buffer 2 after collateral update:\n' .. T.buffer_text(buf2))
assert_headline_types_and_titles(buf2,
  { { 1, 'node', 'subee' },
    { 2, 'node', 'subee-1' },
    { 2, 'node', 'subee-2' } },
  'phase 7: buffer 2 after updating collateral view')

print('=== PHASE 8: Add new-root in buffer 1 ===')
-- Add new-root as a root after the standalone subee in buffer 1, and
-- save the buffer. A root inherits no skgrepo, so
-- the headline carries (skgRepos (nodeRepo main)).
vim.api.nvim_set_current_buf(buf1)
do
  local subee_row = nth_line_with_title(buf1, 'subee', 1)
  T.check(subee_row, 'phase 8: found the standalone subee root')
  local subee_depth = headline_depth_at(buf1, subee_row)
  local insertion_row = end_of_subtree_row(buf1, subee_row)
  insert_lines_before(buf1, insertion_row,
    { string.rep('*', subee_depth)
      .. ' (skg node (skgRepos (nodeRepo main))) new-root' })
end
print('Buffer 1 after inserting new-root:\n' .. T.buffer_text(buf1))
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'phase 8: save response arrived')

print('=== PHASE 9: Verify both buffers after new-root ===')
-- Buffer 1: new-root appears at the top level, everything else
-- unchanged from phase 7.
T.check(vim.api.nvim_buf_is_valid(buf1), 'Buffer 1 still exists')
print('Buffer 1 after new-root save:\n' .. T.buffer_text(buf1))
assert_headline_types_and_titles(buf1,
  { { 1, 'node', '1' },
    { 1, 'node', 'subee' },
    { 2, 'node', 'subee-1' },
    { 2, 'node', 'subee-2' },
    { 1, 'node', 'new-root' } },
  'phase 9: buffer 1 after new-root')
-- We could also verify that buffer 2 is unchanged, but meh.

T.pass('PASS: All phases completed successfully!')
