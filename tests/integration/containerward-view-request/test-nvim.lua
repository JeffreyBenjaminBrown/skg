-- Integration test for containerward-view request functionality, nvim
-- client. The Lua mirror of test-emacs.el in this directory. It
-- tests:
-- 1. Creating initial buffer structure and saving to establish
--    relationships;
-- 2. Replacing the buffer with new content that has no root node;
-- 3. Adding a containerward-view request to node 12;
-- 4. Verifying its containers folder holds 2, with the chain [0]
--    under it, and not 1, which the view shows above 12.
--
-- NOTE: file system operations (backup/cleanup) are handled by
-- run-test.sh.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(30) -- the elisp test's run-at-time timeout was 30s

local buffer = require('skg.buffer')
local save = require('skg.save')
local view_requests = require('skg.views')

---ORG_TEXT with each headline reduced to 'STARS TITLE' (TITLE is the
---line's final whitespace-delimited token, all skg metadata dropped).
---Mirrors strip-all-metadata.
---@param text string
---@return string
local function strip_all_metadata (text)
  local result = {}
  for _, line in ipairs(vim.split(text, '\n')) do
    local stars = line:match('^(%*+) ')
    local title = line:match('%) ([^ )]+)$') -- none on a folder's line
    if stars and title then
      table.insert(result, stars .. ' ' .. title .. '\n')
    end
  end
  return table.concat(result)
end

print('=== SKG Containerward View Request Integration Test ===')

-- PHASE 1: establish relationships on disk. Both phases below reuse
-- the same buffer and view ID, mirroring the elisp test's single
-- *skg-content-view* buffer whose skg-view-id never changes.
print('=== PHASE 1: Establishing relationships on disk ===')
local view_id = buffer.generate_uuid()
local buffer_name = 'skg://containerward-view-request-test'
local initial_content = table.concat({
  '* (skg node (gnid 0) (skgRepos (nodeRepo main))) 0',
  '** (skg node (gnid 1)) 1',
  '*** (skg node (gnid 11)) 11',
  '*** (skg node (gnid 12)) 12',
  '**** (skg node (gnid 121)) 121',
  '*** (skg node (gnid 13)) 13',
  '** (skg node (gnid 2)) 2',
  '*** (skg node (gnid 12) writeProtected) 12',
}, '\n')
local buf = buffer.open_org_buffer_from_text(
  initial_content, buffer_name, view_id)
vim.b[buf].skg_clean_baseline = '' -- the baseline of a new empty view, which a hand-built view stands in for
print('Created initial buffer with full structure')

print('Saving initial buffer to establish relationships...')
save.request_save_buffer()
T.wait_for_response()
print('Relationships established on disk')

-- PHASE 2: replace the buffer with a structure that omits node 0.
print('=== PHASE 2: Creating new buffer without node 0 ===')
local new_content = table.concat({
  '* (skg node (gnid 1) (skgRepos (nodeRepo main))) 1',
  '** (skg node (gnid 11)) 11',
  '** (skg node (gnid 12)) 12',
  '*** (skg node (gnid 121)) 121',
  '** (skg node (gnid 13)) 13',
}, '\n')
buf = buffer.open_org_buffer_from_text(new_content, buffer_name, view_id)
vim.b[buf].skg_clean_baseline = '' -- the baseline of a new empty view, which a hand-built view stands in for
print('Created new buffer without node 0')

-- Position on line 3 ('** (skg node (gnid 12)) 12').
vim.api.nvim_win_set_cursor(0, { 3, 0 })
print('Positioned on node 12 (line 3)')

-- PHASE 3: request the containers folder of node 12.
print('=== PHASE 3: Requesting the containers folder of node 12 ===')
print('Calling view_requests.show_folderOf_containers...')
view_requests.show_folderOf_containers()
require('skg.save').request_save_buffer() -- the save sends the request
T.wait_for_response()

-- PHASE 4: verify the result structure.
print('=== PHASE 4: Verifying result structure ===')
local buffer_content = T.buffer_text(buf)
local stripped_buffer_content = strip_all_metadata(buffer_content)
local expected_without_metadata =
  '* 1\n'
  .. '** 11\n'
  .. '** 12\n'    -- the folder was requested here
  .. '**** 2\n'   -- in its containers folder, which leaves out 1, above 12
  .. '***** 0\n'  -- the chain under 2
  .. '*** 121\n'
  .. '** 13\n'
local expected =
  '* (skg node (gnid 1) (skgRepos (nodeRepo main)) (view (rels (contains (in 1) (out 3))))) 1\n'
  .. '** (skg node (gnid 11) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 11\n'
  .. '** (skg node (gnid 12) (skgRepos (nodeRepo main)) (view (rels (contains (in 2 (ancestors 1)) (out 1))) (birth (contains in 1)))) 12\n'
  .. '*** (skg containerFolder)\n'
  .. '**** (skg node (gnid 2) (skgRepos (nodeRepo main)) writeProtected'
     .. ' (view (rels (contains (in 1) (out 1 (ancestors 2)))) (birth (contains out 2)))) 2\n'
  .. '***** (skg node (gnid 0) (skgRepos (nodeRepo main)) writeProtected'
     .. ' (view (rels (contains (out 2 (ancestors 1)))))) 0\n'
  .. '*** (skg node (gnid 121) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 121\n'
  .. '** (skg node (gnid 13) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 13\n'

print('Buffer-Content with metadata: ' .. buffer_content)
print('Expected buffer-content with metadata: ' .. expected)
print('Stripped buffer-content: ' .. stripped_buffer_content)
print('Expected buffer-content without metadata: '
      .. expected_without_metadata)

T.check(T.without_viewnode_ids(buffer_content) == expected,
        'buffer-content matches expected (with metadata)')
T.check(stripped_buffer_content == expected_without_metadata,
        'stripped buffer-content matches expected structure; '
        .. 'the containers folder of node 12 holds 2, '
        .. 'with the chain [0] under it')

T.pass('PASS: Integration test successful!')
