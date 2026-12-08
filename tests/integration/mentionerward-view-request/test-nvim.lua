-- Integration test for the mentioners folder request,
-- nvim client. The Lua mirror of test-emacs.el in this directory.
--
-- Unlike most view tests, the base buffer here is authored locally
-- (not fetched from the server) -- the elisp test does the same,
-- building a scratch org buffer by hand before calling the view
-- request. That exercises skg.views / save purely, against a
-- buffer whose skg_view_id the test itself assigns.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(30)

local buffer = require('skg.buffer')
local metadata = require('skg.metadata')
local view_requests = require('skg.views')

local base_buffer_text =
  '* (skg node (gnid 1) (skgRepos (nodeRepo main))) 1\n'
  .. '** (skg node (gnid 11)) 11\n'
  .. '** (skg node (gnid 12)) 12\n'

---TEXT with all metadata and body content removed except the id
---headline's stars and title. Port of strip-metadata-and-bodies.
---@param text string
---@return string
local function strip_metadata_and_bodies (text)
  local result = {}
  for _, line in ipairs(vim.split(text, '\n')) do
    local split = metadata.split_as_stars_metadata_title(line)
    if split and split.metadata ~= '' then
      table.insert(result, vim.trim(split.stars) .. ' ' .. split.title)
    end
  end
  if #result == 0 then return '' end
  return table.concat(result, '\n') .. '\n'
end

---Reset the scratch view buffer to base_buffer_text under a fresh
---view ID, position the cursor at LINE_NUMBER (0-based, like the
---elisp), request the mentioners folder, save, and return the
---resulting full buffer text. Port of
---skg-mentionerward--request-on-line.
---@param line_number integer
---@return string
local function request_on_line (line_number)
  local view_id = buffer.generate_uuid()
  local buf = buffer.open_org_buffer_from_text(
    base_buffer_text, 'skg://mentionerward-test-view', view_id)
  vim.b[buf].skg_clean_baseline = '' -- the baseline of a new empty view, which a hand-built view stands in for
  vim.api.nvim_win_set_cursor(0, { line_number + 1, 0 })
  print(string.format(
    'requesting-mentionerward-view-line-%d', line_number))
  view_requests.show_folderOf_mentioners()
  require('skg.save').request_save_buffer() -- the save sends the request
  T.check(T.wait_for_response(),
          string.format('mentionerward view response arrived for line %d',
                        line_number))
  return T.buffer_text(buf)
end

---Run the request at LINE_NUMBER and assert the resulting full and
---stripped text. Port of skg-mentionerward--verify-view.
---@param line_number integer
---@param expected_full string
---@param expected_stripped string
local function verify_view (line_number, expected_full, expected_stripped)
  local buffer_content = request_on_line(line_number)
  print(string.format('Line %d buffer content: %s',
                      line_number, buffer_content))
  T.check(T.without_viewnode_ids(buffer_content) == expected_full,
          string.format(
            'line %d: buffer content exactly matches expected',
            line_number))
  local stripped = strip_metadata_and_bodies(buffer_content)
  T.check(stripped == expected_stripped,
          string.format(
            'line %d: stripped content exactly matches expected',
            line_number))
end

print('=== SKG Mentionerward View Request Integration Test ===')

local expected_line0 =
  '* (skg node (gnid 1) (skgRepos (nodeRepo main))'
  .. ' (view (rels (contains (out 2))))) 1\n'
  .. '** (skg node (gnid 11) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1))) (mentions (in 1 (substantive 0)))) (birth (contains in 1)))) 11\n'
  .. '** (skg node (gnid 12) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 12\n'
local expected_line2 = expected_line0
local expected_changed =
  '* (skg node (gnid 1) (skgRepos (nodeRepo main))'
  .. ' (view (rels (contains (out 2))))) 1\n'
  .. '** (skg node (gnid 11) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1))) (mentions (in 1 (substantive 0)))) (birth (contains in 1)))) 11\n'
  .. '*** (skg mentionerFolder)\n'
  .. '**** (skg node (gnid l-11) (skgRepos (nodeRepo main)) writeProtected'
  .. ' (view (rels (mentions (out 1 (ancestors 2)))) (birth (mentions out 2)))) [[id:11][a link to 11]]\n'
  .. '** (skg node (gnid 12) (skgRepos (nodeRepo main)) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) 12\n'
local expected_no_link = '* 1\n** 11\n** 12\n'
local expected_with_link =
  '* 1\n** 11\n*** \n**** [[id:11][a link to 11]]\n** 12\n' -- '*** ' the folder

verify_view(0, expected_line0, expected_no_link)
verify_view(1, expected_changed, expected_with_link)
verify_view(2, expected_line2, expected_no_link)

T.pass('PASS: Mentionerward view scenarios verified')
