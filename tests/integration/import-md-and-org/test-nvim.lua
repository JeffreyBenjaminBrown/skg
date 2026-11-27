-- Real-server import, preview confirmation, render, and save.
local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(30)

local input_dir = assert(os.getenv('SKG_TEST_INPUT_DIR'))
local repo_dir = assert(os.getenv('SKG_TEST_REPO_DIR'))
local host_prompts, approvals = 0, 0
local picker = require('skg.picker')
local original_read, original_yes_or_no = picker.read_string, picker.yes_or_no
picker.read_string = function () host_prompts = host_prompts + 1 return '' end
picker.yes_or_no = function () approvals = approvals + 1 return true end

require('skg.import_md_and_org').import_md_and_org(input_dir, 'main')
local result = T.wait_for_buffer('skg://messages/import-result', 15)
T.check(result and T.buffer_text(result):find('Imported %d+ nodes'),
  'import result arrived')
picker.read_string, picker.yes_or_no = original_read, original_yes_or_no
T.check(host_prompts == 1, 'absolute filesystem link prompted once')
T.check(approvals == 1, 'valid preview required explicit approval')
T.check(vim.fn.filereadable(repo_dir .. '/import-root.skg') == 1,
  'explicit Org root ID was imported')
-- The import result schedules a clean-view refresh on the same connection.
vim.wait(100, function () return false end, 100)
T.check(T.wait_for_response(15), 'import refresh settled')

require('skg.single_root_content_view')
  .request_single_root_content_view_from_id('import-root')
local view = T.wait_for_buffer('skg://Sample', 15)
T.check(view, 'imported root view opened')
T.check(T.buffer_text(view):find(',%* not a heading'),
  'literal Org-looking heading was safely encoded')
T.check(T.wait_for_response(15), 'imported view settled')

vim.api.nvim_set_current_buf(view)
require('skg.save').request_save_buffer()
T.check(T.wait_for_response(15), 'imported view saved')
local files = vim.fn.glob(repo_dir .. '/*.skg', false, true)
T.check(#files == 6, 'save did not turn the literal heading into a node')
local hard_break = 'First line' .. string.char(92, 92) .. '\n'
local found_hard_break = false
for _, file in ipairs(files) do
  local content = table.concat(vim.fn.readfile(file), '\n')
  if content:find(hard_break, 1, true) then found_hard_break = true end
end
T.check(found_hard_break, 'Markdown hard break became Org double backslash')
local root_text = table.concat(vim.fn.readfile(repo_dir .. '/import-root.skg'), '\n')
T.check(root_text:find('%* not a heading'),
  'saved root retained the literal heading')
T.pass('PASS: mixed import, approval, literal body, save')
