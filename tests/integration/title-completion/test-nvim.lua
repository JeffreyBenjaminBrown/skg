-- Integration test: the fast search and mention (<localleader>ff,
-- <localleader>ee), nvim client. The Lua mirror of test-emacs.el in
-- this directory: <Tab> completes "a" to "ax" and lists the longer
-- titles; <CR> on "AX" visits ax; <CR> on a title no node has makes
-- the node, links to it, and visits it.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(30)

local picker = require('skg.picker')
local tc = require('skg.title_completion')

print('=== SKG Title Completion Integration Test ===')

print('=== PHASE 1: <Tab> ===')
tc.search_fast()
tc.set_text('a')
tc.complete()
T.check(tc.text() == 'ax', 'Tab completes a to ax: ' .. tc.text())
T.check(tc.note() == tc.matched_note,
        'ax is a title, and longer ones exist: ' .. tostring(tc.note()))
local listed = table.concat(
  vim.api.nvim_buf_get_lines(tc.input.list_buf, 0, -1, false), '\n')
T.check(listed == 'axb\nnj ax', 'the longer titles are listed one per line: ' .. listed)
tc.close()

print('=== PHASE 2: <CR> on a title ===')
tc.act('AX', nil)
T.wait_for(function () return T.view_buffer_showing('ax') ~= nil end, 15)
T.check(T.view_buffer_showing('ax') ~= nil, 'CR on AX visits ax')

print('=== PHASE 3: <CR> on a new title ===')
picker.completing_read_with_cycle = function () return '' end
local source = vim.api.nvim_create_buf(true, true)
vim.api.nvim_buf_set_lines(source, 0, -1, false, { 'see .' })
tc.act('a brand new note', { source_buf = source, cursor = { 1, 4 } })
local text = vim.api.nvim_buf_get_lines(source, 0, 1, false)[1]
local gnid = text:match('^see %[%[id:([^%]]+)%]%[a brand new note%]%]%.$')
T.check(gnid ~= nil, 'the new node is linked to: ' .. text)
T.wait_for(function () return T.view_buffer_showing(gnid) ~= nil end, 15)
T.check(T.view_buffer_showing(gnid) ~= nil, 'CR on a new title visits the node it made')
T.check(vim.fn.filereadable('data/owned/skg-data/' .. gnid .. '.skg') == 1,
        'the new node is on disk')

T.pass('PASS: title completion')
