-- Mirrors the dired cases of tests/elisp/test-skg-id-search.el:
-- '<localleader>gg' in a directory listing (netrw, oil) opens the node
-- whose .skg file is on the line, wherever the cursor is on it, and
-- elsewhere says "Not a .skg file" (skg.dired_goto).

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local dired_goto = require('skg.dired_goto')
local id_search = require('skg.id_search')

local id = '11111111-2222-4333-8444-555555555555'

vim.cmd.runtime('plugin/skg.lua') -- the keys of a listing

describe('skg.dired_goto', function ()
  local real_goto_by_id, real_notify, visited, notified, folder

  before_each(function ()
    visited, notified = {}, {}
    real_goto_by_id = id_search.goto_by_id
    id_search.goto_by_id = function (gnid)
      table.insert(visited, gnid)
      return true end
    real_notify = vim.notify
    vim.notify = function (message) table.insert(notified, message) end
    folder = vim.fn.tempname()
    vim.fn.mkdir(folder, 'p')
    for _, name in ipairs({ id .. '.skg', 'notes.txt' }) do
      vim.fn.writefile({}, folder .. '/' .. name) end
  end)

  after_each(function ()
    id_search.goto_by_id = real_goto_by_id
    vim.notify = real_notify
    vim.fn.delete(folder, 'rf')
    package.loaded.oil = nil
  end)

  ---Open FOLDER in netrw, the cursor on the line holding TEXT, at
  ---column COLUMN.
  local function netrw_on (text, column)
    vim.cmd('silent! packadd netrw')
    vim.cmd('Explore ' .. vim.fn.fnameescape(folder))
    vim.api.nvim_win_set_cursor(0, { vim.fn.search('\\V' .. text), column })
  end

  it("binds <localleader>gg and GG in netrw's listing, and gg opens the"
     .. ' node of the .skg file on the line, wherever the cursor is on it',
     function ()
    netrw_on(id, 10)
    assert.are.equal('netrw', vim.bo.filetype)
    local key = vim.api.nvim_replace_termcodes(
      vim.g.maplocalleader or '\\', true, false, true)
    for _, keys in ipairs({ 'gg', 'GG' }) do
      assert.is_truthy(vim.fn.maparg(key .. keys, 'n', false, true).callback)
    end
    vim.api.nvim_feedkeys(key .. 'gg', 'x', false)
    assert.are.same({ id }, visited)
  end)

  it('says "Not a .skg file" on another line, and sends nothing', function ()
    netrw_on('notes.txt', 0)
    assert.is_false(dired_goto.dired_goto())
    assert.are.same({}, visited)
    assert.are.same({ 'Not a .skg file' }, notified)
  end)

  it("reads oil's entry under the cursor", function ()
    local entry = { name = id .. '.skg' }
    package.loaded.oil = { get_cursor_entry = function () return entry end }
    local buf = helpers.buffer_with({ '' })
    vim.bo[buf].filetype = 'oil'
    assert.is_true(dired_goto.dired_goto())
    assert.are.same({ id }, visited)
    entry = { name = 'x.skg.bak' }
    assert.is_false(dired_goto.dired_goto())
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('GG closes the listing once the goto has sent a request', function ()
    netrw_on(id, 0)
    local listing = vim.api.nvim_get_current_buf()
    dired_goto.dired_goto_and_close_this()
    assert.are.same({ id }, visited)
    assert.is_false(vim.api.nvim_buf_is_valid(listing)
                    and vim.bo[listing].buflisted)
  end)
end)
