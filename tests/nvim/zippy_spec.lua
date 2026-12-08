-- Mirrors tests/elisp/test-skg-zippy-mode.el: zippy (skg.zippy), in
-- which typing K in an skg buffer runs what '<localleader>K' runs.
-- Keys are fed as typeahead with remapping, so they go through
-- Neovim's own key lookup.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local keymaps = require('skg.keymaps')
local mode_line = require('skg.mode_line')
local zippy = require('skg.zippy')

local leader = vim.api.nvim_replace_termcodes(
  vim.g.maplocalleader or '\\', true, false, true)

local function type_keys (keys)
  vim.api.nvim_feedkeys(keys, 'mx', false)
end

---A view buffer holding LINES, made current.
local function view_with (lines)
  local buf = helpers.buffer_with(lines or { '' })
  keymaps.attach_content_view(buf)
  return buf
end

local function cursor_group_background ()
  return vim.api.nvim_get_hl(0, { name = zippy.cursor_group }).bg
end

describe('skg.zippy', function ()
  local real_notify, notified, calls, original_guicursor

  before_each(function ()
    notified, calls = {}, {}
    real_notify = vim.notify
    vim.notify = function (message) table.insert(notified, message) end
    original_guicursor = vim.o.guicursor
    package.loaded['skg.test_zippy'] = {
      run = function () table.insert(calls, vim.v.count) end }
    keymaps.commands.TestZippy = { module = 'skg.test_zippy', fn = 'run',
                                   desc = 'a test command' }
  end)

  after_each(function ()
    zippy.set(false)
    zippy.cursor_color = 'green'
    vim.notify = real_notify
    vim.o.guicursor = original_guicursor
    keymaps.commands.TestZippy = nil
    package.loaded['skg.test_zippy'] = nil
    for index, binding in ipairs(keymaps.content_view_bindings) do
      if binding[2] == 'TestZippy' then
        table.remove(keymaps.content_view_bindings, index)
        break end
    end
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf) == ''
         and vim.api.nvim_buf_is_valid(buf)
         and buf ~= vim.api.nvim_get_current_buf() then
        pcall(vim.api.nvim_buf_delete, buf, { force = true }) end
    end
  end)

  it('runs what <localleader> and the typed keys run, even a key bound'
     .. ' after it came on, a count reaching the command; an unbound key'
     .. ' changes nothing; <localleader> is still the prefix', function ()
    local view = view_with({ '* a headline' })
    zippy.set(true)
    table.insert(keymaps.content_view_bindings, { '~q', 'TestZippy' })
    type_keys('~q')
    assert.are.same({ 0 }, calls)
    type_keys('4~q')
    assert.are.same({ 0, 4 }, calls)
    type_keys('xy p')
    assert.are.same({ '* a headline' },
                    vim.api.nvim_buf_get_lines(view, 0, -1, false))
    assert.are.equal('Zippy: x is unbound here (z leaves zippy)',
                     notified[1])
    assert.are.equal('Zippy: <Space> is unbound here (z leaves zippy)',
                     notified[3])
    keymaps.apply_bindings(view, { { '~q', 'TestZippy' } })
    type_keys(leader .. '~q')
    assert.are.same({ 0, 4, 0 }, calls)
  end)

  it("takes only skg's keys: * is unbound, the leaders are not zippy's,"
     .. ' and Ctrl-O, v d and m n p run their commands', function ()
    view_with()
    zippy.set(true)
    type_keys('*')
    assert.are.equal('Zippy: * is unbound here (z leaves zippy)',
                     notified[1])
    assert.are.equal('', vim.fn.maparg(leader, 'n'))
    assert.are.equal('', vim.fn.maparg(':', 'n'))
    assert.are.equal('', vim.fn.maparg('4', 'n'))
    assert.is_truthy(vim.fn.maparg('<C-o>', 'n', false, true).callback)
    local bindings = keymaps.content_view_bindings
    assert.are.equal('GotoMostFocused', (zippy.lookup(bindings, vim.keycode('<C-o>'))))
    assert.are.equal('DiffViewTransformView', (zippy.lookup(bindings, 'vd')))
    assert.are.equal('DiffViewOpen', (zippy.lookup(bindings, 'vDA')))
    assert.are.equal('DiffViewOpenOwningSide', (zippy.lookup(bindings, 'vDa')))
    assert.are.equal('DiffViewOpenUnprocessed', (zippy.lookup(bindings, 'vDU')))
    assert.are.equal('DiffViewOpenUnprocessedOwningSide', (zippy.lookup(bindings, 'vDu')))
    assert.are.equal('MarkNodeProcessed', (zippy.lookup(bindings, 'mnp')))
  end)

  it('a key that begins none says it is undefined, as Emacs does', function ()
    local view = view_with({ '* a headline' })
    zippy.set(true)
    type_keys('dw')
    assert.are.equal('dw is undefined', notified[1])
    assert.are.same({ '* a headline' },
                    vim.api.nvim_buf_get_lines(view, 0, -1, false))
  end)

  it('r n C runs the motion that visits every change, not r n c, which'
     .. ' skips a ☮ member of a folder of other files', function ()
    view_with({
      '* (skg node (gnid x) (skgRepos (nodeRepo main))) x',
      '** (skg mentionerFolder)',
      '*** (skg node (gnid y) (skgRepos (nodeRepo main)) writeProtected (diff (properties changed) (leaves 1 node))) y',
      '** (skg node (gnid z) (skgRepos (nodeRepo main)) (diff (properties changed) (leaves 1 node))) z',
      '* (skg node (gnid y) (skgRepos (nodeRepo main))) y' })
    zippy.set(true)
    assert.are.equal('DiffViewGotoNextChangeAnywhere',
                     (zippy.lookup(keymaps.content_view_bindings, 'ncC')))
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    type_keys('ncc')
    assert.are.equal(4, vim.api.nvim_win_get_cursor(0)[1])
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    type_keys('ncC')
    assert.are.equal(3, vim.api.nvim_win_get_cursor(0)[1])
  end)

  it('is one state for every skg buffer: <localleader>z in one turns it'
     .. ' on in every view, report and .skg file, and in a view made'
     .. ' later; a plain buffer still types; z turns it off', function ()
    local view_a = view_with()
    local view_b = view_with()
    local report = helpers.buffer_with({ '' })
    keymaps.attach_report(report)
    local skg_file = helpers.buffer_with({ '' })
    keymaps.attach_file_buffer(skg_file)
    local plain = helpers.buffer_with({ '' })
    vim.api.nvim_set_current_buf(view_a)
    type_keys(leader .. 'z')
    assert.is_true(zippy.on)
    for _, buf in ipairs({ view_a, view_b, report, skg_file }) do
      assert.is_true(zippy.on_in_buffer(buf), tostring(buf))
      assert.is_truthy(mode_line.marks(buf):find('Zippy', 1, true))
    end
    local _, begins = zippy.lookup(zippy.bindings_of(view_b), 's')
    assert.is_true(begins)
    local command, begins_in_report =
      zippy.lookup(zippy.bindings_of(report), 's')
    assert.is_nil(command)
    assert.is_false(begins_in_report)
    vim.api.nvim_set_current_buf(plain)
    type_keys('ix\27')
    assert.are.same({ 'x' }, vim.api.nvim_buf_get_lines(plain, 0, -1, false))
    assert.is_false(zippy.on_in_buffer(plain))
    assert.is_nil(mode_line.marks(plain):find('Zippy', 1, true))
    local later = view_with()
    assert.is_true(zippy.on_in_buffer(later))
    vim.api.nvim_set_current_buf(view_b)
    type_keys('z')
    assert.is_false(zippy.on)
    assert.is_false(zippy.on_in_buffer(view_a))
    type_keys('ix\27')
    assert.are.same({ 'x' }, vim.api.nvim_buf_get_lines(view_b, 0, -1, false))
  end)

  it('reaches the global keys in every skg buffer: each key of'
     .. " 'global_bindings' is in the table of a view, of a report and"
     .. " of a .skg file, but the e keys in a report, which takes no link",
     function ()
    assert.is_true(#keymaps.global_bindings >= 6)
    for _, name in ipairs({ 'content_view_bindings', 'report_bindings',
                            'file_bindings' }) do
      for _, global in ipairs(keymaps.global_bindings) do
        if not (name == 'report_bindings' and global[1]:sub(1, 1) == 'e') then
          local command = zippy.lookup(keymaps[name],
                                       vim.keycode(global[1]))
          assert.are.equal(global[2], command, name .. ' ' .. global[1])
        end
      end
    end
  end)

  -- Cursor colour. Neovim has one cursor; zippy colours it by adding
  -- its group to 'guicursor'.

  it('colours the cursor exactly while the current window shows an skg'
     .. " buffer, and restores 'guicursor' exactly; its autocmds exist"
     .. ' exactly while zippy is on', function ()
    vim.o.guicursor = 'n:block,i:ver25'
    local view = view_with()
    local plain = helpers.buffer_with({ '' })
    vim.api.nvim_set_current_buf(view)
    zippy.set(true)
    assert.are.equal('n:block,i:ver25,a:SkgZippyCursor', vim.o.guicursor)
    assert.are.equal(vim.api.nvim_get_color_by_name('green'),
                     cursor_group_background())
    assert.is_true(#vim.api.nvim_get_autocmds(
                     { group = 'skg_zippy_cursor' }) > 0)
    vim.api.nvim_set_current_buf(plain)
    assert.are.equal('n:block,i:ver25', vim.o.guicursor)
    vim.api.nvim_set_current_buf(view)
    assert.are.equal('n:block,i:ver25,a:SkgZippyCursor', vim.o.guicursor)
    zippy.cursor_color = 'yellow'
    zippy.refresh_cursor_color()
    assert.are.equal(vim.api.nvim_get_color_by_name('yellow'),
                     cursor_group_background())
    zippy.set(false)
    assert.are.equal('n:block,i:ver25', vim.o.guicursor)
    assert.has_error(function ()
      vim.api.nvim_get_autocmds({ group = 'skg_zippy_cursor' }) end)
    assert.is_nil(zippy.original_guicursor)
  end)

  it('on in a plain buffer, changes nothing, and a buffer becoming an skg'
     .. ' buffer there colours the cursor', function ()
    vim.o.guicursor = 'n:block'
    local buf = helpers.buffer_with({ '' })
    zippy.set(true)
    assert.are.equal('n:block', vim.o.guicursor)
    keymaps.attach_content_view(buf)
    assert.are.equal('n:block,a:SkgZippyCursor', vim.o.guicursor)
    zippy.set(false)
    assert.are.equal('n:block', vim.o.guicursor)
  end)

  it("takes a 'guicursor' something else set meanwhile as the one to"
     .. ' restore, and a colorscheme does not lose the colour', function ()
    vim.o.guicursor = 'n:block'
    view_with()
    zippy.set(true)
    vim.o.guicursor = 'n:hor20'
    vim.cmd('highlight clear')
    vim.cmd('doautocmd ColorScheme')
    assert.are.equal('n:hor20,a:SkgZippyCursor', vim.o.guicursor)
    assert.are.equal(vim.api.nvim_get_color_by_name('green'),
                     cursor_group_background())
    zippy.set(false)
    assert.are.equal('n:hor20', vim.o.guicursor)
  end)

  it("leaves an empty 'guicursor', which styles no cursor, alone", function ()
    vim.o.guicursor = ''
    view_with()
    zippy.set(true)
    assert.are.equal('', vim.o.guicursor)
    zippy.set(false)
    assert.are.equal('', vim.o.guicursor)
  end)
end)
