-- The dispatcher of skg.keymaps: a refusal, an 'error ()' a command
-- raises, is shown as one line at error level, as Emacs shows a
-- 'user-error' ('docs/nvim-client-deviations.org').

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local keymaps = require('skg.keymaps')

describe('skg.keymaps refusals', function ()
  local real_notify = vim.notify
  local shown

  before_each(function ()
    shown = {}
    vim.notify = function (message, level)
      table.insert(shown, { message = message, level = level }) end
  end)

  after_each(function ()
    vim.notify = real_notify
    keymaps.commands.TestRefusal = nil
    package.loaded['skg.test_refusal'] = nil
  end)

  it('strips the FILE:LINE: prefixes error() adds', function ()
    assert.are.equal('Cannot do it',
      keymaps.refusal_line('/x/skg/save.lua:67: /x/skg/save.lua:123: Cannot do it'))
    assert.are.equal('Cannot do it', keymaps.refusal_line('Cannot do it'))
    assert.are.equal('Cannot read b.lua:3: here',
      keymaps.refusal_line('a.lua:1: Cannot read b.lua:3: here'))
  end)

  it('shows a refusal from a command it invokes as one line', function ()
    package.loaded['skg.test_refusal'] = {
      refuse = function () error('Cannot do it here') end }
    keymaps.commands.TestRefusal = { module = 'skg.test_refusal',
                                     fn = 'refuse', desc = 'refuses' }
    assert.has_no.errors(function () keymaps.invoke('TestRefusal') end)
    assert.are.same({ { message = 'Cannot do it here',
                        level = vim.log.levels.ERROR } }, shown)
  end)

  it("shows the switch's refusal of an unsaved view as one line,"
     .. ' from its key and from its Ex command', function ()
    local buf = helpers.buffer_with({ '* (skg node (gnid a)) a' })
    vim.b[buf].skg_view_id = 'view-a'
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { '* (skg node (gnid a)) a!' })
    assert.is_true(vim.bo[buf].modified)
    keymaps.apply_bindings(buf, { { 'vl', 'RestrictRepoSet' } })
    local key = vim.api.nvim_replace_termcodes(
      vim.g.maplocalleader or '\\', true, false, true)
    vim.api.nvim_feedkeys(key .. 'vl', 'x', false)
    keymaps.define_ex_commands()
    vim.cmd('SkgRestrictRepoSet')
    local refusal = 'Save or revert every skg view before switching'
      .. ' the skgrepo restriction'
    assert.are.same({ { message = refusal, level = vim.log.levels.ERROR },
                      { message = refusal, level = vim.log.levels.ERROR } },
                    shown)
    vim.bo[buf].modified = false
    vim.api.nvim_buf_delete(buf, { force = true })
  end)
end)

-- 'keymaps.commands' names each command's module and function as
-- strings, resolved only when the command runs; a function moved to
-- another module without its entry would fail only then.
describe('skg.keymaps command table', function ()
  it("names, for every command, a module that loads and its function",
     function ()
    local unresolved = {}
    for name, spec in pairs(keymaps.commands) do
      local ok, module = pcall(require, spec.module)
      if not (ok and type(module[spec.fn]) == 'function') then
        table.insert(unresolved, name .. ' -> ' .. spec.module
                                 .. '.' .. spec.fn) end
    end
    table.sort(unresolved)
    assert.are.same({}, unresolved)
  end)

  it('binds keys only to commands it defines', function ()
    local undefined = {}
    for _, bindings in ipairs({ keymaps.content_view_bindings,
                                keymaps.file_bindings,
                                keymaps.report_bindings,
                                keymaps.global_bindings,
                                keymaps.neogit_bindings,
                                keymaps.dired_bindings }) do
      for _, binding in ipairs(bindings) do
        if not keymaps.commands[binding[2]] then
          table.insert(undefined, binding[1] .. ' -> ' .. binding[2]) end
      end
    end
    assert.are.same({}, undefined)
  end)
end)

-- Emacs binds C-c C-o to skg-goto-most-focused in views and reports, in place of
-- org's open-at-point, which cannot follow skg links.
describe("skg.keymaps' twin of C-c C-o", function ()
  local id_search = require('skg.id_search')
  local real_goto = id_search.goto_most_focused
  local gotos

  before_each(function ()
    gotos = 0
    id_search.goto_most_focused = function () gotos = gotos + 1 end
  end)

  after_each(function ()
    id_search.goto_most_focused = real_goto
    pcall(vim.api.nvim_buf_delete, vim.api.nvim_get_current_buf(),
          { force = true })
  end)

  it('binds <localleader><C-o> to Goto in a view and a report', function ()
    for _, bindings in ipairs({ keymaps.content_view_bindings,
                                keymaps.report_bindings }) do
      local bound = {}
      for _, binding in ipairs(bindings) do bound[binding[1]] = binding[2] end
      assert.are.equal('GotoMostFocused', bound['<C-o>'])
    end
    local buf = helpers.buffer_with({ '* a' })
    keymaps.attach_report(buf)
    vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes(
      (vim.g.maplocalleader or '\\') .. '<C-o>', true, false, true),
      'x', false)
    assert.are.equal(1, gotos)
  end)

  it("makes nvim-orgmode's open-at-point run Goto in a view, and only"
     .. ' there', function ()
    do -- nvim-orgmode and its parser, as in todo_cycle_spec.lua.
      local busted = vim.api.nvim_get_runtime_file(
        'lua/plenary/busted.lua', false)[1]
      local start = vim.fn.fnamemodify(busted, ':h:h:h:h')
      for _, plugin in ipairs({ 'orgmode', 'nvim-org-treesitter-parser' }) do
        if vim.fn.isdirectory(start .. '/' .. plugin) == 1 then
          vim.opt.runtimepath:append(start .. '/' .. plugin) end
      end
      require('orgmode').setup({})
    end
    local plain = helpers.buffer_with({ '* a' })
    vim.bo[plain].filetype = 'org'
    keymaps.wrap_org_open_at_point()
    pcall(require('orgmode').action, 'org_mappings.open_at_point')
    assert.are.equal(0, gotos)
    vim.api.nvim_buf_delete(plain, { force = true })
    local view = helpers.buffer_with({ '* a' })
    vim.bo[view].filetype = 'org'
    vim.b[view].skg_content_view = true
    keymaps.attach_content_view(view)
    require('orgmode').action('org_mappings.open_at_point')
    assert.are.equal(1, gotos)
  end)
end)

-- Emacs's global keys, and its keys in magit; plugin/skg.lua binds
-- their twins.
describe("plugin/skg.lua's keys outside skg buffers", function ()
  local key = vim.api.nvim_replace_termcodes(
    vim.g.maplocalleader or '\\', true, false, true)

  before_each(function ()
    vim.cmd.runtime('plugin/skg.lua')
  end)

  after_each(function ()
    keymaps.commands.Define.module = 'skg.define'
    package.loaded['skg.test_global'] = nil
    pcall(vim.api.nvim_buf_delete, vim.api.nvim_get_current_buf(),
          { force = true })
  end)

  it('binds search, define, goto by ID and the restriction switch in'
     .. ' every buffer, as Emacs binds them globally', function ()
    helpers.buffer_with({ 'any text' })
    for _, keys in ipairs({ 'ff', 'fm', 'fa', 'ee', 'el', 'hd', 'gi', 'vl' }) do
      local mapping = vim.fn.maparg(key .. keys, 'n', false, true)
      assert.are.equal(0, mapping.buffer, keys)
      assert.is_truthy(mapping.callback, keys)
    end
    local defined = 0
    package.loaded['skg.test_global'] = {
      define = function () defined = defined + 1 end }
    keymaps.commands.Define.module = 'skg.test_global'
    vim.api.nvim_feedkeys(key .. 'hd', 'x', false)
    assert.are.equal(1, defined)
  end)

  it("binds goto, goto-and-close and id-next/prev in neogit's buffers,"
     .. " as Emacs binds them in magit's", function ()
    local buf = helpers.buffer_with({ 'modified  a.skg' })
    vim.bo[buf].filetype = 'NeogitStatus'
    local bound = {}
    for _, keys in ipairs({ 'gg', 'GG', 'gl', 'gr', 'Gr', 'ni', 'pi' }) do
      local mapping = vim.fn.maparg(key .. keys, 'n', false, true)
      bound[keys] = mapping.buffer == 1 and mapping.desc or nil
    end
    assert.are.same({ gg = keymaps.commands.GotoMostFocused.desc,
                      GG = keymaps.commands.GotoMostFocusedAndCloseThis.desc,
                      gl = keymaps.commands.GotoLeastFocused.desc,
                      gr = keymaps.commands.GotoAsRoot.desc,
                      Gr = keymaps.commands.GotoAsRootAndCloseThis.desc,
                      ['ni'] = keymaps.commands.NextId.desc,
                      pi = keymaps.commands.PrevId.desc }, bound)
  end)
end)
