-- Mirrors tests/elisp/test-skg-reload.el (the parts meaningful in Lua:
-- module refresh, what a reload carries across it, and the reload of
-- every module, command and key; the elisp concerns about
-- permanent-local vars and keymap identity have no Lua analog -- see
-- the header of nvim/lua/skg/reload.lua).

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local reload = require('skg.reload')

---Run reload.reload with a module on disk that fails to load, as a
---stray edit in progress would; returns whether the reload succeeded
---and its error.
---@return boolean, any
local function reload_failing_to_load ()
  local real_names = reload.module_names_on_disk
  package.preload['skg.zz_broken'] = function ()
    error('broken module', 0) end
  reload.module_names_on_disk = function ()
    local names = real_names()
    table.insert(names, 'skg.zz_broken')
    return names end
  local ok, err = pcall(reload.reload)
  reload.module_names_on_disk = real_names
  package.preload['skg.zz_broken'] = nil
  package.loaded['skg.zz_broken'] = nil -- the mark a failed require leaves
  return ok, err
end

describe('skg.reload', function ()
  it('replaces skg module tables with fresh ones', function ()
    local payload_before = require('skg.payload')
    payload_before.marker_that_should_not_survive = true
    reload.reload()
    local payload_after = require('skg.payload')
    assert.is_nil(payload_after.marker_that_should_not_survive)
    assert.are_not.equal(payload_before, payload_after)
  end)

  it('keeps skg.log, and so the log settings', function ()
    -- As Emacs's reload never unloads skg-log.
    local log = require('skg.log')
    log.log_file = '/tmp/skg-reload-spec.log'
    log.log_categories = { 'save' }
    reload.reload()
    assert.are.equal(log, require('skg.log'))
    assert.are.equal('/tmp/skg-reload-spec.log', require('skg.log').log_file)
    assert.are.same({ 'save' }, require('skg.log').log_categories)
    log.log_file = nil
    log.log_categories = {}
  end)

  it('leaves non-skg modules alone', function ()
    local plenary_before = package.loaded['plenary.busted']
    reload.reload()
    assert.are.equal(plenary_before, package.loaded['plenary.busted'])
  end)

  it('loads every module on disk', function ()
    -- Mirrors test-skg-reload-unloads-every-client-feature: Emacs's
    -- reload loads every file, so a broken one fails at once.
    local names = reload.module_names_on_disk()
    for _, expected in ipairs({ 'skg', 'skg.client', 'skg.sexpr.parse',
                                'skg.save.confirmations' }) do
      assert.is_true(vim.tbl_contains(names, expected), expected) end
    reload.reload()
    for _, name in ipairs(names) do
      assert.is_truthy(package.loaded[name], name) end
  end)

  it('fails at once, with its own error, on a module that cannot load',
     function ()
    local ok, err = reload_failing_to_load()
    assert.is_false(ok)
    assert.are.equal('broken module', err)
  end)

  it('lets a command whose module cannot load show its own error',
     function ()
    local keymaps = require('skg.keymaps')
    package.preload['skg.zz_broken'] = function ()
      error('broken module', 0) end
    keymaps.commands.ZzBroken = { module = 'skg.zz_broken', fn = 'run',
                                  desc = 'a command of a broken module' }
    local shown = nil
    local real_notify = vim.notify
    vim.notify = function (message, level)
      shown = { message = message, level = level } end
    keymaps.invoke('ZzBroken')
    vim.notify = real_notify
    keymaps.commands.ZzBroken = nil
    package.preload['skg.zz_broken'] = nil
    package.loaded['skg.zz_broken'] = nil
    assert.are.same({ message = 'broken module',
                      level = vim.log.levels.ERROR }, shown)
  end)

  it('carries the port and the config path across a reload, even one'
     .. ' that fails', function ()
    -- Mirrors test-skg-reload-preserves-client-settings.
    for _, fails in ipairs({ false, true }) do
      require('skg.client').port = 1999
      require('skg.config').config_file_path = '/x/y.toml'
      require('skg').config_path = '/x/y.toml'
      if fails then
        assert.is_false(reload_failing_to_load())
      else
        reload.reload() end
      assert.are.equal(1999, require('skg.client').port)
      assert.are.equal('/x/y.toml', require('skg.config').config_file_path)
      assert.are.equal('/x/y.toml', require('skg').config_path)
    end
    require('skg.client').port = nil
    require('skg.config').config_file_path = nil
    require('skg').config_path = nil
  end)

  it('ends the connection as a lost one ends: buffers unlock, handlers'
     .. ' go', function ()
    local server = helpers.connect_to_fake_server(function () end)
    require('skg.client').connect()
    require('skg.state').register_response_handler('content-view',
      function () end, true)
    local lock = require('skg.lock')
    local view = vim.api.nvim_create_buf(true, false)
    vim.b[view].skg_view_id = 'view-locked-by-a-save'
    lock.lock_for_save(view)
    reload.reload()
    server.close()
    assert.is_false(vim.b[view].skg_save_locked)
    vim.api.nvim_buf_delete(view, { force = true })
    assert.is_nil(require('skg.state').tcp)
    helpers.reset_client_state()
  end)

  it('defines commands and binds keys added since startup', function ()
    -- Mirrors Emacs's reload of skg-keymaps-and-aliases.el.
    vim.cmd.runtime('plugin/skg.lua')
    pcall(vim.api.nvim_del_user_command, 'SkgConnectionVerify')
    pcall(vim.api.nvim_del_user_command, 'SkgSave')
    local view = vim.api.nvim_create_buf(true, false)
    vim.b[view].skg_view_id = 'view-opened-before-the-reload'
    reload.reload()
    local commands = vim.api.nvim_get_commands({})
    assert.is_truthy(commands.SkgConnectionVerify)
    assert.is_truthy(commands.SkgSave)
    local bound = vim.api.nvim_buf_call(view, function ()
      return vim.fn.maparg('<localleader>gg', 'n', false, true) end)
    assert.are.equal(1, bound.buffer)
    vim.api.nvim_buf_delete(view, { force = true })
  end)

  -- Mirrors test-skg-reload-refreshes-keymap-bindings.
  it("binds a view's clobbered key to its command again", function ()
    local view = vim.api.nvim_create_buf(true, false)
    vim.b[view].skg_view_id = 'view-with-a-clobbered-key'
    require('skg.keymaps').attach_content_view(view)
    local clobbered = false
    vim.keymap.set('n', '<localleader>gg', function () clobbered = true end,
                   { buffer = view })
    reload.reload()
    local went = false
    local id_search = require('skg.id_search')
    local real_goto = id_search.goto_id_near_point
    id_search.goto_id_near_point = function () went = true end
    local bound = vim.api.nvim_buf_call(view, function ()
      return vim.fn.maparg('<localleader>gg', 'n', false, true) end)
    local ok, err = pcall(bound.callback)
    id_search.goto_id_near_point = real_goto
    vim.api.nvim_buf_delete(view, { force = true })
    assert(ok, err)
    assert.is_true(went)
    assert.is_false(clobbered)
  end)

  it('leaves zippy first, as Emacs unloading skg-zippy-mode does: no'
     .. " buffer keeps zippy's keys, nor the cursor its colour", function ()
    local guicursor = vim.o.guicursor
    local view = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_set_current_buf(view)
    vim.b[view].skg_view_id = 'view-in-zippy'
    require('skg.keymaps').attach_content_view(view)
    require('skg.zippy').set(true)
    assert.are_not.equal(guicursor, vim.o.guicursor)
    reload.reload()
    assert.is_false(require('skg.zippy').on)
    assert.is_nil(vim.b[view].skg_zippy)
    assert.are.equal('', vim.fn.maparg('x', 'n'))
    assert.are.equal(guicursor, vim.o.guicursor)
    vim.api.nvim_buf_delete(view, { force = true })
  end)

  it('preserves the herald rule table across a reload', function ()
    -- Mirrors test-skg-reload.el's herald-table preservation.
    local herald_rules = require('skg.herald_rules')
    local rules = require('skg.sexpr.parse').read(
      '(skg (focused) node (gnid))')
    herald_rules.install_rules(rules)
    reload.reload()
    local reloaded = require('skg.herald_rules')
    assert.are.equal(rules, reloaded.get_rules())
  end)

  it('preserves the skgrepo label table across a reload', function ()
    local herald_rules = require('skg.herald_rules')
    herald_rules.install_skgrepo_labels(require('skg.sexpr.parse').read(
      '(skgrepoLabels ("main" "m"))'))
    local labels = herald_rules.get_skgrepo_labels()
    reload.reload()
    local reloaded = require('skg.herald_rules')
    assert.are_not.equal(herald_rules, reloaded)
    assert.are.equal(labels, reloaded.get_skgrepo_labels())
    assert.are.same({ main = 'm' }, reloaded.get_skgrepo_labels())
  end)

  it('preserves the herald rule table even when the reload fails',
     function ()
    -- The unwind-protect case: a load error must not cost the session
    -- its only copy of the table.
    local herald_rules = require('skg.herald_rules')
    local rules = require('skg.sexpr.parse').read('(skg (folded))')
    herald_rules.install_rules(rules)
    assert.is_false(reload_failing_to_load()) -- the error propagates
    local reloaded = require('skg.herald_rules')
    assert.are.equal(rules, reloaded.get_rules())
  end)

  -- Mirrors test-skg-reload-preserves-herald-rules-on-load-error.
  it('preserves the skgrepo label table even when the reload fails',
     function ()
    local herald_rules = require('skg.herald_rules')
    herald_rules.install_skgrepo_labels(require('skg.sexpr.parse').read(
      '(skgrepoLabels ("main" "m"))'))
    local labels = herald_rules.get_skgrepo_labels()
    assert.is_false(reload_failing_to_load()) -- the error propagates
    local reloaded = require('skg.herald_rules')
    assert.are_not.equal(herald_rules, reloaded)
    assert.are.equal(labels, reloaded.get_skgrepo_labels())
    assert.are.same({ main = 'm' }, reloaded.get_skgrepo_labels())
  end)

  it('preserves the linkstack across a reload, even one that fails',
     function ()
    -- Mirrors test-skg-reload-preserves-client-settings's linkstack.
    for _, fails in ipairs({ false, true }) do
      local stack = { { 'id1', 'title 1' } }
      require('skg.state').linkstack = stack
      if fails then
        assert.is_false(reload_failing_to_load())
      else
        reload.reload() end
      assert.are.equal(stack, require('skg.state').linkstack)
    end
  end)
end)
