-- Coverage for skg.init ('init', ':SkgInit') against the loopback fake
-- server: what a refusal leaves, the words of a bad config, and the
-- ready line after the wait for the herald rule table. The analog of
-- 'skg-client-init' in elisp/skg-client.el, which tests/elisp/
-- test-skg-client.el tests only through the port switch.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local client = require('skg.client')
local config = require('skg.config')
local herald_rules = require('skg.herald_rules')
local init = require('skg')
local state = require('skg.state')

---A config file naming PORT; returns its absolute path.
---@param port integer|nil
---@return string
local function config_file_for (port)
  local file = vim.fn.tempname() .. '.toml'
  vim.fn.writefile(port and { 'port = ' .. port } or { 'nothing' }, file)
  return vim.fn.fnamemodify(file, ':p')
end

describe('skg.init', function ()
  local server, notified, real_notify, real_attempt_timeout_ms

  before_each(function ()
    notified = {}
    real_notify = vim.notify
    vim.notify = function (message) table.insert(notified, message) end
    real_attempt_timeout_ms = herald_rules.attempt_timeout_ms
  end)

  after_each(function ()
    vim.notify = real_notify
    herald_rules.attempt_timeout_ms = real_attempt_timeout_ms
    if server then server.close() server = nil end
    helpers.wipe_skg_buffers()
    helpers.reset_client_state()
    config.config_file_path = nil
    init.config_path = nil
    helpers.install_fixture_herald_rules()
  end)

  ---Serve verify-connection, and the herald rules as RULES_TEXT (none
  ---when nil).
  ---@param rules_text string|nil
  local function serve (rules_text)
    server = helpers.fake_server(function (line, respond)
      if line:find('verify connection', 1, true) then
        respond(helpers.framed(
          '((response-type verify-connection) (content "connected"))'))
      elseif line:find('herald rules', 1, true) and rules_text then
        respond(helpers.framed(
          '((response-type herald-rules) (content "' .. rules_text .. '")'
          .. ' (skgrepoLabels ("main" "m")))'))
      end
    end, nil, false) -- this spec answers the connect-time fetch itself
  end

  it('waits for the herald rule table, replacing the old one, and says'
     .. ' which port is ready with how many rules', function ()
    -- As 'skg-client-init' does: "skg ready on port N -- K herald
    -- rules loaded."
    serve('(skg (a) (b) (c))')
    local config_file = config_file_for(server.port)
    init.init(config_file)
    assert.are.equal('(skg (a) (b) (c))',
      require('skg.sexpr.parse').to_string(herald_rules.get_rules()))
    assert.are.equal(string.format(
      'skg ready on port %d -- 3 herald rules loaded.', server.port),
      notified[#notified])
    assert.are.equal(config_file, config.config_file_path)
    assert.are.equal(server.port, client.port)
  end)

  it('says so when the rule table comes back empty', function ()
    herald_rules.attempt_timeout_ms = 50
    serve(nil)
    local config_file = config_file_for(server.port)
    init.init(config_file)
    assert.is_nil(herald_rules.get_rules())
    assert.are.equal(string.format(
      'skg connected on port %d, but the herald rule table came back'
        .. ' empty, so heralds will not render. See server-to-user.log in'
        .. ' the newest folder of %s.running/ .', server.port, config_file),
      notified[#notified])
  end)

  it('changes nothing when it refuses another port', function ()
    -- Emacs reads the port and refuses before it sets anything.
    serve('(skg (a))')
    local first_config = config_file_for(server.port)
    init.init(first_config)
    local view = vim.api.nvim_create_buf(true, false)
    vim.b[view].skg_view_id = 'view-from-the-first-server'
    local ok, err = pcall(init.init, config_file_for(server.port + 1))
    vim.api.nvim_buf_delete(view, { force = true })
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('SkgCloseAllSkgBuffers', 1, true))
    assert.are.equal(first_config, config.config_file_path)
    assert.are.equal(first_config, init.config_path)
    assert.are.equal(server.port, client.port)
    assert.is_truthy(state.tcp)
  end)

  it('words a bad config as Emacs does, and changes nothing', function ()
    local missing = vim.fn.tempname() .. '-missing.toml'
    local ok, err = pcall(init.init, missing)
    assert.is_false(ok)
    assert.are.equal(
      'Opening input file: No such file or directory, ' .. missing, err)
    local portless = config_file_for(nil)
    ok, err = pcall(init.init, portless)
    assert.is_false(ok)
    assert.are.equal('No port setting found in ' .. portless, err)
    assert.is_nil(config.config_file_path)
    assert.is_nil(client.port)
  end)
end)
