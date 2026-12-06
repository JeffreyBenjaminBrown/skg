-- Mirrors tests/elisp/test-skg-client.el (the connect-failure message
-- test), plus a loopback fake-server suite that exercises the full
-- networking stack -- connect, request, LP-framed reply, dispatch,
-- busy-initializing, sentinel cleanup -- without a real skg server.
-- (The real-server counterparts live in tests/integration/.)

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local client = require('skg.client')
local config = require('skg.config')
local state = require('skg.state')

local fake_server = helpers.fake_server
local framed = helpers.framed

describe('skg.client', function ()
  local server

  before_each(function ()
    state.close_connection()
    state.response_handler_map = {}
    state.lp_pending_count = 0
    state.lp_reset()
    state.connection_reset_hooks = {}
  end)

  after_each(function ()
    if server then server.close() server = nil end
    state.close_connection()
    client.port = nil
    config.config_file_path = nil
  end)

  it('reports a helpful message when the server is unreachable',
     function ()
    -- Mirrors test-skg-connect-failure-points-to-startup-logs.
    local config_dir = vim.fn.tempname()
    vim.fn.mkdir(config_dir, 'p')
    local config_file = config_dir .. '/skgconfig.toml'
    vim.fn.writefile({ 'port = 1' }, config_file) -- nothing listens on 1
    config.config_file_path = config_file
    client.port = nil
    local ok, err = pcall(client.connect)
    assert.is_false(ok)
    local message = tostring(err)
    assert.is_truthy(message:find(
      'Could not connect to the SKG server on port 1', 1, true))
    assert.is_truthy(message:find(
      vim.fn.fnamemodify(config_file, ':p') .. '.running/', 1, true))
    assert.is_truthy(message:find('server-to-user.log', 1, true))
    assert.is_truthy(message:find('start-servers.*.log', 1, true))
    assert.is_falsy(message:find('logs/', 1, true))
    vim.fn.delete(config_dir, 'rf')
  end)

  -- Mirrors test-skg-connect-failure-points-to-startup-logs.
  it('names the cause of a failed connection, as libuv says it',
     function ()
    local config_dir = vim.fn.tempname()
    vim.fn.mkdir(config_dir, 'p')
    local config_file = config_dir .. '/skgconfig.toml'
    vim.fn.writefile({ 'port = 1' }, config_file) -- nothing listens on 1
    config.config_file_path = config_file
    client.port = nil
    local ok, err = pcall(client.connect)
    vim.fn.delete(config_dir, 'rf')
    assert.is_false(ok)
    assert.are.equal('Connection error: ECONNREFUSED',
                     vim.split(tostring(err), '\n')[7])
  end)

  -- Mirrors test-skg-connect-before-init-says-so.
  it('refuses before init, saying how to initialize, and tries no'
     .. ' connection', function ()
    config.config_file_path = nil
    client.port = nil
    local tried = false
    local real_new_tcp = vim.uv.new_tcp
    vim.uv.new_tcp = function () tried = true return real_new_tcp() end
    local ok, err = pcall(client.connect)
    vim.uv.new_tcp = real_new_tcp
    assert.is_false(ok)
    assert.are.equal('skg: not initialized; run :SkgInit <skgconfig.toml>',
                     require('skg.keymaps').refusal_line(err))
    assert.is_false(tried)
  end)

  it('names the run folder in words when the config is unknown',
     function ()
    config.config_file_path = nil
    local message = client.server_unavailable_message('refused')
    assert.is_truthy(message:find(
      'CONFIG.running/, beside the config file', 1, true))
    assert.is_falsy(message:find('logs/', 1, true))
  end)

  it('connects, sends a request, and dispatches the framed reply',
     function ()
    server = fake_server(function (line, respond)
      if line:find('verify connection', 1, true) then
        respond(framed(
          '((response-type verify-connection) (content "pong"))'))
      end
    end)
    client.port = server.port
    local seen = nil
    state.register_response_handler('verify-connection',
      function (payload) seen = payload end, true)
    client.send_string('((request . "verify connection"))\n')
    vim.wait(2000, function () return seen ~= nil end, 10)
    assert.is_truthy(seen)
    assert.is_truthy(seen:find('pong', 1, true))
  end)

  it('handles a reply split across many small chunks', function ()
    local payload =
      '((response-type verify-connection) (content "chunked ñ"))'
    local message = framed(payload)
    server = fake_server(function (_line, respond)
      -- Send one byte at a time: worst-case reassembly.
      for i = 1, #message do respond(message:sub(i, i)) end
    end)
    client.port = server.port
    local seen = nil
    state.register_response_handler('verify-connection',
      function (payload_text) seen = payload_text end, true)
    client.send_string('((request . "verify connection"))\n')
    vim.wait(2000, function () return seen ~= nil end, 10)
    assert.are.equal(payload, seen)
  end)

  it('tears down streams and handlers on busy-initializing',
     function ()
    server = fake_server(function (_line, respond)
      respond('((busy-initializing . "still loading the graph"))\n')
    end, false) -- a busy server answers the warnings request so too
    client.port = server.port
    local reset_ran = false
    table.insert(state.connection_reset_hooks,
                 function () reset_ran = true end)
    state.register_response_handler('verify-connection',
      function () end, true)
    client.send_string('((request . "verify connection"))\n')
    vim.wait(2000, function () return reset_ran end, 10)
    assert.is_true(reset_ran)
    assert.are.same({}, state.response_handler_map)
    assert.are.equal(0, state.lp_pending_count)
  end)

  it('runs the sentinel cleanup when the server closes the socket',
     function ()
    server = fake_server(function () end)
    client.port = server.port
    client.connect()
    state.register_response_handler('collateral-view',
      function () end, false)
    local reset_ran = false
    table.insert(state.connection_reset_hooks,
                 function () reset_ran = true end)
    -- a reply cut off with the connection
    state.lp_buffer = '((response-type . collat'
    state.lp_bytes_left = 40
    server.close()
    vim.wait(2000, function () return reset_ran end, 10)
    assert.is_true(reset_ran)
    assert.are.same({}, state.response_handler_map)
    assert.is_nil(state.tcp)
    assert.are.equal('', state.lp_buffer)
    assert.is_nil(state.lp_bytes_left)
  end)

  it('resets the reader only where the connection ends or starts over',
     function ()
    -- A reset before a request dropped a reply half read
    -- (TODO/DONE/problems.org, "A request's 'skg-lp-reset' can drop
    -- another request's reply").
    local dir = vim.fn.fnamemodify(debug.getinfo(1, 'S').source:sub(2), ':h:h:h')
      .. '/nvim/lua/skg'
    local callers = {}
    for _, file in ipairs(vim.fn.globpath(dir, '**/*.lua', false, true)) do
      for line in io.lines(file) do
        if line:find('lp_reset()', 1, true) and not line:find('function M.lp_reset', 1, true) then
          table.insert(callers, vim.fn.fnamemodify(file, ':t')) end end end
    assert.are.same({ 'client.lua', 'client.lua' }, callers)
  end)

  it('ends the connection on request as a lost one ends', function ()
    -- Emacs's skg-connection-end deletes the process, which runs the
    -- sentinel: buffers unlock, the stream ends, the handlers go.
    server = fake_server(function () end)
    client.port = server.port
    client.connect()
    state.register_response_handler('content-view', function () end, true)
    local reset_ran = false
    table.insert(state.connection_reset_hooks,
                 function () reset_ran = true end)
    client.connection_end()
    assert.is_true(reset_ran)
    assert.are.same({}, state.response_handler_map)
    assert.are.equal(0, state.lp_pending_count)
    assert.is_nil(state.tcp)
  end)

  it('waits as long as the connect takes, past three seconds', function ()
    -- Emacs's make-network-process with :nowait nil blocks until the
    -- system's connect ends.
    local real_new_tcp = vim.uv.new_tcp
    vim.uv.new_tcp = function ()
      local tcp = real_new_tcp()
      return setmetatable({
        connect = function (_self, _host, _port, callback)
          vim.defer_fn(function () callback(nil) end, 3200) end,
        read_start = function () end,
        write = function () end,
      }, { __index = function (_table, key)
             return function (_self, ...) return tcp[key](tcp, ...) end
           end })
    end
    client.port = 1
    local ok, err = pcall(client.connect)
    vim.uv.new_tcp = real_new_tcp
    assert.is_true(ok, tostring(err))
    state.tcp = nil
  end)

  it('says a malformed answer as one line, without a Lua path',
     function ()
    local shown = nil
    local real_notify = vim.notify
    vim.notify = function (message, level)
      shown = { message = message, level = level } end
    client.handle_rust_response_telling_errors(
      'Content-Type: nonsense\r\n\r\n')
    vim.notify = real_notify
    assert.are.same({ message = 'Malformed header in length-prefixed response',
                      level = vim.log.levels.ERROR }, shown)
  end)

  it('is idempotent while a live connection exists', function ()
    server = fake_server(function () end)
    client.port = server.port
    local first = client.connect()
    local second = client.connect()
    assert.are.equal(first, second)
  end)

  it('keeps a live connection when init names the same port', function ()
    server = fake_server(function () end)
    client.port = server.port
    local tcp = client.connect()
    client.end_connection_to_another_port(server.port)
    assert.are.equal(tcp, state.tcp)
  end)

  it('ends a live connection to another port when no skg buffer is open',
     function ()
    helpers.wipe_skg_buffers()
    server = fake_server(function () end)
    client.port = server.port
    client.connect()
    client.end_connection_to_another_port(server.port + 1)
    assert.is_nil(state.tcp)
  end)

  it('refuses another port while skg buffers are open', function ()
    server = fake_server(function () end)
    client.port = server.port
    local tcp = client.connect()
    local view = vim.api.nvim_create_buf(true, false)
    vim.b[view].skg_view_id = 'test-view'
    local ok, message = pcall(client.end_connection_to_another_port,
                              server.port + 1)
    vim.api.nvim_buf_delete(view, { force = true })
    assert.is_false(ok)
    assert.is_truthy(message:find('SkgCloseAllSkgBuffers', 1, true))
    assert.are.equal(tcp, state.tcp)
  end)

  describe('server warnings', function ()
    local server_warnings = require('skg.server_warnings')

    local function warnings_buffer ()
      for _, buf in ipairs(vim.api.nvim_list_bufs()) do
        if vim.api.nvim_buf_get_name(buf) == server_warnings.buffer_name then
          return buf end
      end
      return nil
    end

    local function wipe_warnings_buffer ()
      local buf = warnings_buffer()
      if buf then vim.api.nvim_buf_delete(buf, { force = true }) end
    end

    before_each(wipe_warnings_buffer)
    after_each(wipe_warnings_buffer)

    it('a new connection asks once, and a non-empty answer opens the'
       .. ' buffer', function ()
      server = fake_server(function () end,
        { "skgconfig.toml sets 'max_role_tree_depth', a key skg does not"
          .. " know, so it has no effect. Its current spelling is"
          .. " 'max_roleTree_depth'." })
      client.port = server.port
      client.connect()
      vim.wait(2000, function () return warnings_buffer() ~= nil end, 10)
      local buf = warnings_buffer()
      assert.is_truthy(buf)
      local text = table.concat(
        vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
      assert.is_truthy(text:find(
        "* skgconfig.toml sets 'max_role_tree_depth'", 1, true))
      assert.is_truthy(text:find("'max_roleTree_depth'", 1, true))
    end)

    -- Mirrors test-skg-a-new-connection-asks-for-the-server-warnings:
    -- a connection already open asks again for nothing.
    it('asks once per connection, not again while connected', function ()
      local asked = 0
      server = fake_server(function (line, respond)
        if line:find('server warnings', 1, true) then
          asked = asked + 1
          respond(helpers.framed_server_warnings({})) end
      end, false)
      client.port = server.port
      client.connect()
      vim.wait(2000, function () return asked == 1 end, 10)
      client.connect()
      vim.wait(200, function () return asked > 1 end, 10)
      assert.are.equal(1, asked)
    end)

    it('an empty answer opens nothing', function ()
      server = fake_server(function () end)
      client.port = server.port
      client.connect()
      assert.is_truthy(state.response_handler_map['server-warnings'])
      vim.wait(2000, function ()
        return state.response_handler_map['server-warnings'] == nil end, 10)
      assert.is_nil(state.response_handler_map['server-warnings'])
      assert.is_nil(warnings_buffer())
    end)
  end)
  it('send_request_line refuses an inner newline and adds a final one',
     function ()
    -- Mirrors test-skg-send-request-line-refuses-an-inner-newline.
    local sent, original = {}, client.send_string
    client.send_string = function (text) table.insert(sent, text) end
    local ok = pcall(function ()
      client.send_request_line('((request . "a"))')
      client.send_request_line('((request . "b"))\n') end)
    local refused = not pcall(client.send_request_line,
                              '((terms . "x\ny"))\n')
    client.send_string = original
    assert.is_true(ok)
    assert.is_true(refused)
    assert.are.same({ '((request . "a"))\n', '((request . "b"))\n' }, sent)
  end)
end)
