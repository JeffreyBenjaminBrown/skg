-- Shared helpers for the skg nvim specs.
-- (The analog of elisp/skg-test-utils.el, plus the loopback fake
-- server several protocol specs use.)

local M = {}

---The parsed sexp in the file at PATH_IN_REPO, relative to the
---repository root.
---@param path_in_repo string
---@return any
local function read_fixture_sexp (path_in_repo)
  local handle = assert(io.open(
    _G.skg_test_repo_root() .. '/' .. path_in_repo, 'r'))
  local text = handle:read('*a')
  handle:close()
  return require('skg.sexpr.parse').read(text)
end

---Install the pinned herald-rule fixture, and the skgrepo label table
---the rendering cases assume, so specs need no server. (The Emacs
---tests draw by the herald script instead: 'skg-test-install-herald-script'.)
function M.install_fixture_herald_rules ()
  local herald_rules = require('skg.herald_rules')
  herald_rules.install_rules(
    read_fixture_sexp('tests/shared/herald-rules.sexp'))
  herald_rules.install_skgrepo_labels(
    read_fixture_sexp('tests/shared/herald-skgrepo-labels.sexp'))
end

---An LP-framed message around PAYLOAD.
---@param payload string
---@return string
function M.framed (payload)
  return string.format('Content-Length: %d\r\n\r\n%s',
                       #payload, payload)
end

---The text of the file at PATH_IN_REPO, relative to the repository
---root, without its trailing newline.
---@param path_in_repo string
---@return string
local function fixture_text (path_in_repo)
  local handle = assert(io.open(
    _G.skg_test_repo_root() .. '/' .. path_in_repo, 'r'))
  local text = handle:read('*a')
  handle:close()
  return (text:gsub('\n$', ''))
end

---The framed answer to a "herald rules" request: the pinned fixture
---tables, those 'install_fixture_herald_rules' installs.
---@return string
function M.framed_fixture_herald_rules ()
  local rules = fixture_text('tests/shared/herald-rules.sexp')
    :gsub('\\', '\\\\'):gsub('"', '\\"')
  return M.framed('((response-type herald-rules) (content "' .. rules .. '") '
                  .. fixture_text('tests/shared/herald-skgrepo-labels.sexp')
                  .. ')')
end

---The framed answer to a "server warnings" request listing WARNINGS.
---@param warnings string[]
---@return string
function M.framed_server_warnings (warnings)
  local quoted = {}
  for _, warning in ipairs(warnings) do
    table.insert(quoted, string.format('%q', warning)) end
  return M.framed(string.format(
    '((response-type server-warnings) (warnings (%s)))',
    table.concat(quoted, ' ')))
end

---A minimal TCP server on 127.0.0.1. ON_REQUEST(line, respond) runs
---for each newline-terminated request line; respond(text) writes raw
---bytes back. The "server warnings" request every new connection
---sends is answered here, with SERVER_WARNINGS (default none), and
---not passed to ON_REQUEST -- unless SERVER_WARNINGS is false, which
---passes it on like any other line. So is the first "herald rules"
---request of each connection, which every new connection sends,
---answered with the pinned fixture tables
---('framed_fixture_herald_rules') -- unless HERALD_RULES is false.
---Returns {port, close}.
---@param on_request fun(line: string, respond: fun(text: string))
---@param server_warnings string[]|false|nil
---@param herald_rules false|nil
---@return table
function M.fake_server (on_request, server_warnings, herald_rules)
  local server = vim.uv.new_tcp()
  server:bind('127.0.0.1', 0)
  local connections = {}
  server:listen(16, function ()
    local connection = vim.uv.new_tcp()
    server:accept(connection)
    table.insert(connections, connection)
    local pending = ''
    local rules_asked = false
    connection:read_start(function (err, chunk)
      if err or chunk == nil then return end
      pending = pending .. chunk
      while true do
        local line, rest = pending:match('^([^\n]*)\n(.*)$')
        if not line then break end
        pending = rest
        if line == '((request . "server warnings"))'
           and server_warnings ~= false then
          connection:write(M.framed_server_warnings(server_warnings or {}))
        elseif line == '((request . "herald rules"))'
               and herald_rules ~= false and not rules_asked then
          rules_asked = true
          connection:write(M.framed_fixture_herald_rules())
        else
          on_request(line, function (text) connection:write(text) end) end
      end
    end)
  end)
  return {
    port = server:getsockname().port,
    close = function ()
      for _, connection in ipairs(connections) do
        pcall(function ()
          connection:read_stop()
          connection:close() end)
      end
      pcall(function () server:close() end)
    end }
end

---Point the client at a fake server; returns it. Callers own closing
---it and calling M.reset_client_state after. HERALD_RULES as for
---M.fake_server.
---@param on_request fun(line: string, respond: fun(text: string))
---@param herald_rules false|nil
---@return table
function M.connect_to_fake_server (on_request, herald_rules)
  local server = M.fake_server(on_request, nil, herald_rules)
  require('skg.client').port = server.port
  return server
end

---Tear down connection and handler state between specs.
function M.reset_client_state ()
  require('skg.lock').end_stream()
  require('skg.lock').unlock_all_save_locked()
  local state = require('skg.state')
  state.close_connection()
  state.response_handler_map = {}
  state.lp_pending_count = 0
  state.lp_reset()
  state.connection_reset_hooks = {}
  require('skg.client').port = nil
end

---Delete every skg view buffer without ceremony.
function M.wipe_skg_buffers ()
  local buffer = require('skg.buffer')
  for _, buf in ipairs(buffer.all_skg_buffers()) do
    vim.bo[buf].modified = false
    pcall(vim.api.nvim_buf_delete, buf, { force = true })
  end
end

---A listed buffer holding TEXT (one string, or a list of lines), made
---current, with the cursor on LINE (default 1).
---@param text string|string[]
---@param line? integer
---@return integer
function M.buffer_with (text, line)
  local lines = type(text) == 'table' and text or vim.split(text, '\n')
  local buf = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  vim.api.nvim_set_current_buf(buf)
  vim.api.nvim_win_set_cursor(0, { line or 1, 0 })
  return buf
end

---The current buffer's text, its lines joined by newlines.
---@return string
function M.buffer_text ()
  return table.concat(vim.api.nvim_buf_get_lines(0, 0, -1, false), '\n')
end

return M
