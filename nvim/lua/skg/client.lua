-- PURPOSE: The one TCP connection to the skg server, which every
-- command's request travels on. 'send_string' sends, connecting
-- first ('connect') when there is no live connection; 'connect' reads
-- the port from skgconfig.toml, asks for the startup warnings
-- (skg.server_warnings) and registers the repo-files-reloaded handler
-- (skg.repo_files_reloaded). Each chunk read goes to
-- 'handle_rust_response', thence to skg.length_prefix, which splits
-- and dispatches the messages. 'sentinel' cleans up a lost
-- connection; ':SkgConnectionEnd' runs 'connection_end'. The Lua port
-- of elisp/skg-client.el (minus the require hub, which lua/skg/init.lua
-- plays).
--
-- Concurrency model: vim.uv callbacks may not touch most editor
-- state, so the read callback forwards each chunk through
-- vim.schedule; scheduled callbacks run in FIFO order, preserving the
-- byte stream's order, and everything downstream (LP machine,
-- handlers, buffer updates) runs on the main loop -- the same
-- single-threaded discipline Emacs's process filter gave the elisp
-- client.

local config = require('skg.config')
local length_prefix = require('skg.length_prefix')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---The server port, read from skgconfig.toml at init.
---@type integer|nil
M.port = nil

---Connect, persistently, to the Rust TCP server. Idempotent: creates
---a new connection only if none exists or the existing one is dead.
---Errors with a user-facing message if the server is unreachable.
---@return any the tcp handle
function M.connect ()
  if state.tcp and not state.tcp:is_closing() then return state.tcp end
  if not M.port then
    if not config.config_file() then
      error('skg: not initialized; run :SkgInit <skgconfig.toml>') end
    M.port = config.port_from_toml(config.config_file()) end
  local tcp = vim.uv.new_tcp()
  local connect_result = nil
  tcp:connect('127.0.0.1', M.port, function (err)
    connect_result = err or 'ok'
  end)
  do -- Wait as long as the system's connect takes, as Emacs's
     -- make-network-process with :nowait nil blocks; Ctrl-C quits.
    local waited = vim.wait(math.huge,
                            function () return connect_result ~= nil end,
                            10)
    if connect_result ~= 'ok' then
      pcall(function () tcp:close() end)
      state.tcp = nil
      if waited ~= true then error('Quit', 0) end
      error(M.server_unavailable_message(connect_result), 0) end
  end
  state.tcp = tcp
  tcp:read_start(function (err, chunk)
    -- The uv read callback: forward data (or closure) to the main
    -- loop. A nil chunk without error means EOF; both tear down like
    -- the elisp sentinel.
    if err or chunk == nil then
      vim.schedule(M.sentinel)
    else
      vim.schedule(function () M.handle_rust_response_telling_errors(chunk) end) end
  end)
  -- Once per connection, before any view is requested.
  require('skg.server_warnings').request_server_warnings(tcp)
  -- Likewise the herald rule table: the server now answering may be
  -- another build than the one whose table is cached (a restart, or a
  -- reconnect after a reload), and a client drawing with an older
  -- server's table shows raw forms, such as "⌂:(home LABEL)". Its
  -- reply comes before that of any view this connection asks for.
  require('skg.herald_rules').request_herald_rules()
  require('skg.repo_files_reloaded').register()
  local annotations = package.loaded['skg.link_annotations']
  if annotations then annotations.connection_changed() end
  return state.tcp
end

---A user-facing message for a failed server connection.
---@param err string
---@return string
function M.server_unavailable_message (err)
  return string.format(
    'Could not connect to the SKG server on port %s.\n'
    .. 'The server may have failed during startup.\n'
    .. 'Look for the startup error in the run folder\n  %s\n'
    .. 'where the newest folder holds server-to-user.log,\n'
    .. 'and the start-servers.*.log files beside it'
    .. " hold the start script's output.\n"
    .. 'Connection error: %s',
    M.port and tostring(M.port) or '[unknown]',
    M.run_folder_for_messages(),
    tostring(err))
end

---The run folder, CONFIG.running/ beside the config, as messages name
---it: the config file's path plus '.running/'. The newest folder in it
---holds the server's logs, one folder per server run; the client cannot
---know which run is current, so this names no timestamp. When the
---config file is unknown, this says so in words instead of guessing a
---path.
---@return string
function M.run_folder_for_messages ()
  local config_file = config.config_file()
  if config_file then
    return vim.fn.fnamemodify(config_file, ':p') .. '.running/' end
  return 'CONFIG.running/, beside the config file the server'
    .. ' was started with (its path is unknown here)'
end

---'handle_rust_response', saying an error it raises (a malformed
---message header) as one line, as Emacs says an error in a process
---filter, not as a Lua error with its traceback.
---@param chunk string
function M.handle_rust_response_telling_errors (chunk)
  local ok, err = pcall(M.handle_rust_response, chunk)
  if not ok then
    vim.notify(length_prefix.error_text(err), vim.log.levels.ERROR) end
end

---Route a chunk from the server to the LP machine -- unless it is the
---plain-text (un-prefixed) busy-initializing signal, which tears down
---any in-flight streams and tells the user the server is still
---starting.
---@param chunk string
function M.handle_rust_response (chunk)
  local trimmed = chunk:gsub('^%s+', '')
  if trimmed:sub(1, #'((busy-initializing') == '((busy-initializing' then
    local ok, parsed = pcall(sexpr.read, trimmed)
    local message = 'skg server is still initializing'
    if ok and sexpr.is_pair(parsed[1]) then
      message = tostring(parsed[1].cdr) end
    vim.notify(message)
    state.run_connection_reset_hooks()
    state.response_handler_map = {}
    state.lp_pending_count = 0
    state.lp_reset()
  else
    length_prefix.handle_generic_chunk(chunk) end
end

---Clean up when the TCP connection closes, whether the server closed
---it or the client ended it ('connection_end'): run the reset hooks
---(which unlock all save-locked buffers and end any stream) and clear
---the handler map, so stale non-one-shot handlers (like
---collateral-view or rerender-view) cannot linger after a server
---crash.
function M.sentinel ()
  state.close_connection()
  state.run_connection_reset_hooks()
  state.response_handler_map = {}
  state.lp_pending_count = 0
  state.lp_reset() -- a reply cut off with the connection is not the next one's start
end

---Send TEXT on the persistent connection, connecting first if needed.
---@param text string
function M.send_string (text)
  local tcp = M.connect()
  tcp:write(text)
end

---Send LINE as one request: the request's printed sexp, with or
---without its final newline, which this adds when missing. The server
---reads one request per line, so a LINE that holds a newline before its
---end is refused, and nothing is sent: sent, it would reach the server
---as several broken requests, and a command waiting on their answer
---would wait until the connection ends. (A save's length-prefixed body
---is not a line; it goes by M.send_string.) Mirrors
---skg-send-request-line.
---@param line string
function M.send_request_line (line)
  local request = line:gsub('\n$', '')
  if request:find('\n') then
    error('skg: a request holding a newline was not sent: '
          .. request:sub(1, 80))
  end
  M.send_string(request .. '\n')
end

---Before connecting to PORT, end a live connection to another port.
---Refuse instead while any skg buffer is open: its views came from the
---other server, and saving one would write it into this server's graph.
---@param port integer
function M.end_connection_to_another_port (port)
  if not (state.tcp and not state.tcp:is_closing())
     or M.port == port then
    return end
  if #require('skg.buffer').all_skg_buffers() > 0 then
    error(string.format(
      'skg is connected to the server on port %s, and skg buffers from'
      .. ' it are open. Close them all (:SkgCloseAllSkgBuffers) before'
      .. ' connecting to the server on port %s.',
      tostring(M.port), tostring(port)), 0) end
  M.connection_end()
end

---Manually close the connection to the Rust server, cleaning up as a
---lost connection does ('sentinel'), as Emacs's 'delete-process' runs
---its sentinel.
function M.connection_end ()
  if state.tcp and not state.tcp:is_closing() then M.sentinel() end
end

return M
