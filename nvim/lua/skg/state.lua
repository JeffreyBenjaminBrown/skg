-- PURPOSE: The skg client's session-wide state: the TCP handle, the
-- maps from response-type to the handler awaiting it
-- ('register_response_handler', 'unregister_response_handlers'), the
-- length-prefix receiver's buffer and counts ('lp_reset'), the
-- connection-reset hooks skg.client runs when a connection is lost,
-- and the linkstack. Using them is other modules' (skg.client,
-- skg.length_prefix, skg.lock, skg.linkstack). The Lua port of
-- elisp/skg-state.el. (One difference of homes: the config path
-- lives in skg.config here ('config.config_file_path'), not in
-- state.)

local M = {}

---The persistent TCP connection to the Rust backend: a vim.uv tcp
---handle, or nil when disconnected.
M.tcp = nil

---Map from response-type names (strings) to handler entries
---{ handler = fn(payload_text, parsed_response), one_shot = boolean }.
---
---PITFALL (inherited from the Emacs client): keyed by response-type,
---not by request instance. If the user fires two requests of the same
---type in rapid succession, the second registration replaces the
---first's handler. In practice this hasn't been a problem because
---responses are fast. If it ever matters, the fix is a per-request
---token or a queue.
M.response_handler_map = {}

---Map from response-type names to the handlers, fn(payload_text,
---parsed_response), of the messages the server sends unprompted,
---between responses ('repo-files-reloaded'). Consulted when
---response_handler_map has no handler for a type; a lost connection
---does not clear it.
M.unprompted_response_handler_map = {}

---Register HANDLER for RESPONSE_TYPE (a string). If ONE_SHOT, the
---handler is removed after first use and the pending count is
---incremented. Replaces any existing handler for the same type.
---@param response_type string
---@param handler fun(payload_text: string, parsed_response: any)
---@param one_shot boolean|nil
function M.register_response_handler (response_type, handler, one_shot)
  M.response_handler_map[response_type] =
    { handler = handler, one_shot = one_shot or false }
  if one_shot then
    M.lp_pending_count = M.lp_pending_count + 1 end
end

---Remove the handler of each of RESPONSE_TYPES, balancing the pending
---count for each one-shot handler removed.
---@param response_types string[]
function M.unregister_response_handlers (response_types)
  for _, response_type in ipairs(response_types) do
    local entry = M.response_handler_map[response_type]
    if entry and entry.one_shot then
      M.lp_pending_count = math.max(0, M.lp_pending_count - 1)
    end
    M.response_handler_map[response_type] = nil
  end
end

-- Length-prefixed (Content-Length) receiver state. Lua strings are
-- byte strings, so the accumulator needs no unibyte special-casing.
do
  ---Byte accumulator for length-prefixed responses.
  M.lp_buffer = ''
  ---If nil, expecting a header; if an integer, body bytes remaining.
  M.lp_bytes_left = nil
  ---Number of one-shot responses still expected. Incremented by
  ---register_response_handler for one-shot handlers, decremented by
  ---the dispatcher after processing one.
  M.lp_pending_count = 0
  ---The window a pending -and-close-this goto lands in, or nil.
  ---'goto_then_close' sets it once its goto has sent a request and it
  ---has closed the buffer it was called from; the answer takes it
  ---('finish_switch_to_content_view') or drops it (a new view opens in
  ---the current window anyway). So with the screen split, the goto
  ---changes one window, the one it was called from, not the other too.
  ---@type integer|nil
  M.goto_window = nil
end

---Reset the LP state machine to expect a fresh message. Called only
---where the connection ends or starts over (the sentinel; a server
---still initializing), never before a request: a reply to an earlier
---one may be half read. Does not reset lp_pending_count -- that is
---managed by register_response_handler and the dispatcher.
function M.lp_reset ()
  M.lp_buffer = ''
  M.lp_bytes_left = nil
end

---Hooks run when the connection resets (sentinel fire or a
---busy-initializing teardown). The lock/stream modules register here
---so a server crash mid-save cannot leave buffers permanently locked.
---@type fun()[]
M.connection_reset_hooks = {}

---Run every connection-reset hook, ignoring individual failures.
function M.run_connection_reset_hooks ()
  for _, hook in ipairs(M.connection_reset_hooks) do
    pcall(hook) end
end

---Close the TCP handle if open. Used by skg.client and skg.reload.
function M.close_connection ()
  if M.tcp and not M.tcp:is_closing() then
    M.tcp:read_stop()
    M.tcp:close() end
  M.tcp = nil
end

---The linkstack (skg.linkstack): a stack of trees, the top first.
---Each is {GNID, LABEL, EDGE, CHILDREN}, a note, how it joins the note
---above it (nil at a root), and the trees below it, missing parts left
---out, so that a tree of one note is {GNID, LABEL}
---(skg.linkstack's 'tree').
---@type table[]
M.linkstack = {}

return M
