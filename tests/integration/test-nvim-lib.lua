-- PURPOSE: Shared bootstrap and polling utilities for the nvim-client
-- integration tests, the Lua analog of loading elisp/skg-init.el plus
-- ../test-wait.el. Load from a test directory with
--   local T = dofile('../test-nvim-lib.lua')
-- It puts the skgrepo's nvim/ plugin on the runtimepath, points the
-- client at $SKG_TEST_PORT, and arms a global timeout.

local M = {}

do -- runtimepath and editor settings
  local this_file = vim.fn.fnamemodify(
    debug.getinfo(1, 'S').source:sub(2), ':p')
  local repo_root = vim.fn.fnamemodify(this_file, ':h:h:h')
  vim.opt.runtimepath:prepend(repo_root .. '/nvim')
  vim.o.swapfile = false
  M.repo_root = repo_root
end

M.state = require('skg.state')
M.client = require('skg.client')

do -- the test server's port
  local port = os.getenv('SKG_TEST_PORT')
  if port then
    M.client.port = tonumber(port)
    print('Using test port: ' .. port)
  end
end

do -- the server's temporary config, for relative file-path responses
  local config_file = os.getenv('SKG_CONFIG_FILE')
  if config_file and config_file ~= '' then
    require('skg.config').config_file_path = config_file
  end
end

---Fail the test after TIMEOUT_SECS (default 20) if it has not passed.
---@param timeout_secs number|nil
function M.arm_timeout (timeout_secs)
  vim.defer_fn(function ()
    print('TIMEOUT: Integration test timed out!')
    os.exit(1)
  end, (timeout_secs or 20) * 1000)
end

---Poll PREDICATE every 0.1s, processing I/O between polls. Returns
---its first truthy value, or nil after TIMEOUT_SECS (default 15).
---@param predicate fun(): any
---@param timeout_secs number|nil
---@return any
function M.wait_for (predicate, timeout_secs)
  local result = nil
  vim.wait((timeout_secs or 15) * 1000, function ()
    result = predicate()
    return result and true or false
  end, 100)
  return result
end

---The first valid buffer for which PREDICATE is truthy, or nil.
---No polling: wrap it in 'wait_for' to wait for one.
---@param predicate fun(buf: integer): any
---@return integer|nil
function M.first_buffer_where (predicate)
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(buf) and predicate(buf) then
      return buf end
  end
  return nil
end

---Wait for a buffer named BUFFER_NAME; returns its bufnr or nil.
---@param buffer_name string
---@param timeout_secs number|nil
---@return integer|nil
function M.wait_for_buffer (buffer_name, timeout_secs)
  return M.wait_for(function ()
    return M.first_buffer_where(function (buf)
      return vim.api.nvim_buf_get_name(buf) == buffer_name end)
  end, timeout_secs)
end

---Wait until no one-shot handlers are pending and the LP machine is
---idle. Returns true on success, nil on timeout.
---@param timeout_secs number|nil
---@return boolean|nil
function M.wait_for_response (timeout_secs)
  return M.wait_for(function ()
    return M.state.lp_pending_count == 0
           and M.state.lp_bytes_left == nil
           and #M.state.lp_buffer == 0
  end, timeout_secs)
end

---@param buf integer
---@return string BUF's full text
function M.buffer_text (buf)
  return table.concat(
    vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
end

---A skg view buffer (one with a view ID) whose text mentions
---(gnid GNID), or nil. No polling.
---@param gnid string
---@return integer|nil
function M.view_buffer_showing (gnid)
  local needle = '(gnid ' .. gnid .. ')'
  return M.first_buffer_where(function (buf)
    return vim.b[buf].skg_view_id ~= nil
           and M.buffer_text(buf):find(needle, 1, true)
  end)
end

---Write TEXT to PATH (the tests log intermediate buffer states).
---@param path string
---@param text string
function M.write_file (path, text)
  local handle = assert(io.open(path, 'w'))
  handle:write(text)
  handle:close()
end

---Report success and exit 0.
---@param message string|nil
function M.pass (message)
  print(message or 'PASS: Integration test successful!')
  os.exit(0)
end

---Report failure and exit 1.
---@param message string
function M.fail (message)
  print('FAIL: ' .. message)
  os.exit(1)
end

---TEXT without its viewnode IDs: every '(vnid X)' atom, and the space
---before it. A literal of expected buffer text does not spell them.
---@param text string
---@return string
function M.without_viewnode_ids (text)
  return (text:gsub(' ?%(vnid [%l%d]+%)', ''))
end

---FAIL unless CONDITION; the message names what was expected.
---@param condition any
---@param message string
function M.check (condition, message)
  if not condition then M.fail(message) end
  print('ok: ' .. message)
end

---Move the cursor in the current buffer onto the first line that
---starts with SNIPPET (the analog of an elisp "^..."-anchored search).
---Fails the test if no line does.
---@param snippet string
---@param description string|nil the failure message, if not the default
---@return integer the line's number
function M.goto_line_starting_with (snippet, description)
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  for i, line in ipairs(lines) do
    if line:sub(1, #snippet) == snippet then
      vim.api.nvim_win_set_cursor(0, { i, 0 })
      return i
    end
  end
  M.fail(description or ('could not find a line starting with: ' .. snippet))
end

---Move the cursor in the current buffer onto the first line containing
---SNIPPET anywhere. Fails the test if no line does.
---@param snippet string
---@param description string|nil the failure message, if not the default
---@return integer the line's number
function M.goto_line_containing (snippet, description)
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  for i, line in ipairs(lines) do
    if line:find(snippet, 1, true) then
      vim.api.nvim_win_set_cursor(0, { i, 0 })
      return i
    end
  end
  M.fail(description or ('could not find a line containing: ' .. snippet))
end

---@param buf integer
---@param needle string
---@return integer the number of BUF's first line containing NEEDLE
function M.line_containing (buf, needle)
  for line_number, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    if line:find(needle, 1, true) then return line_number end
  end
  M.fail('no line contains ' .. needle)
  return 0
end

---A content-view (non-search) buffer, other than any in EXCLUDED. The
---Lua mirror of elisp's find-skg-content-buffer, which relies on
---Emacs's most-recently-used buffer-list ordering to prefer the
---newest view; nvim's buffer list is creation-ordered instead, so we
---track and exclude buffers we already know about to find the newest
---one.
---@param excluded integer[]|nil
---@return integer|nil
function M.find_skg_content_buffer (excluded)
  local excluded_set = {}
  for _, buf in ipairs(excluded or {}) do excluded_set[buf] = true end
  return M.first_buffer_where(function (buf)
    return vim.b[buf].skg_content_view == true
           and not excluded_set[buf]
           and not vim.api.nvim_buf_get_name(buf):match('^skg://%?')
  end)
end

return M
