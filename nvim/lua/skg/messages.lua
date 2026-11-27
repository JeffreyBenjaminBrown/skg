-- PURPOSE: The message buffers in which the client shows
-- what the server reported -- a save's or a rerender's errors and
-- warnings, say -- shown where Emacs's 'display-buffer' would show
-- them ('display_buffer', and given back by 'quit_window'), without
-- taking the cursor
-- ('big_nonfatal_message', 'big_nonfatal_message_appended',
-- 'errors_and_warnings_to_org_string'); and 'with_neovim_bindings',
-- which rewrites the Emacs chords and command names a server message
-- names as this client's '<localleader>' keys and ':Skg*' commands.
-- The Lua port of elisp/skg-messages.el ('skg-big-nonfatal-message'
-- and friends), which content views, saves, and the stream consumers
-- all share.

local keymaps = require('skg.keymaps')

local M = {}

---@param message_list string[]|nil
---@return boolean true when MESSAGE_LIST has at least one message
function M.message_list_nonempty_p (message_list)
  return type(message_list) == 'table' and #message_list > 0
end

---The Emacs chords of content views that server messages name, each
---with the name in skg.keymaps of the command it runs.
local command_names_of_emacs_chords = {
  ['C-c s e'] = 'SetEditable',
  ['C-c s w'] = 'RequestWriteProtected',
  ['C-c s s'] = 'SetRepo',
  ['C-c s r'] = 'SetRelRepo',
  ['C-c g RET'] = 'Goto',
  ['C-c l u'] = 'ShowFolderOfMirroredContent',
  ['C-c g v'] = 'GotoViewnodeId',
  ['C-c v p'] = 'CyclePerspective',
}

---The Emacs commands that server messages name. Each one's Neovim
---twin is the Ex command its name gives by the rule of
---'docs/nvim-client-deviations.org', "The two clients' names match".
local emacs_commands_messages_name = {
  'skg-restore-deleted-node', 'skg-restore-removed-membership',
  'skg-investigate-unknown-node', 'skg-set-relRepo',
  'skg-set-flag-search-matching',
}

---The content-view binding of the command COMMAND_NAME names in
---skg.keymaps, with its '<localleader>'.
---@param command_name string
---@return string
local function content_view_binding_of (command_name)
  for _, binding in ipairs(keymaps.content_view_bindings) do
    if binding[2] == command_name then return '<localleader>' .. binding[1] end
  end
  error('skg.keymaps binds no key to ' .. command_name)
end

---The name in skg.keymaps of the Neovim twin of EMACS_COMMAND: without
---its 'skg-', each word capitalized ('skg-set-relRepo' is 'SetRelRepo').
---@param emacs_command string
---@return string
local function command_name_of_emacs_command (emacs_command)
  local name = emacs_command:gsub('^skg%-', ''):gsub(
    '(%w)([%w]*)%-?', function (first, rest) return first:upper() .. rest end)
  if not keymaps.commands[name] then
    error('skg.keymaps has no command ' .. name) end
  return name
end

---The Emacs chords that server messages name, each with the Neovim
---binding that plays it, from skg.keymaps.
M.neovim_bindings_of_emacs_chords = {
  -- the fork-confirmation buffer's own keys (save.confirmations.show_fork_confirmation)
  ['C-c C-c'] = '<localleader>' .. keymaps.fork_confirmation_bindings.approve,
  ['C-c C-k'] = '<localleader>' .. keymaps.fork_confirmation_bindings.decline,
}
for emacs_chord, command_name in pairs(command_names_of_emacs_chords) do
  M.neovim_bindings_of_emacs_chords[emacs_chord] =
    content_view_binding_of(command_name) end

---The Emacs commands that server messages name, each with the Ex
---command that is its Neovim twin.
M.neovim_commands_of_emacs_commands = {}
for _, emacs_command in ipairs(emacs_commands_messages_name) do
  M.neovim_commands_of_emacs_commands[emacs_command] =
    ':Skg' .. command_name_of_emacs_command(emacs_command) end

---MESSAGE with each Emacs chord it names replaced by its Neovim
---binding, and each Emacs command by its Neovim twin.
---@param message string
---@return string
function M.with_neovim_bindings (message)
  for _, table_of_twins in ipairs({ M.neovim_bindings_of_emacs_chords,
                                    M.neovim_commands_of_emacs_commands }) do
    for emacs_name, neovim_name in pairs(table_of_twins) do
      message = message:gsub(vim.pesc(emacs_name),
                             function () return neovim_name end)
    end
  end
  return message
end

---ERRORS and WARNINGS as one org document with two sections.
---@param errors string[]|nil
---@param warnings string[]|nil
---@return string
function M.errors_and_warnings_to_org_string (errors, warnings)
  local sections = {}
  if M.message_list_nonempty_p(errors) then
    local lines = { '* errors' }
    for _, message in ipairs(errors) do
      table.insert(lines, '** ' .. M.with_neovim_bindings(message)) end
    table.insert(sections, table.concat(lines, '\n'))
  end
  if M.message_list_nonempty_p(warnings) then
    local lines = { '* warnings' }
    for _, message in ipairs(warnings) do
      table.insert(lines, '** ' .. M.with_neovim_bindings(message)) end
    table.insert(sections, table.concat(lines, '\n'))
  end
  return table.concat(sections, '\n')
end

---Display CONTENT in an org scratch buffer named BUFFER_NAME (shown
---as 'display_buffer' shows it, the cursor on its first line, without
---stealing focus) and echo MESSAGE_TEXT.
---@param buffer_name string
---@param message_text string
---@param content string
---@return integer bufnr
function M.big_nonfatal_message (buffer_name, message_text, content)
  local buf = M.scratch_org_buffer(buffer_name, content)
  M.show_without_stealing_focus_and_notify(buf, message_text, 1)
  return buf
end

---Like big_nonfatal_message, but CONTENT goes after whatever the
---buffer named BUFFER_NAME already holds, erasing none of it, and the
---cursor goes to the start of CONTENT.
---@param buffer_name string
---@param message_text string
---@param content string
---@return integer bufnr
function M.big_nonfatal_message_appended (buffer_name, message_text,
                                          content)
  local buf, first_appended_line =
    M.scratch_org_buffer_appended(buffer_name, content)
  M.show_without_stealing_focus_and_notify(
    buf, message_text, first_appended_line)
  return buf
end

---Show BUF as 'display_buffer' does, keeping the current window
---current, with the cursor of the window showing it on LINE; then
---echo MESSAGE_TEXT.
---@param buf integer
---@param message_text string
---@param line integer
function M.show_without_stealing_focus_and_notify (buf, message_text, line)
  local window = M.display_buffer(buf)
  pcall(vim.api.nvim_win_set_cursor, window, { line, 0 })
  vim.notify(message_text)
end

---The normal (not floating) windows of the current tab page.
---@return integer[]
local function normal_windows ()
  return vim.tbl_filter(function (window)
    return vim.api.nvim_win_get_config(window).relative == '' end,
    vim.api.nvim_tabpage_list_wins(0))
end

---Show BUF as Emacs's 'display-buffer' does by default, and return
---the window, which is not selected: a window already showing BUF;
---else a new one split off the largest window, below it when that is
---at least 80 lines tall ('split-height-threshold'), beside it when it
---is at least 160 columns wide ('split-width-threshold'), and below it
---when it is the only window; else another window, which shows BUF
---in place of its own. A new window is marked as made for BUF, and a
---borrowed one as not, so that 'quit_window' closes only the first.
---@param buf integer
---@return integer window
function M.display_buffer (buf)
  local windows = normal_windows()
  for _, window in ipairs(windows) do
    if vim.api.nvim_win_get_buf(window) == buf then return window end end
  local largest = windows[1]
  for _, window in ipairs(windows) do
    if vim.api.nvim_win_get_width(window) * vim.api.nvim_win_get_height(window)
       > vim.api.nvim_win_get_width(largest)
         * vim.api.nvim_win_get_height(largest) then
      largest = window end end
  local split =
    (vim.api.nvim_win_get_height(largest) >= 80 and 'below')
    or (vim.api.nvim_win_get_width(largest) >= 160 and 'right')
    or (#windows == 1 and 'below')
  if split then
    local window =
      vim.api.nvim_open_win(buf, false, { split = split, win = largest })
    vim.w[window].skg_made_for_buffer = buf
    return window
  end
  local current = vim.api.nvim_get_current_win()
  local other = vim.tbl_filter(function (window) return window ~= current end,
                               windows)[1]
  vim.api.nvim_win_set_buf(other, buf)
  vim.w[other].skg_made_for_buffer = nil
  return other
end

---Give back each window showing BUF, keeping BUF, as Emacs's
---'quit-window' does: a window 'display_buffer' made for BUF closes,
---unless it is the last one; any other shows the buffer it showed
---before ('buffer.replacement_buffer').
---@param buf integer
function M.quit_window (buf)
  for _, window in ipairs(vim.fn.win_findbuf(buf)) do
    if vim.w[window].skg_made_for_buffer == buf
       and #vim.api.nvim_list_wins() > 1 then
      vim.api.nvim_win_close(window, true)
    else
      vim.api.nvim_win_set_buf(
        window, require('skg.buffer').replacement_buffer(window, buf)) end
  end
end

---Find-or-create a scratch org buffer named NAME holding CONTENT.
---@param name string
---@param content string
---@return integer bufnr
function M.scratch_org_buffer (name, content)
  local buf = M.find_or_create_scratch_buffer(name)
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                             vim.split(content, '\n'))
  vim.bo[buf].filetype = 'org'
  vim.bo[buf].modified = false
  return buf
end

---Find-or-create a scratch org buffer named NAME, and append CONTENT
---after its last line. A buffer holding only an empty line (as a new
---one does) is replaced rather than appended to, so CONTENT starts
---on line 1.
---@param name string
---@param content string
---@return integer bufnr
---@return integer the line on which CONTENT starts
function M.scratch_org_buffer_appended (name, content)
  local buf = M.find_or_create_scratch_buffer(name)
  vim.bo[buf].modifiable = true
  local existing_lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local first_line_to_replace =
    (#existing_lines == 1 and existing_lines[1] == '')
    and 0 or #existing_lines
  vim.api.nvim_buf_set_lines(buf, first_line_to_replace, -1, false,
                             vim.split(content, '\n'))
  vim.bo[buf].filetype = 'org'
  vim.bo[buf].modified = false
  return buf, first_line_to_replace + 1
end

---The scratch buffer named NAME, created (listed, unbacked by any
---file) if there is none.
---@param name string
---@return integer bufnr
function M.find_or_create_scratch_buffer (name)
  local buf = nil
  for _, existing in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_get_name(existing) == name then
      buf = existing break end
  end
  if not buf or not vim.api.nvim_buf_is_valid(buf) then
    buf = vim.api.nvim_create_buf(true, true)
    vim.api.nvim_buf_set_name(buf, name)
  end
  return buf
end

return M
