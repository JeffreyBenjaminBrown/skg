-- PURPOSE: Zippy, in which typing runs skg commands instead of
-- editing: in an skg buffer, the keys K run what '<localleader>K'
-- runs there. '<localleader>z' (':SkgZippyMode', 'toggle') turns it
-- on, 'z' (':SkgZippyExit', 'exit') turns it off. The Lua port of
-- elisp/skg-zippy-mode.el; docs/COMMANDS-nvim.org, "<localleader>z",
-- says what the user sees.
--
-- The mode is global: one on/off state ('M.on') for every skg buffer,
-- the existing ones and those made later, and no effect anywhere else.
-- An skg buffer is one whose '<localleader>' keys skg.keymaps bound
-- from one of its tables ('content_view_bindings', 'report_bindings',
-- 'file_bindings'), which 'vim.b.skg_bindings' names: the analog of
-- Emacs's three mode maps that bind keys under C-c. While zippy is on,
-- each such buffer gets buffer-local normal-mode keys ('install'), and
-- skg.keymaps' attach functions call 'update_buffer', so that a buffer
-- that becomes an skg buffer while zippy is on starts in zippy.
--
-- Its keys, in order of precedence, as Emacs composes its keymap:
-- - 'z' leaves zippy.
-- - the buffer's table, read when a key is typed ('dispatch'), so a key
--   added to it later is a zippy key too. Only skg's own table counts:
--   nvim-orgmode's keys stay out of zippy, as org's C-c keys do.
-- - every other printable key says it is unbound, but the digits,
--   which make Neovim's count, as Emacs's make a prefix argument (the
--   command runs with it in 'v:count').
-- A key that begins a key of the table waits for the next key, as an
-- Emacs prefix key does, with no timeout; Escape or Ctrl-C there runs
-- nothing, as C-g quits. Keys none of these take work as usual: the
-- control keys and the arrows (Neovim's motions among them, as Emacs's
-- are), ':', Neovim's M-x, and the leader and local leader, Neovim's C-c
-- and C-x, so '<localleader>vDA' still opens the diff view. Control keys
-- of the table are zippy keys too: Ctrl-O runs what '<localleader><C-o>'
-- runs.
--
-- Cursor colour: while zippy is on and the current window shows an skg
-- buffer, the cursor's highlight is 'SkgZippyCursor', whose background
-- is 'M.cursor_color', added to 'guicursor' after what it held, so the
-- cursor keeps its shape and blinking. Neovim has one cursor where
-- Emacs has one per frame. Before its first change zippy keeps the
-- 'guicursor' it found, and restores exactly that when the cursor no
-- longer wants zippy's colour; if something else changes 'guicursor'
-- meanwhile, the new value becomes the one to restore. An empty
-- 'guicursor', which styles no cursor, is left alone, as Emacs leaves
-- a terminal frame alone. The autocmds that re-decide it (window and
-- buffer changes, colorschemes) exist exactly while zippy is on.

local M = {}

---Whether zippy is on: one state for every skg buffer.
M.on = false

---The cursor's colour while zippy is on and the current window shows
---an skg buffer: a colour name or '#rrggbb', as 'nvim_set_hl' takes.
M.cursor_color = 'green'

---The highlight group of zippy's cursor.
M.cursor_group = 'SkgZippyCursor'

---The 'guicursor' found before zippy's first change, while zippy's
---colour is applied; nil otherwise.
---@type string|nil
M.original_guicursor = nil

---The 'guicursor' zippy last set; nil while it has set none.
---@type string|nil
M.applied_guicursor = nil

---Turn zippy on when it is off, off when it is on, as Emacs's
---'skg-zippy-mode' toggles.
function M.toggle ()
  M.set(not M.on)
end

---Leave zippy, in every skg buffer.
function M.exit ()
  M.set(false)
end

---Turn zippy on (ON true) or off, in every skg buffer at once.
---@param on boolean
function M.set (on)
  M.on = on
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(buf) then M.update_buffer(buf) end
  end
  M.install_or_remove_cursor_autocmds()
  M.refresh_cursor_color()
end

---The table of '<localleader>' keys skg.keymaps bound in BUF, nil if
---BUF is no skg buffer.
---@param buf integer
---@return table[]|nil
function M.bindings_of (buf)
  local name = vim.b[buf].skg_bindings
  return name and require('skg.keymaps')[name] or nil
end

---Whether BUF has zippy's keys.
---@param buf integer
---@return boolean
function M.on_in_buffer (buf)
  return vim.b[buf].skg_zippy == true
end

---Give BUF zippy's keys when zippy is on and BUF is an skg buffer;
---take them away otherwise.
---@param buf integer
function M.update_buffer (buf)
  if M.on and M.bindings_of(buf) then
    if not M.on_in_buffer(buf) then M.install(buf) end
  elseif M.on_in_buffer(buf) then
    M.remove(buf) end
  if vim.api.nvim_get_current_buf() == buf then
    M.refresh_cursor_color() end
end

---The keys zippy binds in BUF, in Neovim's notation: every printable
---ASCII key but the digits, ':', the leader and the local leader; and
---the first key of each key of BUF's table that is not printable
---('<C-o>').
---@param buf integer
---@return string[]
function M.keys_for (buf)
  local spared = { [':'] = true }
  for _, prefix in ipairs({ vim.g.mapleader or '\\',
                            vim.g.maplocalleader or '\\' }) do
    local raw = vim.keycode(prefix)
    if #raw == 1 then spared[raw] = true end
  end
  local keys, seen = {}, {}
  local function add (key)
    if not seen[key] then seen[key] = true; table.insert(keys, key) end
  end
  for byte = 0x20, 0x7e do
    local char = string.char(byte)
    if not char:match('%d') and not spared[char] then
      add(vim.fn.keytrans(char)) end
  end
  for _, binding in ipairs(M.bindings_of(buf) or {}) do
    local first = binding[1]:match('^<[^>]+>')
    if first then add(first) end
  end
  return keys
end

---Bind zippy's keys in BUF.
---@param buf integer
function M.install (buf)
  local keys = M.keys_for(buf)
  for _, key in ipairs(keys) do
    vim.keymap.set('n', key, function () M.dispatch(key) end,
                   { buffer = buf, nowait = true,
                     desc = 'skg zippy: what <localleader>' .. key
                            .. ' runs' })
  end
  vim.b[buf].skg_zippy_keys = keys
  vim.b[buf].skg_zippy = true
end

---Unbind zippy's keys in BUF.
---@param buf integer
function M.remove (buf)
  for _, key in ipairs(vim.b[buf].skg_zippy_keys or {}) do
    pcall(vim.keymap.del, 'n', key, { buffer = buf }) end
  vim.b[buf].skg_zippy_keys = nil
  vim.b[buf].skg_zippy = nil
end

---Run what '<localleader>' and the keys typed from KEY on run in the
---current buffer: 'z' leaves zippy; keys that begin a key of the
---buffer's table wait for the next; a whole key runs its command
---(skg.keymaps' 'invoke'); keys that begin none say so, a single one
---as zippy's own message, more as Emacs's command loop does. Escape
---or Ctrl-C at a wait runs nothing.
---@param key string the first key, in Neovim's notation
function M.dispatch (key)
  if key == 'z' then return M.exit() end
  local bindings = M.bindings_of(vim.api.nvim_get_current_buf()) or {}
  local typed, count = vim.keycode(key), 1
  while true do
    local command, begins_another = M.lookup(bindings, typed)
    if command then return require('skg.keymaps').invoke(command) end
    if not begins_another then
      if count == 1 then
        vim.notify(string.format(
          'Zippy: %s is unbound here (z leaves zippy)',
          vim.fn.keytrans(typed)))
      else
        vim.notify(string.format('%s is undefined',
                                 vim.fn.keytrans(typed))) end
      return end
    local read, char = pcall(vim.fn.getcharstr)
    if not read or char == '\27' or char == '\3' then return end
    typed, count = typed .. char, count + 1
  end
end

---The command of the key of BINDINGS that TYPED (raw keys) is, if any,
---and whether TYPED begins a longer key of BINDINGS.
---@param bindings table[]
---@param typed string
---@return string|nil command
---@return boolean begins_another
function M.lookup (bindings, typed)
  local command, begins_another = nil, false
  for _, binding in ipairs(bindings) do
    local keys = vim.keycode(binding[1])
    if keys == typed then command = binding[2]
    elseif vim.startswith(keys, typed) then begins_another = true end
  end
  return command, begins_another
end

---Define the highlight group of zippy's cursor, from M.cursor_color.
function M.define_cursor_group ()
  vim.api.nvim_set_hl(0, M.cursor_group, { bg = M.cursor_color })
end

---While zippy is on, re-decide the cursor's colour when the current
---window or its buffer changes, and when a colorscheme loads (which
---also clears the group); off, remove those autocmds.
function M.install_or_remove_cursor_autocmds ()
  if not M.on then
    pcall(vim.api.nvim_del_augroup_by_name, 'skg_zippy_cursor')
    return end
  local group = vim.api.nvim_create_augroup('skg_zippy_cursor',
                                            { clear = true })
  vim.api.nvim_create_autocmd({ 'WinEnter', 'BufEnter', 'BufWinEnter' }, {
    group = group,
    callback = function () M.refresh_cursor_color() end })
  vim.api.nvim_create_autocmd('ColorScheme', {
    group = group,
    callback = function () M.refresh_cursor_color() end })
end

---Whether the cursor should have zippy's colour: zippy is on and the
---current window shows an skg buffer.
---@return boolean
function M.wants_zippy_cursor ()
  return M.on and M.on_in_buffer(vim.api.nvim_get_current_buf())
end

---Make the cursor's colour agree with whether it wants zippy's. The
---'guicursor' before zippy's first change is kept, and restored
---exactly; one set by something else since zippy's last change is
---taken as the one to restore.
function M.refresh_cursor_color ()
  local current = vim.o.guicursor
  if M.original_guicursor and current ~= M.applied_guicursor then
    M.original_guicursor = current end
  if current == '' then -- no cursor styling to colour
    M.original_guicursor, M.applied_guicursor = nil, nil
    return end
  if M.wants_zippy_cursor() then
    M.original_guicursor = M.original_guicursor or current
    M.define_cursor_group()
    M.applied_guicursor = M.original_guicursor .. ',a:' .. M.cursor_group
    if current ~= M.applied_guicursor then
      vim.o.guicursor = M.applied_guicursor end
  elseif M.original_guicursor then
    vim.o.guicursor = M.original_guicursor
    M.original_guicursor, M.applied_guicursor = nil, nil
  end
end

return M
