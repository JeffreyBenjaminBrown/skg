-- PURPOSE: ':SkgReload' ('reload'): reload every skg Lua module from
-- disk, to pick up code changes without restarting the editor.
-- The Lua port of elisp/skg-reload.el.
--
-- It ends the connection first ('client.connection_end', which cleans
-- up as a lost connection does), unloads every skg module but
-- 'M.kept_modules', then requires every module file again
-- ('M.reload_modules'), so that a module that fails to load fails the
-- reload at once, as Emacs's reload of every file does. Then it runs
-- plugin/skg.lua again and binds the keys of the open views and .skg
-- files again, so that commands and keys added since startup work, as
-- Emacs's reload of its key file makes them work.
--
-- It carries across the reload what would otherwise be lost
-- ('M.preserved_fields'): the settings 'init' made (the port and the
-- config path), the linkstack, and the herald rule table and skgrepo
-- label table fetched from the server (session-only, no on-disk
-- copy), restored whether or not the reload succeeds, so that a load
-- error in some module cannot lose them for the rest of the session.
-- The reload error itself still propagates. The log settings survive
-- because skg.log is never unloaded, as Emacs never unloads skg-log.
--
-- The elisp version must spare skg-buffer and skg-keymaps-and-aliases
-- from unloading (a permanent-local view ID, and minor-mode maps
-- captured at definition time). Neither hazard exists here:
-- buffer-scoped state lives in 'vim.b', untouched by reloading Lua
-- modules.

local M = {}

---The modules a reload never unloads: skg.log, which holds the user's
---log settings.
M.kept_modules = { 'skg.log' }

---{MODULE, FIELD} pairs whose values a reload carries across.
M.preserved_fields = {
  { 'skg.client', 'port' },
  { 'skg.config', 'config_file_path' },
  { 'skg', 'config_path' },
  { 'skg.state', 'linkstack' },
  { 'skg.herald_rules', 'rules' },
  { 'skg.herald_rules', 'skgrepo_labels' },
  { 'skg.herald_rules', 'foreign_skgrepos' },
  { 'skg.heralds', 'rainbow_headlines' } }

---Unload every skg module and reload them all from disk.
function M.reload ()
  do -- End the live connection before its module is discarded.
    local client = package.loaded['skg.client']
    if type(client) == 'table'
       and type(client.connection_end) == 'function' then
      pcall(client.connection_end) end
  end
  do -- Leave zippy, so that no buffer keeps its keys and the cursor
     -- its colour, as Emacs's unload of skg-zippy-mode does.
    local zippy = package.loaded['skg.zippy']
    if type(zippy) == 'table' and type(zippy.exit) == 'function' then
      pcall(zippy.exit) end
  end
  local captured = M.captured_fields()
  local reload_succeeded, reload_error = pcall(M.reload_modules)
  M.restore_fields(captured)
  if not reload_succeeded then error(reload_error, 0) end
  M.rerun_startup_surfaces()
  vim.notify('skg: all modules reloaded')
end

---The values of M.preserved_fields in the loaded modules, as
---{MODULE, FIELD, VALUE} triples; a module not loaded gives none.
---@return table[]
function M.captured_fields ()
  local captured = {}
  for _, pair in ipairs(M.preserved_fields) do
    local module = package.loaded[pair[1]]
    if type(module) == 'table' and module[pair[2]] ~= nil then
      table.insert(captured, { pair[1], pair[2], module[pair[2]] }) end
  end
  return captured
end

---Set each {MODULE, FIELD, VALUE} of CAPTURED in the freshly loaded
---modules, ignoring a module that cannot load.
---@param captured table[]
function M.restore_fields (captured)
  for _, triple in ipairs(captured) do
    local loaded, module = pcall(require, triple[1])
    if loaded and type(module) == 'table' then
      module[triple[2]] = triple[3] end
  end
end

---The folder holding the 'skg' Lua modules: this file's folder's
---parent, '.../nvim/lua'.
---@return string
function M.lua_folder ()
  local this_file = debug.getinfo(1, 'S').source:sub(2)
  return vim.fn.fnamemodify(this_file, ':p:h:h')
end

---The names of every skg module on disk, sorted: 'skg' for
---skg/init.lua, 'skg.sexpr.parse' for skg/sexpr/parse.lua.
---@return string[]
function M.module_names_on_disk ()
  local lua_folder = M.lua_folder()
  local names = {}
  for _, file in ipairs(vim.fn.globpath(lua_folder, 'skg/**/*.lua',
                                        false, true)) do
    local name = file:sub(#lua_folder + 2):gsub('%.lua$', '')
                     :gsub('/init$', ''):gsub('/', '.')
    table.insert(names, name) end
  table.sort(names)
  return names
end

---Unload every skg module but M.kept_modules, then require every skg
---module on disk. A module that fails to load raises its error.
function M.reload_modules ()
  for module_name in pairs(package.loaded) do
    if (module_name == 'skg' or module_name:match('^skg%.'))
       and not vim.tbl_contains(M.kept_modules, module_name) then
      package.loaded[module_name] = nil end
  end
  for _, module_name in ipairs(M.module_names_on_disk()) do
    require(module_name) end
end

---Run plugin/skg.lua again, which defines the ':Skg*' commands and the
---startup keys and autocmds, bind the keys of every open view and
---.skg file again, and turn link annotations back on where they were.
function M.rerun_startup_surfaces ()
  vim.g.loaded_skg = nil
  vim.cmd.source(vim.fn.fnameescape(
    vim.fn.fnamemodify(M.lua_folder(), ':h') .. '/plugin/skg.lua'))
  local keymaps = require('skg.keymaps')
  local annotations = require('skg.link_annotations')
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(buf) then
      if vim.b[buf].skg_view_id then
        keymaps.attach_content_view(buf)
      elseif vim.api.nvim_buf_get_name(buf):match('%.skg$') then
        keymaps.attach_file_buffer(buf) end
      if vim.b[buf].skg_link_annotations_enabled == true then
        annotations.enable(buf) end
    end
  end
end

return M
