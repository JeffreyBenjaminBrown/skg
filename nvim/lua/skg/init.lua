-- PURPOSE: Start the skg Neovim client against a skgconfig.toml:
-- 'init' (':SkgInit FILE', or require('skg').init(FILE) in a user's
-- config) checks the Neovim version, connects to the server the file
-- names, verifies the connection and waits for the herald rule table.
-- The other modules are required where they are used, not from here;
-- 'nvim/README.org', "Where things live", lists them with what each
-- is for. The Ex commands and autocmds are wired in plugin/skg.lua.
-- The analog of elisp/skg-init.el and the 'skg-client-init' entry in
-- elisp/skg-client.el.

local M = {}

---The nvim version floor, which 'nvim/README.org' states.
local minimum_nvim_version = { major = 0, minor = 11 }

---Error unless the running nvim meets the version floor.
function M.check_nvim_version ()
  local v = vim.version()
  if v.major > minimum_nvim_version.major then return end
  if v.major == minimum_nvim_version.major
     and v.minor >= minimum_nvim_version.minor then return end
  error(string.format(
    'skg requires nvim %d.%d or newer; this is %d.%d.%d',
    minimum_nvim_version.major, minimum_nvim_version.minor,
    v.major, v.minor, v.patch))
end

---Absolute path of the skgconfig.toml given to init. Nothing in the
---client reads it; skg.config keeps the path it reads from
---('config_file_path').
---@type string|nil
M.config_path = nil

---Initialize the client against a server config: read its port, end
---a connection to another port (or refuse, while views from it are
---open), remember the config, connect, verify, and wait for the
---herald rule table, saying which port is ready and how many herald
---rules it sent. A refusal changes nothing. The analog of
---'skg-client-init'.
---@param config_toml_path string path to a skgconfig.toml
function M.init (config_toml_path)
  M.check_nvim_version()
  local absolute = vim.fn.fnamemodify(config_toml_path, ':p')
  if vim.fn.filereadable(absolute) == 0 then
    error(string.format(
      'Opening input file: %s, %s',
      vim.uv.fs_stat(absolute) and 'Permission denied'
        or 'No such file or directory',
      absolute), 0) end
  local config = require('skg.config')
  local client = require('skg.client')
  local herald_rules = require('skg.herald_rules')
  local port = config.port_from_toml(absolute)
  client.end_connection_to_another_port(port)
  client.port = port
  M.config_path = absolute
  config.config_file_path = absolute
  client.connect()
  require('skg.misc_requests').connection_verify()
  herald_rules.install_rules(nil)
  local rules = herald_rules.ensure_rules()
  if rules then
    -- The table is '(skg RULE ...)', hence the minus one.
    vim.notify(string.format('skg ready on port %d -- %d herald rules loaded.',
                             port, #rules - 1))
  else
    vim.notify(string.format(
      'skg connected on port %d, but the herald rule table came back'
        .. ' empty, so heralds will not render. See server-to-user.log in'
        .. ' the newest folder of %s .',
      port, client.run_folder_for_messages())) end
end

return M
