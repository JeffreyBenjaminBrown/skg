-- PURPOSE: What Neovim sets up for skg at startup, before any view
-- is open: the ':SkgInit', ':SkgReload', ':SkgConnectionVerify' and
-- ':SkgConnectionEnd' commands; every other ':Skg*' command, through
-- 'keymaps.define_ex_commands'; the keys of every buffer
-- ('keymaps.global_bindings', Emacs's global ones); the '<C-x>'
-- linkstack keys of the command line (the analog of Emacs's minibuffer
-- bindings) and the linkstack keys of terminal buffers (of its
-- shell-mode ones); the key subset and readable IDs of '.skg' files
-- (the analog of skg-file-minor-mode); the keys of neogit's buffers
-- (of magit's) and of netrw's and oil's listings (of dired's); and
-- readable IDs refreshed with neogit's status. The analog of the
-- global bindings of elisp/skg-keymaps-and-aliases.el. A view's
-- buffer-local keys are skg.keymaps', which skg.buffer attaches to
-- each view.

if vim.g.loaded_skg then return end
vim.g.loaded_skg = true

-- One group for this file's autocmds, cleared when ':SkgReload' runs
-- the file again.
local autocmd_group = vim.api.nvim_create_augroup('skg_plugin', { clear = true })

-- Each command calls through 'call_showing_refusal' (lua/skg/keymaps.lua),
-- as the ':Skg*' commands of lua/skg/keymaps.lua do, so that a refusal
-- shows as one line.
vim.api.nvim_create_user_command('SkgInit', function (opts)
  require('skg.keymaps').call_showing_refusal(require('skg').init, opts.args)
end, {
  nargs = 1,
  complete = 'file',
  desc = 'Initialize the skg client against a skgconfig.toml',
})

vim.api.nvim_create_user_command('SkgReload', function ()
  require('skg.keymaps').call_showing_refusal(require('skg.reload').reload)
end, {
  desc = 'Reload all skg Lua modules from disk (dev convenience)',
})

vim.api.nvim_create_user_command('SkgConnectionVerify', function ()
  require('skg.keymaps').call_showing_refusal(
    require('skg.misc_requests').connection_verify)
end, {
  desc = 'Ping the skg server and echo its reply',
})

vim.api.nvim_create_user_command('SkgConnectionEnd', function ()
  require('skg.keymaps').call_showing_refusal(
    require('skg.client').connection_end)
end, {
  desc = 'Close the TCP connection to the skg server',
})

-- The rest of the command surface (one :Skg* command per user-facing
-- command, lazily resolved) lives in lua/skg/keymaps.lua.
require('skg.keymaps').define_ex_commands()

-- Search, define, go to a typed ID and switch the skgrepo restriction
-- from any buffer, as Emacs's global keys do.
require('skg.keymaps').apply_global_bindings()

-- Linkstack paste/pop inside command-line prompts, the analog of the
-- elisp minibuffer bindings (C-c chords are not available in the
-- cmdline; <C-x> chords are free there). Each calls through
-- 'call_showing_refusal', so that a refused paste shows as one line.
for _, binding in ipairs({
      { '<C-x>i', 'paste_id', 'skg: paste the top-of-stack id' },
      { '<C-x>l', 'paste_link', 'skg: paste a link to the top-of-stack node' },
      { '<C-x>I', 'pop_id', 'skg: pop the top-of-stack id' },
      { '<C-x>L', 'pop_link', 'skg: pop a link to the top-of-stack node' } }) do
  vim.keymap.set('c', binding[1], function ()
    require('skg.keymaps').call_showing_refusal(
      require('skg.linkstack')[binding[2]]) end,
    { desc = binding[3] })
end

-- Terminal buffers get the linkstack's paste and pop keys of an ID or
-- a link, sending the text to the terminal's job (the analog of
-- Emacs's shell-mode bindings).
vim.api.nvim_create_autocmd('TermOpen', {
  group = autocmd_group,
  callback = function (event)
    local keymaps = require('skg.keymaps')
    keymaps.apply_bindings(event.buf, keymaps.terminal_bindings)
  end,
})

-- .skg files get the goto/id-navigation/linkstack subset (the analog
-- of skg-file-minor-mode, auto-enabled by find-file-hook) plus
-- readable ids (title-annotated UUIDs).
vim.api.nvim_create_autocmd({ 'BufReadPost', 'BufNewFile' }, {
  group = autocmd_group,
  pattern = '*.skg',
  callback = function (event)
    require('skg.keymaps').attach_file_buffer(event.buf)
    require('skg.readable_ids').enable(event.buf)
  end,
})

-- Neogit's buffers get the goto and id-navigation keys, as Emacs's
-- magit buffers do; netrw's and oil's listings the goto keys of the
-- .skg file on the line, as Emacs's dired buffers do.
vim.api.nvim_create_autocmd('FileType', {
  group = autocmd_group,
  pattern = { 'Neogit*', 'netrw', 'oil' },
  callback = function (event)
    local keymaps = require('skg.keymaps')
    keymaps.apply_bindings(event.buf,
      vim.startswith(event.match, 'Neogit') and keymaps.neogit_bindings
                                            or keymaps.dired_bindings)
  end,
})

-- Re-annotate readable ids in neogit's buffers whenever neogit
-- refreshes its status (the magit-post-refresh-hook analog).
vim.api.nvim_create_autocmd('User', {
  group = autocmd_group,
  pattern = 'NeogitStatusRefreshed',
  callback = function ()
    require('skg.readable_ids').annotate_neogit_buffers()
  end,
})
