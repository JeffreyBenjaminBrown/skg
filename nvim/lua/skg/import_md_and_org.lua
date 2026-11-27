-- PURPOSE: ':SkgImportMdAndOrg' ('import_md_and_org') imports a
-- directory of Markdown and Org files into an owned skgrepo, adding
-- nodes and changing no input file. It asks for the input directory
-- (a path on the server's filesystem) and the destination skgrepo,
-- which sets the privacy of every imported node; shows the server's
-- preview, asking for a host root first when the server needs one;
-- and on approval sends the preview's approval token, then shows the
-- result in a report buffer and, when the result names an import
-- record ('record-id'), rerenders the views without unsaved edits.
-- Declining, or Esc at the host-root or approval prompt, sends a
-- cancel ('cancel'); Esc at the folder or skgrepo prompt sends
-- nothing. The Lua port of elisp/skg-request-import-md-and-org.el.
local client = require('skg.client')
local messages = require('skg.messages')
local payload = require('skg.payload')
local picker = require('skg.picker')
local rerender = require('skg.rerender_all_views')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}
local response_types = {
  'import-md-and-org-host-mapping-needed',
  'import-md-and-org-preview',
  'import-md-and-org-result',
}

local function cleanup ()
  state.unregister_response_handlers(response_types)
end

local function send (fields, input_directory, destination_skgrepo)
  client.connect()
  cleanup()
  state.register_response_handler('import-md-and-org-host-mapping-needed',
    function (_text, response)
      cleanup()
      messages.big_nonfatal_message('skg://messages/import-host',
        'Import needs a host root', payload.field_text(response, 'content') or '')
      vim.schedule(function ()
        local host_root = picker.read_string(
          'Absolute host path corresponding to input directory (blank leaves links unresolved): ')
        if host_root == nil then
          M.cancel(input_directory, destination_skgrepo)
          return end
        send({ action = 'preview', ['input-directory'] = input_directory,
          ['destination-repo'] = destination_skgrepo,
          ['host-root'] = host_root }, input_directory, destination_skgrepo)
      end)
    end, false)
  state.register_response_handler('import-md-and-org-preview',
    function (_text, response)
      cleanup()
      local content = payload.field_text(response, 'content') or ''
      local token = payload.field_text(response, 'approval-token')
      messages.big_nonfatal_message('skg://messages/import-preview',
        'Import preview', content)
      if token then vim.schedule(function ()
        if picker.yes_or_no('Import exactly this preview? ') then
          send({ action = 'apply', ['approval-token'] = token },
            input_directory, destination_skgrepo)
        else M.cancel(input_directory, destination_skgrepo) end
      end) end
    end, false)
  state.register_response_handler('import-md-and-org-result',
    function (_text, response)
      cleanup()
      local buf = messages.big_nonfatal_message('skg://messages/import-result',
        'Import result', payload.field_text(response, 'content') or '')
      require('skg.keymaps').attach_report(buf)
      if payload.field_text(response, 'record-id') then
        vim.schedule(function () rerender.request_rerender_clean_views_after_import() end)
      end
    end, false)
  state.lp_reset()
  local request = { sexpr.pair(sexpr.symbol('request'), 'import md and org') }
  for _, name in ipairs({ 'action', 'input-directory', 'destination-repo',
                         'host-root', 'approval-token' }) do
    if fields[name] ~= nil then
      table.insert(request, sexpr.pair(sexpr.symbol(name), fields[name])) end
  end
  local ok, err = pcall(client.send_string, sexpr.to_string(request) .. '\n')
  if not ok then
    cleanup()
    error(err)
  end
end

function M.cancel (input_directory, destination_skgrepo)
  send({ action = 'cancel' }, input_directory, destination_skgrepo)
end

---Preview importing INPUT_DIRECTORY (asked for when absent; an empty
---one is sent, and the server answers it) into DESTINATION_SKGREPO
---(asked for when absent).
---@param input_directory string|nil
---@param destination_skgrepo string|nil
function M.import_md_and_org (input_directory, destination_skgrepo)
  input_directory = input_directory or picker.read_string(
    'Input directory on server (absolute path): ')
  if input_directory == nil then return end
  if not destination_skgrepo then
    vim.notify('Choose an owned repo; it determines privacy for every imported node.')
  end
  destination_skgrepo = destination_skgrepo or picker.prompt_for_owned_repo('Import into repo: ')
  if not destination_skgrepo then return end
  send({ action = 'preview', ['input-directory'] = input_directory,
    ['destination-repo'] = destination_skgrepo },
    input_directory, destination_skgrepo)
end

return M
