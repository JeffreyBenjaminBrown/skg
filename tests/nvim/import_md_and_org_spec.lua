-- Client flow for additive mixed Markdown/Org import.
local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local importer = require('skg.import_md_and_org')
local buffer = require('skg.buffer')
local state = require('skg.state')

describe('skg mixed Markdown/Org import', function ()
  local server
  before_each(function ()
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
  end)
  after_each(function ()
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
  end)

  it('prompts for host root only when requested, confirms a token, and reports', function ()
    local requests = {}
    local original_input = vim.fn.input
    local prompts = {}
    vim.fn.input = function (opts)
      table.insert(prompts, opts.prompt)
      return opts.prompt:find('yes or no', 1, true) and 'yes' or '/host/notes'
    end
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      if #requests == 1 then
        respond(helpers.framed(
          '((response-type import-md-and-org-host-mapping-needed)'
          .. ' (content "Host mapping needed"))'))
      elseif #requests == 2 then
        respond(helpers.framed(
          '((response-type import-md-and-org-preview)'
          .. ' (content "Valid preview") (approval-token "opaque"))'))
      elseif #requests == 3 then
        respond(helpers.framed(
          '((response-type import-md-and-org-result)'
          .. ' (content "Imported") (record-id "record"))'))
      else
        respond(helpers.framed(
          '((response-type rerender-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type rerender-done) (errors ()) (warnings ()))'))
      end
    end)
    helpers.install_fixture_herald_rules()
    local dirty = buffer.open_org_buffer_from_text(
      '* (skg node (gnid dirty)) Unsaved\nlocal edit',
      'skg://dirty', 'dirty-view_id')
    vim.bo[dirty].modified = true
    importer.import_md_and_org('/container/notes', 'private')
    local complete = vim.wait(3000, function () return #requests >= 4 end, 10)
    vim.fn.input = original_input
    assert.is_true(complete, vim.inspect(requests))
    assert.are.equal('Import exactly this preview? (yes or no) ', prompts[2])
    assert.is_truthy(requests[1]:find('input-directory', 1, true))
    assert.is_truthy(requests[2]:find('/host/notes', 1, true))
    assert.is_truthy(requests[3]:find('opaque', 1, true))
    assert.is_truthy(requests[4]:find('dirty-view_id', 1, true))
    assert.is_true(vim.bo[dirty].modified)
    assert.is_nil(state.response_handler_map['import-md-and-org-preview'])
    -- The result buffer can follow its record link.
    local result = vim.fn.bufnr('skg://messages/import-result')
    local has_goto = false
    for _, map in ipairs(vim.api.nvim_buf_get_keymap(result, 'n')) do
      if map.desc and map.desc:find('Open a view') then
        has_goto = true end
    end
    assert.is_true(has_goto)
  end)

  it('declining a valid preview sends cancel and leaves no handlers', function ()
    local requests = {}
    local original_input = vim.fn.input
    vim.fn.input = function () return 'no' end
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      if #requests == 1 then
        respond(helpers.framed(
          '((response-type import-md-and-org-preview)'
          .. ' (content "Valid preview") (approval-token "opaque"))'))
      else
        respond(helpers.framed(
          '((response-type import-md-and-org-result) (content "Cancelled"))'))
      end
    end)
    importer.import_md_and_org('/container/notes', 'private')
    local complete = vim.wait(3000, function () return #requests == 2 end, 10)
    vim.fn.input = original_input
    assert.is_true(complete, vim.inspect(requests))
    assert.is_truthy(requests[2]:find('cancel', 1, true))
    vim.wait(100, function ()
      return state.response_handler_map['import-md-and-org-result'] == nil end, 10)
    assert.is_nil(state.response_handler_map['import-md-and-org-result'])
  end)

  it('Esc at the host root or the approval cancels the import, as C-g'
     .. ' does in Emacs', function ()
    for _, first in ipairs({
        '((response-type import-md-and-org-host-mapping-needed)'
          .. ' (content "Host mapping needed"))',
        '((response-type import-md-and-org-preview)'
          .. ' (content "Valid preview") (approval-token "opaque"))' }) do
      local requests = {}
      local original_input = vim.fn.input
      vim.fn.input = function (opts) return opts.cancelreturn end
      server = helpers.connect_to_fake_server(function (line, respond)
        table.insert(requests, line)
        if #requests == 1 then respond(helpers.framed(first))
        else respond(helpers.framed(
          '((response-type import-md-and-org-result) (content "Cancelled"))'))
        end
      end)
      importer.import_md_and_org('/container/notes', 'private')
      local complete = vim.wait(3000, function () return #requests == 2 end, 10)
      vim.fn.input = original_input
      assert.is_true(complete, vim.inspect(requests))
      assert.is_truthy(requests[2]:find('"cancel"', 1, true))
      server.close() server = nil
      helpers.reset_client_state()
    end
  end)

  it('sends an empty input folder, as Emacs does, and nothing after Esc',
     function ()
    local client = require('skg.client')
    local sent = {}
    local original_send, original_connect, original_input =
      client.send_string, client.connect, vim.fn.input
    client.send_string = function (text) table.insert(sent, text) end
    client.connect = function () end
    vim.fn.input = function (opts) return opts.cancelreturn end
    importer.import_md_and_org(nil, 'private')
    vim.fn.input = function () return '' end
    importer.import_md_and_org(nil, 'private')
    client.send_string, client.connect, vim.fn.input =
      original_send, original_connect, original_input
    assert.are.equal(1, #sent)
    assert.is_truthy(sent[1]:find('(input-directory . "")', 1, true))
  end)
end)
