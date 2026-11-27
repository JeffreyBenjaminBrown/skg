-- Client coverage for the explicit cleanup of an Unknown's raw ID.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local cleanup = require('skg.delete_references_to_absent_node')
local lock = require('skg.lock')

describe('skg absent-reference cleanup', function ()
  local server

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    helpers.reset_client_state()
    lock.end_stream()
  end)

  after_each(function ()
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('requires a clean Unknown, confirms, retries, and reports success', function ()
    local requests, notices = {}, {}
    local original_confirm, original_notify = require('skg.picker').yes_or_no, vim.notify
    require('skg.picker').yes_or_no = function () return true end
    vim.notify = function (text) table.insert(notices, text) end
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      if #requests == 1 then
        respond(helpers.framed(
          '((response-type delete-references-confirmation)'
          .. ' (approved-preview "opaque-token")'
          .. ' (content "* References to absent ID gone"))'))
        respond(helpers.framed(
          '((response-type rerender-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type rerender-done) (errors ()) (warnings ()))'))
      else
        respond(helpers.framed(
          '((response-type delete-references-result)'
          .. ' (content "* Absent-reference cleanup complete"))'))
        respond(helpers.framed(
          '((response-type rerender-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type rerender-done) (errors ()) (warnings ()))'))
      end
    end)
    local unknown = buffer.open_org_buffer_from_text(
      '* (skg node (gnid recorder)) recorder\n** (skg unknown (gnid gone))',
      'skg://recorder', 'cleanup-view_id')
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    cleanup.delete_references_to_absent_node()
    vim.wait(3000, function ()
      return #requests == 2 and #notices > 0 and lock.stream_in_progress == nil
    end, 10)
    require('skg.picker').yes_or_no, vim.notify = original_confirm, original_notify
    assert.are.equal(2, #requests, vim.inspect(requests))
    assert.is_truthy(requests[1]:find('delete references to absent node', 1, true))
    assert.is_truthy(requests[1]:find('(id . "gone")', 1, true))
    assert.is_truthy(requests[2]:find('(approved%-preview . "opaque%-token")'))
    assert.is_truthy(table.concat(notices, '\n')
      :find('Absent%-reference cleanup complete'))
    assert.is_true(vim.bo[unknown].modifiable)
    -- The report has its buffer, as Emacs's has.
    local report = buffer.buffer_named(cleanup.report_buffer_name)
    assert.are.same({ '* Absent-reference cleanup complete' },
                    vim.api.nvim_buf_get_lines(report, 0, -1, false))
  end)

  it('shows each preview in the one warning buffer', function ()
    -- The second preview used to fail with E95, showing nothing and
    -- asking nothing.
    local requests, asked = {}, 0
    local original_confirm, original_notify = require('skg.picker').yes_or_no, vim.notify
    require('skg.picker').yes_or_no = function () asked = asked + 1 return false end
    vim.notify = function () end
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      respond(helpers.framed(string.format(
        '((response-type delete-references-confirmation)'
        .. ' (approved-preview "token") (content "* preview %d"))',
        #requests)))
      respond(helpers.framed(
        '((response-type rerender-lock) (lock-views ()))'))
      respond(helpers.framed(
        '((response-type rerender-done) (errors ()) (warnings ()))'))
    end)
    local unknown = buffer.open_org_buffer_from_text(
      '* (skg node (gnid recorder)) recorder\n** (skg unknown (gnid gone))',
      'skg://recorder', 'cleanup-view_id')
    local view_window = vim.api.nvim_get_current_win()
    for run = 1, 2 do
      vim.api.nvim_set_current_win(view_window)
      vim.api.nvim_set_current_buf(unknown)
      vim.api.nvim_win_set_cursor(0, { 2, 0 })
      cleanup.delete_references_to_absent_node()
      vim.wait(3000, function ()
        return asked == run and lock.stream_in_progress == nil end, 10)
    end
    require('skg.picker').yes_or_no, vim.notify = original_confirm, original_notify
    assert.are.equal(2, asked)
    local warning = buffer.buffer_named(cleanup.warning_buffer_name)
    assert.are.same({ '* preview 2' },
                    vim.api.nvim_buf_get_lines(warning, 0, -1, false))
    -- As Emacs's 'pop-to-buffer', it is shown and selected.
    assert.are.equal(warning, vim.api.nvim_get_current_buf())
    assert.are_not.equal(view_window, vim.api.nvim_get_current_win())
  end)

  -- Mirrors test-delete-absent-references-shows-result-and-error.
  it('shows the result, and tells the error the server answers',
     function ()
    local rerender = require('skg.rerender_all_views')
    local messages = require('skg.messages')
    local sexpr = require('skg.sexpr.parse')
    local others, shown, notices = nil, nil, {}
    local original_send = rerender.send_streaming_request
    local original_big = messages.big_nonfatal_message
    local original_notify = vim.notify
    rerender.send_streaming_request =
      function (_label, _type, _request, _handler, other_handlers)
        others = other_handlers end
    messages.big_nonfatal_message =
      function (...) shown = { ... } end
    vim.notify = function (text) table.insert(notices, text) end
    buffer.open_org_buffer_from_text(
      '* (skg node (gnid recorder)) recorder\n** (skg unknown (gnid gone))',
      'skg://recorder', 'cleanup-view_id')
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local ok, err = pcall(function ()
      cleanup.delete_references_to_absent_node()
      others['delete-references-result'](
        '', sexpr.read('((content "* Finished"))'))
      others['error']('', sexpr.read('((content "stale preview"))'))
    end)
    rerender.send_streaming_request = original_send
    messages.big_nonfatal_message = original_big
    vim.notify = original_notify
    assert(ok, err)
    assert.are.equal('* Finished', shown[#shown])
    assert.are.same({ 'skg absent-reference cleanup: stale preview' },
                    notices)
  end)

  it('refuses a non-Unknown point and every dirty view', function ()
    local normal = buffer.open_org_buffer_from_text(
      '* (skg node (gnid recorder)) recorder', 'skg://recorder', 'normal-view_id')
    local ok, err = pcall(cleanup.delete_references_to_absent_node)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('Point must be on an unknown viewnode', 1, true))
    vim.api.nvim_buf_set_lines(normal, 0, -1, false, {
      '* (skg unknown (gnid gone))' })
    vim.bo[normal].modified = true
    ok, err = pcall(cleanup.delete_references_to_absent_node)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('Save or revert every skg view', 1, true))
  end)
end)
