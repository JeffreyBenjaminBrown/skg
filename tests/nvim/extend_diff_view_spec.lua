-- Client coverage for the extend-diff-view command.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local lock = require('skg.lock')
local extend_diff_view = require('skg.extend_diff_view')

describe('skg extend diff view', function ()
  local server
  local original_notify

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    helpers.reset_client_state()
    lock.end_stream()
    original_notify = vim.notify
  end)

  after_each(function ()
    vim.notify = original_notify
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('refuses a modified buffer', function ()
    local requests = {}
    server = helpers.connect_to_fake_server(function (line)
      table.insert(requests, line) end)
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://diff-view: all changes',
      'diff-view: all changes')
    vim.api.nvim_set_current_buf(view)
    vim.bo[view].modified = true
    local ok, err = pcall(extend_diff_view.diffView_extend)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('Save the buffer first.', 1, true))
    vim.wait(100, function () return #requests > 0 end, 10)
    assert.are.equal(0, #requests)
  end)

  it('refuses outside a skg view', function ()
    vim.api.nvim_set_current_buf(vim.api.nvim_create_buf(true, true))
    local ok, err = pcall(extend_diff_view.diffView_extend)
    assert.is_false(ok)
    assert.are.equal('Not in a skg view', err)
  end)

  it('shows the processed summary, or the errors', function ()
    local notices = {}
    vim.notify = function (text) table.insert(notices, text) end
    local read = require('skg.sexpr.parse').read
    extend_diff_view.handler(read(
      '((processed-summary (processed 1) (changed 3) (foreign 0) (order-only 0) (notEditable 0)) (errors ()) (warnings ()))'))
    extend_diff_view.handler(read(
      '((errors ("View x is not a buffer of the diff view.")) (warnings ()))'))
    assert.are.same({ '1 of 3 changed nodes are processed',
                      'View x is not a buffer of the diff view.' }, notices)
  end)

  it('sends the request on a clean buffer and rerenders it', function ()
    local requests, notices = {}, {}
    vim.notify = function (text) table.insert(notices, text) end
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      respond(helpers.framed(
        '((response-type extend-diff-view)'
        .. ' (processed-summary (processed 1) (changed 3) (foreign 0) (order-only 0) (notEditable 0))'
        .. ' (errors ()) (warnings ()))'))
      respond(helpers.framed(
        '((response-type rerender-lock) (lock-views ("diff-view: all changes")))'))
      respond(helpers.framed(
        '((response-type rerender-view) (view-id "diff-view: all changes")'
        .. ' (content "* (skg node (gnid b)) b"))'))
      respond(helpers.framed(
        '((response-type rerender-done) (errors ()) (warnings ()))'))
    end)
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://diff-view: all changes',
      'diff-view: all changes')
    vim.api.nvim_set_current_buf(view)
    extend_diff_view.diffView_extend()
    vim.wait(3000, function ()
      return #notices > 0 and lock.stream_in_progress == nil end, 10)
    assert.are.equal(1, #requests, vim.inspect(requests))
    assert.is_truthy(requests[1]:find(
      '(request . "extend diff view")', 1, true))
    assert.is_truthy(requests[1]:find(
      '(view-id . "diff-view: all changes")', 1, true))
    assert.is_truthy(vim.tbl_contains(
      notices, '1 of 3 changed nodes are processed'), vim.inspect(notices))
    assert.are.same({ '* (skg node (gnid b)) b' },
                    vim.api.nvim_buf_get_lines(view, 0, -1, false))
  end)

  it('transforms a view: sends the request, and on success names its kind', function ()
    local requests, notices = {}, {}
    vim.notify = function (text) table.insert(notices, text) end
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      respond(helpers.framed(
        '((response-type transform-view-to-diff-view)'
        .. ' (processed-summary (processed 1) (changed 3) (foreign 0) (order-only 0) (notEditable 0))'
        .. ' (errors ()) (warnings ()))'))
      respond(helpers.framed(
        '((response-type rerender-lock) (lock-views ("content-view:a")))'))
      respond(helpers.framed(
        '((response-type rerender-view) (view-id "content-view:a")'
        .. ' (content "* (skg node (gnid a)) a"))'))
      respond(helpers.framed(
        '((response-type rerender-done) (errors ()) (warnings ()))'))
    end)
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://content-view:a', 'content-view:a')
    vim.api.nvim_set_current_buf(view)
    extend_diff_view.diffView_transform_view()
    vim.wait(3000, function ()
      return #notices > 0 and lock.stream_in_progress == nil end, 10)
    assert.are.same(
      { '((request . "transform view to diff view") (view-id . "content-view:a"))' },
      requests)
    assert.are.equal('transformed view', vim.b[view].skg_diffView_buffer_kind)
    assert.are.equal('1 of 3 changed nodes are processed', notices[1])
  end)

  it('refuses to transform a buffer already of the diff view', function ()
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://diff-view: all changes',
      'diff-view: all changes')
    vim.api.nvim_set_current_buf(view)
    vim.b[view].skg_diffView_buffer_kind = 'all changes'
    local ok, err = pcall(extend_diff_view.diffView_transform_view)
    assert.is_false(ok)
    assert.are.equal('This buffer is already in the diff view', err)
  end)

  it('leaves a refused view unnamed', function ()
    local notices = {}
    vim.notify = function (text) table.insert(notices, text) end
    local buf = vim.api.nvim_create_buf(true, true)
    extend_diff_view.transform_handler(buf, require('skg.sexpr.parse').read(
      '((errors ("A search view cannot be transformed to the diff view.")) (warnings ()))'))
    assert.is_nil(vim.b[buf].skg_diffView_buffer_kind)
    assert.are.same({ 'A search view cannot be transformed to the diff view.' }, notices)
  end)
end)
