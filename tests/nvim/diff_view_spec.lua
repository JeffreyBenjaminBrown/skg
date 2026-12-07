-- Coverage for skg.diff_view against the loopback fake server:
-- the one command requests the four buffers in order and opens only
-- the nonempty ones; a refusal ends the sequence. Mirrors tests/elisp/test-skg-diff-view.el.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local diff_view = require('skg.diff_view')

describe('skg.diff_view', function ()
  local server

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
  end)

  after_each(function ()
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
  end)

  it('says, at a flock request in a buffer of the diff view, that no mirrored-content folder is drawn',
    function ()
      -- Mirrors test-skg-diff-view-flock-request-says-no-mirrored-content-is-drawn.
      local views = require('skg.views')
      for _, kind in ipairs({ 'all changes', false }) do
        local buf = require('skg.buffer').open_org_buffer_from_text(
          '* (skg node (gnid x) (skgRepos (nodeRepo main))) x',
          'skg://flock-request', 'flock-request-view_id')
        vim.api.nvim_set_current_buf(buf)
        vim.b[buf].skg_diffView_buffer_kind = kind or nil
        vim.api.nvim_win_set_cursor(0, { 1, 0 })
        local notified = {}
        local real_notify = vim.notify
        vim.notify = function (message) table.insert(notified, message) end
        local ok, err = pcall(views.show_foldersOf_flock)
        vim.notify = real_notify
        if not ok then error(err, 0) end
        assert.is_truthy(vim.api.nvim_get_current_line():find(
          '(viewRequests (folder mirroredContent))', 1, true))
        assert.are.equal(kind and true or false,
          vim.tbl_contains(notified, views.diffView_flock_only_message), tostring(kind))
        helpers.wipe_skg_buffers()
      end
    end)

  it('carries the buffer and the view-id', function ()
    assert.are.equal(
      '((request . "diff view") (buffer . "all changes")'
      .. ' (view-id . "view_id-1"))\n',
      diff_view.request_string('all changes', 'view_id-1'))
  end)

  it('requests every buffer in order and opens only the nonempty ones',
     function ()
    local requested = {}
    local answers = {
      ['all changes'] = '* (skg node (gnid a)) a',
      ['skgrepo changes'] = '* (skg node (gnid b)) b' }
    server = helpers.connect_to_fake_server(function (line, respond)
      local name = line:match('%(buffer %. "([^"]*)"%)')
      if name then
        table.insert(requested, name)
        if answers[name] then
          respond(helpers.framed(
            '((response-type diff-view) (content "'
            .. answers[name] .. '") (errors ()) (warnings ()))'))
        else
          respond(helpers.framed(
            '((response-type diff-view) (empty . t)'
            .. ' (errors ()) (warnings ()))')) end end
    end)
    diff_view.diffView_open()
    vim.wait(3000, function () return #requested == 4 end, 10)
    vim.wait(200, function () return false end, 10)
    assert.are.same(diff_view.buffers, requested)
    local opened = {}
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      local name = vim.api.nvim_buf_get_name(buf)
      if name:find('skg://diff-view: ', 1, true) then
        table.insert(opened, name) end end
    table.sort(opened)
    assert.are.same({ 'skg://diff-view: all changes',
                      'skg://diff-view: skgrepo changes' }, opened)
  end)

  it('opens the unprocessed buffers in order, and names its own buffers',
     function ()
    local requested = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      local name = line:match('%(buffer %. "([^"]*)"%)')
      if name then
        table.insert(requested, name)
        if name == 'unprocessed changes' then
          respond(helpers.framed(
            '((response-type diff-view) (content "* (skg node (gnid a)) a")'
            .. ' (errors ()) (warnings ()))'))
        else
          respond(helpers.framed(
            '((response-type diff-view) (empty . t)'
            .. ' (errors ()) (warnings ()))')) end end
    end)
    diff_view.diffView_open_unprocessed()
    vim.wait(3000, function () return #requested == 4 end, 10)
    vim.wait(200, function () return false end, 10)
    assert.are.same(diff_view.unprocessed_buffers, requested)
    local found
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf)
           == 'skg://diff-view: unprocessed changes' then found = buf end end
    assert.is_not_nil(found)
    assert.are.equal('unprocessed changes',
                     vim.b[found].skg_diffView_buffer_kind)
  end)

  it('opens the owning-side buffers, the all-changes one first', function ()
    for _, case in ipairs({
        { diff_view.diffView_open_owning_side, diff_view.owning_side_buffers,
          'owning-side changes' },
        { diff_view.diffView_open_unprocessed_owning_side,
          diff_view.unprocessed_owning_side_buffers,
          'unprocessed owning-side changes' } }) do
      local requested = {}
      server = helpers.connect_to_fake_server(function (line, respond)
        local name = line:match('%(buffer %. "([^"]*)"%)')
        if name then
          table.insert(requested, name)
          respond(helpers.framed(
            '((response-type diff-view) (empty . t)'
            .. ' (errors ()) (warnings ()))')) end
      end)
      case[1]()
      vim.wait(3000, function () return #requested == 4 end, 10)
      assert.are.same(case[2], requested)
      assert.are.equal(case[3], requested[1])
      server.close() server = nil
      helpers.reset_client_state()
    end
  end)

  it('ends the sequence at a refusal, showing it in its own buffer', function ()
    local requested = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      local name = line:match('%(buffer %. "([^"]*)"%)')
      if name then
        table.insert(requested, name)
        respond(helpers.framed(
          '((response-type diff-view) (content "")'
          .. ' (errors ("The diff view requires no skgrepo restriction"))'
          .. ' (warnings ()))')) end
    end)
    diff_view.diffView_open()
    vim.wait(3000, function () return #requested > 0 end, 10)
    vim.wait(200, function () return false end, 10)
    assert.are.same({ 'all changes' }, requested)
    local names = {}
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      table.insert(names, vim.api.nvim_buf_get_name(buf)) end
    assert.is_false(vim.tbl_contains(names, 'skg://diff-view: all changes'))
    -- Emacs's '*SKG Diff View Messages*'.
    local messages = vim.fn.bufnr('skg://SKG Diff View Messages')
    assert.is_true(messages > 0, vim.inspect(names))
    assert.is_truthy(table.concat(
      vim.api.nvim_buf_get_lines(messages, 0, -1, false), '\n'):find(
        'The diff view requires no skgrepo restriction', 1, true))
    vim.api.nvim_buf_delete(messages, { force = true })
  end)

  it('shows the processed summary of a buffer it opens', function ()
    local notices = {}
    local original_notify = vim.notify
    vim.notify = function (text) table.insert(notices, text) end
    local requested = 0
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:match('%(buffer %. "all changes"%)') then
        requested = requested + 1
        respond(helpers.framed(
          '((response-type diff-view) (content "* (skg node (gnid a)) a")'
          .. ' (errors ()) (warnings ())'
          .. ' (processed-summary (processed 1) (changed 3) (foreign 0)'
          .. ' (order-only 0) (notEditable 2)))'))
      elseif line:match('%(buffer %. ') then
        requested = requested + 1
        respond(helpers.framed(
          '((response-type diff-view) (empty . t)'
          .. ' (errors ()) (warnings ()))')) end
    end)
    diff_view.diffView_open()
    vim.wait(3000, function () return requested == 4 end, 10)
    vim.wait(200, function () return false end, 10)
    vim.notify = original_notify
    assert.are.same(
      { '1 of 3 changed nodes are processed, 2 changes are not editable'
        .. ' in this view; <localleader>de extends the diff view to them' }, notices)
  end)
end)
