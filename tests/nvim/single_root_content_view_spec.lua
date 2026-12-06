-- Coverage for skg.single_root_content_view against the loopback fake server:
-- the normal open, the switch-to-view redirect, and the error/warning
-- display. Mirrors the response-handling halves of the Emacs request tests
-- and test-skg-warning-channel.el (the content-view channel).

package.path = package.path -- (helpers live beside the specs)
local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local content_view = require('skg.single_root_content_view')

describe('skg.single_root_content_view request strings', function ()
  it('carries id and view-id', function ()
    assert.are.equal(
      '((request . "single root content view") (id . "abc")'
      .. ' (view-id . "view_id-1"))\n',
      content_view.single_root_view_request_string('abc', 'view_id-1'))
  end)

  it('carries only the overPrivateText telescope pids approved on retry', function ()
    assert.are.equal(
      '((request . "single root content view") (id . "abc")'
      .. ' (view-id . "view_id-1")'
      .. ' (approved-overPrivateText-pids "pid-a" "pid-b"))\n',
      content_view.single_root_view_request_string(
        'abc', 'view_id-1', { 'pid-a', 'pid-b' }))
  end)

  it('carries the occurrence to reuse, when one is named', function ()
    assert.are.equal(
      '((request . "single root content view") (id . "abc")'
      .. ' (view-id . "view_id-1")'
      .. ' (reuse-occurrence . "most-focused"))\n',
      content_view.single_root_view_request_string(
        'abc', 'view_id-1', nil, 'most-focused'))
  end)
end)

describe('skg.single_root_content_view responses', function ()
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

  local function serve_content (payload)
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('single root content view', 1, true) then
        respond(helpers.framed(payload))
      end
    end)
  end

  it('opens a buffer holding the served view', function ()
    serve_content(
      '((response-type content-view)'
      .. ' (content "* (skg node (gnid abc)) served title\n** child")'
      .. ' (errors ()) (warnings ()))')
    content_view.request_single_root_content_view_from_id('abc')
    local opened = nil
    vim.wait(2000, function ()
      opened = buffer.find_buffer_by_view_id(
        vim.b[vim.api.nvim_get_current_buf()].skg_view_id or '')
      return vim.b[vim.api.nvim_get_current_buf()].skg_content_view
             == true
    end, 10)
    local buf = vim.api.nvim_get_current_buf()
    assert.are.equal('skg://served title',
                     vim.api.nvim_buf_get_name(buf))
    assert.are.equal('* (skg node (gnid abc)) served title',
      vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1])
    assert.is_truthy(vim.b[buf].skg_view_id)
  end)

  it('switches to an already-open view instead of duplicating',
     function ()
    local existing = buffer.open_org_buffer_from_text(
      '* already open', 'skg://already open', 'view_id-existing')
    local scratch = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_set_current_buf(scratch)
    serve_content(
      '((response-type content-view)'
      .. ' (switch-to-view "view_id-existing"))')
    content_view.request_single_root_content_view_from_id('abc')
    vim.wait(2000, function ()
      return vim.api.nvim_get_current_buf() == existing
    end, 10)
    assert.are.equal(existing, vim.api.nvim_get_current_buf())
  end)

  -- The three below mirror, in test-skg-warning-channel.el,
  -- test-switch-to-view-lands-on-the-headline-the-server-names,
  -- test-switch-to-the-headline-point-is-on-says-so and
  -- test-switch-to-a-headline-that-is-gone-shows-the-view-and-says-so.
  local three_deep = '* (skg (vnid 0a) node (gnid a)) a\n'
    .. '** (skg (vnid 0b) node (gnid b)) b\n'
    .. "b's body\n"
    .. '*** (skg (vnid 0c) node (gnid c)) c'

  ---Handle the switch RESPONSE_TEXT for a request that asked to reuse
  ---REUSE_OCCURRENCE, and return the last notification once the
  ---scheduled switch has run.
  local function switch_and_wait (response_text, reuse_occurrence)
    local shown, done = nil, false
    local real_notify = vim.notify
    vim.notify = function (message) shown = message end
    content_view.handle_content_view_sexp(
      '', require('skg.sexpr.parse').read(response_text),
      'unused-view-id', 'node-x', nil, nil, reuse_occurrence)
    vim.schedule(function () done = true end)
    vim.wait(2000, function () return done end, 10)
    vim.notify = real_notify
    return shown
  end

  it('lands on the headline the server names', function ()
    local existing = buffer.open_org_buffer_from_text(
      three_deep, 'skg://a', 'view_id-existing')
    vim.api.nvim_set_current_buf(vim.api.nvim_create_buf(true, false))
    switch_and_wait(
      '((switch-to-view "view_id-existing") (viewnode-id 0c))',
      'most-focused')
    assert.are.equal(existing, vim.api.nvim_get_current_buf())
    assert.are.same({ 4, 0 }, vim.api.nvim_win_get_cursor(0))
  end)

  it('says so, and moves nothing, when the cursor is on that headline'
     .. ' or in its body', function ()
    buffer.open_org_buffer_from_text(
      three_deep, 'skg://a', 'view_id-existing')
    for reuse_occurrence, message in pairs({
      ['most-focused'] = 'Already at its most focused open occurrence. '
        .. '<localleader>gr opens it as a root.',
      ['least-focused'] = 'Already at its least focused open occurrence.',
      root = 'Already viewing this node (it is a root of this view)' }) do
      vim.api.nvim_win_set_cursor(0, { 3, 2 })
      assert.are.equal(message, switch_and_wait(
        '((switch-to-view "view_id-existing") (viewnode-id 0b))',
        reuse_occurrence ~= 'root' and reuse_occurrence or nil))
      assert.are.same({ 3, 2 }, vim.api.nvim_win_get_cursor(0))
    end
  end)

  it('shows the view and says so when that headline is gone', function ()
    local existing = buffer.open_org_buffer_from_text(
      three_deep, 'skg://a', 'view_id-existing')
    vim.api.nvim_set_current_buf(vim.api.nvim_create_buf(true, false))
    local shown = switch_and_wait(
      '((switch-to-view "view_id-existing") (viewnode-id 0z))',
      'most-focused')
    assert.are.equal(existing, vim.api.nvim_get_current_buf())
    assert.is_truthy(shown:find('a headline that is gone', 1, true))
  end)

  it('selects a window that already shows the view', function ()
    -- As Emacs's 'pop-to-buffer' does; this window keeps its buffer.
    local existing = buffer.open_org_buffer_from_text(
      '* already open', 'skg://already open', 'view_id-existing')
    vim.cmd('split')
    local other_window = vim.api.nvim_get_current_win()
    local scratch = vim.api.nvim_create_buf(true, false)
    vim.cmd('wincmd w')
    local this_window = vim.api.nvim_get_current_win()
    vim.api.nvim_win_set_buf(this_window, scratch)
    assert.are_not.equal(this_window, other_window)
    assert.are.equal(existing, vim.api.nvim_win_get_buf(other_window))
    serve_content(
      '((response-type content-view)'
      .. ' (switch-to-view "view_id-existing"))')
    content_view.request_single_root_content_view_from_id('abc')
    vim.wait(2000, function ()
      return vim.api.nvim_get_current_win() == other_window end, 10)
    assert.are.equal(other_window, vim.api.nvim_get_current_win())
    assert.are.equal(scratch, vim.api.nvim_win_get_buf(this_window))
    vim.cmd('only')
  end)

  it('lands an -and-close-this goto in the window it came from',
     function ()
    -- With the screen split, the goto changes one window: the answer
    -- shows the view where the closed buffer was, though the other
    -- window already shows it.
    local existing = buffer.open_org_buffer_from_text(
      '* already open', 'skg://already open', 'view_id-existing')
    vim.cmd('split')
    local other_window = vim.api.nvim_get_current_win()
    local scratch = vim.api.nvim_create_buf(true, false)
    vim.cmd('wincmd w')
    local this_window = vim.api.nvim_get_current_win()
    vim.api.nvim_win_set_buf(this_window, scratch)
    assert.are.equal(existing, vim.api.nvim_win_get_buf(other_window))
    require('skg.state').goto_window = this_window
    serve_content(
      '((response-type content-view)'
      .. ' (switch-to-view "view_id-existing"))')
    content_view.request_single_root_content_view_from_id('abc')
    vim.wait(2000, function ()
      return vim.api.nvim_win_get_buf(this_window) == existing end, 10)
    assert.are.equal(this_window, vim.api.nvim_get_current_win())
    assert.are.equal(existing, vim.api.nvim_win_get_buf(this_window))
    assert.are.equal(existing, vim.api.nvim_win_get_buf(other_window))
    assert.is_nil(require('skg.state').goto_window)
    vim.cmd('only')
  end)

  it('closes a missing view on the server and asks again, once',
     function ()
    -- Mirrors test-missing-switch-view-id-closes-and-retries-only-once.
    local closed, retried, shown = nil, nil, nil
    local real_close = buffer.send_close_view_id
    local real_request = content_view.request_single_root_content_view_from_id
    local real_notify = vim.notify
    buffer.send_close_view_id = function (view_id) closed = view_id end
    content_view.request_single_root_content_view_from_id =
      function (...) retried = { ... } end
    vim.notify = function (message) shown = message end
    content_view.handle_content_view_sexp(
      '', require('skg.sexpr.parse').read(
        '((switch-to-view stale-view-id))'),
      'unused-view-id', 'node-x', { 'approved-pid' }, nil)
    vim.wait(2000, function () return retried ~= nil end, 10)
    assert.are.equal('stale-view-id', closed)
    assert.are.same({ 'node-x', { 'approved-pid' }, nil, true }, retried)
    closed, retried = nil, nil
    content_view.handle_content_view_sexp(
      '', require('skg.sexpr.parse').read('((switch-to-view still-stale))'),
      'unused-view-id', 'node-x', nil, true)
    vim.wait(2000, function () return shown ~= nil end, 10)
    buffer.send_close_view_id = real_close
    content_view.request_single_root_content_view_from_id = real_request
    vim.notify = real_notify
    assert.is_nil(closed)
    assert.is_nil(retried)
    assert.are.equal('skg: could not visit node-x: server twice returned'
                     .. ' a missing view (still-stale)', shown)
  end)

  it('registers no handler when the connect fails', function ()
    require('skg.client').port = 1 -- nothing listens on 1
    assert.is_false(pcall(
      content_view.request_single_root_content_view_from_id, 'abc'))
    assert.are.same({}, require('skg.state').response_handler_map)
    assert.are.equal(0, require('skg.state').lp_pending_count)
  end)

  it('shows errors and warnings in a messages buffer', function ()
    -- Mirrors test-skg-warning-channel.el's content-view case.
    serve_content(
      '((response-type content-view) (content "")'
      .. ' (errors ("boom one" "boom two"))'
      .. ' (warnings ("careful")))')
    local notified = nil
    local original_notify = vim.notify
    vim.notify = function (msg) notified = msg end
    content_view.request_single_root_content_view_from_id('abc')
    vim.wait(2000, function () return notified ~= nil end, 10)
    vim.notify = original_notify
    assert.is_truthy(
      tostring(notified):find('errors and warnings'))
    local messages_buf = nil
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf)
         == 'skg://SKG Content View Messages' then
        messages_buf = buf end
    end
    assert.is_truthy(messages_buf)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(messages_buf, 0, -1, false), '\n')
    assert.is_truthy(text:find('%* errors'))
    assert.is_truthy(text:find('%*%* boom one'))
    assert.is_truthy(text:find('%* warnings'))
    assert.is_truthy(text:find('%*%* careful'))
    vim.api.nvim_buf_delete(messages_buf, { force = true })
  end)

  ---The text of the buffer named NAME, or nil when none is.
  local function text_of_buffer_named (name)
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf) == name then
        return table.concat(
          vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n'), buf end
    end
  end

  ---Call handle_content_view_sexp on RESPONSE_TEXT for view-1, its
  ---notifications silenced.
  local function handle (response_text)
    local original_notify = vim.notify
    vim.notify = function () end
    local ok, err = pcall(content_view.handle_content_view_sexp,
      response_text, require('skg.sexpr.parse').read(response_text),
      'view-1', 'node-x')
    vim.notify = original_notify
    assert(ok, err)
  end

  -- Mirrors
  -- test-content-view-success-with-warnings-opens-content-and-shows-warning.
  it('content with warnings opens the view and shows the warnings',
     function ()
    handle('((content "* root\n") (errors ()) (warnings ("audit warning")))')
    local view = buffer.find_buffer_by_view_id('view-1')
    assert.is_truthy(view)
    assert.are.equal('* root', vim.api.nvim_buf_get_lines(view, 0, 1, false)[1])
    local text, messages_buf =
      text_of_buffer_named('skg://SKG Content View Messages')
    assert.is_truthy(text)
    assert.is_truthy(text:find('* warnings\n** audit warning', 1, true))
    vim.api.nvim_buf_delete(messages_buf, { force = true })
  end)

  -- Mirrors test-content-view-failure-with-errors-shows-error_without_opening.
  it('errors without content show the errors and open no view',
     function ()
    local buffers_before = #vim.api.nvim_list_bufs()
    handle('((content "") (errors ("restricted repo")) (warnings ()))')
    assert.is_nil(buffer.find_buffer_by_view_id('view-1'))
    local text, messages_buf =
      text_of_buffer_named('skg://SKG Content View Messages')
    assert.is_truthy(text)
    assert.is_truthy(text:find('* errors\n** restricted repo', 1, true))
    vim.api.nvim_buf_delete(messages_buf, { force = true })
    assert.are.equal(buffers_before, #vim.api.nvim_list_bufs())
  end)

  it('nests the headlines a message names under it', function ()
    -- Mirrors test-messages-nest-the-headlines-they-name.
    local messages = require('skg.messages')
    local error_text = 'NOTHING WAS SAVED\n\nValidation errors found in buffer.\n\n'
      .. '** Error 1\nLocal structure violation:\n- ID: p\n'
      .. '*** a stray alias\n- viewnode ID: 0f. To find it: C-c g v 0f\n'
    local warning_text = 'A processed request names no current change; it was dropped.\n'
      .. '*** b\n- graphnode ID: b\n'
      .. '- viewnode ID: 0z. To find it: C-c g v 0z\n'
    assert.are.equal(
      '* errors\n'
      .. '** NOTHING WAS SAVED\n\nValidation errors found in buffer.\n\n'
      .. '** Error 1\nLocal structure violation:\n- ID: p\n'
      .. '*** a stray alias\n- viewnode ID: 0f. To find it: <localleader>gv 0f\n'
      .. '\n* warnings\n'
      .. '** A processed request names no current change; it was dropped.\n'
      .. '*** b\n- graphnode ID: b\n'
      .. '- viewnode ID: 0z. To find it: <localleader>gv 0z\n',
      messages.errors_and_warnings_to_org_string(
        { error_text }, { warning_text }))
  end)
end)

-- M-x skg-request-single-root-content-view-from-id asks "Node ID: "
-- and opens a view of it.
describe(':SkgRequestSingleRootContentViewFromId', function ()
  local picker = require('skg.picker')
  local real_read_string = picker.read_string
  local real_request = content_view.request_single_root_content_view_from_id
  local asked, requested

  before_each(function ()
    asked, requested = {}, {}
    content_view.request_single_root_content_view_from_id = function (id)
      table.insert(requested, id) end
    require('skg.keymaps').define_ex_commands()
  end)

  after_each(function ()
    picker.read_string = real_read_string
    content_view.request_single_root_content_view_from_id = real_request
  end)

  it('asks for the ID and requests its view; Esc sends nothing', function ()
    picker.read_string = function (prompt)
      table.insert(asked, prompt)
      return 'typed-id' end
    vim.cmd('SkgRequestSingleRootContentViewFromId')
    picker.read_string = function (prompt)
      table.insert(asked, prompt)
      return nil end
    vim.cmd('SkgRequestSingleRootContentViewFromId')
    assert.are.same({ 'Node ID: ', 'Node ID: ' }, asked)
    assert.are.same({ 'typed-id' }, requested)
  end)
end)
