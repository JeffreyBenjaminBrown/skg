-- Coverage for skg.misc_requests' rebuild of the session-lifetime
-- stores, which also reloads the server's config. Mirrors
-- tests/elisp/test-skg-rebuild-session-lifetime-stores.el.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local misc_requests = require('skg.misc_requests')

describe('skg.misc_requests rebuild_session_lifetime_stores', function ()
  local server
  local real_notify

  before_each(function ()
    real_notify = vim.notify
    vim.notify = function () end
  end)

  after_each(function ()
    vim.notify = real_notify
    if server then server.close() server = nil end
    helpers.reset_client_state()
  end)

  ---Serve the rebuild with CONTENT; returns the request lines received.
  local function serve_rebuild (content)
    local requests = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      if line:find('rebuild session-lifetime stores', 1, true) then
        respond(helpers.framed(
          '((response-type rebuild-session-lifetime-stores)'
          .. ' (content "' .. content .. '"))'))
      end
    end)
    return requests
  end

  it('sends its request, and after success fetches the herald rules,'
     .. ' then rerenders every view', function ()
    local requests = serve_rebuild('Config reloaded; rebuilt.')
    misc_requests.rebuild_session_lifetime_stores()
    assert.is_truthy(vim.wait(2000, function ()
      return #requests >= 3 end, 10))
    assert.are.equal('((request . "rebuild session-lifetime stores"))',
                     requests[1])
    assert.are.equal('((request . "herald rules"))', requests[2])
    assert.is_truthy(requests[3]:find('(request . "rerender all views")',
                                      1, true))
  end)

  it('after a failure fetches nothing more', function ()
    local requests = serve_rebuild('Rebuild failed: Reloading config: bad')
    misc_requests.rebuild_session_lifetime_stores()
    vim.wait(300, function () return false end, 10)
    assert.are.same({ '((request . "rebuild session-lifetime stores"))' },
                    requests)
  end)

  it('shows its answer, failure or not, as an ordinary message, and'
     .. ' rings the bell', function ()
    -- As Emacs's handler does: '(ding)', then '(message ...)'.
    for _, content in ipairs({ 'Config reloaded; rebuilt.',
                               'Rebuild failed: Reloading config: bad' }) do
      local shown, rung = nil, false
      vim.notify = function (message, level)
        if message == content then shown = { level = level } end end
      local real_ring_bell = misc_requests.ring_bell
      misc_requests.ring_bell = function () rung = true end
      serve_rebuild(content)
      misc_requests.rebuild_session_lifetime_stores()
      vim.wait(2000, function () return shown ~= nil end, 10)
      misc_requests.ring_bell = real_ring_bell
      assert.is_truthy(shown, content)
      assert.is_nil(shown.level, content)
      assert.is_true(rung, content)
      server.close() server = nil
      helpers.reset_client_state()
    end
  end)
end)

describe('skg.misc_requests when the connect fails', function ()
  after_each(helpers.reset_client_state)

  it('registers no handler', function ()
    -- Emacs's verify, rebuild and strip connect before they register.
    local real_notify = vim.notify
    vim.notify = function () end
    local state = require('skg.state')
    for _, request in ipairs({ 'connection_verify',
                               'rebuild_session_lifetime_stores',
                               'strip_trailing_whitespace_from_bodies' }) do
      require('skg.client').port = 1 -- nothing listens on 1
      assert.is_false(pcall(misc_requests[request]), request)
      assert.are.same({}, state.response_handler_map, request)
      assert.are.equal(0, state.lp_pending_count, request)
    end
    vim.notify = real_notify
  end)
end)
