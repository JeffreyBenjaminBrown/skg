-- Coverage for skg.text_search's one message (search-results, carrying
-- the search buffer) against the loopback fake server, plus skg.search_make_link's finish paths, mirroring
-- tests/elisp/test-skg-search-make-link.el (the finish-at-link,
-- finish-at-headline and no-target cases; the label-reduction cases
-- are in id_search_spec.lua).

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local client = require('skg.client')
local lock = require('skg.lock')
local search = require('skg.text_search')
local search_make_link = require('skg.search_make_link')
local state = require('skg.state')

describe('skg.text_search', function ()
  local server

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    search_make_link.pending = nil
  end)

  after_each(function ()
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
  end)

  it('sends the four search axes on the wire', function ()
    local seen = nil
    server = helpers.connect_to_fake_server(function (line)
      if line:find('text search', 1, true) then seen = line end
    end)
    search.request_text_search(
      'dog cat', { regex = true, body = false, operators = true })
    vim.wait(2000, function () return seen ~= nil end, 10)
    assert.are.equal(
      '((request . "text search") (terms . "dog cat")'
      .. ' (regex . "true") (body . "false")'
      .. ' (operators . "true"))', seen)
  end)

  -- The request line SEARCH sends, its prompts answered in order by
  -- ANSWERS; nil when it sends none.
  local function sent_by (search_function, answers)
    local seen = nil
    server = helpers.connect_to_fake_server(function (line)
      if line:find('text search', 1, true) then seen = line end
    end)
    local original_input = vim.fn.input
    vim.fn.input = function () return table.remove(answers, 1) end
    local ok, err = pcall(search_function)
    vim.fn.input = original_input
    assert(ok, err)
    vim.wait(500, function () return seen ~= nil end, 10)
    return seen
  end

  local default_request = '((request . "text search") (terms . "dog")'
    .. ' (default . "true"))'

  it("the default search asks for the server's default, no threshold",
     function ()
    assert.are.equal(default_request,
      sent_by(function () search.search('dog') end, {}))
  end)

  it("the search that makes a link asks for the server's default",
     function ()
    assert.are.equal(default_request,
      sent_by(function () search_make_link.search_make_link('dog') end, {}))
  end)

  it("option n asks for the threshold until it is a whole number",
     function ()
    assert.are.equal(
      '((request . "text search") (terms . "dog")'
      .. ' (regex . "true") (body . "false")'
      .. ' (operators . "true") (title-length-threshold . "12"))',
      sent_by(function () search.search_interactive() end,
              { 'dog', 'rtn', 'twelve', '-1', '2.5', ' 12 ' }))
  end)

  it('option n answered by Esc abandons the search', function ()
    assert.is_nil(sent_by(function () search.search_interactive() end,
                          { 'dog', 'n', '' }))
  end)

  it('shows the notices of how the search went, after the hooks say theirs',
     function ()
    local shown = nil
    local original_notify = vim.notify
    vim.notify = function (text) shown = text end
    search.display_search_results(
      (require('skg.sexpr.parse').read(
        '((response-type search-results)'
        .. ' (content "* (skg node (gnid a)) a hit")'
        .. ' (warnings ()) (notices ("Left out 2 hits.")))')),
      'notice-test')
    assert.are.equal('Left out 2 hits.', shown)
    local original_hooks = search.search_buffer_setup_hooks
    search.search_buffer_setup_hooks = {
      function () return 'Pick a result.' end, function () end }
    search.display_search_results(
      (require('skg.sexpr.parse').read(
        '((response-type search-results)'
        .. ' (content "* (skg node (gnid a)) a hit")'
        .. ' (warnings ()) (notices ("Left out 2 hits.")))')),
      'notice-test')
    search.search_buffer_setup_hooks = original_hooks
    vim.notify = original_notify
    assert.are.equal('Pick a result.\nLeft out 2 hits.', shown)
  end)

  it('serializes the explicit overPrivateText telescope search choice', function ()
    local seen = nil
    server = helpers.connect_to_fake_server(function (line)
      if line:find('text search', 1, true) then seen = line end
    end)
    search.request_text_search(
      'dog cat', 'default', nil, 'exclude')
    vim.wait(2000, function () return seen ~= nil end, 10)
    assert.is_truthy(seen:find(
      '(overPrivateText-telescopes . "exclude")', 1, true))
  end)

  it('answering the overPrivateText question keeps the threshold',
     function ()
    local original_send = client.send_string
    local original_confirm = vim.fn.confirm
    local sent = {}
    client.send_string = function (line) table.insert(sent, line) end
    vim.fn.confirm = function () return 2 end
    local ok, err = pcall(function ()
      search.request_text_search(
        'dog', { regex = true, body = false, operators = true }, '12')
      state.response_handler_map['overPrivateText-telescope-confirmation']
        .handler('', {})
    end)
    client.send_string = original_send
    vim.fn.confirm = original_confirm
    assert(ok, err)
    assert.are.equal(2, #sent)
    assert.are.equal(
      '((request . "text search") (terms . "dog")'
      .. ' (regex . "true") (body . "false")'
      .. ' (operators . "true") (title-length-threshold . "12")'
      .. ' (overPrivateText-telescopes . "exclude"))\n', sent[2])
  end)

  it('a search leaves the stream-in-progress guard alone', function ()
    server = helpers.connect_to_fake_server(function () end)
    lock.begin_stream('save')
    search.request_text_search('while saving',
    { regex = false, body = false, operators = false })
    assert.are.equal('save', lock.stream_in_progress)
    lock.end_stream()
    search.request_text_search('then',
    { regex = false, body = false, operators = false })
    assert.is_nil(lock.stream_in_progress)
  end)

  it('local send failure unwinds search handlers', function ()
    local original_send = client.send_string
    client.send_string = function () error('synthetic send failure') end
    local ok, err = pcall(
      search.request_text_search, 'fails locally',
      { regex = false, body = false, operators = false })
    client.send_string = original_send
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('synthetic send failure', 1, true))
    assert.are.equal(0, state.lp_pending_count)
    for _, response_type in ipairs({
        'search-results', 'overPrivateText-telescope-confirmation' }) do
      assert.is_nil(state.response_handler_map[response_type])
    end
  end)

  it('opens the search buffer from one message, clean', function ()
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('"text search"', 1, true) then
        respond(helpers.framed(
          '((response-type search-results)'
          .. ' (content "* (skg node (gnid r1)) first result'
          .. '\\n** (skg folded containerFolder)'
          .. '\\n* (skg node (gnid r2)) second result")'
          .. ' (warnings ()))'))
      end
    end)
    search.search('dog')
    local buf = nil
    vim.wait(3000, function ()
      buf = buffer.find_buffer_by_view_id('search:dog')
      return buf ~= nil
    end, 10)
    assert.is_truthy(buf)
    assert.are.equal('skg://?dog', vim.api.nvim_buf_get_name(buf))
    local text = table.concat(
      vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
    assert.is_truthy(text:find('second result', 1, true))
    assert.is_true(vim.bo[buf].modifiable)
    assert.is_false(vim.bo[buf].modified)
    assert.are.equal(text, vim.b[buf].skg_clean_baseline)
    assert.is_nil(state.response_handler_map['search-results'])
  end)

  it('search_make_link finish inserts a link at the recorded spot',
     function ()
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('"text search"', 1, true) then
        respond(helpers.framed(
          '((response-type search-results)'
          .. ' (content "* (skg node (gnid pick-me))'
          .. ' chosen [[id:inner][with link]] title"))'))
      end
    end)
    local skgrepo = buffer.open_org_buffer_from_text(
      '* (skg node (gnid src)) repo\nbody line ',
      'skg://repo', 'view_id-repo')
    vim.api.nvim_win_set_cursor(0, { 2, 9 })
    search_make_link.search_make_link('chosen')
    vim.wait(3000, function ()
      return buffer.find_buffer_by_view_id('search:chosen') ~= nil
    end, 10)
    local search_buf = buffer.find_buffer_by_view_id('search:chosen')
    vim.api.nvim_set_current_buf(search_buf)
    vim.api.nvim_win_set_cursor(0, { 1, 4 })
    search_make_link.finish()
    -- The search buffer died; we are back in the skgrepo; the link's
    -- label had its inner link reduced.
    assert.is_false(vim.api.nvim_buf_is_valid(search_buf))
    assert.are.equal(skgrepo, vim.api.nvim_get_current_buf())
    local text = table.concat(
      vim.api.nvim_buf_get_lines(skgrepo, 0, -1, false), '\n')
    assert.is_truthy(text:find(
      '[[id:pick-me][chosen with link title]]', 1, true))
  end)

  it('finish errors helpfully with no target', function ()
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_set_current_buf(buf)
    local ok, err = pcall(search_make_link.finish)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find(
      'Not in a link-creation search buffer', 1, true))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('a plain search does not inherit link-creation state', function ()
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('"text search"', 1, true) then
        respond(helpers.framed(
          '((response-type search-results)'
          .. ' (content "* (skg node (gnid r1)) result"))'))
      end
    end)
    search.search('plain')
    vim.wait(3000, function ()
      return buffer.find_buffer_by_view_id('search:plain') ~= nil
    end, 10)
    local buf = buffer.find_buffer_by_view_id('search:plain')
    assert.is_nil(vim.b[buf].skg_link_target_buf)
  end)
end)
