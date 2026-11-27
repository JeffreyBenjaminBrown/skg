-- Coverage for the rerender stream and its consumers (skgrepo
-- sets), plus the report-shaped requests (investigate unknown node,
-- export). Mirrors
-- tests/elisp/test-skg-investigate-unknown-node.el's wiring cases and
-- test-skg-warning-channel.el's rerender-done
-- channel, end-to-end through the loopback fake server.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local client = require('skg.client')
local investigate_unknown_node = require('skg.investigate_unknown_node')
local length_prefix = require('skg.length_prefix')
local lock = require('skg.lock')
local picker = require('skg.picker')
local rerender = require('skg.rerender_all_views')
local repo_sets = require('skg.repo_sets')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local function wipe_named (name)
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_get_name(buf) == name then
      pcall(vim.api.nvim_buf_delete, buf, { force = true })
    end
  end
end

describe('skg stream consumers', function ()
  local server
  local real_yes_or_no = picker.yes_or_no

  before_each(function ()
    -- The restriction switch's question, answered yes as Emacs's
    -- tests answer 'yes-or-no-p'.
    picker.yes_or_no = function () return true end
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  after_each(function ()
    if server then server.close() server = nil end
    picker.yes_or_no = real_yes_or_no
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
    wipe_named('skg://skg rerender messages')
    wipe_named('skg://skg unknown node')
  end)

  it('sends a streaming request after the prologue', function ()
    -- Mirrors test-skg-send-streaming-request-sends-after-the-prologue.
    local calls = {}
    local stubs = {
      { lock, 'begin_stream', function (label)
          table.insert(calls, 'begin_stream ' .. label) end },
      { lock, 'lock_all_skg_buffers', function ()
          table.insert(calls, 'lock') end },
      { rerender, 'register_rerender_stream_handlers', function ()
          table.insert(calls, 'rerender handlers') end },
      { state, 'register_response_handler',
        function (response_type, _handler, one_shot)
          table.insert(calls, 'handler ' .. response_type
                              .. (one_shot and ' one-shot' or '')) end },
      { state, 'lp_reset', function () table.insert(calls, 'reset') end },
      { client, 'send_string', function (text)
          table.insert(calls, 'send ' .. text) end } }
    local originals = {}
    for i, stub in ipairs(stubs) do
      originals[i] = stub[1][stub[2]]
      stub[1][stub[2]] = stub[3] end
    local ok, err = pcall(rerender.send_streaming_request,
      'the label', 'the-answer',
      { sexpr.pair(sexpr.symbol('request'), 'a request') },
      function () end,
      { ['other-answer'] = function () end })
    for i, stub in ipairs(stubs) do stub[1][stub[2]] = originals[i] end
    assert(ok, err)
    assert.are.same({ 'begin_stream the label',
                      'lock',
                      'rerender handlers',
                      'handler the-answer one-shot',
                      'handler other-answer one-shot',
                      'reset',
                      'send ((request . "a request"))\n' },
                    calls)
  end)

  it('registers an over-private-text retry after the answer handlers',
     function ()
    -- Mirrors the last case of
    -- test-skg-send-streaming-request-sends-after-the-prologue.
    local calls = {}
    local stubs = {
      { lock, 'begin_stream', function () end },
      { lock, 'lock_all_skg_buffers', function () end },
      { rerender, 'register_rerender_stream_handlers', function () end },
      { state, 'register_response_handler',
        function (response_type) table.insert(calls,
                                              'handler ' .. response_type) end },
      { rerender, 'register_rerender_overPrivateText_confirmation',
        function (_retry, unfired_response_type)
          table.insert(calls, 'confirmation ' .. unfired_response_type) end },
      { state, 'lp_reset', function () table.insert(calls, 'reset') end },
      { client, 'send_string', function () table.insert(calls, 'send') end } }
    local originals = {}
    for i, stub in ipairs(stubs) do
      originals[i] = stub[1][stub[2]]
      stub[1][stub[2]] = stub[3] end
    local ok, err = pcall(rerender.send_streaming_request,
      'the label', 'the-answer',
      { sexpr.pair(sexpr.symbol('request'), 'a request') },
      function () end, nil, function () end)
    for i, stub in ipairs(stubs) do stub[1][stub[2]] = originals[i] end
    assert(ok, err)
    assert.are.same({ 'handler the-answer', 'confirmation the-answer',
                      'reset', 'send' },
                    calls)
  end)

  it('unwinds a streaming request whose send fails', function ()
    -- Mirrors test-skg-send-streaming-request-unwinds-a-failed-send.
    local original_send = client.send_string
    client.send_string = function () error('connection lost') end
    local ok = pcall(rerender.send_streaming_request,
      'the label', 'the-answer',
      { sexpr.pair(sexpr.symbol('request'), 'a request') },
      function () end, { ['other-answer'] = function () end },
      function () end)
    client.send_string = original_send
    assert.is_false(ok)
    assert.are.same({}, state.response_handler_map)
    assert.are.equal(0, state.lp_pending_count)
    assert.is_nil(lock.stream_in_progress)
  end)

  it('refuses a request holding a newline before the stream begins',
     function ()
    -- Mirrors test-skg-send-streaming-request-refuses-a-request-holding-a-newline.
    local sent = {}
    local original_send = client.send_string
    client.send_string = function (text) table.insert(sent, text) end
    local ok, err = pcall(rerender.send_streaming_request,
      'the label', 'the-answer',
      { sexpr.pair(sexpr.symbol('request'), 'a request'),
        sexpr.pair(sexpr.symbol('text'), 'two\nlines') },
      function () end, nil, function () end)
    client.send_string = original_send
    assert.is_false(ok)
    assert.are.equal(
      'skg: the label: the request holds a newline, so it was not sent', err)
    assert.are.same({}, sent)
    assert.is_nil(lock.stream_in_progress)
    assert.are.same({}, state.response_handler_map)
    assert.are.equal(0, state.lp_pending_count)
  end)

  it('says its own error, without the Lua path, when the rerender is'
     .. ' done', function ()
    local messages = require('skg.messages')
    local real_big = messages.big_nonfatal_message
    local real_notify = vim.notify
    local told = nil
    messages.big_nonfatal_message = function () error('boom') end
    vim.notify = function (text) told = text end
    rerender.rerender_done_handler(
      sexpr.read('((response-type rerender-done) (errors ("e")) (warnings ()))'))
    messages.big_nonfatal_message = real_big
    vim.notify = real_notify
    assert.are.equal('skg: rerender-done handler error: boom', told)
  end)

  it('names the stream of a rerender after an import', function ()
    local labels = {}
    local real_send = rerender.send_streaming_request
    rerender.send_streaming_request = function (label)
      table.insert(labels, label) end
    rerender.request_rerender_clean_views_after_import()
    rerender.request_rerender_all_views()
    rerender.send_streaming_request = real_send
    assert.are.same({ 'import rerender', 'rerender' }, labels)
  end)

  it("cancels the repo-set switch's answer on a confirmation and"
     .. ' retries with the approved PIDs', function ()
    -- Mirrors
    -- test-skg-restrict-repo-set-confirmation-cancels-its-answer-and-retries.
    local sent = {}
    local original_send, original_y_or_n =
      client.send_string, picker.y_or_n
    client.send_string = function (text) table.insert(sent, text) end
    picker.y_or_n = function () return true end
    local ok, err = pcall(function ()
      repo_sets.restrict_repo_set('public')
      assert.are.equal(1, #sent)
      assert.is_falsy(sent[1]:find('approved-overPrivateText-pids', 1, true))
      assert.is_truthy(state.response_handler_map['skgrepo-restriction'])
      assert.are.equal(3, state.lp_pending_count) -- lock, done, the answer
      length_prefix.dispatch_by_type(
        '((response-type overPrivateText-telescope-confirmation)'
        .. ' (operation rerender) (pids (p1 p2)) (prompt "Include?"))')
      assert.is_nil(state.response_handler_map['skgrepo-restriction'])
      assert.are.equal(2, state.lp_pending_count)
      length_prefix.dispatch_by_type(
        '((response-type rerender-lock) (lock-views ()))')
      length_prefix.dispatch_by_type(
        '((response-type rerender-done) (errors ()) (warnings ()))')
      vim.wait(2000, function () return #sent == 2 end, 10)
      assert.are.equal(2, #sent)
      assert.are.equal(
        '((request . "set skgrepo restriction") (name . "public")'
        .. ' (approved-overPrivateText-pids "p1" "p2"))\n',
        sent[2])
      assert.is_truthy(state.response_handler_map['skgrepo-restriction'])
    end)
    client.send_string, picker.y_or_n = original_send, original_y_or_n
    assert(ok, err)
  end)

  -- Mirrors test-skg-request-rerender-views-names-the-views-and-retries-a-challenge.
  it('names the views of a released rerender, and retries a challenge'
     .. ' with the PIDs it lists once its empty stream is done', function ()
    local sent = {}
    local original_send, original_y_or_n =
      client.send_string, picker.y_or_n
    client.send_string = function (text) table.insert(sent, text) end
    picker.y_or_n = function () return true end
    local ok, err = pcall(function ()
      rerender.request_rerender_views({ 'saved-view', 'other-view' }, { 'p1' })
      assert.are.same({
        '((request . "rerender views") (view-ids "saved-view" "other-view")'
        .. ' (approved-overPrivateText-pids "p1"))\n' }, sent)
      length_prefix.dispatch_by_type(
        '((response-type overPrivateText-telescope-confirmation)'
        .. ' (operation rerender-views) (pids (p1 p2)) (prompt "Include?"))')
      length_prefix.dispatch_by_type(
        '((response-type rerender-lock) (lock-views ()))')
      length_prefix.dispatch_by_type(
        '((response-type rerender-done) (errors ()) (warnings ()))')
      assert.are.equal(0, state.lp_pending_count)
      assert.is_nil(lock.stream_in_progress)
      assert.are.equal(1, #sent)
      vim.wait(2000, function () return #sent == 2 end, 10)
      assert.are.same({
        '((request . "rerender views") (view-ids "saved-view" "other-view")'
        .. ' (approved-overPrivateText-pids "p1"))\n',
        '((request . "rerender views") (view-ids "saved-view" "other-view")'
        .. ' (approved-overPrivateText-pids "p1" "p2"))\n' }, sent)
    end)
    client.send_string, picker.y_or_n = original_send, original_y_or_n
    assert(ok, err)
  end)

  -- Mirrors test-rerender-done-with-errors-and-warnings-shows-both.
  it('shows an error beside a warning when the rerender is done, and'
     .. ' removes the rerender-view handler', function ()
    local notices, unlocked = {}, false
    local original_notify, original_unlock =
      vim.notify, lock.unlock_all_save_locked
    vim.notify = function (text) table.insert(notices, text) end
    lock.unlock_all_save_locked = function () unlocked = true end
    local ok, err = pcall(function ()
      lock.begin_stream('rerender')
      rerender.register_rerender_stream_handlers()
      assert.is_truthy(state.response_handler_map['rerender-view'])
      state.response_handler_map['rerender-done'].handler('', sexpr.read(
        '((errors ("view failed")) (warnings ("audit warning")))'))
    end)
    vim.notify, lock.unlock_all_save_locked = original_notify, original_unlock
    assert(ok, err)
    assert.is_nil(lock.stream_in_progress)
    assert.is_true(unlocked)
    assert.is_nil(state.response_handler_map['rerender-view'])
    assert.is_true(vim.tbl_contains(
      notices, 'Rerender completed with errors and warnings'), vim.inspect(notices))
    local found = nil
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf)
         == 'skg://skg rerender messages' then found = buf end
    end
    assert.is_truthy(found)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(found, 0, -1, false), '\n')
    assert.is_truthy(text:find('^%* errors\n%*%* view failed'), text)
    assert.is_truthy(text:find('\n%* warnings\n%*%* audit warning'), text)
  end)

  it('sends a foreign choice of the repo-set switch without a name',
     function ()
    -- Mirrors test-skg-restrict-repo-set-sends-a-foreign-choice-without-a-name.
    local sent = {}
    local original_send, original_y_or_n =
      client.send_string, picker.y_or_n
    client.send_string = function (text) table.insert(sent, text) end
    picker.y_or_n = function () return true end
    local ok, err = pcall(function ()
      repo_sets.restrict_repo_set(picker.foreign_repos_choices[2])
      assert.are.equal(
        '((request . "set skgrepo restriction") (foreign-repos . "hidden"))\n',
        sent[1])
    end)
    client.send_string, picker.y_or_n = original_send, original_y_or_n
    assert(ok, err)
  end)

  it('refuses the repo-set switch while a view is unsaved, before it'
     .. ' prompts for a name', function ()
    -- Mirrors test-skg-restrict-repo-set-refuses-while-a-view-is-unsaved.
    local sent, questions, name_prompted = {}, {}, false
    local original_send, original_prompt =
      client.send_string, picker.prompt_for_repo_set
    client.send_string = function (text) table.insert(sent, text) end
    picker.yes_or_no = function (question)
      table.insert(questions, question) return true end
    picker.prompt_for_repo_set = function ()
      name_prompted = true return 'public' end
    local ok, err = pcall(function ()
      local view = buffer.open_org_buffer_from_text(
        '* (skg node (gnid a)) a', 'skg://a', 'a-view_id')
      vim.bo[view].modified = true
      for _, switch in ipairs({
          function () repo_sets.restrict_repo_set('public') end,
          function () repo_sets.restrict_repo_set() end }) do
        local refused, refusal = pcall(switch)
        assert.is_false(refused)
        assert.are.equal(
          'Save or revert every skg view before switching the'
          .. ' skgrepo restriction', refusal)
      end
      assert.is_false(name_prompted)
      assert.are.same({}, questions)
      assert.are.same({}, sent)
      vim.bo[view].modified = false
      repo_sets.restrict_repo_set()
      assert.is_true(name_prompted)
      assert.are.same(
        { 'Switch the skgrepo restriction and re-render all SKG buffers? ' },
        questions)
      assert.are.equal(1, #sent)
      assert.is_truthy(sent[1]:find('set skgrepo restriction', 1, true))
    end)
    client.send_string, picker.prompt_for_repo_set =
      original_send, original_prompt
    assert(ok, err)
  end)

  it('asks nothing more, and sends nothing, after no or Esc at the'
     .. ' repo-set question', function ()
    local sent = {}
    local original_send = client.send_string
    client.send_string = function (text) table.insert(sent, text) end
    for _, answer in ipairs({ false, 'esc' }) do
      picker.yes_or_no = function ()
        if answer == 'esc' then return nil end return answer end
      repo_sets.restrict_repo_set('public')
    end
    client.send_string = original_send
    assert.are.same({}, sent)
  end)

  it("says a repo-set handler's error by the command's name, as Emacs"
     .. ' does', function ()
    local shown, original_notify = nil, vim.notify
    vim.notify = function (text) shown = text end
    local original_message = repo_sets.skgrepo_restriction_message
    repo_sets.skgrepo_restriction_message = function () error('boom') end
    local original_send = client.send_string
    client.send_string = function () end
    local ok, err = pcall(function ()
      repo_sets.show_skgrepo_restriction()
      state.response_handler_map['skgrepo-restriction'].handler('', {})
    end)
    client.send_string = original_send
    repo_sets.skgrepo_restriction_message = original_message
    vim.notify = original_notify
    assert(ok, err)
    assert.are.equal('skg-show-skgrepo-restriction: boom', shown)
  end)

  it("joins a response's errors into one line", function ()
    assert.are.equal('first; second', rerender.response_errors_line(
      sexpr.read('((errors ("first" "second")) (warnings ("w")))')))
    assert.are.equal('only', rerender.response_errors_line(
      sexpr.read('((errors ("only")))')))
    assert.is_nil(rerender.response_errors_line(
      sexpr.read('((errors ()) (warnings ("w")))')))
    assert.is_nil(rerender.response_errors_line(
      sexpr.read('((content "x"))')))
  end)

  it('drives the rerender stream: lock, per-view update, done with'
     .. ' warnings', function ()
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('rerender all views', 1, true) then
        respond(helpers.framed(
          '((response-type rerender-lock)'
          .. ' (lock-views (view_id-a)))'))
        respond(helpers.framed(
          '((response-type rerender-view) (view-id view_id-a)'
          .. ' (content "* (skg node (gnid a)) a rerendered"))'))
        respond(helpers.framed(
          '((response-type rerender-done) (errors ())'
          .. ' (warnings ("stale herald")))'))
      end
    end)
    local a = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://a', 'view_id-a')
    local b = buffer.open_org_buffer_from_text(
      '* (skg node (gnid b)) b', 'skg://b', 'view_id-b')
    rerender.request_rerender_all_views()
    -- Locked immediately; b unlocks on rerender-lock (not listed).
    assert.is_false(vim.bo[a].modifiable)
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    assert.is_true(vim.bo[a].modifiable)
    assert.is_true(vim.bo[b].modifiable)
    assert.are.equal('* (skg node (gnid a)) a rerendered',
      vim.api.nvim_buf_get_lines(a, 0, 1, false)[1])
    -- The warning channel fired (mirrors test-skg-warning-channel).
    local found = nil
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf)
         == 'skg://skg rerender messages' then found = buf end
    end
    assert.is_truthy(found)
    assert.is_truthy(table.concat(
      vim.api.nvim_buf_get_lines(found, 0, -1, false), '\n')
      :find('stale herald', 1, true))
  end)

  it('skips every view with unsaved edits when rerendering all views',
     function ()
    local seen = nil
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('rerender all views', 1, true) then
        seen = line
        respond(helpers.framed(
          '((response-type rerender-lock) (lock-views (view_id-a)))'))
        respond(helpers.framed(
          '((response-type rerender-done) (errors ()) (warnings ()))'))
      end
    end)
    local notices = {}
    local original_notify = vim.notify
    vim.notify = function (message) table.insert(notices, message) end
    local ok, err = pcall(function ()
      buffer.open_org_buffer_from_text(
        '* (skg node (gnid a)) a', 'skg://a', 'view_id-a')
      local b = buffer.open_org_buffer_from_text(
        '* (skg node (gnid b)) b', 'skg://b', 'view_id-b')
      vim.api.nvim_buf_set_lines(b, 0, 1, false, { '* (skg node (gnid b)) b edited' })
      assert.is_true(vim.bo[b].modified)
      rerender.request_rerender_all_views()
      vim.wait(3000, function ()
        return lock.stream_in_progress == nil end, 10)
      assert.is_truthy(seen and seen:find('(exclude-view-ids "view_id-b")', 1, true))
      assert.is_falsy(seen:find('view_id-a', 1, true))
      assert.are.equal('* (skg node (gnid b)) b edited',
        vim.api.nvim_buf_get_lines(b, 0, 1, false)[1])
      assert.is_truthy(table.concat(notices, '\n')
        :find('not rerendered, having unsaved edits: skg://b', 1, true))
    end)
    vim.notify = original_notify
    assert(ok, err)
  end)

  it('switches the repo-set and rides the rerender stream',
     function ()
    local seen = nil
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('set skgrepo restriction', 1, true) then
        seen = line
        respond(helpers.framed(
          '((response-type skgrepo-restriction) (restriction "public"))'))
        respond(helpers.framed(
          '((response-type rerender-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type rerender-done) (errors ())'
          .. ' (warnings ()))'))
      end
    end)
    repo_sets.restrict_repo_set('public')
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil and seen ~= nil end, 10)
    assert.are.equal(
      '((request . "set skgrepo restriction") (name . "public"))',
      seen)
  end)

  it('investigates the unknown headline at point and shows the answer'
     .. ' read-only, with the navigation keymap', function ()
    -- Mirrors test-skg-investigate-unknown-node.el.
    local seen = nil
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('investigate unknown node', 1, true) then
        seen = line
        respond(helpers.framed(
          '((response-type investigate-unknown-node)'
          .. ' (content "* gone-id\\n** never present in the git history'
          .. ' of any skgrepo") (errors ()) (warnings ()))'))
      end
    end)
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid p)) p\n** (skg unknown (gnid gone-id)) ',
      'skg://p', 'view_id-p')
    vim.api.nvim_set_current_buf(view)
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    investigate_unknown_node.investigate_unknown_node()
    vim.wait(3000, function () return seen ~= nil end, 10)
    assert.are.equal(
      '((request . "investigate unknown node") (id . "gone-id"))', seen)
    local answer = nil
    vim.wait(2000, function ()
      for _, buf in ipairs(vim.api.nvim_list_bufs()) do
        if vim.api.nvim_buf_get_name(buf) == 'skg://skg unknown node'
        then answer = buf end
      end
      return answer ~= nil
    end, 10)
    assert.is_truthy(answer)
    assert.are.equal('org', vim.bo[answer].filetype)
    assert.is_false(vim.bo[answer].modifiable)
    assert.is_truthy(table.concat(
      vim.api.nvim_buf_get_lines(answer, 0, -1, false), '\n')
      :find('never present', 1, true))
    local has_goto = false
    for _, map in ipairs(vim.api.nvim_buf_get_keymap(answer, 'n')) do
      if map.desc and map.desc:find('Open a view') then
        has_goto = true end
    end
    assert.is_true(has_goto)
  end)

  it('prompts for the ID away from an unknown headline', function ()
    local seen = nil
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('investigate unknown node', 1, true) then
        seen = line
        respond(helpers.framed(
          '((response-type investigate-unknown-node)'
          .. ' (content "typed-id resolves to node t (typed-id) in main")'
          .. ' (errors ()) (warnings ()))'))
      end
    end)
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid p)) p', 'skg://p', 'view_id-p')
    vim.api.nvim_set_current_buf(view)
    local original_input = vim.fn.input
    local prompted = nil
    vim.fn.input = function (opts) prompted = opts.prompt return 'typed-id' end
    investigate_unknown_node.investigate_unknown_node()
    vim.fn.input = original_input
    assert.are.equal('Investigate ID: ', prompted)
    vim.wait(3000, function () return seen ~= nil end, 10)
    assert.is_truthy(seen:find('(id . "typed-id")', 1, true))
  end)

  it('refuses an empty ID to investigate, and sends nothing after Esc',
     function ()
    local sent = {}
    local original_send, original_input = client.send_string, vim.fn.input
    client.send_string = function (text) table.insert(sent, text) end
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid p)) p', 'skg://p', 'view_id-p')
    vim.api.nvim_set_current_buf(view)
    vim.fn.input = function () return '' end
    local refused, refusal =
      pcall(investigate_unknown_node.investigate_unknown_node)
    vim.fn.input = function (opts) return opts.cancelreturn end
    local ok, err = pcall(investigate_unknown_node.investigate_unknown_node)
    client.send_string, vim.fn.input = original_send, original_input
    assert.is_false(refused)
    assert.are.equal('No ID to investigate', refusal)
    assert(ok, err)
    assert.are.same({}, sent)
  end)

  it("the investigate and export handlers say their own errors, as"
     .. " Emacs's do", function ()
    local messages = require('skg.messages')
    local export_org = require('skg.export_org')
    local shown = {}
    local original_notify, original_big, original_send =
      vim.notify, messages.big_nonfatal_message, client.send_string
    vim.notify = function (text) table.insert(shown, text) end
    messages.big_nonfatal_message = function () error('boom') end
    client.send_string = function () end
    local ok, err = pcall(function ()
      investigate_unknown_node.investigate_unknown_node('x')
      state.response_handler_map['investigate-unknown-node'].handler('', {})
      export_org.export_some_to_org('public', 'out')
      state.response_handler_map['export-to-org'].handler('', {})
    end)
    vim.notify, messages.big_nonfatal_message, client.send_string =
      original_notify, original_big, original_send
    assert(ok, err)
    assert.is_true(vim.tbl_contains(shown,
      'skg: investigate-unknown-node handler error: boom'))
    assert.is_true(vim.tbl_contains(shown,
      'skg: export-to-org handler error: boom'))
  end)

  it('export sends nothing after Esc at the folder prompt, and takes'
     .. ' org-exports for an empty answer', function ()
    local export_org = require('skg.export_org')
    local sent = {}
    local original_send, original_input = client.send_string, vim.fn.input
    client.send_string = function (text) table.insert(sent, text) end
    vim.fn.input = function (opts) return opts.cancelreturn end
    export_org.export_some_to_org('public')
    vim.fn.input = function () return '' end
    export_org.export_some_to_org('public')
    client.send_string, vim.fn.input = original_send, original_input
    assert.are.equal(1, #sent)
    assert.is_truthy(sent[1]:find('(output-dir . "org-exports")', 1, true))
  end)
end)
