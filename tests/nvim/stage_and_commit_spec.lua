-- Client coverage for the stage-and-commit command.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local lock = require('skg.lock')
local stage_and_commit = require('skg.stage_and_commit')

local NEEDS_CONFIRMATION =
  '((response-type stage-and-commit) (needs-confirmation . t)'
  .. ' (processed-summary (processed 1) (changed 3) (foreign 0) (order-only 0) (waiting 0) (notEditable 0))'
  .. ' (errors ()) (warnings ()))'

describe('skg stage and commit', function ()
  local server
  local original_input, original_notify

  local function delete_commit_message_buffer ()
    local buf = stage_and_commit.commit_message_buffer()
    if buf then vim.api.nvim_buf_delete(buf, { force = true }) end
  end

  ---Open the commit-message buffer by OPENER (stage_and_commit by
  ---default), write TEXT in it, and send it (<localleader>cc).
  local function write_and_send (text, opener)
    (opener or stage_and_commit.stage_and_commit)()
    local buf = stage_and_commit.commit_message_buffer()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, vim.split(text, '\n'))
    vim.api.nvim_buf_call(buf, stage_and_commit.commit_message_send)
    return buf
  end

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    helpers.reset_client_state()
    lock.end_stream()
    original_input, original_notify = vim.fn.input, vim.notify
    delete_commit_message_buffer()
  end)

  after_each(function ()
    vim.fn.input, vim.notify = original_input, original_notify
    if server then server.close() server = nil end
    delete_commit_message_buffer()
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  ---Answer the first request with NEEDS_CONFIRMATION, the second with
  ---commits and a rerendered, now empty, view.
  local function serve (requests)
    return helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      if #requests == 1 then
        respond(helpers.framed(NEEDS_CONFIRMATION))
        respond(helpers.framed('((response-type rerender-lock) (lock-views ()))'))
      else
        respond(helpers.framed(
          '((response-type stage-and-commit)'
          .. ' (commits ((public 5f135fea1585) (private bff3a57e0670)))'
          .. ' (errors ()) (warnings ()))'))
        respond(helpers.framed(
          '((response-type rerender-lock) (lock-views ("diff-view: all changes")))'))
        respond(helpers.framed(
          '((response-type rerender-view) (view-id "diff-view: all changes") (content ""))'))
      end
      respond(helpers.framed(
        '((response-type rerender-done) (errors ()) (warnings ()))'))
    end)
  end

  it('resends confirmed on "yes", reports the commits, and empties the view', function ()
    local requests, notices, prompts = {}, {}, {}
    local typed = { 'yes' }
    vim.fn.input = function (prompt)
      table.insert(prompts, prompt)
      return table.remove(typed, 1) end
    vim.notify = function (text) table.insert(notices, text) end
    server = serve(requests)
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://diff-view: all changes',
      'diff-view: all changes')
    write_and_send('one message', stage_and_commit.stage_and_commit_everything)
    vim.wait(3000, function ()
      return #requests == 2 and #notices > 0 and lock.stream_in_progress == nil
    end, 10)
    assert.are.equal(2, #requests, vim.inspect(requests))
    assert.is_truthy(requests[1]:find('(request . "stage and commit")', 1, true))
    assert.is_truthy(requests[1]:find('(message-lines "one message")', 1, true))
    assert.is_falsy(requests[1]:find('confirmed', 1, true))
    assert.is_falsy(requests[1]:find('processed-only', 1, true))
    assert.is_truthy(requests[2]:find('(confirmed . t)', 1, true))
    assert.is_falsy(requests[2]:find('processed-only', 1, true))
    assert.are.equal('1 of 3 changed nodes are processed. Type yes to commit anyway: ',
                     prompts[1])
    assert.is_nil(stage_and_commit.commit_message_buffer())
    assert.is_truthy(vim.tbl_contains(
      notices, 'Committed in public (5f135fe), private (bff3a57).'), vim.inspect(notices))
    assert.are.same({ '' }, vim.api.nvim_buf_get_lines(view, 0, -1, false))
    assert.is_true(vim.bo[view].modifiable)
  end)

  it('sends a message of several lines one string per line', function ()
    local requests = {}
    vim.fn.input = function () return 'n' end
    server = serve(requests)
    write_and_send('summary\n\n  indented\n\n  ')
    vim.wait(3000, function ()
      return #requests == 1 and lock.stream_in_progress == nil end, 10)
    assert.are.equal(1, #requests, vim.inspect(requests))
    assert.is_truthy(requests[1]:find(
      '(message-lines "summary" "" "  indented") (processed-only . t))', 1, true),
      requests[1])
  end)

  it('commits the processed with :SkgStageAndCommit and everything with :SkgStageAndCommitEverything, no key, the buffer remembering which', function ()
    local keymaps = require('skg.keymaps')
    for _, binding in ipairs(keymaps.content_view_bindings) do
      assert.is_nil(binding[2]:match('^StageAndCommit'), binding[1]) end
    for name, fn in pairs({ StageAndCommit = 'stage_and_commit',
                            StageAndCommitEverything = 'stage_and_commit_everything' }) do
      local spec = keymaps.commands[name]
      assert.is_not_nil(spec, name)
      assert.are.equal('skg.stage_and_commit', spec.module, name)
      assert.are.equal(fn, spec.fn, name)
      assert.is_function(stage_and_commit[spec.fn], name)
    end
    local requests = {}
    vim.fn.input = function () return 'n' end
    server = serve(requests)
    stage_and_commit.stage_and_commit_everything()
    local buf = stage_and_commit.commit_message_buffer()
    assert.is_false(vim.b[buf].skg_commit_processed_only)
    write_and_send('kept')
    vim.wait(3000, function ()
      return #requests == 1 and lock.stream_in_progress == nil end, 10)
    assert.is_truthy(requests[1]:find('(processed-only . t)', 1, true), requests[1])
    write_and_send('kept', stage_and_commit.stage_and_commit_everything)
    vim.wait(3000, function ()
      return #requests == 2 and lock.stream_in_progress == nil end, 10)
    assert.are.equal(2, #requests, vim.inspect(requests))
    assert.is_falsy(requests[2]:find('processed-only', 1, true), requests[2])
  end)

  it('does not resend unless the word typed is exactly "yes"', function ()
    local requests = {}
    local typed = { 'y' }
    vim.fn.input = function () return table.remove(typed, 1) end
    server = serve(requests)
    write_and_send('one message', stage_and_commit.stage_and_commit_everything)
    vim.wait(3000, function ()
      return #requests == 1 and lock.stream_in_progress == nil end, 10)
    vim.wait(100, function () return #requests > 1 end, 10)
    assert.are.equal(1, #requests, vim.inspect(requests))
  end)

  for _, case in ipairs({
      { name = 'a decline', answer = function () return 'no' end },
      { name = 'an interrupt',
        answer = function () error('Keyboard interrupt') end } }) do
    it('says "Not committed" on ' .. case.name
       .. ', with the stream done and the message kept', function ()
      local requests, notices = {}, {}
      local not_committed =
        'Not committed; your message is kept in skg://skg commit message.'
      vim.fn.input = case.answer
      vim.notify = function (text) table.insert(notices, text) end
      server = serve(requests)
      write_and_send('summary\n\nbody', stage_and_commit.stage_and_commit_everything)
      vim.wait(3000, function ()
        return vim.tbl_contains(notices, not_committed) end, 10)
      assert.is_true(vim.tbl_contains(notices, not_committed),
                     vim.inspect({ notices = notices, requests = requests }))
      assert.is_nil(lock.stream_in_progress)
      assert.are.equal(1, #requests, vim.inspect(requests))
      stage_and_commit.stage_and_commit()
      assert.are.same({ 'summary', '', 'body' }, vim.api.nvim_buf_get_lines(
        stage_and_commit.commit_message_buffer(), 0, -1, false))
    end)
  end

  it('asks about an answer without a processed summary as about one counting nothing',
     function ()
    local prompts, notices = {}, {}
    vim.fn.input = function (prompt)
      table.insert(prompts, prompt)
      return 'no' end
    vim.notify = function (text) table.insert(notices, text) end
    stage_and_commit.confirm_and_resend('m', require('skg.sexpr.parse').read(
      '((needs-confirmation . t) (errors ()) (warnings ()))'))
    assert.are.same(
      { 'Commit ready. All 0 of 0 changed nodes are processed. Type yes to commit anyway: ' },
      prompts)
    assert.are.same({ 'Not committed.' }, notices)
  end)

  it('keeps the message until it is moot', function ()
    for _, case in ipairs({
        { result = '((commits ((public 5f135fea))) (errors ()) (warnings ()))',
          kept = false, line = 'Committed in public (5f135fe).' },
        { result = '((commits (("public" "5f135fea"))) (committed-nodes 1) (left-nodes 2) (waiting ()) (errors ()) (warnings ()))',
          kept = false,
          line = 'Committed 1 node, in public (5f135fe). 2 changed nodes are left.' },
        { result = '((commits ()) (errors ()) (warnings ()))',
          kept = false, line = 'Nothing has changed, so nothing was committed.' },
        { result = '((commits ()) (committed-nodes 0) (left-nodes 5) (waiting ()) (errors ()) (warnings ()))',
          kept = true,
          line = 'Nothing is processed, so nothing was committed; :SkgStageAndCommitEverything'
            .. ' commits everything. Your message is kept in skg://skg commit message.' },
        { result = '((commits ()) (committed-nodes 0) (left-nodes 2) (waiting (("a" "Plans" names-new "b" "Seeds"))) (errors ()) (warnings ()))',
          kept = true,
          line = "Nothing was committed. 2 changed nodes are left; 1 of them is"
            .. " processed but waits: 'Plans' names 'Seeds', which is new and"
            .. " does not go in. Your message is kept in skg://skg commit message." },
        { result = '((commits ()) (errors ("skgrepo private: no git author is configured")) (warnings ()))',
          kept = true,
          line = 'Nothing was committed. Errors: skgrepo private: no git author'
            .. ' is configured Your message is kept in skg://skg commit message.' },
        { result = '((errors ("A commit message is required.")) (warnings ()))',
          kept = true,
          line = 'Nothing was committed. Errors: A commit message is required.'
            .. ' Your message is kept in skg://skg commit message.' } }) do
      local notices = {}
      vim.notify = function (text) table.insert(notices, text) end
      stage_and_commit.stage_and_commit()
      stage_and_commit.report_result(
        require('skg.sexpr.parse').read(case.result))
      assert.are.equal(case.line, notices[#notices])
      assert.are.equal(case.kept, stage_and_commit.commit_message_buffer() ~= nil)
      delete_commit_message_buffer()
    end
  end)

  it('binds <localleader>cc, and cancels with <localleader>ck, deleting the buffer and sending nothing', function ()
    local requests, notices = {}, {}
    vim.notify = function (text) table.insert(notices, text) end
    server = serve(requests)
    stage_and_commit.stage_and_commit()
    local buf = stage_and_commit.commit_message_buffer()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { 'never sent' })
    local cancel = vim.fn.maparg('<localleader>ck', 'n', false, true)
    assert.are.equal(1, cancel.buffer)
    assert.are.equal(1, vim.fn.maparg('<localleader>cc', 'n', false, true).buffer)
    vim.api.nvim_buf_call(buf, cancel.callback)
    assert.is_nil(stage_and_commit.commit_message_buffer())
    assert.are.equal('Commit canceled; nothing was staged or committed.',
                     notices[#notices])
    vim.wait(100, function () return #requests > 0 end, 10)
    assert.are.equal(0, #requests)
  end)

  it('shows one buffer, in one window, its winbar saying what its keys do', function ()
    -- Emacs's pop-to-buffer reuses a window showing the buffer, and its
    -- header line says what C-c C-c commits.
    vim.cmd('silent only')
    local view = vim.api.nvim_get_current_win()
    stage_and_commit.stage_and_commit()
    local buf = stage_and_commit.commit_message_buffer()
    local window = vim.api.nvim_get_current_win()
    assert.are_not.equal(view, window)
    assert.are.equal(buf, vim.api.nvim_win_get_buf(window))
    assert.are.equal('Commit message: <localleader>cc commits the processed'
                     .. ' nodes, <localleader>ck cancels', vim.wo[window].winbar)
    vim.api.nvim_set_current_win(view)
    stage_and_commit.stage_and_commit_everything()
    assert.are.equal(2, #vim.api.nvim_list_wins())
    assert.are.equal(window, vim.api.nvim_get_current_win())
    assert.are.equal('Commit message: <localleader>cc commits every changed'
                     .. ' node, <localleader>ck cancels', vim.wo[window].winbar)
    -- Another buffer in that window shows no such winbar.
    vim.api.nvim_win_set_buf(window, vim.api.nvim_create_buf(true, true))
    assert.are.equal('', vim.wo[window].winbar)
  end)

  it("sends nothing on ':w', as Emacs's C-x C-s sends nothing", function ()
    local requests = {}
    server = serve(requests)
    stage_and_commit.stage_and_commit()
    local buf = stage_and_commit.commit_message_buffer()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { 'not by :w' })
    local ok = pcall(vim.cmd, 'write')
    assert.is_false(ok)
    vim.wait(100, function () return #requests > 0 end, 10)
    assert.are.equal(0, #requests)
    assert.are.same({ 'not by :w' },
                    vim.api.nvim_buf_get_lines(buf, 0, -1, false))
  end)

  it('sends and cancels by command, refusing outside its buffer', function ()
    local keymaps = require('skg.keymaps')
    for name, fn in pairs({ CommitMessageSend = 'commit_message_send',
                            CommitMessageCancel = 'commit_message_cancel' }) do
      assert.are.equal('skg.stage_and_commit', keymaps.commands[name].module)
      assert.are.equal(fn, keymaps.commands[name].fn)
      local ok, err = pcall(stage_and_commit[fn])
      assert.is_false(ok, name)
      assert.are.equal('Not in the skg commit-message buffer', err, name)
    end
    local requests = {}
    vim.fn.input = function () return 'n' end
    server = serve(requests)
    stage_and_commit.stage_and_commit()
    vim.api.nvim_buf_set_lines(0, 0, -1, false, { 'by command' })
    keymaps.invoke('CommitMessageSend')
    vim.wait(3000, function ()
      return #requests == 1 and lock.stream_in_progress == nil end, 10)
    assert.are.equal(1, #requests, vim.inspect(requests))
    assert.is_truthy(requests[1]:find('(message-lines "by command")', 1, true))
  end)

  it('gives back its window when sent or cancelled, as quit-window does', function ()
    -- A window made for it closes; a window it borrowed shows its
    -- earlier buffer again.
    local requests = {}
    vim.fn.input = function () return 'n' end
    server = serve(requests)
    vim.cmd('silent only')
    local view = vim.api.nvim_get_current_win()
    stage_and_commit.stage_and_commit()
    local buf = stage_and_commit.commit_message_buffer()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { 'sent' })
    stage_and_commit.commit_message_send()
    assert.are.same({ view }, vim.api.nvim_list_wins())
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
    vim.wait(3000, function ()
      return #requests == 1 and lock.stream_in_progress == nil end, 10)
    local earlier = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_set_current_buf(earlier)
    vim.api.nvim_set_current_buf(buf)
    stage_and_commit.commit_message_cancel()
    assert.are.same({ view }, vim.api.nvim_list_wins())
    assert.are.equal(earlier, vim.api.nvim_win_get_buf(view))
    assert.is_nil(stage_and_commit.commit_message_buffer())
  end)

  it('refuses a dirty view and an empty message', function ()
    local view = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://a', 'a-view_id')
    vim.bo[view].modified = true
    local ok, err = pcall(stage_and_commit.stage_and_commit)
    assert.is_false(ok)
    assert.are.equal('Save or revert every skg view before staging and committing', err)
    vim.bo[view].modified = false
    stage_and_commit.stage_and_commit()
    local buf = stage_and_commit.commit_message_buffer()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { '  ', '' })
    ok, err = pcall(stage_and_commit.send_from_buffer, buf)
    assert.is_false(ok)
    assert.are.equal('A commit message is required', err)
    assert.is_truthy(stage_and_commit.commit_message_buffer())
  end)

  it('reports errors with the commits', function ()
    assert.are.equal(
      'Nothing was committed. Errors: skgrepo private: no git author is configured',
      stage_and_commit.result_message(require('skg.sexpr.parse').read(
        '((commits ()) (errors ("skgrepo private: no git author is configured")) (warnings ()))')))
  end)

  it('says what went in, what is left, and what waits and why', function ()
    local read = require('skg.sexpr.parse').read
    assert.are.equal(
      "Committed 2 nodes, in public (9c1e40d), private (41aa07f). 2 changed"
      .. " nodes are left; 1 of them is processed but waits: 'Plans for spring'"
      .. " names 'Seed order', which is new and does not go in.",
      stage_and_commit.result_message(read(
        '((commits (("public" "9c1e40d2") ("private" "41aa07fe"))) (committed-nodes 2)'
        .. ' (left-nodes 2) (waiting (("PID-A" "Plans for spring" names-new "PID-B"'
        .. ' "Seed order"))) (errors ()) (warnings ()))')))
    assert.are.equal(
      "Committed 1 node, in public (9c1e40d). 3 changed nodes are left; 3 of"
      .. " them are processed but wait: 'X' is deleted, but 'Y', which does not"
      .. " go in, still names it; 'M' is part of a merge with 'N', which does"
      .. " not go in; 'P' waits for 'Q' (someday).",
      stage_and_commit.result_message(read(
        '((commits (("public" "9c1e40d2"))) (committed-nodes 1) (left-nodes 3)'
        .. ' (waiting (("x" "X" still-named "y" "Y") ("m" "M" merge "n" "N")'
        .. ' ("p" "P" someday "q" "Q"))) (errors ()) (warnings ()))')))
    assert.are.equal(
      'Committed 3 nodes, in public (9c1e40d). 1 changed node is left.'
      .. ' Errors: skgrepo private: git commit failed',
      stage_and_commit.result_message(read(
        '((commits (("public" "9c1e40d2"))) (committed-nodes 3) (left-nodes 1)'
        .. ' (waiting ()) (errors ("skgrepo private: git commit failed")) (warnings ()))')))
  end)

  it('names each node left because it changed in a way no mark covers', function ()
    local read = require('skg.sexpr.parse').read
    assert.are.equal(
      "Committed 1 node, in public (9c1e40d). 3 changed nodes are left; 1 of"
      .. " them is processed but waits: 'X' is deleted, but 'Y', which does not"
      .. " go in, still names it; 2 of them changed in ways no mark covers,"
      .. " which :SkgStageAndCommitEverything or Git can commit: 'H' (its file changed in a way the diff view does not show (formatting, say));"
      .. " 'T' (its file changed in a way the diff view does not show (formatting, say)).",
      stage_and_commit.result_message(read(
        '((commits (("public" "9c1e40d2"))) (committed-nodes 1) (left-nodes 3)'
        .. ' (waiting (("x" "X" still-named "y" "Y")))'
        .. ' (unmarkable (("h" "H" ("its file changed in a way the diff view does not show (formatting, say)"))'
        .. ' ("t" "T" ("its file changed in a way the diff view does not show (formatting, say)"))))'
        .. ' (errors ()) (warnings ()))')))
    assert.are.equal(
      "Nothing was committed. 1 changed node is left; 1 of them changed in a"
      .. " way no mark covers, which :SkgStageAndCommitEverything or Git can commit: 'S'"
      .. " (its file changed in a way the diff view does not show (formatting, say)).",
      stage_and_commit.result_message(read(
        '((commits ()) (committed-nodes 0) (left-nodes 1) (waiting ())'
        .. ' (unmarkable (("s" "S" ("its file changed in a way the diff view does not show (formatting, say)")))) (errors ()) (warnings ()))')))
  end)

  -- Mirrors test-stage-and-commit-takes-the-message-from-its-buffer.
  it('keeps an unsent message for the next attempt, and keeps a sent one'
     .. ' as written, sending it less its trailing whitespace', function ()
    local requests = {}
    vim.fn.input = function () return 'n' end
    vim.notify = function () end
    server = serve(requests)
    stage_and_commit.stage_and_commit()
    local buf = stage_and_commit.commit_message_buffer()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { 'kept' })
    stage_and_commit.stage_and_commit()
    assert.are.equal(buf, stage_and_commit.commit_message_buffer())
    assert.are.same({ 'kept' }, vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    local text = '  summary\n\nbody  \n\n \n'
    write_and_send(text)
    assert.are.equal(text, table.concat(
      vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n'))
    vim.wait(3000, function ()
      return #requests == 1 and lock.stream_in_progress == nil end, 10)
    assert.are.equal(1, #requests, vim.inspect(requests))
    assert.is_truthy(requests[1]:find(
      '(message-lines "  summary" "" "body") (processed-only . t))', 1, true),
      requests[1])
    assert.are.equal(buf, stage_and_commit.commit_message_buffer())
    assert.are.equal(text, table.concat(
      vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n'))
  end)

  -- Mirrors test-stage-and-commit-keeps-the-message-until-it-is-moot.
  it('deletes the message once something is committed, though errors'
     .. ' came with the commits', function ()
    local notices = {}
    vim.notify = function (text) table.insert(notices, text) end
    stage_and_commit.stage_and_commit()
    stage_and_commit.report_result(require('skg.sexpr.parse').read(
      '((commits ((public 5f135fea)))'
      .. ' (errors ("skgrepo private: no git author is configured")) (warnings ()))'))
    assert.are.equal('Committed in public (5f135fe). Errors: skgrepo private:'
                     .. ' no git author is configured', notices[#notices])
    assert.is_nil(stage_and_commit.commit_message_buffer())
  end)

  -- Mirrors test-stage-and-commit-sends-a-message-of-several-lines-on-one-line.
  it('sends a message of several lines on one line, escaping a backslash'
     .. ' and a quote', function ()
    local client = require('skg.client')
    local sent = {}
    local original_send = client.send_string
    client.send_string = function (text) table.insert(sent, text) end
    local ok, err = pcall(stage_and_commit.send,
                          'summary\n\n  indented \\n "quoted"', true, false)
    client.send_string = original_send
    assert(ok, err)
    assert.are.equal(1, #sent)
    assert.is_truthy(sent[1]:find(
      '(message-lines "summary" "" "  indented \\\\n \\"quoted\\"")', 1, true),
      sent[1])
    assert.are.equal(1, select(2, sent[1]:gsub('\n', '')))
    assert.are.equal('\n', sent[1]:sub(-1))
  end)

  -- Mirrors test-stage-and-commit-result-message.
  it('says nothing has changed when nothing went in and no changed node'
     .. ' is left', function ()
    assert.are.equal(
      'Nothing has changed, so nothing was committed.',
      stage_and_commit.result_message(require('skg.sexpr.parse').read(
        '((commits ()) (committed-nodes 0) (left-nodes 0) (waiting ())'
        .. ' (errors ()) (warnings ()))')))
  end)
end)
