-- Client coverage for the mark-reply-swaths command, as
-- tests/elisp/test-skg-mark-reply-swaths.el covers Emacs's.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local lock = require('skg.lock')
local mark_reply_swaths = require('skg.mark_reply_swaths')
local sexpr = require('skg.sexpr.parse')

describe('skg mark reply swaths', function ()
  local server, original_notify

  before_each(function ()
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

  it('sends both skgrepos and says what it marked', function ()
    local requests, notices = {}, {}
    vim.notify = function (text) table.insert(notices, text) end
    server = helpers.connect_to_fake_server(function (line, respond)
      table.insert(requests, line)
      respond(helpers.framed(
        '((response-type mark-reply-swaths) (replies 2) (nodes 5) (marked 9)'
        .. ' (processed-summary (processed 5) (changed 7) (foreign 0) (order-only 0) (waiting 0) (notEditable 0))'
        .. ' (errors ()) (warnings ()))'))
      respond(helpers.framed('((response-type rerender-lock) (lock-views ()))'))
      respond(helpers.framed(
        '((response-type rerender-done) (errors ()) (warnings ()))'))
    end)
    mark_reply_swaths.send('public', 'theirs')
    vim.wait(3000, function ()
      return #notices > 0 and lock.stream_in_progress == nil end, 10)
    assert.are.same(
      { '((request . "mark reply swaths processed") (follower-skgrepo . "public") (followee-skgrepo . "theirs"))' },
      requests)
    assert.are.same(
      { '2 replies, 5 nodes in their swaths: 9 changes newly marked processed. 5 of 7 changed nodes are processed' },
      notices)
  end)

  it('words a refusal, and a warning before the counts', function ()
    assert.are.equal('No skgrepo is named nowhere.',
      mark_reply_swaths.result_message(sexpr.read(
        '((errors ("No skgrepo is named nowhere.")) (warnings ()))')))
    assert.are.equal(
      'No new note homed in public follows a note homed in theirs.'
      .. ' 0 replies, 0 nodes in their swaths: 0 changes newly marked processed.'
      .. ' Commit ready. All 1 of 1 changed nodes are processed.',
      mark_reply_swaths.result_message(sexpr.read(
        '((replies 0) (nodes 0) (marked 0)'
        .. ' (processed-summary (processed 1) (changed 1) (foreign 0) (order-only 0) (waiting 0) (notEditable 0))'
        .. ' (errors ()) (warnings ("No new note homed in public follows a note homed in theirs.")))')))
  end)

  it('refuses while a view has unsaved edits, sending nothing', function ()
    local buf = require('skg.buffer').open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://content-view:a', 'content-view:a')
    vim.bo[buf].modified = true
    local ok, err = pcall(mark_reply_swaths.send, 'public', 'theirs')
    assert.is_false(ok)
    assert.are.equal('Save or revert every skg view before marking reply swaths', err)
  end)
end)
