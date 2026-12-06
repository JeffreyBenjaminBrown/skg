-- Mirrors tests/elisp/test-skg-answer-errors-told.el: each handler
-- that catches an error while applying the server's answer logs it,
-- but the log is off by default, so it must also notify the user
-- (length_prefix.tell_answer_not_applied); otherwise a save whose
-- answer could not be applied looks like a save that did nothing.
-- Each case makes the answer unreadable by making the payload
-- accessors throw, which every handler calls first inside its pcall.

local diff_view = require('skg.diff_view')
local length_prefix = require('skg.length_prefix')
local lock = require('skg.lock')
local payload = require('skg.payload')
local rerender_all_views = require('skg.rerender_all_views')
local save = require('skg.save')
local save_confirmations = require('skg.save.confirmations')
local redraw_whole_view = require('skg.redraw_whole_view')
local state = require('skg.state')

local CONFIRMATION_FAILED =
  'the save stopped for a confirmation, which failed, so it may not have saved'

local function failing_accessor ()
  error('skg-gone-after-reload') end

---Run FN with the payload accessors throwing and the save stream's
---cleanup stubbed out; return the notifications it showed.
local function told_by (fn)
  local shown = {}
  local saved = {
    notify = vim.notify,
    field = payload.field,
    field_text = payload.field_text,
    end_stream = lock.end_stream,
    unlock_all_save_locked = lock.unlock_all_save_locked }
  vim.notify = function (message) table.insert(shown, message) end
  payload.field = failing_accessor
  payload.field_text = failing_accessor
  lock.end_stream = function () end
  lock.unlock_all_save_locked = function () end
  local ok, err = pcall(fn)
  vim.notify = saved.notify
  payload.field = saved.field
  payload.field_text = saved.field_text
  lock.end_stream = saved.end_stream
  lock.unlock_all_save_locked = saved.unlock_all_save_locked
  assert(ok, err)
  return shown
end

local function assert_told (shown, answer, consequence)
  local wanted_start = 'skg: ' .. consequence .. ': '
  local wanted_answer =
    "applying the server's " .. answer .. ' answer failed ('
  for _, message in ipairs(shown) do
    if message:sub(1, #wanted_start) == wanted_start
       and message:find(wanted_answer, 1, true)
       and message:find('skg-gone-after-reload', 1, true) then
      return end
  end
  error('no notification for ' .. answer .. ' among: '
        .. vim.inspect(shown))
end

describe('a handler that fails on the server answer says so', function ()
  before_each(function ()
    state.response_handler_map = {}
    state.lp_pending_count = 0
  end)

  it('save-result', function ()
    local buf = vim.api.nvim_create_buf(false, true)
    assert_told(told_by(function ()
                  save.save_result_handler(buf, {}) end),
                'save-result',
                'the server may have saved, but the buffer was not updated')
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('save-lock', function ()
    assert_told(told_by(function () save.broad_save_lock_handler({}) end),
                'save-lock', 'views stay locked until the save ends')
  end)

  it('save-relax-lock', function ()
    assert_told(told_by(function ()
                  save.save_relax_lock_handler('view-id-saved', {}) end),
                'save-relax-lock', 'views stay locked until the save ends')
  end)

  it('collateral-view and rerender-view', function ()
    assert_told(told_by(function ()
                  redraw_whole_view.apply_streamed_view_update(
                    '', {}, 'save', 'collateral-view', true) end),
                'collateral-view',
                'the server may have saved, but a view was not redrawn')
    assert_told(told_by(function ()
                  redraw_whole_view.apply_streamed_view_update(
                    '', {}, 'rerender', 'rerender-view') end),
                'rerender-view', 'a view was not redrawn')
  end)

  it('follow-confirmation', function ()
    assert_told(told_by(function ()
                  save_confirmations.follow_confirmation_handler(0, {}) end),
                'follow-confirmation',
                'nothing was saved, and the follow confirmation was not shown')
  end)

  it('telescope-hoist-confirmation', function ()
    assert_told(told_by(function ()
                  save_confirmations.telescope_hoist_confirmation_handler(0, {}) end),
                'telescope-hoist-confirmation', CONFIRMATION_FAILED)
  end)

  it('delete-from-confirmation', function ()
    assert_told(told_by(function ()
                  save_confirmations.delete_from_confirmation_handler(0, {}) end),
                'delete-from-confirmation', CONFIRMATION_FAILED)
  end)

  it('strandeds-confirmation', function ()
    assert_told(told_by(function ()
                  save_confirmations.strandeds_confirmation_handler(0, {}) end),
                'strandeds-confirmation', CONFIRMATION_FAILED)
  end)

  it('save text-release confirmation', function ()
    -- Mirrors test-skg-save-text-release-confirmation-error-is-told.
    assert_told(told_by(function ()
                  save_confirmations.save_text_release_confirmation_handler({}) end),
                'overPrivateText-telescope-confirmation',
                'the server saved, but the views it withheld were not redrawn')
  end)

  it('rerender-lock', function ()
    assert_told(told_by(function ()
                  rerender_all_views.register_rerender_stream_handlers()
                  state.response_handler_map['rerender-lock'].handler('', {})
                end),
                'rerender-lock',
                'every view was unlocked before the rerender redrew it')
  end)

  it('diff-view', function ()
    local outcome
    assert_told(told_by(function ()
                  outcome = diff_view.handle_diffView_response(
                    {}, 'all changes', 'diff-view-id') end),
                'diff-view', 'the diff view was not shown')
    assert.are.equal('failed', outcome)
  end)

  it('the dispatcher, for an error a handler lets out', function ()
    state.register_response_handler('save-result',
      function () error('skg-gone-after-reload') end, true)
    local shown = {}
    local real_notify = vim.notify
    vim.notify = function (message) table.insert(shown, message) end
    length_prefix.dispatch_by_type('((response-type save-result))')
    vim.notify = real_notify
    assert_told(shown, 'save-result',
                'the server may have acted (saved, say), but the client'
                  .. ' did not finish handling its answer')
    -- The error's own words, without the Lua path 'error ()' adds.
    assert.is_truthy(shown[1]:find('failed (skg-gone-after-reload)', 1, true))
  end)

  -- Mirrors test-skg-dispatch-error-is-told.
  it('the dispatcher, for an answer it cannot read', function ()
    local shown = {}
    local real_notify = vim.notify
    vim.notify = function (message) table.insert(shown, message) end
    length_prefix.dispatch_by_type('(')
    vim.notify = real_notify
    assert.are.equal(1, #shown)
    local wanted = 'skg: the server may have acted (saved, say), but the'
      .. ' client did not finish handling its answer: applying the'
      .. " server's unreadable answer failed ("
    assert.are.equal(wanted, shown[1]:sub(1, #wanted))
  end)
end)

describe('a handler Emacs names says its own error', function ()
  -- As Emacs's handlers of the server's startup warnings, its
  -- unprompted reloads, a commit and an extended diff view do: "skg:
  -- NAME handler error: ERR"; the dispatcher then removes a one-shot.
  before_each(function ()
    state.response_handler_map = {}
    state.unprompted_response_handler_map = {}
    state.lp_pending_count = 0
  end)

  ---Dispatch an answer of RESPONSE_TYPE with the payload accessors
  ---throwing; returns the notifications shown.
  local function told_by_dispatch (response_type)
    return told_by(function ()
      length_prefix.dispatch_by_type(
        '((response-type ' .. response_type .. '))') end)
  end

  ---The handler a streaming request of MODULE_NAME's function
  ---FUNCTION_NAME registers for its answer, called with ARGUMENTS.
  local function streamed_handler (module_name, function_name, ...)
    local captured = nil
    local real_send = rerender_all_views.send_streaming_request
    rerender_all_views.send_streaming_request =
      function (_label, _type, _request, handler) captured = handler end
    pcall(require(module_name)[function_name], ...)
    rerender_all_views.send_streaming_request = real_send
    return captured
  end

  it('server-warnings', function ()
    require('skg.server_warnings').request_server_warnings(
      { write = function () end })
    assert.are.same({ 'skg: server-warnings handler error: skg-gone-after-reload' },
                    told_by_dispatch('server-warnings'))
    assert.is_nil(state.response_handler_map['server-warnings'])
    assert.are.equal(0, state.lp_pending_count)
  end)

  it('repo-files-reloaded', function ()
    require('skg.repo_files_reloaded').register()
    assert.are.same(
      { 'skg: repo-files-reloaded handler error: skg-gone-after-reload' },
      told_by_dispatch('repo-files-reloaded'))
  end)

  it('stage-and-commit', function ()
    local handler = streamed_handler('skg.stage_and_commit', 'send',
                                     'a message')
    assert.are.same(
      { 'skg: stage-and-commit handler error: skg-gone-after-reload' },
      told_by(function () handler('', {}) end))
  end)

  it('extend-diff-view', function ()
    vim.b.skg_view_id = 'a-diff-view'
    local handler = streamed_handler('skg.extend_diff_view',
                                     'diffView_extend')
    vim.b.skg_view_id = nil
    assert.are.same(
      { 'skg: extend-diff-view handler error: skg-gone-after-reload' },
      told_by(function () handler('', {}) end))
  end)
end)
