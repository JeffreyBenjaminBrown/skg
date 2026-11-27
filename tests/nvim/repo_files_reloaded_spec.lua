-- Coverage for skg.repo_files_reloaded: the message the server sends
-- unprompted when it reloaded files changed on disk. Mirrors
-- tests/elisp/test-skg-repo-files-reloaded.el.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local length_prefix = require('skg.length_prefix')
local lock = require('skg.lock')
local repo_files_reloaded = require('skg.repo_files_reloaded')
local rerender = require('skg.rerender_all_views')
local server_warnings = require('skg.server_warnings')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local function wipe_warnings_buffer ()
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_get_name(buf) == server_warnings.buffer_name then
      pcall(vim.api.nvim_buf_delete, buf, { force = true }) end
  end
end

local function warnings_text ()
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_get_name(buf) == server_warnings.buffer_name then
      return table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
    end
  end
  return nil
end

---A scratch buffer standing for an open view VIEW_ID, with unsaved
---edits iff DIRTY.
local function view_buffer (view_id, dirty)
  local buf = vim.api.nvim_create_buf(true, false)
  vim.b[buf].skg_view_id = view_id
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, { '* a headline' })
  vim.bo[buf].modified = dirty
  return buf
end

describe('skg.repo_files_reloaded', function ()
  local buffers
  local real_notify
  local real_request
  local requested
  local requested_label

  before_each(function ()
    buffers = {}
    requested = nil
    requested_label = nil
    wipe_warnings_buffer()
    lock.end_stream()
    real_notify = vim.notify
    vim.notify = function () end
    real_request = rerender.request_rerender_views_excluding
    rerender.request_rerender_views_excluding =
      function (label, excluded)
        requested_label = label
        requested = excluded end
  end)

  after_each(function ()
    rerender.request_rerender_views_excluding = real_request
    vim.notify = real_notify
    for _, buf in ipairs(buffers) do
      vim.bo[buf].modified = false
      pcall(vim.api.nvim_buf_delete, buf, { force = true }) end
    wipe_warnings_buffer()
    lock.end_stream()
    helpers.reset_client_state()
  end)

  it('is dispatched though no request registered a handler', function ()
    local handled = nil
    local saved = state.unprompted_response_handler_map['repo-files-reloaded']
    state.unprompted_response_handler_map['repo-files-reloaded'] =
      function (payload_text) handled = payload_text end
    state.response_handler_map = {}
    length_prefix.dispatch_by_type(
      '((response-type repo-files-reloaded) (reloaded ()) (warnings ()) (view-ids ()))')
    state.unprompted_response_handler_map['repo-files-reloaded'] = saved
    assert.is_truthy(handled and handled:find('repo-files-reloaded', 1, true))
    assert.are.equal(0, state.lp_pending_count)
  end)

  it('is registered as unprompted', function ()
    repo_files_reloaded.register()
    assert.is_function(
      state.unprompted_response_handler_map['repo-files-reloaded'])
  end)

  it('notifies its counts, without the warnings buffer, when it has no warnings', function ()
    local notified = nil
    vim.notify = function (text) notified = text end
    repo_files_reloaded.handler(sexpr.read(
      '((response-type repo-files-reloaded) '
      .. '(reloaded ((first 2) ("my main" 1))) (warnings ()) '
      .. '(view-ids ()))'))
    assert.are.equal(
      'skg: reloaded 2 files from repo first; reloaded 1 file from repo my main',
      notified)
    assert.is_nil(warnings_text())
  end)

  it('appends counts and warnings to the server-warnings buffer', function ()
    repo_files_reloaded.handler(sexpr.read(
      '((response-type repo-files-reloaded) '
      .. '(reloaded ((first 2))) '
      .. '(warnings ("Node bad-id changed on disk but could not be read.")) '
      .. '(view-ids ()))'))
    assert.are.equal(
      "* Repo changes\n** reloaded 2 files from repo first\n"
      .. '** Node bad-id changed on disk but could not be read.',
      warnings_text())
  end)

  it('rerenders the clean views it names, excluding every other', function ()
    table.insert(buffers, view_buffer('named-clean', false))
    table.insert(buffers, view_buffer('named-dirty', true))
    table.insert(buffers, view_buffer('unnamed', false))
    repo_files_reloaded.rerender_views_changed_on_disk(
      { 'named-clean', 'named-dirty' }, 0)
    table.sort(requested)
    assert.are.same({ 'named-dirty', 'unnamed' }, requested)
    assert.are.equal('repo-change rerender', requested_label)
  end)

  it('asks for nothing when no named view is clean', function ()
    table.insert(buffers, view_buffer('named-dirty', true))
    repo_files_reloaded.rerender_views_changed_on_disk(
      { 'named-dirty', 'not-open' }, 0)
    assert.is_nil(requested)
  end)

  it('waits for a stream in flight', function ()
    table.insert(buffers, view_buffer('named-clean', false))
    local real_defer = vim.defer_fn
    local deferred = nil
    vim.defer_fn = function (fn, ms) deferred = { fn = fn, ms = ms } end
    lock.begin_stream('save')
    repo_files_reloaded.rerender_views_changed_on_disk({ 'named-clean' }, 0)
    vim.defer_fn = real_defer
    assert.is_nil(requested)
    assert.are.equal(repo_files_reloaded.retry_milliseconds, deferred.ms)
    lock.end_stream()
    deferred.fn()
    assert.are.same({}, requested)
  end)

  -- Mirrors test-skg-repo-files-reloaded-real-warnings-go-to-the-warnings-buffer.
  it('shows the server-warnings buffer in a window when a warning came',
     function ()
    repo_files_reloaded.handler(sexpr.read(
      '((response-type repo-files-reloaded) '
      .. '(reloaded ((first 2))) '
      .. '(warnings ("Node bad-id changed on disk but could not be read.")) '
      .. '(view-ids ()))'))
    local shown = nil
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf) == server_warnings.buffer_name then
        shown = buf end
    end
    assert.is_truthy(shown)
    assert.are_not.same({}, vim.fn.win_findbuf(shown))
  end)

  -- Mirrors test-skg-repo-files-reloaded-rerenders-the-clean-views-it-names.
  it('asks, from its handler, for a rerender of all views excluding all'
     .. ' but the clean views it names', function ()
    local client = require('skg.client')
    local sent = {}
    local original_send = client.send_string
    client.send_string = function (text) table.insert(sent, text) end
    rerender.request_rerender_views_excluding = real_request
    table.insert(buffers, view_buffer('named-clean', false))
    table.insert(buffers, view_buffer('named-dirty', true))
    table.insert(buffers, view_buffer('unnamed', false))
    local ok, err = pcall(function ()
      repo_files_reloaded.handler(sexpr.read(
        '((response-type repo-files-reloaded) (reloaded ((mine 1)))'
        .. ' (warnings ()) (view-ids (named-clean named-dirty)))'))
      vim.wait(2000, function () return #sent > 0 end, 10)
    end)
    client.send_string = original_send
    assert(ok, err)
    assert.are.equal(1, #sent)
    assert.is_truthy(sent[1]:find('(request . "rerender all views")', 1, true),
                     sent[1])
    assert.is_truthy(sent[1]:find('(exclude-view-ids ', 1, true), sent[1])
    assert.is_truthy(sent[1]:find('"named-dirty"', 1, true), sent[1])
    assert.is_truthy(sent[1]:find('"unnamed"', 1, true), sent[1])
    assert.is_falsy(sent[1]:find('"named-clean"', 1, true), sent[1])
  end)

  it('gives up after its last try, naming the command that rerenders',
     function ()
    table.insert(buffers, view_buffer('named-clean', false))
    local notified = nil
    vim.notify = function (text) notified = text end
    lock.begin_stream('save')
    repo_files_reloaded.rerender_views_changed_on_disk(
      { 'named-clean' }, repo_files_reloaded.retry_limit)
    lock.end_stream()
    assert.is_nil(requested)
    assert.are.equal('skg: views showing files changed on disk were not'
                     .. ' rerendered; rerender them with :SkgRerenderAllViews',
                     notified)
  end)
end)
