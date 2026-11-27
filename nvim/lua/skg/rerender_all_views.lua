-- PURPOSE: Redraw the open views from the server.
-- ':SkgRerenderAllViews' ('request_rerender_all_views') rerenders
-- every view that holds no unsaved edits, naming those it skips.
-- The same rerender stream (rerender-lock -> rerender-view* ->
-- rerender-done) follows every request sent through
-- 'send_streaming_request': switching the skgrepo restriction,
-- cycling a perspective, a receipt, stage-and-commit, extending the
-- diff view, deleting references to an absent node.
-- 'request_rerender_views' releases a save's withheld rerender;
-- 'request_rerender_views_excluding' serves skg.repo_files_reloaded.
-- Redrawing each view is skg.redraw_whole_view's
-- ('apply_streamed_view_update'). The Lua port of
-- elisp/skg-request-rerender-all-views.el.

local client = require('skg.client')
local length_prefix = require('skg.length_prefix')
local lock = require('skg.lock')
local log = require('skg.log')
local messages = require('skg.messages')
local payload = require('skg.payload')
local redraw_whole_view = require('skg.redraw_whole_view')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

M.overPrivateText_retry = nil
M.overPrivateText_challenged = false
M.after_empty_stream = nil

---Ask the server to re-render every open view that holds no unsaved
---edits: lock everything, then drive the streaming protocol. The
---server draws a view from what it last rendered or saved for it,
---which would discard unsaved edits; so each buffer that has them is
---left as it is, and named in a notification.
function M.request_rerender_all_views ()
  local dirty_view_ids, dirty_bufs = M.dirty_view_buffers()
  if #dirty_bufs > 0 then
    local names = {}
    for _, buf in ipairs(dirty_bufs) do
      table.insert(names, vim.api.nvim_buf_get_name(buf)) end
    vim.notify('skg: not rerendered, having unsaved edits: '
               .. table.concat(names, ', '))
  end
  return M.request_rerender_views_excluding('rerender', dirty_view_ids)
end

---The view IDs of the skg view buffers with unsaved edits, and the
---buffers, in the same order.
---@return string[], integer[]
function M.dirty_view_buffers ()
  local dirty_view_ids, dirty_bufs = {}, {}
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    local view_id = vim.api.nvim_buf_is_valid(buf) and vim.b[buf].skg_view_id
    if view_id and vim.bo[buf].modified then
      table.insert(dirty_view_ids, view_id)
      table.insert(dirty_bufs, buf)
    end
  end
  return dirty_view_ids, dirty_bufs
end

---Ask the server to rerender every open view but EXCLUDED_VIEW_IDS.
---LABEL names the stream. APPROVED_PIDS approve the text a privacy
---challenge asked about; a challenge accepted asks again with them.
---@param label string
---@param excluded_view_ids string[]
---@param approved_pids string[]|nil
function M.request_rerender_views_excluding (label, excluded_view_ids,
                                             approved_pids)
  local excluded = { sexpr.symbol('exclude-view-ids') }
  for _, view_id in ipairs(excluded_view_ids) do
    table.insert(excluded, view_id) end
  local request = {
    sexpr.pair(sexpr.symbol('request'), 'rerender all views'),
    excluded }
  if approved_pids and #approved_pids > 0 then
    local approval = { sexpr.symbol('approved-overPrivateText-pids') }
    for _, pid in ipairs(approved_pids) do table.insert(approval, pid) end
    table.insert(request, approval) end
  M.send_streaming_request(label, nil, request, nil, nil,
    function (pids)
      M.request_rerender_views_excluding(label, excluded_view_ids, pids)
    end)
end

---Refresh the clean views after an import, leaving each with unsaved
---edits as it is.
function M.request_rerender_clean_views_after_import ()
  return M.request_rerender_views_excluding('import rerender',
                                            (M.dirty_view_buffers()))
end

---Ask the server to rerender the open views VIEW_IDS, approving the
---text of APPROVED_PIDS. This releases a save's withheld rerender
---('save.confirmations.save_text_release_confirmation_handler'); it writes nothing.
---A challenge accepted asks again with the PIDs it lists.
---@param view_ids string[]
---@param approved_pids string[]
function M.request_rerender_views (view_ids, approved_pids)
  local named = { sexpr.symbol('view-ids') }
  for _, view_id in ipairs(view_ids) do table.insert(named, view_id) end
  local approval = { sexpr.symbol('approved-overPrivateText-pids') }
  for _, pid in ipairs(approved_pids) do table.insert(approval, pid) end
  M.send_streaming_request('rerender', nil,
    { sexpr.pair(sexpr.symbol('request'), 'rerender views'),
      named, approval },
    nil, nil,
    function (pids) M.request_rerender_views(view_ids, pids) end)
end

---Send REQUEST, a list of sexpr pairs, for a command whose answer a
---rerender stream follows. A request whose printed form holds a
---newline is refused before anything begins: the server reads one
---request per line. First begin the stream (LABEL names it in
---the error when another is in flight), lock every skg buffer,
---register the rerender stream's handlers and, one-shot, HANDLER for
---RESPONSE_TYPE, then reset the receiver. RESPONSE_TYPE and HANDLER
---may be nil, for a command whose only answer is the rerender stream.
---OTHER_HANDLERS, a table from response type to handler, are the
---command's other possible answers, also one-shot.
---OVERPRIVATETEXT_RETRY, a function of the approved PIDs, resends the
---request when the server challenges it over private text; a
---challenge cancels the one-shot handler for RESPONSE_TYPE, which the
---challenged request no longer answers. Each handler is called as
---HANDLER(payload_text, response). If any step after the stream
---begins fails, the handlers registered here are removed, the stream
---ends, the buffers unlock and the error propagates.
---@param label string
---@param response_type string|nil
---@param request table
---@param handler function|nil
---@param other_handlers table<string, function>|nil
---@param overPrivateText_retry function|nil
function M.send_streaming_request (label, response_type, request,
                                   handler, other_handlers,
                                   overPrivateText_retry)
  local request_line = sexpr.to_string(request)
  if request_line:find('\n', 1, true) then
    error(string.format(
      'skg: %s: the request holds a newline, so it was not sent', label), 0)
  end
  lock.begin_stream(label)
  local ok, err = pcall(function ()
    lock.lock_all_skg_buffers()
    M.register_rerender_stream_handlers()
    if response_type then
      state.register_response_handler(response_type, handler, true) end
    for other_type, other_handler in pairs(other_handlers or {}) do
      state.register_response_handler(other_type, other_handler, true) end
    if overPrivateText_retry then
      M.register_rerender_overPrivateText_confirmation(overPrivateText_retry,
                                              response_type) end
    state.lp_reset()
    client.send_string(request_line .. '\n')
  end)
  if not ok then
    local registered_types = { 'rerender-lock', 'rerender-view',
                               'rerender-done',
                               'overPrivateText-telescope-confirmation' }
    if response_type then
      table.insert(registered_types, response_type) end
    for other_type in pairs(other_handlers or {}) do
      table.insert(registered_types, other_type) end
    state.unregister_response_handlers(registered_types)
    lock.end_stream()
    lock.unlock_all_save_locked()
    error(err, 0)
  end
end

---The errors of RESPONSE joined into one line, or nil when it has
---none.
---@param response any
---@return string|nil
function M.response_errors_line (response)
  local errors = payload.string_list(payload.field(response, 'errors'))
  if #errors == 0 then return nil end
  return table.concat(errors, '; ')
end

---Register the alternative privacy challenge for a rerendering request.
---The retry waits for the server's balanced empty unwind to finish.
function M.register_rerender_overPrivateText_confirmation (
    retry, unfired_response_type)
  M.overPrivateText_retry = nil
  M.overPrivateText_challenged = false
  state.register_response_handler('overPrivateText-telescope-confirmation',
    function (_payload_text, response)
      state.unregister_response_handlers(
        { 'overPrivateText-telescope-confirmation', unfired_response_type })
      M.overPrivateText_challenged = true
      length_prefix.when_overPrivateText_approved(response,
        'This rerender includes text selected below home. Include it?',
        function (pids)
          M.overPrivateText_retry = function () retry(pids) end end)
    end, false)
end

---Register the three handlers for streamed rerender responses.
---Shared by every rerender-carrying request.
function M.register_rerender_stream_handlers ()
  state.register_response_handler('rerender-lock',
    function (_payload_text, response)
      M.rerender_lock_handler(response)
    end, true)
  state.register_response_handler('rerender-view',
    function (payload_text, response)
      redraw_whole_view.apply_streamed_view_update(
        payload_text, response, 'rerender', 'rerender-view')
    end, false) -- non-one-shot: fires for each streamed view
  state.register_response_handler('rerender-done',
    function (_payload_text, response)
      M.rerender_done_handler(response)
    end, true)
end

---Handle a rerender stream's lock message: unlock the buffers not in
---its view ID list.
function M.rerender_lock_handler (response)
  if not M.overPrivateText_challenged then
    state.unregister_response_handlers(
      { 'overPrivateText-telescope-confirmation' })
  end
  local ok, err = pcall(function ()
    local lock_views = payload.field(response, 'lock-views')
    if lock_views ~= nil then
      lock.unlock_buffers_not_in_view_id_list(
        payload.string_list(lock_views)) end
  end)
  if not ok then
    lock.unlock_all_save_locked()
    log.log('error', 'rerender',
            'rerender-lock handler error: %s', tostring(err))
    length_prefix.tell_answer_not_applied(
      'rerender-lock', err,
      'every view was unlocked before the rerender redrew it')
  end
end

---Handle a rerender stream's done message: end the stream, show its
---errors and warnings, and start an approved overPrivateText retry or
---a confirmation waiting for the empty stream to end.
function M.rerender_done_handler (response)
  state.unregister_response_handlers({ 'rerender-view' })
  lock.end_stream()
  lock.unlock_all_save_locked() -- safety net
  local ok, err = pcall(function ()
    local errors =
      payload.string_list(payload.field(response, 'errors'))
    local warnings =
      payload.string_list(payload.field(response, 'warnings'))
    if #errors > 0 or #warnings > 0 then
      local headline
      if #errors > 0 and #warnings > 0 then
        headline = 'Rerender completed with errors and warnings'
      elseif #errors > 0 then
        headline = 'Rerender completed with errors'
      else
        headline = 'Rerender completed with warnings' end
      messages.big_nonfatal_message(
        'skg://skg rerender messages', headline,
        messages.errors_and_warnings_to_org_string(
          errors, warnings))
    end
  end)
  if not ok then
    vim.notify('skg: rerender-done handler error: '
               .. length_prefix.error_text(err))
  end
  local retry = M.overPrivateText_challenged and M.overPrivateText_retry or nil
  M.overPrivateText_retry = nil
  M.overPrivateText_challenged = false
  if retry then vim.schedule(retry) end
  local after_empty = M.after_empty_stream
  M.after_empty_stream = nil
  if after_empty then vim.schedule(after_empty) end
end

return M
