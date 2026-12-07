-- PURPOSE: <localleader>de (':SkgDiffViewExtend', 'diffView_extend')
-- extends the current buffer of the diff view to the changes it does
-- not make editable ('docs/diff-view.org', "Extending the diff
-- view"). A save never makes an occurrence editable or appends a root
-- on its own; this command asks the server to, refusing while the
-- buffer has unsaved edits. The answer carries the processed summary,
-- as a save's does ('handler'), and a rerender stream follows it,
-- carrying the rerendered buffer (skg.rerender_all_views). Opening
-- the diff view is skg.diff_view's. The Lua port of
-- elisp/skg-request-extend-diff-view.el.
--
-- <localleader>vd (':SkgDiffViewTransformView', 'diffView_transform_view')
-- makes the current view, whatever its roots, a buffer of the diff view
-- ('docs/diff-view.org', "A view transformed into the diff view"): the
-- server rerenders it so, and does so at every rerender until it is
-- closed. It keeps its roots, and shows the changes of the nodes it
-- draws. Its handler ('transform_handler') names the buffer's kind
-- ('vim.b.skg_diffView_buffer_kind'), which its saves then send.

local processed = require('skg.processed')
local rerender = require('skg.rerender_all_views')
local sexpr = require('skg.sexpr.parse')

local M = {}

function M.diffView_extend ()
  local view_id = vim.b.skg_view_id
  if not view_id then error('Not in a skg view', 0) end
  if vim.bo.modified then error('Save the buffer first.', 0) end
  rerender.send_streaming_request('extend diff view',
    'extend-diff-view',
    { sexpr.pair(sexpr.symbol('request'), 'extend diff view'),
      sexpr.pair(sexpr.symbol('view-id'), view_id) },
    require('skg.length_prefix').handler_telling_its_error('extend-diff-view',
      function (_payload_text, response) M.handler(response) end))
end

---Show the processed summary in RESPONSE, or its errors.
---@param response any
function M.handler (response)
  local errors_line = rerender.response_errors_line(response)
  if errors_line then
    vim.notify(errors_line)
    return end
  local summary = processed.processed_summary_from_response(response)
  if summary then
    vim.notify(processed.processed_summary_message(summary)) end
end

---The 'vim.b.skg_diffView_buffer_kind' of a view diffView_transform_view
---made a buffer of the diff view.
M.transformed_view_buffer_kind = 'transformed view'

---Make the current view a buffer of the diff view: it keeps its roots,
---and shows the changes since the last commits of the nodes it draws.
---Refuses while the buffer has unsaved changes, and in a buffer of the
---diff view.
function M.diffView_transform_view ()
  local view_id = vim.b.skg_view_id
  if not view_id then error('Not in a skg view', 0) end
  if vim.b.skg_diffView_buffer_kind then
    error('This buffer is already in the diff view', 0) end
  if vim.bo.modified then error('Save the buffer first.', 0) end
  local buf = vim.api.nvim_get_current_buf()
  rerender.send_streaming_request('transform view to diff view',
    'transform-view-to-diff-view',
    { sexpr.pair(sexpr.symbol('request'), 'transform view to diff view'),
      sexpr.pair(sexpr.symbol('view-id'), view_id) },
    require('skg.length_prefix').handler_telling_its_error(
      'transform-view-to-diff-view',
      function (_payload_text, response) M.transform_handler(buf, response) end))
end

---Show the errors in RESPONSE, or else mark BUF a transformed view of
---the diff view and show the processed summary.
---@param buf integer
---@param response any
function M.transform_handler (buf, response)
  local errors_line = rerender.response_errors_line(response)
  if errors_line then
    vim.notify(errors_line)
    return end
  if vim.api.nvim_buf_is_valid(buf) then
    vim.b[buf].skg_diffView_buffer_kind = M.transformed_view_buffer_kind end
  local summary = processed.processed_summary_from_response(response)
  if summary then
    vim.notify(processed.processed_summary_message(summary)) end
end

return M
