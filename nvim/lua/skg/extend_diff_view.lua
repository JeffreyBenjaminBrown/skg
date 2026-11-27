-- PURPOSE: <localleader>ru (':SkgDiffViewExtend', 'diffView_extend')
-- extends the current buffer of the diff view to the changes it does
-- not make editable ('docs/diff-view.org', "Extending the diff
-- view"). A save never makes an occurrence editable or appends a root
-- on its own; this command asks the server to, refusing while the
-- buffer has unsaved edits. The answer carries the processed summary,
-- as a save's does ('handler'), and a rerender stream follows it,
-- carrying the rerendered buffer (skg.rerender_all_views). Opening
-- the diff view is skg.diff_view's. The Lua port of
-- elisp/skg-request-extend-diff-view.el.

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

return M
