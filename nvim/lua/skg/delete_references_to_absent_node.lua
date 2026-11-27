-- PURPOSE: <localleader>da (':SkgDeleteReferencesToAbsentNode',
-- 'delete_references_to_absent_node') removes the owned references to
-- the unknown viewnode at point: the explicit cleanup of one
-- unknown's raw relationship ID. It refuses while a view has unsaved
-- edits. The server first answers with a preview, shown in
-- M.warning_buffer_name; on "Yes" the request is resent with that
-- preview approved, and the report goes to M.report_buffer_name. Each
-- answer is followed by a rerender stream
-- (skg.rerender_all_views). Learning what the unknown node was is
-- skg.investigate_unknown_node's. The Lua port of
-- elisp/skg-request-delete-references-to-absent-node.el.

local buffer = require('skg.buffer')
local messages = require('skg.messages')
local metadata = require('skg.metadata')
local payload = require('skg.payload')
local rerender = require('skg.rerender_all_views')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---The buffer that shows the server's preview, refilled each time.
M.warning_buffer_name = 'skg://skg absent-reference warning'

---The buffer that shows the server's report of the cleanup.
M.report_buffer_name = 'skg://skg absent-reference cleanup'

---Show the preview CONTENT in M.warning_buffer_name, read-only, in a
---window that 'messages.display_buffer' finds, and select that window,
---as Emacs's 'pop-to-buffer' does.
---@param content string
local function show_preview (content)
  local buf = messages.scratch_org_buffer(M.warning_buffer_name, content)
  vim.bo[buf].modifiable = false
  local window = messages.display_buffer(buf)
  vim.api.nvim_set_current_win(window)
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
end

local function send (gnid, approved_preview)
  local request = { sexpr.pair(sexpr.symbol('request'), 'delete references to absent node'),
                    sexpr.pair(sexpr.symbol('id'), gnid) }
  if approved_preview then
    table.insert(request, sexpr.pair(sexpr.symbol('approved-preview'), approved_preview)) end
  rerender.send_streaming_request('delete absent references',
    'delete-references-confirmation', request,
    function (_text, response)
      state.unregister_response_handlers(
        { 'delete-references-result', 'error' })
      local content = messages.with_neovim_bindings(
        payload.field_text(response, 'content') or '')
      local approval = payload.field_text(response, 'approved-preview') or ''
      show_preview(content)
      if vim.fn.confirm('Remove the structured references?', '&Yes\n&No', 2) == 1 then
        rerender.after_empty_stream = function () send(gnid, approval) end end
    end,
    { ['delete-references-result'] = function (_text, response)
        state.unregister_response_handlers({ 'error' })
        messages.big_nonfatal_message(M.report_buffer_name,
          'Absent-reference cleanup complete',
          messages.with_neovim_bindings(
            payload.field_text(response, 'content') or ''))
      end,
      ['error'] = function (_text, response)
        -- The dispatcher removes `error' itself.  Remove only terminal
        -- alternatives that can no longer arrive.
        state.unregister_response_handlers({ 'delete-references-confirmation',
                                           'delete-references-result' })
        vim.notify('skg absent-reference cleanup: ' ..
                   (payload.field_text(response, 'content') or 'server error'))
      end })
end

function M.delete_references_to_absent_node ()
  local gnid = metadata.unknown_node_id_at_point()
  if not gnid then error('Point must be on an unknown viewnode') end
  if #buffer.unsaved_view_buffers(nil) > 0 then
    error('Save or revert every skg view before global reference cleanup') end
  send(gnid, nil)
end

return M
