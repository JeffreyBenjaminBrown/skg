-- PURPOSE: ':SkgMarkReplySwathsProcessed' (<localleader>ms,
-- 'mark_reply_swaths_processed') asks for two skgrepos and marks
-- processed, at once, the swath of every reply from the first to the
-- second ('docs/diff-view.org', "Marking reply swaths"): each new note
-- homed in the first that follows a note homed in the second, with
-- the new content homed in the first, recursively, leaving out content
-- homed elsewhere and all beneath it. Then :SkgStageAndCommit
-- commits them. Unlike skg.processed's gestures, it writes no request
-- into a buffer: the server marks them in its store, and rerenders the
-- open buffers of the diff view. The Lua port of
-- elisp/skg-request-mark-reply-swaths.el.

local M = {}

local buffer = require('skg.buffer')
local config = require('skg.config')
local payload = require('skg.payload')
local picker = require('skg.picker')
local processed = require('skg.processed')
local rerender = require('skg.rerender_all_views')
local sexpr = require('skg.sexpr.parse')

---Ask for the two skgrepos, then mark the reply swaths from the first
---to the second processed. Refuses while a view has unsaved edits,
---since the open buffers of the diff view are rerendered. Esc at
---either prompt sends nothing.
function M.mark_reply_swaths_processed ()
  M.require_saved_views()
  local follower = picker.prompt_for_owned_repo('Replies homed in: ')
  if not follower or follower == '' then return end
  local foreign = config.foreign_repos() or {}
  local others = vim.list_extend(vim.deepcopy(foreign), vim.tbl_filter(
    function (name) return not vim.tbl_contains(foreign, name) end,
    config.repo_names() or {}))
  local followee = picker.completing_read_with_cycle(
    'Replies from ' .. follower .. ' to notes homed in: ', others,
    { require_match = true, default = others[1], cycle_values = others })
  if not followee or followee == '' then return end
  M.send(follower, followee)
end

---Refuse while some skg view has unsaved edits: the rerender of the
---buffers of the diff view that follows would discard them.
function M.require_saved_views ()
  if #buffer.unsaved_view_buffers(nil) > 0 then
    error('Save or revert every skg view before marking reply swaths', 0) end
end

---Send the request for FOLLOWER and FOLLOWEE, skgrepo names.
---@param follower string
---@param followee string
function M.send (follower, followee)
  M.require_saved_views()
  rerender.send_streaming_request('mark reply swaths', 'mark-reply-swaths',
    { sexpr.pair(sexpr.symbol('request'), 'mark reply swaths processed'),
      sexpr.pair(sexpr.symbol('follower-skgrepo'), follower),
      sexpr.pair(sexpr.symbol('followee-skgrepo'), followee) },
    require('skg.length_prefix').handler_telling_its_error('mark-reply-swaths',
      function (_payload_text, response)
        vim.notify(M.result_message(response)) end))
end

---The line for RESPONSE, the answer to "mark reply swaths processed":
---its errors, or what it marked, its warnings and the processed
---summary.
---@param response any
---@return string
function M.result_message (response)
  local errors = rerender.response_errors_line(response)
  if errors then return errors end
  local function count (key)
    return tonumber(payload.field_text(response, key) or '') or 0 end
  local function noun (n, one, many) return n == 1 and one or many end
  local warnings =
    payload.string_list(payload.field(response, 'warnings'))
  local replies, nodes, marked = count('replies'), count('nodes'), count('marked')
  return (#warnings > 0 and (table.concat(warnings, ' ') .. ' ') or '')
    .. string.format('%d %s, %d %s in their swaths: %d %s newly marked processed. ',
                     replies, noun(replies, 'reply', 'replies'),
                     nodes, noun(nodes, 'node', 'nodes'),
                     marked, noun(marked, 'change', 'changes'))
    .. processed.processed_summary_message(
         processed.processed_summary_from_response(response))
end

return M
