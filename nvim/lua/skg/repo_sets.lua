-- PURPOSE: List, query, and switch the per-connection skgrepo
-- restriction of display and search. <localleader>vl
-- (':SkgRestrictRepoSet', 'restrict_repo_set') switches it, choosing
-- the most private owned skgrepo to show or whether foreign skgrepos
-- are shown; it refuses while a view has unsaved edits, and the
-- switch rerenders every open view in place.
-- ':SkgListRepoSets' ('list_repo_sets') lists the restrictions the
-- config offers; ':SkgShowSkgrepoRestriction'
-- ('show_skgrepo_restriction') echoes the current one. The chooser
-- is skg.picker's. The Lua port of elisp/skg-request-repo-sets.el.

local buffer = require('skg.buffer')
local client = require('skg.client')
local config = require('skg.config')
local payload = require('skg.payload')
local picker = require('skg.picker')
local rerender = require('skg.rerender_all_views')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---What a handler named NAME says when it fails, as Emacs's handlers
---here say it ("skg-list-repo-sets: ERR"), the dispatcher then seeing
---no error.
---@param name string
---@param handler fun(payload_text: string, response: any)
---@return fun(payload_text: string, response: any)
local function handler_saying_its_error (name, handler)
  return function (payload_text, response)
    local ok, err = pcall(handler, payload_text, response)
    if not ok then
      vim.notify(name .. ': ' .. require('skg.length_prefix').error_text(err))
    end
  end
end

---Ask the server for the skgrepo restriction and its rungs; shows
---each owned repo by its name, the most private one with ' (no
---restriction)' appended, and whether foreign repos are shown.
function M.list_repo_sets ()
  state.register_response_handler('repo-sets',
    handler_saying_its_error('skg-list-repo-sets',
    function (_payload_text, response)
      local sets =
        payload.string_list(payload.field(response, 'sets'))
      vim.notify(string.format(
        '%s; available: %s',
        M.skgrepo_restriction_message(response),
        table.concat(vim.tbl_map(config.skgrepo_restriction_label, sets),
                     ', ')))
    end), true)
  state.lp_reset()
  client.send_request_line('((request . "list repo sets"))\n')
end

---Ask the server for the skgrepo restriction.
function M.show_skgrepo_restriction ()
  state.register_response_handler('skgrepo-restriction',
    handler_saying_its_error('skg-show-skgrepo-restriction',
    function (_payload_text, response)
      vim.notify(M.skgrepo_restriction_message(response))
    end), true)
  state.lp_reset()
  client.send_request_line('((request . "skgrepo restriction"))\n')
end

---What to show for a skgrepo-restriction RESPONSE: a refusal carries
---its words in 'content'; otherwise the response names the skgrepo
---restriction's rung, shown by its label, and says whether foreign
---repos are hidden. With them hidden, no rung is no restriction, so
---the rung is shown by its name alone.
---@return string
function M.skgrepo_restriction_message (response)
  local content = payload.field_text(response, 'content')
  if content then return content end
  local restriction = payload.field_text(response, 'restriction')
  if payload.field_text(response, 'foreign-repos') == 'hidden' then
    return 'Skgrepo restriction: ' .. (restriction or '?')
      .. '; foreign repos hidden' end
  return 'Skgrepo restriction: '
    .. (restriction and config.skgrepo_restriction_label(restriction) or '?')
end

---Set the skgrepo restriction for this connection by CHOICE (prompted
---when absent), after confirmation: a repo name, the most private
---owned repo to show, which keeps foreign repos shown or hidden as
---they were; or an entry of 'picker.foreign_repos_choices', which
---shows or hides the foreign repos and keeps the rung. The prompt
---offers both kinds. The server replies with the confirmation
---followed by the rerender stream. Refuses while any view has unsaved
---edits, which the rerender would replace. The confirmation is a
---'yes_or_no' question, as in Emacs.
---@param choice string|table|nil
function M.restrict_repo_set (choice, approved_pids)
  if #buffer.unsaved_view_buffers(nil) > 0 then
    error('Save or revert every skg view before switching the skgrepo'
          .. ' restriction', 0)
  end
  choice = choice or picker.prompt_for_repo_set({ offer_foreign_repos = true })
  if not choice then return end
  if not approved_pids
     and not picker.yes_or_no('Switch the skgrepo restriction and'
                              .. ' re-render all SKG buffers? ') then
    return end
  local request = {
    sexpr.pair(sexpr.symbol('request'), 'set skgrepo restriction'),
    type(choice) == 'table'
      and sexpr.pair(sexpr.symbol('foreign-repos'), choice.foreign_repos)
      or sexpr.pair(sexpr.symbol('name'), choice) }
  if approved_pids and #approved_pids > 0 then
    local approval = { sexpr.symbol('approved-overPrivateText-pids') }
    for _, pid in ipairs(approved_pids) do table.insert(approval, pid) end
    table.insert(request, approval) end
  rerender.send_streaming_request('rerender', 'skgrepo-restriction',
    request,
    handler_saying_its_error('skg-restrict-repo-set',
    function (_payload_text, response)
      vim.notify(M.skgrepo_restriction_message(response))
    end), nil,
    function (pids) M.restrict_repo_set(choice, pids) end)
end

return M
