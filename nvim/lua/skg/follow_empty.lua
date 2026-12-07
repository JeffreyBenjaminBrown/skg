-- PURPOSE: 'follow_empty' (':SkgFollowEmpty', '<localleader>mf'): follow the
-- node at the cursor into a new note of yours that has its title and
-- body but contains and hides nothing, so that all of the node's
-- content stands under it in the new note's followed-and-followers folder, to take one
-- child at a time; then open a view of the new note. The server makes
-- the follower in one write and redraws the views that show the node. It
-- first refuses, naming the owned skgrepos and the one the follow
-- operation would suggest; 'handler' asks, as the follow-confirmation
-- prompt does, and 'send' sends again with the choice. Sending the
-- request and receiving the redraws are skg.rerender_all_views's.
-- The Lua port of elisp/skg-request-follow-empty.el.
--
-- DATA USED/ASSUMED: See docs/api-and-formats.org, "Follow empty", and
-- docs/follows.org, "The empty follower".

local metadata = require('skg.metadata')
local payload = require('skg.payload')
local rerender = require('skg.rerender_all_views')
local sexpr = require('skg.sexpr.parse')

local M = {}

---The number of the headline line at or above LINE_NUMBER, or nil.
---@param line_number integer
---@return integer|nil
local function headline_line_at_or_above (line_number)
  for candidate = line_number, 1, -1 do
    if metadata.at_headline_p(candidate) then
      return candidate end
  end
  return nil
end

---The texts of the list under KEY in RESPONSE, or {}.
---@param response any
---@param key string
---@return string[]
local function strings_of (response, key)
  local value = payload.field(response, key)
  local texts = {}
  if sexpr.is_list(value) then
    for _, element in ipairs(value) do
      table.insert(texts, sexpr.atom_text(element)) end end
  return texts
end

---The ID of the nearest node above the headline on LINE, folders
---skipped, or nil: the server suggests its skgrepo for a foreign
---node, as the follow operation does.
---@param line integer
---@return string|nil
function M.context_of (line)
  local above = metadata.parent_line(line)
  while above do
    local id = metadata.node_id(metadata.metadata_sexp_at_line_or_nil(above))
    if id then return id end
    above = metadata.parent_line(above)
  end
  return nil
end

---Ask the server for an empty follower of ID (titled TITLE, for the
---prompt) into the skgrepo INTO, or, when INTO is nil, for the
---choices, CONTEXT being the node above it. The views with unsaved
---edits are not redrawn.
---@param id string
---@param title string
---@param context string|nil
---@param into string|nil
function M.send (id, title, context, into)
  local request = {
    sexpr.pair(sexpr.symbol('request'), 'follow-empty'),
    sexpr.pair(sexpr.symbol('id'), id) }
  if into then
    table.insert(request, sexpr.pair(sexpr.symbol('into'), into)) end
  if context then
    table.insert(request, sexpr.pair(sexpr.symbol('context'), context)) end
  local excluded = { sexpr.symbol('exclude-view-ids') }
  for _, view_id in ipairs(rerender.dirty_view_buffers()) do
    table.insert(excluded, view_id) end
  table.insert(request, excluded)
  rerender.send_streaming_request('follow-empty', 'follow-empty', request,
    function (_payload_text, response)
      M.handler(id, title, context, response) end)
end

---Show what the empty follower RESPONSE says it wrote, and once the
---rerender stream after it is done, open a view of the follower. A
---refusal naming skgrepos asks for one once the empty stream after it
---is done, the suggested one the default, and sends the empty follower of
---ID again with it (TITLE and CONTEXT as before); any other refusal
---is shown.
---@param id string
---@param title string
---@param context string|nil
---@param response any
function M.handler (id, title, context, response)
  local refusal = payload.field_text(response, 'refusal')
  if not refusal then
    vim.notify(table.concat(strings_of(response, 'lines'), '\n'))
    local follow_id = payload.field_text(response, 'follow-id')
    if follow_id then
      rerender.after_empty_stream = function ()
        require('skg.single_root_content_view')
          .request_single_root_content_view_from_id(follow_id)
      end
    end
    return end
  local choices = strings_of(response, 'choose-skgrepo')
  if #choices > 0 then
    local default = payload.field_text(response, 'suggested-skgrepo') or choices[1]
    rerender.after_empty_stream = function ()
      -- The input starts empty, Enter taking the default, cycling
      -- starts from the first choice, and a wrong answer is asked
      -- again, as in Emacs.
      local choice = require('skg.picker').completing_read_with_cycle(
        string.format('Repo for the clone "%s" (default %s): ', title, default),
        choices, { cycle_values = choices, default = default,
                   require_match = true })
      if choice == nil then return end -- aborted
      M.send(id, title, context, choice)
    end
  else
    vim.notify('skg follow-empty: ' .. refusal)
  end
end

---Follow the node of the headline at or above the cursor into a new
---note of yours with its title and body, containing and hiding
---nothing, so that all of the node's content stands under it in the
---new note's followed-and-followers folder; then show the new note. Asks for the
---skgrepo, as the follow confirmation does. Refuses while this buffer
---has unsaved edits, which the redraw would replace; other buffers
---with unsaved edits are left as they are.
function M.follow_empty ()
  local buf = vim.api.nvim_get_current_buf()
  if not vim.b[buf].skg_view_id then error('Not in a skg view', 0) end
  if vim.bo[buf].modified then
    error('Save or revert this buffer first: the empty follower redraws it,'
          .. ' which would lose its unsaved edits', 0) end
  local line = headline_line_at_or_above(metadata.current_line_number())
  local id = line and metadata.node_id(metadata.metadata_sexp_at_line_or_nil(line))
  if not id then error("Point must be on a node's headline", 0) end
  local parts = metadata.split_as_stars_metadata_title(metadata.line_text(line) or '')
  M.send(id, (parts and parts.title) or id, M.context_of(line), nil)
end

return M
