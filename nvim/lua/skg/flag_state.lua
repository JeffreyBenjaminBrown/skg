-- PURPOSE: Stage whether the node at point may match text searches,
-- its user-mutable noSearchMatching flag. <localleader>sx
-- (':SkgRequestFlagSearchMatching', 'request_flag_search_matching') asks the
-- server for the flag's value (a "flag state" request), offers
-- "search matching" or "no search matching", and writes the choice
-- as the headline's edit request, replacing a pending relRepo request
-- there. <localleader>sX ('request_flag_search_matching_recursive') does
-- the same to the occurrences below it reached through ones that
-- claim membership of their viewparents, skipping one that is
-- foreign, write-protected, unsaved or holds an edit request. The
-- flag changes at the next save (skg.save). The Lua port of
-- elisp/skg-request-flag-state.el.

local client = require('skg.client')
local config = require('skg.config')
local metadata = require('skg.metadata')
local payload = require('skg.payload')
local picker = require('skg.picker')
local relRepo_info = require('skg.relRepo_info')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}
local choices = { 'search matching', 'no search matching' }
local request_namespace = vim.api.nvim_create_namespace('skg-flag-request')

local function flag_eligible_root_id (line)
  local meta = metadata.metadata_sexp_at_line_or_nil(line)
  if not metadata.occurrence_sexp_p(meta) then
    error('Search matching can be set only on an occurrence', 0) end
  if metadata.node_write_protected_p(meta) then
    error('Cannot set search matching on a write-protected node', 0) end
  if metadata.node_edit_request_p(meta) then
    error('This node already has an editRequest', 0) end
  local gnid = metadata.node_id(meta)
  if not gnid then error('Save the node first; it has no graph ID', 0) end
  return gnid
end

---Make the flag request the edit request of the headline at LINE. It
---replaces a pending relRepo request there, as the delete and merge
---commands do.
---@param line integer
---@param desired boolean
---@return boolean did it replace a pending relRepo request?
local function stamp_search_matching_request (line, desired)
  local replaced_relRepo_request =
    relRepo_info.relRepo_requested_value(line) ~= nil
  metadata.write_edit_request_at_line(line, {
    sexpr.symbol('flag'), sexpr.symbol('noSearchMatching'),
    sexpr.symbol(desired and 'true' or 'false') }, 'node')
  return replaced_relRepo_request
end

---The part of the flag command's message that says it replaced COUNT
---pending relRepo requests: empty when COUNT is zero. Mirrors
---skg--flag-replaced-relRepo-requests-phrase.
---@param count integer
---@return string
local function flag_replaced_relRepo_requests_phrase (count)
  if count == 0 then return '' end
  if count == 1 then return '; replaced a pending relRepo request' end
  return string.format('; replaced %d pending relRepo requests', count)
end

local function flag_recursive_targets (root_line)
  local result = { root_line }
  local root_level = metadata.outline_level(root_line)
  local line = metadata.next_headline_line(root_line)
  while line and (metadata.outline_level(line) or 0) > root_level do
    local meta = metadata.metadata_sexp_at_line_or_nil(line)
    if metadata.occurrence_sexp_p(meta)
       and metadata.claims_membership_p(meta) then
      table.insert(result, line)
      line = metadata.next_headline_line(line)
    else
      line = metadata.next_headline_after_subtree(line)
    end
  end
  return result
end

local function apply (root_line, desired, recursive)
  if not recursive then
    local replaced = stamp_search_matching_request(root_line, desired)
    vim.notify(string.format('Search matching staged for 1 node%s. Save to apply.',
      flag_replaced_relRepo_requests_phrase(replaced and 1 or 0)))
    return
  end
  local owned = {}
  for _, name in ipairs(config.owned_repos() or {}) do owned[name] = true end
  local seen, skipped, changed, replaced = {}, {}, 0, 0
  for _, line in ipairs(flag_recursive_targets(root_line)) do
    local meta = metadata.metadata_sexp_at_line_or_nil(line)
    local gnid = metadata.node_id(meta)
    local reason
    if not gnid then reason = 'no saved ID'
    elseif seen[gnid] then reason = 'duplicate occurrence'
    elseif metadata.node_write_protected_p(meta) then reason = 'write-protected'
    elseif metadata.node_edit_request_p(meta) then reason = 'already has an editRequest'
    elseif not owned[metadata.node_repo(meta)] then reason = 'foreign repo' end
    if reason == 'duplicate occurrence' then
      -- A PID already stamped is intentionally silent.
    elseif reason then
      table.insert(skipped, string.format('%s (%s)', gnid or 'no-id', reason))
    else
      seen[gnid] = true
      if stamp_search_matching_request(line, desired) then
        replaced = replaced + 1 end
      changed = changed + 1
    end
  end
  vim.notify(string.format(
    'Search matching staged for %d node%s%s; skipped: %s. Save to apply.',
    changed, changed == 1 and '' or 's',
    flag_replaced_relRepo_requests_phrase(replaced),
    #skipped > 0 and table.concat(skipped, ', ') or 'none'))
end

local function request (recursive)
  if not metadata.at_headline_p() then error('Not on a headline', 0) end
  local buf = vim.api.nvim_get_current_buf()
  local line = metadata.current_line_number()
  local expected_gnid = flag_eligible_root_id(line)
  local mark = metadata.set_headline_extmark(buf, request_namespace, line)
  state.register_response_handler('flag-state',
    function (_payload_text, response)
      require('skg.keymaps').call_showing_refusal(function ()
        M.request_flag_search_matching_from_state(
          buf, mark, expected_gnid, recursive, response) end)
    end, true)
  client.send_request_line(string.format(
    '((request . "flag state") (id . %q) (flag . "noSearchMatching"))\n',
    expected_gnid))
end

---Handle RESPONSE, the parsed flag-state answer, for the request made
---at the headline MARK (an extmark) holds in BUF: refuse, as Emacs
---does, when the buffer or the headline is gone, the server answered
---an error, the headline now holds another node, the node is foreign,
---or it no longer takes the flag; else prompt, and stage the choice.
---Mirrors skg--set-flag-search-matching-from-state.
---@param buf integer
---@param mark integer
---@param expected_gnid string
---@param recursive boolean
---@param response any
function M.request_flag_search_matching_from_state (buf, mark, expected_gnid,
                                                recursive, response)
  if not vim.api.nvim_buf_is_valid(buf) then
    error('skg: buffer vanished before the search-matching prompt', 0) end
  local position = vim.api.nvim_buf_get_extmark_by_id(
    buf, request_namespace, mark, {})
  pcall(vim.api.nvim_buf_del_extmark, buf, request_namespace, mark)
  if #position == 0 then
    error('skg: headline vanished before the search-matching prompt', 0) end
  local err = payload.field_text(response, 'error')
  local canonical_gnid = payload.field_text(response, 'id')
  local value = payload.field_text(response, 'value')
  local owned = payload.field_text(response, 'owned')
  metadata.call_in_buffer(buf, function ()
    local current_line = position[1] + 1
    local current_meta = metadata.metadata_sexp_at_line_or_nil(current_line)
    local current_gnid = current_meta and metadata.node_id(current_meta)
    if err then error('flag state: ' .. err, 0) end
    if not (current_gnid
            and (current_gnid == expected_gnid
                 or current_gnid == canonical_gnid)) then
      error('The headline changed while flag state was loading', 0) end
    if owned ~= 'true' then
      error('Cannot set search matching on a foreign node', 0) end
    -- Re-run the local refusal after the network round trip.
    flag_eligible_root_id(current_line)
    local initial = value == 'true'
      and 'no search matching' or 'search matching'
    local choice = picker.completing_read_with_cycle(
      'Search behavior (S-left/right cycle): ', choices, {
        initial_input = initial, cycle_values = choices,
        require_match = true })
    if not choice then return end
    apply(current_line, choice == 'no search matching', recursive)
  end)
end

function M.request_flag_search_matching () request(false) end
function M.request_flag_search_matching_recursive () request(true) end

M._apply = apply
M._request = request

return M
