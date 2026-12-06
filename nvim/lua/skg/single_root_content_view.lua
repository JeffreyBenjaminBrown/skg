-- PURPOSE: Open a view of one node: ask the server for a single-root
-- content view of it ('request_single_root_content_view_from_id') and
-- open the reply as a view buffer ('handle_content_view_sexp'), or,
-- when an open view already holds the occurrence of the node that the
-- request would reuse (a root; or, when the request says so, the most
-- or the least focused occurrence), switch to that buffer and move
-- the cursor to that headline. Errors and warnings go to a messages
-- buffer; a privacy challenge asks, then sends again with the
-- approval. The workhorse behind ':SkgGotoMostFocused'
-- ('<localleader>gg'), ':SkgGotoAsRoot' ('<localleader>gr') and
-- ':SkgGotoById' ('<localleader>gi'), whose commands, finding the ID,
-- are skg.id_search's; setting up the buffer is skg.buffer's. The Lua
-- port of elisp/skg-request-single-root-content-view.el.

local buffer = require('skg.buffer')
local client = require('skg.client')
local length_prefix = require('skg.length_prefix')
local log = require('skg.log')
local messages = require('skg.messages')
local payload = require('skg.payload')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---The request sexp string for a single-root content view of NODE_ID.
---REUSE_OCCURRENCE, 'most-focused' or 'least-focused', is sent as the
---request's reuse-occurrence; nil sends none.
---@param node_gnid string
---@param view_id string
---@param approved_pids string[]|nil
---@param reuse_occurrence string|nil
---@return string
function M.single_root_view_request_string (node_gnid, view_id, approved_pids,
                                            reuse_occurrence)
  local request = {
    sexpr.pair(sexpr.symbol('request'), 'single root content view'),
    sexpr.pair(sexpr.symbol('id'), node_gnid),
    sexpr.pair(sexpr.symbol('view-id'), view_id) }
  if reuse_occurrence then
    table.insert(request, sexpr.pair(sexpr.symbol('reuse-occurrence'),
                                     reuse_occurrence)) end
  if approved_pids and #approved_pids > 0 then
    local approval = { sexpr.symbol('approved-overPrivateText-pids') }
    for _, pid in ipairs(approved_pids) do
      table.insert(approval, pid) end
    table.insert(request, approval) end
  return sexpr.to_string(request) .. '\n'
end

---Ask the server for a single-root content view of NODE_GNID.
---The server opens the requested node itself. When an open content
---view already has NODE_GNID as a root, the server names that view
---instead, and no view opens. REUSE_OCCURRENCE widens that: with
---'most-focused' ('least-focused') an occurrence of NODE_GNID
---anywhere in an open content view will do, and the server names the
---one fewest (most) levels below a root. APPROVED_PIDS and
---EXISTING_VIEW_ID carry an overPrivateText-telescope approval into a
---retry; STALE_VIEW_ID_RETRY_P, set on the one retry after the server
---named a view no buffer holds, stops a second.
---@param node_gnid string
---@param approved_pids string[]|nil
---@param existing_view_id string|nil
---@param stale_view_id_retry_p boolean|nil
---@param reuse_occurrence string|nil
function M.request_single_root_content_view_from_id (node_gnid,
                                                     approved_pids,
                                                     existing_view_id,
                                                     stale_view_id_retry_p,
                                                     reuse_occurrence)
  client.connect() -- First, so that a failed connect registers nothing.
  local view_id = existing_view_id or buffer.generate_uuid()
  state.register_response_handler('content-view',
    function (payload_text, response)
      state.unregister_response_handlers(
        { 'overPrivateText-telescope-confirmation' })
      M.handle_content_view_sexp(payload_text, response, view_id,
                                 node_gnid, approved_pids,
                                 stale_view_id_retry_p, reuse_occurrence)
    end, true)
  -- Alternative to content-view. It is non-one-shot so the pending
  -- response count represents only the one terminal reply.
  length_prefix.register_overPrivateText_confirmation_instead_of(
    'content-view',
    'This view includes text selected below a node home repo. Include it?',
    function (pids)
      M.request_single_root_content_view_from_id(
        node_gnid, pids, view_id, stale_view_id_retry_p, reuse_occurrence)
    end)
  client.send_request_line(
    M.single_root_view_request_string(
      node_gnid, view_id, approved_pids, reuse_occurrence))
end

---Ask for 'Node ID: ' and request a single-root content view of it
---(':SkgRequestSingleRootContentViewFromId'), as M-x
---skg-request-single-root-content-view-from-id does. Esc sends
---nothing, as C-g quits.
function M.request_single_root_content_view_from_typed_id ()
  local node_gnid = require('skg.picker').read_string('Node ID: ')
  if node_gnid == nil then return end
  M.request_single_root_content_view_from_id(node_gnid)
end

---The line (1-based) of the headline of BUF carrying VIEWNODE_ID, or
---nil.
---@param buf integer
---@param viewnode_id string
---@return integer|nil
local function line_of_viewnode_id (buf, viewnode_id)
  local needle = '(vnid ' .. viewnode_id .. ')'
  for line_number, line in
    ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    if line:match('^%*+ %(skg ') and line:find(needle, 1, true) then
      return line_number end
  end
  return nil
end

---The line (1-based) of the headline the cursor is on or under in the
---current buffer, or nil above the first.
---@return integer|nil
local function line_of_headline_at_cursor ()
  local cursor_line = vim.api.nvim_win_get_cursor(0)[1]
  local lines = vim.api.nvim_buf_get_lines(0, 0, cursor_line, false)
  for line_number = cursor_line, 1, -1 do
    if lines[line_number]:match('^%*+ ') then return line_number end
  end
  return nil
end

---Show the view SWITCH_VIEW_ID with the cursor on the headline whose
---viewnode ID is VIEWNODE_ID, the occurrence the server chose for
---REUSE_OCCURRENCE: select a window of this tab page that shows its
---buffer, as Emacs's 'pop-to-buffer' does, or else show it in this
---window. When the cursor is on that headline already, say so and move
---nothing; when the buffer has no such headline (an unsaved edit
---removed it), show the buffer and say so. When no buffer holds that
---view, the server's bookkeeping is stale: tell it to close the view,
---and ask again for NODE_GNID, once (STALE_VIEW_ID_RETRY_P marks the
---retry).
---@param switch_view_id string
---@param node_gnid string|nil
---@param approved_pids string[]|nil
---@param stale_view_id_retry_p boolean|nil
---@param viewnode_id string|nil
---@param reuse_occurrence string|nil
function M.finish_switch_to_content_view (switch_view_id, node_gnid,
                                          approved_pids,
                                          stale_view_id_retry_p,
                                          viewnode_id, reuse_occurrence)
  local buf = buffer.find_buffer_by_view_id(switch_view_id)
  if not buf then
    log.log('warn', 'view',
            'server said switch to view %s, but no buffer found',
            switch_view_id)
    if stale_view_id_retry_p then
      vim.notify(string.format(
        'skg: could not visit %s: server twice returned a missing view (%s)',
        tostring(node_gnid), switch_view_id))
    else
      buffer.send_close_view_id(switch_view_id)
      M.request_single_root_content_view_from_id(
        node_gnid, approved_pids, nil, true, reuse_occurrence) end
    return end
  local goto_window = state.goto_window
  state.goto_window = nil
  local headline_line = viewnode_id and line_of_viewnode_id(buf, viewnode_id)
  local is_current = buf == vim.api.nvim_get_current_buf()
  if is_current and headline_line
     and headline_line == line_of_headline_at_cursor() then
    if reuse_occurrence == 'most-focused' then
      vim.notify('Already at its most focused open occurrence. '
                 .. messages.with_neovim_bindings('C-c g r')
                 .. ' opens it as a root.')
    elseif reuse_occurrence == 'least-focused' then
      vim.notify('Already at its least focused open occurrence.')
    else
      vim.notify('Already viewing this node (it is a root of this view)')
    end
    return end
  if not is_current then
    -- An -and-close-this goto lands where it was called, even when
    -- another window shows BUF: with the screen split, it changes one.
    local window = vim.fn.bufwinid(buf)
    if goto_window and vim.api.nvim_win_is_valid(goto_window) then
      vim.api.nvim_set_current_win(goto_window)
      vim.api.nvim_set_current_buf(buf)
    elseif window ~= -1 then
      vim.api.nvim_set_current_win(window)
    else
      vim.api.nvim_set_current_buf(buf) end
  end
  if headline_line then
    require('skg.id_search').goto_viewnode_id(viewnode_id)
  elseif viewnode_id then
    vim.notify('This view showed it at a headline that is gone (an unsaved'
               .. ' edit?). ' .. messages.with_neovim_bindings('C-c g r')
               .. ' opens it as a root.')
  end
end

---Handle a content-view response: either a (switch-to-view ID)
---redirect to an already-open buffer, or content plus errors and
---warnings. VIEW_ID is the client-generated uuid. NODE_GNID,
---APPROVED_PIDS, STALE_VIEW_ID_RETRY_P and REUSE_OCCURRENCE reproduce
---the request for the one retry after a redirect to a missing view.
---@param payload_text string
---@param response any
---@param view_id string
---@param node_gnid string|nil
---@param approved_pids string[]|nil
---@param stale_view_id_retry_p boolean|nil
---@param reuse_occurrence string|nil
function M.handle_content_view_sexp (payload_text, response, view_id,
                                     node_gnid, approved_pids,
                                     stale_view_id_retry_p,
                                     reuse_occurrence)
  local ok, err = pcall(function ()
    local switch_view_id = payload.field_text(response, 'switch-to-view')
    if switch_view_id then
      -- An open view holds the occurrence the request would reuse.
      -- Outside the handler: the retry after a missing view sends a
      -- request.
      local viewnode_id = payload.field_text(response, 'viewnode-id')
      vim.schedule(function ()
        M.finish_switch_to_content_view(switch_view_id, node_gnid,
                                        approved_pids,
                                        stale_view_id_retry_p,
                                        viewnode_id, reuse_occurrence) end)
      return end
    -- A new view opens in the current window: a pending goto's
    -- window is not needed.
    state.goto_window = nil
    local content = payload.field(response, 'content')
    local content_text =
      (content ~= nil and not sexpr.is_list(content))
      and sexpr.atom_text(content) or nil
    local errors = payload.string_list(payload.field(response, 'errors'))
    local warnings =
      payload.string_list(payload.field(response, 'warnings'))
    if content_text and content_text ~= '' then
      buffer.open_org_buffer_from_text(
        content_text,
        buffer.content_view_buffer_name(content_text),
        view_id) end
    local has_errors = #errors > 0
    local has_warnings = #warnings > 0
    if has_errors or has_warnings then
      local headline
      if has_errors and has_warnings then
        headline = 'Content view reported errors and warnings'
      elseif has_errors then
        headline = 'Content view failed'
      else
        headline = 'Content view completed with warnings' end
      messages.big_nonfatal_message(
        'skg://SKG Content View Messages', headline,
        messages.errors_and_warnings_to_org_string(errors, warnings))
    end
  end)
  if not ok then
    vim.notify('skg content view error: ' .. length_prefix.error_text(err))
    log.log('error', 'view', 'parsing content view response: %s',
            tostring(err))
    log.log('error', 'view', 'sexp string was: %s',
            payload_text:sub(1, 200))
  end
end

return M
