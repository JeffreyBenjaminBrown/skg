-- PURPOSE: Show which links in a view are broken: the label of each
-- '[[id:ID][LABEL]]' link whose target the server reports missing is
-- underlined in the herald style 'ugly' ('SkgBrokenLink').
-- ':SkgToggleRepoOverlayOnLinks' ('<localleader>vL',
-- 'toggle_repo_overlay') also shows after each other link its
-- target's home skgrepo label, "[⌂:LABEL]", or why there is none
-- ("restricted", "lookup failed", "…" while pending). Display only:
-- the buffer text is unchanged. skg.buffer calls 'enable' on every
-- view, which re-scans ('refresh') soon after each edit; 'refresh'
-- paints from the session's cache of link statuses and asks the
-- server ("link statuses", 'request') for the targets it lacks. Link
-- syntax in text Org shows literally (blocks, fixed-width lines,
-- =verbatim=, ~code~) is an example, not a link ('literal_lines').
-- An edit wipes every annotation of its buffer at once, and the
-- re-scan paints them again once the edits pause.
-- 'invalidate_all' empties the cache and re-scans every view;
-- skg.length_prefix calls it after a save, a rerender, a skgrepo
-- restriction change and the like, and skg.client on each connect
-- ('connection_changed'). The Lua port of
-- elisp/skg-link-annotations.el.

local client = require('skg.client')
local heralds = require('skg.heralds') -- defines the SkgHerald* groups used here
local payload = require('skg.payload')
local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')
local state = require('skg.state')

local M = {}

M.namespace = vim.api.nvim_create_namespace('skg-link-annotations')
M.cache = {}
M.requests = {}
M.epoch = 0
M.next_request = 0

---Define the highlight group of a broken link's label.
function M.define_highlight_groups ()
  vim.api.nvim_set_hl(0, 'SkgBrokenLink',
    { fg = shared.herald_styles.styles.ugly.foreground, underline = true,
      default = true })
end
M.define_highlight_groups()
heralds.define_again_after_colorscheme(
  'skg_link_annotations_highlights', M.define_highlight_groups)

local function valid (buf)
  return vim.api.nvim_buf_is_valid(buf)
         and vim.b[buf].skg_link_annotations_enabled == true
end

-- Characters Org accepts just before an opening = or ~,
-- and just after a closing one.
local VERBATIM_PRE = "-('\"{"
local VERBATIM_POST = "-.,:!?;'\")}\\["

local function is_space (char)
  return char == ' ' or char == '\t' or char == '\r' or char == '\f'
end

---=verbatim= and ~code~ spans in LINE, as {start, finish} byte columns
---(1-based, inclusive). The opening marker follows the line start,
---whitespace or a VERBATIM_PRE character, and precedes a non-space; the
---closing marker follows a non-space and precedes the line end,
---whitespace or a VERBATIM_POST character.
function M.inline_verbatim_spans (line)
  local spans = {}
  local index = 1
  while index <= #line do
    local marker = line:sub(index, index)
    local before = line:sub(index - 1, index - 1)
    local opens = (marker == '=' or marker == '~')
      and (index == 1 or is_space(before)
           or VERBATIM_PRE:find(before, 1, true) ~= nil)
      and index < #line
      and not is_space(line:sub(index + 1, index + 1))
    local closing = nil
    if opens then
      for candidate = index + 2, #line do
        local after = line:sub(candidate + 1, candidate + 1)
        if line:sub(candidate, candidate) == marker
           and not is_space(line:sub(candidate - 1, candidate - 1))
           and (candidate == #line or is_space(after)
                or VERBATIM_POST:find(after, 1, true) ~= nil) then
          closing = candidate
          break
        end
      end
    end
    if closing then
      table.insert(spans, { index, closing })
      index = closing + 1
    else
      index = index + 1
    end
  end
  return spans
end

---For each line of LINES, true if the whole line is shown literally by
---Org, else its inline literal spans. Mirrors the server's
---'org_literal_ranges' (server/types/links/org_literal_ranges.rs):
---#+begin_X ... #+end_X blocks, ``` fences, fixed-width lines, and
---inline =verbatim= and ~code~. A headline ends any open block, as the
---end of a node's body does on the server. tests/shared/literal-link-cases.txt
---holds the cases this, the server and the Emacs client must agree on.
function M.literal_lines (lines)
  local result = {}
  local closing = nil
  for row, line in ipairs(lines) do
    local trimmed = line:gsub('^%s+', ''):lower()
    if closing and line:find('^%*+ ') then closing = nil end
    if closing then
      result[row] = true
      if trimmed:sub(1, #closing) == closing then closing = nil end
    elseif trimmed:sub(1, 8) == '#+begin_' then
      result[row] = true
      closing = '#+end_' .. (trimmed:sub(9):match('^%S*'))
    elseif trimmed:sub(1, 3) == '```' then
      result[row] = true
      closing = '```'
    elseif trimmed == ':' or trimmed:sub(1, 2) == ': ' then
      result[row] = true
    else
      result[row] = M.inline_verbatim_spans(line)
    end
  end
  return result
end

---Whether bytes START..FINISH of a line lie within its LITERAL_ROW
---(an entry of 'M.literal_lines'). Only a literal span containing the
---whole link makes it an example; =verbatim= in a link's label is just
---its formatting.
local function within_literal (literal_row, start, finish)
  if literal_row == true then return true end
  for _, span in ipairs(literal_row) do
    if span[1] <= start and finish <= span[2] then return true end
  end
  return false
end

---All [[id:ID][LABEL]] links in BUF that Org treats as links, with byte
---columns. Link syntax in text Org shows literally is an example.
function M.collect (buf)
  local positions = {}
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local literal = M.literal_lines(lines)
  for row, line in ipairs(lines) do
    local from = 1
    while true do
      local start, finish, gnid, label =
        line:find('%[%[id:([^%]\n]+)%]%[([^\n]-)%]%]', from)
      if not start then break end
      from = finish + 1
      if not within_literal(literal[row], start, finish) then
        local label_start = start + 6 + #gnid
        table.insert(positions, {
          row = row - 1, label_start = label_start,
          label_end = label_start + #label, link_end = finish,
          id = gnid })
      end
    end
  end
  return positions
end

function M.paint (buf, positions)
  vim.api.nvim_buf_clear_namespace(buf, M.namespace, 0, -1)
  local suffix_enabled = vim.b[buf].skg_link_repo_suffix == true
  for _, position in ipairs(positions) do
    local status = M.cache[position.id]
    local kind = status and status[1] or 'pending'
    if kind == 'missing' and position.label_end > position.label_start then
      vim.api.nvim_buf_set_extmark(buf, M.namespace,
        position.row, position.label_start, {
          end_row = position.row, end_col = position.label_end,
          hl_group = 'SkgBrokenLink', priority = 150 })
    end
    -- A dangling link's label is styled above and gets no suffix.
    if suffix_enabled and kind ~= 'missing' then
      local label = ({ restricted = '⌂:restricted',
                       lookup_failed = '⌂:lookup failed', pending = '⌂:…' })[kind]
                    or ('⌂:' .. status[3])
      local group = kind ~= 'resolved' and 'SkgHeraldUgly'
        or status[4] == 'foreign'
          and shared.style_highlight_group(shared.herald_styles.node_heralds.foreignSkgrepo)
        or 'SkgHeraldNormal'
      vim.api.nvim_buf_set_extmark(buf, M.namespace,
        position.row, position.link_end, {
          virt_text = { { ' ', 'Normal' }, { '[' .. label .. ']', group } },
          virt_text_pos = 'inline', right_gravity = false })
    end
  end
end

function M.refresh (buf)
  buf = buf ~= 0 and buf or vim.api.nvim_get_current_buf()
  if not valid(buf) then return end
  -- This refresh stands for any that an edit put off (M.after_change).
  vim.b[buf].skg_link_annotations_edit_serial =
    (vim.b[buf].skg_link_annotations_edit_serial or 0) + 1
  local buffer_generation = (vim.b[buf].skg_link_annotations_buffer_generation or 0) + 1
  vim.b[buf].skg_link_annotations_buffer_generation = buffer_generation
  local tick = vim.api.nvim_buf_get_changedtick(buf)
  local positions = M.collect(buf)
  M.paint(buf, positions)
  local seen, gnids = {}, {}
  for _, position in ipairs(positions) do
    if M.cache[position.id] == nil and not seen[position.id] then
      seen[position.id] = true
      table.insert(gnids, position.id) end
  end
  if #gnids > 0 then M.request(buf, buffer_generation, tick, gnids) end
end

function M.request (buf, buffer_generation, tick, gnids)
  if not state.tcp or state.tcp:is_closing() then
    for _, gnid in ipairs(gnids) do M.cache[gnid] = { 'lookup_failed' } end
    M.paint(buf, M.collect(buf))
    return end
  M.next_request = M.next_request + 1
  local request_id = 'links-' .. M.next_request
  local ids_form = { sexpr.symbol('ids') }
  for _, gnid in ipairs(gnids) do table.insert(ids_form, gnid) end
  local request = sexpr.to_string({
    sexpr.pair(sexpr.symbol('request'), 'link statuses'),
    sexpr.pair(sexpr.symbol('request-id'), request_id),
    ids_form }) .. '\n'
  state.register_response_handler('link-statuses',
    function (_payload_text, response) M.handle_response(response) end,
    false)
  M.requests[request_id] = { buf = buf, buffer_generation = buffer_generation,
    tick = tick, epoch = M.epoch, ids = gnids }
  state.lp_pending_count = state.lp_pending_count + 1
  local ok = pcall(client.send_request_line, request)
  if not ok then
    M.requests[request_id] = nil
    state.lp_pending_count = math.max(0, state.lp_pending_count - 1)
    for _, gnid in ipairs(gnids) do M.cache[gnid] = { 'lookup_failed' } end
    if valid(buf) then M.paint(buf, M.collect(buf)) end
  end
end

function M.handle_response (response)
  local request_id = payload.field_text(response, 'request-id')
  local entry = request_id and M.requests[request_id] or nil
  if not entry then return end
  M.requests[request_id] = nil
  state.lp_pending_count = math.max(0, state.lp_pending_count - 1)
  local buf = entry.buf
  if entry.epoch ~= M.epoch or not valid(buf)
     or entry.buffer_generation ~= vim.b[buf].skg_link_annotations_buffer_generation
     or entry.tick ~= vim.api.nvim_buf_get_changedtick(buf) then
    return end
  local requested = {}
  for _, gnid in ipairs(entry.ids) do requested[gnid] = true end
  local results = payload.field(response, 'results')
  if sexpr.is_list(results) then
    for _, row in ipairs(results) do
      if sexpr.is_list(row) then
        local gnid = sexpr.atom_text(row[1])
        if requested[gnid] then
          local kind = sexpr.atom_text(row[2])
          -- { 'resolved', PID, LABEL [, 'foreign'] }: 'foreign' when the
          -- user does not own the target's home skgrepo.
          M.cache[gnid] = kind == 'resolved'
            and { kind, sexpr.atom_text(row[3]), sexpr.atom_text(row[4]),
                  row[5] ~= nil and sexpr.atom_text(row[5]) == 'foreign'
                    and 'foreign' or nil }
            or { kind }
        end
      end
    end
  end
  M.paint(buf, M.collect(buf))
end

function M.invalidate_all ()
  M.epoch = M.epoch + 1
  M.cache = {}
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if valid(buf) then M.refresh(buf) end end
end

function M.connection_reset ()
  M.requests = {}
  M.invalidate_all()
end

function M.connection_changed ()
  M.invalidate_all()
end

---After an edit to BUF, its server's replacement of the view among
---them, of the lines from FIRSTLINE up to (not including) NEW_LASTLINE,
---as 'on_lines' counts them, or of the line FIRSTLINE when a deletion
---left none: wipe the annotations of those lines, which
---may no longer sit on their links, and re-scan once the edits have
---paused for 150 ms. The other annotations moved with their text. Only
---those lines, since a gesture edits many headlines one by one.
---@param buf integer
---@param firstline integer
---@param new_lastline integer
function M.after_change (buf, firstline, new_lastline)
  vim.api.nvim_buf_clear_namespace(buf, M.namespace, firstline,
                                   math.max(new_lastline, firstline + 1))
  local serial = (vim.b[buf].skg_link_annotations_edit_serial or 0) + 1
  vim.b[buf].skg_link_annotations_edit_serial = serial
  vim.defer_fn(function ()
    if valid(buf)
       and vim.b[buf].skg_link_annotations_edit_serial == serial then
      M.refresh(buf) end
  end, 150)
end

---Watch BUF's edits (M.after_change) while its annotations are on;
---the watch ends at the first edit after they are turned off.
---@param buf integer
function M.watch_buffer (buf)
  if vim.b[buf].skg_link_annotations_watched then return end
  vim.b[buf].skg_link_annotations_watched = true
  vim.api.nvim_buf_attach(buf, false, {
    on_lines = function (_, _, _, firstline, _, new_lastline)
      if not valid(buf) then
        if vim.api.nvim_buf_is_valid(buf) then
          vim.b[buf].skg_link_annotations_watched = false end
        return true -- detach
      end
      M.after_change(buf, firstline, new_lastline)
    end })
end

function M.enable (buf)
  buf = buf ~= 0 and buf or vim.api.nvim_get_current_buf()
  vim.b[buf].skg_link_annotations_enabled = true
  M.watch_buffer(buf)
  M.refresh(buf)
end

function M.disable (buf)
  buf = buf ~= 0 and buf or vim.api.nvim_get_current_buf()
  if not vim.api.nvim_buf_is_valid(buf) then return end
  vim.b[buf].skg_link_annotations_enabled = false
  vim.b[buf].skg_link_annotations_buffer_generation =
    (vim.b[buf].skg_link_annotations_buffer_generation or 0) + 1
  vim.api.nvim_buf_clear_namespace(buf, M.namespace, 0, -1)
end

function M.toggle_repo_overlay (buf)
  buf = buf ~= 0 and buf or vim.api.nvim_get_current_buf()
  if not valid(buf) then error('This command needs an Skg view buffer') end
  vim.b[buf].skg_link_repo_suffix =
    not (vim.b[buf].skg_link_repo_suffix == true)
  M.refresh(buf)
end

table.insert(state.connection_reset_hooks, M.connection_reset)

return M
