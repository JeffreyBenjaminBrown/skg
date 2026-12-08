-- PURPOSE: The fast search and the fast mention: <localleader>ff
-- (':SkgSearchFast', 'search_fast') goes to a node by its title, and
-- <localleader>ee (':SkgMentionFast', 'mention_fast') inserts a link
-- to it where the cursor was. The title is typed in a small input
-- window of its own, completed with <Tab>. The Lua port of
-- elisp/skg-title-completion.el; see docs/COMMANDS.org, "C-c f RET".
--
-- <Tab> asks the server to complete the text ("complete title",
-- server/title_completion.rs): it extends the text as far as every
-- title offered agrees, and lists the others, one per line, in a
-- window above the input, where <C-n> and <C-p> step through them,
-- each putting its title in the input. After the text it writes, in
-- the nonstandard herald style, "(Matched. C-f for yet more.)",
-- "(No match. C-f for yet more.)" or "(No match.)"; <C-f> shows the
-- list again; typing erases the note.
--
-- <CR>: when one node has the text as its title, goes there (or links
-- to it); when several do, runs the menu search on it (or the menu
-- mention, skg.search_make_link); when none does, asks for a skgrepo,
-- makes the node ("create titled node"), and goes there (or links to
-- it, then goes there). <Esc> or <C-c> abandons it. Each request is
-- answered at once; 'request' waits for the answer.

local client = require('skg.client')
local payload = require('skg.payload')
local picker = require('skg.picker')
local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')
local state = require('skg.state')

local M = {}

M.matched_note = '(Matched. C-f for yet more.)'
M.no_match_note = '(No match. C-f for yet more.)'
M.no_match_alone_note = '(No match.)'
M.request_timeout_ms = 10000
M.namespace = vim.api.nvim_create_namespace('skg_title_completion')

---The open input, while one is: {buf, win, list_buf, list_win,
---source_win, source_buf, cursor, link, listed, count, chosen, tick}.
M.input = nil

---Go to a node by its title, typed and completed in the input window.
function M.search_fast () M.open('Go to title', false) end

---Insert a link, where the cursor is, to a node found by its title.
function M.mention_fast () M.open('Link to title', true) end

---Open the input window. LINK: insert a link rather than go there.
---@param prompt string
---@param link boolean
function M.open (prompt, link)
  if M.input then M.close() end
  local source_win = vim.api.nvim_get_current_win()
  local input = {
    source_win = source_win,
    source_buf = vim.api.nvim_get_current_buf(),
    cursor = vim.api.nvim_win_get_cursor(source_win),
    link = link, listed = {}, count = 0, chosen = 0 }
  input.buf = vim.api.nvim_create_buf(false, true)
  vim.bo[input.buf].bufhidden = 'wipe'
  local width = math.max(20, math.min(80, vim.o.columns - 4))
  input.win = vim.api.nvim_open_win(input.buf, true, {
    relative = 'editor', style = 'minimal', border = 'single',
    row = math.max(0, vim.o.lines - 5), col = 1,
    width = width, height = 1,
    title = ' ' .. prompt .. ' ', title_pos = 'left' })
  M.input = input
  local function map (lhs, fn)
    vim.keymap.set({ 'i', 'n' }, lhs, function ()
      require('skg.keymaps').call_showing_refusal(fn) end,
      { buffer = input.buf, nowait = true }) end
  map('<Tab>', M.complete)
  map('<C-f>', M.show_offered)
  map('<C-n>', function () M.step(1) end)
  map('<C-p>', function () M.step(-1) end)
  map('<CR>', M.accept)
  map('<C-c>', M.close)
  vim.keymap.set('i', '<Esc>', M.close, { buffer = input.buf, nowait = true })
  vim.keymap.set('n', '<Esc>', M.close, { buffer = input.buf, nowait = true })
  vim.api.nvim_create_autocmd({ 'TextChangedI', 'TextChanged' }, {
    buffer = input.buf,
    callback = function ()
      if M.input and vim.b[M.input.buf].changedtick ~= M.input.tick then
        M.set_note(nil) end end })
  vim.api.nvim_create_autocmd('WinLeave', {
    buffer = input.buf, once = true,
    callback = function () vim.schedule(function ()
      if M.input and M.input.buf == input.buf then M.close() end end) end })
  vim.cmd.startinsert()
end

---The text typed in the input.
---@return string
function M.text ()
  return vim.api.nvim_buf_get_lines(M.input.buf, 0, 1, false)[1] or ''
end

---Replace the input's text by TEXT, the cursor after it, without
---erasing the note that is about to be written.
---@param text string
function M.set_text (text)
  vim.api.nvim_buf_set_lines(M.input.buf, 0, -1, false, { text })
  vim.api.nvim_win_set_cursor(M.input.win, { 1, #text })
  M.input.tick = vim.b[M.input.buf].changedtick
end

---Complete the text as far as every title offered agrees; list the
---others; say whether a node has the result as its title.
function M.complete ()
  local text = M.text()
  if vim.trim(text) == '' then
    error('Type the start of a title first') end
  local answer = M.complete_title(text, true)
  local completed = payload.field_text(answer, 'completed') or text
  local exact = payload.string_list(payload.field(answer, 'exact-ids'))
  local listed = payload.string_list(payload.field(answer, 'listed'))
  local count = tonumber(payload.field_text(answer, 'offered-count') or '0') or 0
  if completed ~= text then M.set_text(completed) end
  M.input.listed, M.input.count, M.input.chosen = listed, count, 0
  local note = nil
  if #exact == 0 and count > 0 then note = M.no_match_note
  elseif #exact == 0 then note = M.no_match_alone_note
  elseif count > 0 then note = M.matched_note end
  M.set_note(note)
  if #listed > 0 then M.show_list()
  else M.close_list() end
end

---Show again the titles <Tab> last offered.
function M.show_offered ()
  if #M.input.listed == 0 then
    vim.notify('No titles offered; <Tab> completes')
  else M.show_list() end
end

---Put the next (DIRECTION 1) or previous (-1) listed title in the input.
---@param direction integer
function M.step (direction)
  local listed = M.input.listed
  if #listed == 0 then return end
  M.input.chosen = (M.input.chosen - 1 + direction) % #listed + 1
  M.set_text(listed[M.input.chosen])
  M.set_note(nil)
  M.show_list()
end

---The window above the input listing the offered titles, one per
---line, the chosen one highlighted, then how many more there are.
function M.show_list ()
  local input = M.input
  local lines = vim.deepcopy(input.listed)
  if input.count > #input.listed then
    table.insert(lines, string.format(
      '... and %d more; type more of the title', input.count - #input.listed)) end
  if not (input.list_buf and vim.api.nvim_buf_is_valid(input.list_buf)) then
    input.list_buf = vim.api.nvim_create_buf(false, true)
    vim.bo[input.list_buf].bufhidden = 'wipe' end
  vim.api.nvim_buf_set_lines(input.list_buf, 0, -1, false, lines)
  vim.api.nvim_buf_clear_namespace(input.list_buf, M.namespace, 0, -1)
  if input.chosen > 0 then
    vim.api.nvim_buf_set_extmark(input.list_buf, M.namespace, input.chosen - 1, 0,
      { line_hl_group = 'Visual' }) end
  local height = math.max(1, math.min(#lines, vim.o.lines - 10, 15))
  local config = {
    relative = 'editor', style = 'minimal', border = 'single',
    row = math.max(0, vim.o.lines - 7 - height), col = 1,
    width = vim.api.nvim_win_get_width(input.win), height = height,
    focusable = false }
  if input.list_win and vim.api.nvim_win_is_valid(input.list_win) then
    vim.api.nvim_win_set_config(input.list_win, config)
  else
    input.list_win = vim.api.nvim_open_win(input.list_buf, false, config) end
  if input.chosen > 0 then
    vim.api.nvim_win_set_cursor(input.list_win, { input.chosen, 0 }) end
end

function M.close_list ()
  if M.input and M.input.list_win and vim.api.nvim_win_is_valid(M.input.list_win) then
    vim.api.nvim_win_close(M.input.list_win, true) end
  if M.input then M.input.list_win = nil end
end

---Write NOTE after the input's text; nil erases it.
---@param note string|nil
function M.set_note (note)
  vim.api.nvim_buf_clear_namespace(M.input.buf, M.namespace, 0, -1)
  if note then
    vim.api.nvim_buf_set_extmark(M.input.buf, M.namespace, 0, 0, {
      virt_text = { { ' ' }, { note, shared.style_highlight_group('nonstandard') } },
      virt_text_pos = 'eol' }) end
end

---The note written after the input's text, or nil.
---@return string|nil
function M.note ()
  local marks = vim.api.nvim_buf_get_extmarks(
    M.input.buf, M.namespace, 0, -1, { details = true })
  local mark = marks[1]
  if not (mark and mark[4].virt_text) then return nil end
  return mark[4].virt_text[2][1]
end

---Close the input (and its list), returning to where it was opened.
function M.close ()
  local input = M.input
  if not input then return end
  M.input = nil
  if input.list_win and vim.api.nvim_win_is_valid(input.list_win) then
    vim.api.nvim_win_close(input.list_win, true) end
  if vim.api.nvim_win_is_valid(input.win) then
    vim.api.nvim_win_close(input.win, true) end
  if vim.api.nvim_win_is_valid(input.source_win) then
    vim.api.nvim_set_current_win(input.source_win) end
  vim.cmd.stopinsert()
end

---Close the input and act on its text.
function M.accept ()
  local input = M.input
  local text = vim.trim(M.text())
  M.close()
  vim.schedule(function ()
    require('skg.keymaps').call_showing_refusal(function ()
      M.act(text, input.link and input or nil) end) end)
end

---Go to the node titled TEXT, or with TARGET ({source_buf, cursor}),
---link to it there.
---@param text string
---@param target table|nil
function M.act (text, target)
  if text == '' then error('No title given') end
  local answer = M.complete_title(text, false)
  local exact = payload.string_list(payload.field(answer, 'exact-ids'))
  local id_search = require('skg.id_search')
  if #exact == 1 then
    if target then
      M.insert_link(target, exact[1],
                    payload.field_text(answer, 'exact-title') or text)
    else id_search.goto_by_id(exact[1]) end
  elseif #exact > 1 then
    vim.notify(string.format('%d nodes have that title; searching', #exact))
    if target then
      M.return_to(target)
      require('skg.search_make_link').search_make_link(text)
    else require('skg.text_search').search(text) end
  else
    local gnid = M.create_node(text)
    if gnid == nil then return end
    if target then M.insert_link(target, gnid, text) end
    id_search.goto_by_id(gnid)
  end
end

---Return to TARGET's buffer and cursor.
---@param target table
function M.return_to (target)
  if not vim.api.nvim_buf_is_valid(target.source_buf) then
    error('Cannot insert the link: its buffer no longer exists') end
  vim.api.nvim_set_current_buf(target.source_buf)
  local line = math.min(target.cursor[1],
                        vim.api.nvim_buf_line_count(target.source_buf))
  local length = #vim.api.nvim_buf_get_lines(
    target.source_buf, line - 1, line, false)[1]
  vim.api.nvim_win_set_cursor(0, { line, math.min(target.cursor[2], length) })
end

---Insert [[id:GNID][TITLE]] at TARGET.
function M.insert_link (target, gnid, title)
  M.return_to(target)
  local label = require('skg.id_search').replace_links_with_labels(title)
  vim.api.nvim_put({ string.format('[[id:%s][%s]]', gnid, label) },
                   'c', false, true)
  vim.notify('Inserted link to ' .. gnid)
end

---Make a node titled TITLE, asking for its skgrepo; its ID, or nil
---when the question is abandoned.
---@param title string
---@return string|nil
function M.create_node (title)
  local asked = M.request('create-titled-node', {
    sexpr.pair(sexpr.symbol('request'), 'create titled node'),
    sexpr.pair(sexpr.symbol('title'), title) })
  local choices = payload.string_list(payload.field(asked, 'choose-skgrepo'))
  if #choices == 0 then
    error('skg: ' .. (payload.field_text(asked, 'refusal') or 'the server made no node')) end
  local default = payload.field_text(asked, 'suggested-skgrepo') or choices[1]
  local choice = picker.completing_read_with_cycle(
    string.format('Repo for the new node "%s" (default %s): ', title, default),
    choices, { cycle_values = choices, default = default, require_match = true })
  if choice == nil then return nil end
  if choice == '' then choice = default end
  local made = M.request('create-titled-node', {
    sexpr.pair(sexpr.symbol('request'), 'create titled node'),
    sexpr.pair(sexpr.symbol('title'), title),
    sexpr.pair(sexpr.symbol('into'), choice) })
  local gnid = payload.field_text(made, 'node-id')
  if not gnid then
    error('skg: ' .. (payload.field_text(made, 'refusal') or 'the server made no node')) end
  return gnid
end

---The server's completion of TEXT, extended when EXTEND.
function M.complete_title (text, extend)
  return M.request('complete-title', {
    sexpr.pair(sexpr.symbol('request'), 'complete title'),
    sexpr.pair(sexpr.symbol('text'), text),
    sexpr.pair(sexpr.symbol('extend'), extend and 'true' or 'false') })
end

---Send FORM, a request, and return the answer of RESPONSE_TYPE,
---parsed, waiting at most M.request_timeout_ms.
---@param response_type string
---@param form table
---@return any
function M.request (response_type, form)
  local answer = nil
  state.register_response_handler(response_type,
    function (_payload_text, response) answer = response end, true)
  client.send_request_line(sexpr.to_string(form) .. '\n')
  vim.wait(M.request_timeout_ms,
           function () return answer ~= nil or state.tcp == nil end, 10)
  if answer == nil then
    state.unregister_response_handlers({ response_type })
    error('skg: the server did not answer') end
  return answer
end

return M
