-- PURPOSE: The linkstack, a stack of {id, title} pairs kept in
-- 'state.linkstack'. <localleader>u ('push_id') pushes the link or
-- headline at the cursor; <localleader>o then 'i', 'l' or 'n'
-- ('paste_id', 'paste_link', 'paste_node') inserts the top's ID, a
-- link to it, or a write-protected headline of it; <localleader>O
-- ('pop_id', 'pop_link', 'pop_node') does the same and pops it.
-- <localleader>vs ('view_linkstack') opens the stack as an editable
-- buffer, 'skg://linkstack', each entry a headline of ordinary
-- metadata (its ID and writeProtected) drawn by skg.heralds, whose
-- ':w' replaces the stack ('save_linkstack_buffer'). Finding the ID at the cursor is
-- skg.id_search's. The Lua port of elisp/skg-linkstack.el, without
-- its trees: there an entry can be a view-ancestry
-- (skg-push-ancestry); here each is one note.
--
-- Paste/pop work in ordinary buffers (inserting at the cursor) and in
-- command-line prompts (inserting into the command line; <C-x>i, l,
-- I, L, mapped in 'nvim/plugin/skg.lua'), the analog of the elisp
-- minibuffer bindings. In a prompt, the link label is taken from the
-- stack without asking, as elisp does under minibufferp.

local heralds = require('skg.heralds')
local id_search = require('skg.id_search')
local metadata = require('skg.metadata')
local state = require('skg.state')

local M = {}

---@return table|nil the {id, title} top of the stack, messaging when
---empty
function M.stack_top_or_message ()
  local top = state.linkstack[1]
  if not top then
    vim.notify('linkstack is empty')
    return nil end
  return top
end

---Push an ID and its title/label onto the stack: an inline link's id
---and label when point is on one, else the headline's metadata id and
---title.
function M.push_id ()
  local link_hit = id_search.point_in_link_p()
  if link_hit then
    table.insert(state.linkstack, 1, { link_hit.id, link_hit.label })
    vim.notify('pushed to stack: ' .. link_hit.label)
    return end
  local split = metadata.split_as_stars_metadata_title(
    metadata.get_current_headline_text())
  if not split or split.metadata == '' then
    vim.notify('No metadata on this line')
    return end
  local sexp = metadata.metadata_sexp_at_line_or_nil(nil)
  local gnid = sexp and id_search.extract_id_from_metadata_sexp(sexp)
  if not gnid then
    vim.notify('No ID in metadata on this line')
    return end
  table.insert(state.linkstack, 1, { gnid, split.title })
  vim.notify('pushed to stack: ' .. split.title)
end

---@return boolean is a command-line prompt active?
function M.in_cmdline_p ()
  return vim.fn.getcmdtype() ~= ''
end

---Insert TEXT at the cursor, or into the active command line.
---A cursor sitting on the line's last character inserts at the line's
---END (normal mode has no past-the-end position, but that is what a
---line-end paste means); anywhere else inserts before the cursor's
---character, as Emacs 'insert' did at point.
---@param text string
function M.insert_text (text)
  if M.in_cmdline_p() then
    local line = vim.fn.getcmdline()
    local pos = vim.fn.getcmdpos()
    vim.fn.setcmdline(
      line:sub(1, pos - 1) .. text .. line:sub(pos),
      pos + #text)
    return
  end
  local cursor = vim.api.nvim_win_get_cursor(0)
  local row = cursor[1] - 1
  local line = vim.api.nvim_buf_get_lines(0, row, row + 1, false)[1]
                or ''
  local offset = cursor[2]
  if #line > 0 and offset >= #line - 1 then offset = #line end
  local lines = vim.split(text, '\n')
  vim.api.nvim_buf_set_text(0, row, offset, row, offset, lines)
  if #lines == 1 then
    vim.api.nvim_win_set_cursor(0,
      { cursor[1], offset + #lines[1] })
  else
    vim.api.nvim_win_set_cursor(0,
      { cursor[1] + #lines - 1, #lines[#lines] })
  end
end

---Insert an org link from ENTRY ({id, title}); in a buffer, prompts
---for the label (defaulting to the title); in a prompt, uses the
---title directly.
---@param entry table
function M.insert_link_from_entry (entry)
  local label = entry[2]
  if not M.in_cmdline_p() then
    local answer = vim.fn.input('Link label: ', entry[2])
    if answer ~= '' then label = answer end
  end
  M.insert_text(string.format('[[id:%s][%s]]', entry[1], label))
end

---Headline stars for inserting a node at point: the current
---headline's level, else one star.
---@return string
function M.org_stars_for_node_insertion ()
  local line = require('skg.focus').owning_headline_line()
  if line then
    return string.rep('*', metadata.outline_level(line) or 1) end
  return '*'
end

---Insert a write-protected occurrence headline from ENTRY. In a view
---whose buffer has no editable occurrence of the node, the headline
---also requests an editable view, so the next save makes it writable
---with its real title, body and content. (Saving a bare writable
---headline would instead erase that body and content.) If point is
---already just after headline stars at the start of a line, insert
---only the metadata and title; otherwise insert a full same-level
---headline.
---@param entry table
function M.insert_node_from_entry (entry)
  local request_editable_view = false
  if vim.b.skg_view_id ~= nil then
    if M.buffer_has_editable_occurrence_p(entry[1]) then
      vim.notify('NOTE: Pasting node write-protected because a writable'
                 .. ' occurrence is already present in this same buffer.')
    else
      request_editable_view = true end
  end
  local node_text = string.format(
    request_editable_view
      and '(skg node (gnid %s) writeProtected (viewRequests editableView)) %s'
      or '(skg node (gnid %s) writeProtected) %s',
    entry[1], entry[2])
  local line = metadata.line_text()
  local col = vim.api.nvim_win_get_cursor(0)[2]
  local stars = line:match('^(%*+[ \t]*)')
  if stars and col >= #line:match('^%*+')
     and vim.trim(line:sub(#line:match('^%*+') + 1, col)) == '' then
    M.insert_text(node_text)
  else
    M.insert_text(string.format(
      '%s %s\n', M.org_stars_for_node_insertion(), node_text))
  end
end

---Does the current buffer have a headline for node ID that is
---writable, or that will become writable at the next save because it
---requests an editable view? The server allows only one of those per ID.
---@param gnid string
---@return boolean
function M.buffer_has_editable_occurrence_p (gnid)
  for line = 1, vim.api.nvim_buf_line_count(0) do
    local sexp = metadata.metadata_sexp_at_line_or_nil(line)
    if metadata.occurrence_sexp_p(sexp)
       and metadata.node_id(sexp) == gnid
       and (not metadata.node_write_protected_p(sexp)
            or metadata.node_requests_editable_view_p(sexp)) then
      return true end
  end
  return false
end

function M.paste_id ()
  local entry = M.stack_top_or_message()
  if entry then M.insert_text(entry[1]) end
end

function M.paste_link ()
  local entry = M.stack_top_or_message()
  if entry then M.insert_link_from_entry(entry) end
end

function M.paste_node ()
  local entry = M.stack_top_or_message()
  if entry then M.insert_node_from_entry(entry) end
end

function M.pop_id ()
  local entry = M.stack_top_or_message()
  if entry then
    table.remove(state.linkstack, 1)
    M.insert_text(entry[1]) end
end

function M.pop_link ()
  local entry = M.stack_top_or_message()
  if entry then
    table.remove(state.linkstack, 1)
    M.insert_link_from_entry(entry) end
end

function M.pop_node ()
  local entry = M.stack_top_or_message()
  if entry then
    table.remove(state.linkstack, 1)
    M.insert_node_from_entry(entry) end
end

-- ── the editable stack buffer ──────────────────────────────────────

---The metadata of the stack buffer's headline for the note GNID: only
---its ID and that it is write-protected, as Emacs's
---'skg--linkstack-element-metadata' writes a note with no edge (this
---stack holds no chains).
---@param gnid string
---@return string
function M.element_metadata (gnid)
  return string.format('(skg node (gnid %s) writeProtected)', gnid)
end

---The stack as org text: each {id, label} becomes a headline of
---ordinary metadata (M.element_metadata) and its label; the head of
---the stack is at the top.
---@return string
function M.format_linkstack_as_org ()
  local blocks = {}
  for _, entry in ipairs(state.linkstack) do
    table.insert(blocks, string.format('* %s %s',
                                       M.element_metadata(entry[1]),
                                       entry[2]))
  end
  return table.concat(blocks, '\n')
end

---Read BUF, the stack buffer, as the stack. Each headline is an entry:
---ordinary metadata naming its note, (skg node (gnid ID) ...), then its
---label. No content may precede the first headline, and none may stand
---below one. A headline's level is not read: this stack holds single
---notes. Returns ok, result-or-error where result lists {id, label}
---pairs in buffer order (first headline = head of stack).
---@param buf integer
---@return boolean ok
---@return any
function M.validate_linkstack_buffer (buf)
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local result = {}
  for _, line in ipairs(lines) do
    if metadata.headline_level_on_line(line) or line:match('^%*+$') then
      local split = metadata.split_as_stars_metadata_title(line)
      local title = split and split.title or ''
      if title == '' then
        return false, 'headline with empty title' end
      local gnid = metadata.node_id(metadata.metadata_on_line(line))
      if not gnid then
        return false, string.format(
          "headline '%s' names no note: its metadata must be"
          .. ' (skg node (gnid ID) ...)', title) end
      table.insert(result, { gnid, title })
    elseif vim.trim(line) ~= '' then
      if #result == 0 then
        return false, 'content before first headline' end
      return false, string.format(
        "headline '%s' has text below it; an element is its headline alone",
        result[#result][2])
    end
  end
  return true, result
end

---Replace the stack from BUF's contents, or report why not.
---@param buf integer
function M.save_linkstack_buffer (buf)
  local ok, result = M.validate_linkstack_buffer(buf)
  if ok then
    state.linkstack = result
    vim.bo[buf].modified = false
    vim.notify(string.format('linkstack updated (%d items)', #result))
  else
    vim.notify('Invalid ID buffer: ' .. tostring(result))
  end
end

---Open a buffer to view and edit the stack, its metadata drawn as
---heralds (skg.heralds), as in a view; ':w' validates and updates it
---without touching disk. When the buffer is open with unsaved edits,
---asks before redrawing it over them.
function M.view_linkstack ()
  local name = 'skg://linkstack'
  local buf = nil
  for _, existing in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(existing)
       and vim.api.nvim_buf_get_name(existing) == name then
      buf = existing break end
  end
  if not buf then
    buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_name(buf, name)
  end
  if vim.bo[buf].modified
     and vim.fn.confirm('The linkstack buffer has unsaved edits. Discard them?',
                        '&Yes\n&No', 2) ~= 1 then
    vim.api.nvim_set_current_buf(buf)
    vim.notify("Kept the linkstack buffer's unsaved edits. :w saves them.")
    return end
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_lines(buf, 0, -1, false,
    vim.split(M.format_linkstack_as_org(), '\n'))
  vim.bo[buf].buftype = 'acwrite'
  vim.bo[buf].swapfile = false
  vim.bo[buf].filetype = 'org'
  vim.bo[buf].modified = false
  if not vim.b[buf].skg_linkstack_autocmd then
    vim.b[buf].skg_linkstack_autocmd = true
    vim.api.nvim_create_autocmd('BufWriteCmd', {
      buffer = buf,
      callback = function () M.save_linkstack_buffer(buf) end })
  end
  vim.api.nvim_set_current_buf(buf)
  heralds.enable(buf)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  vim.notify('Edit the linkstack. :w to save changes.')
end

return M
