-- PURPOSE: The view buffer itself: what makes a buffer a view, and
-- its life from the server's text to its closing. Every view opens
-- through 'open_org_buffer_from_text' (from
-- skg.single_root_content_view, skg.text_search, skg.diff_view,
-- skg.view_new_empty), which fills a new buffer named after the name
-- its caller gives (a content view's, "skg://TITLE", from
-- 'content_view_buffer_name'; qualified by skgrepo, or numbered, when
-- taken: 'generate_contentView_buffer'), sets it up ('configure_view_buffer':
-- heralds, link annotations, the keys, the fold model, and ':w'
-- calling skg.save's 'request_save_buffer'), acts on the fold and
-- focus atoms the server sent ('act_on_fold_and_focus_atoms') and
-- records the clean baseline ('capture_clean_baseline'). Editing a
-- view while another holds unsaved edits asks first
-- ('confirm_before_dirtying_another_view'). Closing a view tells the
-- server ('send_close_view'); ':SkgCloseAllSkgBuffers'
-- ('close_all_skg_buffers') closes every view. The buffer also keeps
-- its view ID ('find_buffer_by_view_id') and its perspective
-- ('set_perspective', 'perspective_mode_line').
-- Redrawing an open view is skg.redraw_whole_view's and
-- skg.redraw_delta's; the keys are skg.keymaps's; the fold model is
-- skg.folds's; cycling the perspective is skg.perspective's. The Lua
-- port of elisp/skg-buffer.el.
--
-- Where Emacs uses a derived major mode plus a permanent-local
-- 'skg-view-id', an skg view buffer here is: filetype org (so
-- nvim-orgmode, where installed, highlights it; its folds are
-- skg.folds's own), buftype acwrite (so ':w' fires our BufWriteCmd
-- instead of writing a file -- there is no file),
-- 'vim.b.skg_view_id' as the registry key, and
-- 'vim.b.skg_content_view' marking the buffer as ours. The
-- permanent-local hazard (mode switches wiping the view_id) does not
-- exist: vim.b survives filetype changes.

local heralds = require('skg.heralds')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

-- ── naming ─────────────────────────────────────────────────────────

---Buffer name for a content view of ORG_TEXT; errors if ORG_TEXT has
---no headline. (Elisp wrapped names in asterisks; here the skg://
---scheme plays that role and keeps nvim from treating the name as a
---file path.)
---@param org_text string
---@return string
function M.content_view_buffer_name (org_text)
  local title = M.extract_top_headline_title(org_text)
  if not title then
    error(string.format(
      'skg: content view has no headline (first 200 chars: %s)',
      (org_text or ''):sub(1, 200))) end
  return 'skg://'
         .. M.sanitize_buffer_name(M.normalize_id_links(title))
end

---@param search_terms string
---@return string buffer name for a title search
function M.search_buffer_name (search_terms)
  return 'skg://?' .. M.sanitize_buffer_name(search_terms)
end

---TEXT with org id links shortened for display: every
---[[id:ID][LABEL]] becomes [[LABEL]], for a buffer's name and for a
---title annotation (skg.readable_ids), which then reads as links
---without exposing the ids. Mirrors skg-normalize-id-links.
---@param text string
---@return string
function M.normalize_id_links (text)
  return (text:gsub('%[%[id:[^%]]+%]%[([^%]]+)%]%]', '[[%1]]'))
end

---The title of the first headline in ORG_TEXT, with any leading
---(skg ...) metadata stripped; nil if there is no headline.
---@param org_text string|nil
---@return string|nil
function M.extract_top_headline_title (org_text)
  if not org_text then return nil end
  local after_stars = org_text:match('^%*+ +(.-)[\r]?\n')
                      or org_text:match('^%*+ +(.+)$')
  if not after_stars then
    after_stars = org_text:match('\n%*+ +(.-)[\r]?\n')
                  or org_text:match('\n%*+ +(.+)$') end
  if not after_stars then return nil end
  local split = require('skg.metadata').split_as_stars_metadata_title(
    '* ' .. after_stars)
  -- nil for metadata whose parentheses do not close
  return split and split.title or after_stars
end

---NAME sanitized for use as a buffer name: no nulls or newlines,
---trimmed, truncated to a reasonable length, counted in characters.
---@param name string
---@return string
function M.sanitize_buffer_name (name)
  local cleaned = name:gsub('%z', ''):gsub('[\n\r]', ' ')
  cleaned = vim.trim(cleaned)
  local max_len = 80
  if vim.fn.strchars(cleaned) > max_len then
    return vim.fn.strcharpart(cleaned, 0, max_len - 3) .. '...' end
  return cleaned
end

---The skgrepo of the first headline in ORG_TEXT whose metadata opens
---it, from its '(skgRepos (nodeRepo R))', or nil. Malformed or absent
---metadata gives nil: it must not stop a view from opening. Mirrors
---skg-content-view-repo-name.
---@param org_text string|nil
---@return string|nil
function M.content_view_repo_name (org_text)
  local metadata = require('skg.metadata')
  for line in vim.gsplit(org_text or '', '\n', { plain = true }) do
    if line:match('^%*+ +%(skg[%s%)]') then
      return metadata.first_value_at_path(
        metadata.metadata_on_line(line), { 'skg', 'skgRepos', 'nodeRepo' })
    end
  end
  return nil
end

---BUFFER_NAME with SKGREPO in angle brackets after it.
---@param buffer_name string
---@param skgrepo string
---@return string
function M.repo_qualified_buffer_name (buffer_name, skgrepo)
  return string.format('%s <%s>', buffer_name,
                       M.sanitize_buffer_name(skgrepo))
end

---The buffer named NAME, listed or not, or nil.
---@param name string
---@return integer|nil
function M.buffer_named (name)
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_get_name(buf) == name then return buf end end
  return nil
end

---NAME if no buffer bears it, else NAME<N> for the least N from 2
---that none bears, as Emacs's 'generate-new-buffer-name' does.
---@param name string
---@return string
function M.generate_new_buffer_name (name)
  if not M.buffer_named(name) then return name end
  local suffix = 2
  while M.buffer_named(string.format('%s<%d>', name, suffix)) do
    suffix = suffix + 1 end
  return string.format('%s<%d>', name, suffix)
end

---A new listed buffer named after NAME by 'generate_new_buffer_name',
---as Emacs's 'generate-new-buffer' makes one.
---@param name string
---@param scratch boolean|nil a throwaway buffer ('nvim_create_buf')
---@return integer bufnr
function M.generate_new_buffer (name, scratch)
  local buf = vim.api.nvim_create_buf(true, scratch == true)
  vim.api.nvim_buf_set_name(buf, M.generate_new_buffer_name(name))
  return buf
end

---Rename BUF to NEW_NAME. Neovim keeps the old name on a new unlisted
---buffer, as the alternate file of ':file'; that one is wiped, so
---that the old name is free, as it is after Emacs's 'rename-buffer'.
---@param buf integer
---@param new_name string
function M.rename_buffer (buf, new_name)
  local old_name = vim.api.nvim_buf_get_name(buf)
  vim.api.nvim_buf_set_name(buf, new_name)
  local leftover = M.buffer_named(old_name)
  if leftover and leftover ~= buf and not vim.bo[leftover].buflisted
     and not vim.api.nvim_buf_is_loaded(leftover) then
    vim.api.nvim_buf_delete(leftover, { force = true }) end
end

---A new buffer for a content view named BUFFER_NAME, whose first root
---is of SKGREPO (nil when unknown). When a view from another skgrepo
---holds that name, both are named by their skgrepos
---('repo_qualified_buffer_name'); otherwise a taken name gets a
---numeric suffix ('generate_new_buffer_name'). No buffer is reused or
---overwritten. Mirrors skg--generate-contentView-buffer.
---@param buffer_name string
---@param skgrepo string|nil
---@return integer bufnr
function M.generate_contentView_buffer (buffer_name, skgrepo)
  local existing = M.buffer_named(buffer_name)
  if not existing then return M.generate_new_buffer(buffer_name) end
  local existing_skgrepo = M.buffer_p(existing)
    and vim.b[existing].skg_contentView_initialRoot_repo or nil
  local existing_name = existing_skgrepo
    and M.repo_qualified_buffer_name(buffer_name, existing_skgrepo)
  local new_name = skgrepo
    and M.repo_qualified_buffer_name(buffer_name, skgrepo)
  if existing_skgrepo and skgrepo and existing_skgrepo ~= skgrepo
     and not M.buffer_named(existing_name)
     and not M.buffer_named(new_name) then
    M.rename_buffer(existing, existing_name)
    return M.generate_new_buffer(new_name) end
  return M.generate_new_buffer(buffer_name)
end

-- ── the registry ───────────────────────────────────────────────────

---The buffer whose skg_view_id is VIEW_ID, or nil.
---@param view_id string
---@return integer|nil bufnr
function M.find_buffer_by_view_id (view_id)
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(buf)
       and vim.b[buf].skg_view_id == view_id then
      return buf end
  end
  return nil
end

---Is BUF an skg view buffer? It qualifies if it carries a view ID or
---the content-view marker, both set solely by skg's own view code --
---so a real .skg file the user merely opened never matches (and is
---never reaped by close_all_skg_buffers).
---@param buf integer
---@return boolean
function M.buffer_p (buf)
  return vim.api.nvim_buf_is_valid(buf)
         and (vim.b[buf].skg_view_id ~= nil
              or vim.b[buf].skg_content_view == true)
end

---@return integer[] all skg view buffers
function M.all_skg_buffers ()
  local result = {}
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if M.buffer_p(buf) then table.insert(result, buf) end
  end
  return result
end

---A view is a buffer with a view ID: a content view or search
---results, but not the fork-confirmation buffer.
---@return integer[] views other than BUF with unsaved edits
function M.unsaved_view_buffers (buf)
  local result = {}
  for _, other in ipairs(vim.api.nvim_list_bufs()) do
    if other ~= buf and vim.api.nvim_buf_is_valid(other)
       and vim.b[other].skg_view_id ~= nil
       and vim.bo[other].modified then
      table.insert(result, other) end
  end
  return result
end

---@param buf integer
---@return string exact logical buffer text, including a represented final newline
function M.text (buf)
  return table.concat(
    vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
end

-- ── a view's perspective ───────────────────────────────────────────
--
-- 'vim.b.skg_perspective': this view's perspective, as the server
-- names it on the wire: nil for its root homes (each tree is drawn
-- from its root's home skgrepo), as every fresh view is; "skgrepo
-- NAME" for the skgrepo NAME's, in every tree.
-- 'vim.b.skg_perspective_name': how the server named it ("the
-- perspective of tracy", say), nil for the root homes.
-- 'perspective.cycle_perspective' sets both once the
-- server has switched the view. A save sends the first as
-- (perspective . NAME), so that the server checks and redraws
-- the buffer as it was drawn, and keeps it for the redraws it starts
-- itself, even after a restart. Like every 'vim.b' variable they
-- survive filetype changes, as Emacs's permanent-locals do.

---Record that BUF shows the PERSPECTIVE, the server's wire
---name, which the server calls NAME. The root homes are recorded as
---nil, so that they stay unmarked and unsaid.
---@param buf integer
---@param perspective string|nil
---@param name string|nil
function M.set_perspective (buf, perspective, name)
  local default = perspective == nil or perspective == 'root homes'
  vim.b[buf].skg_perspective = (not default) and perspective or nil
  vim.b[buf].skg_perspective_name = (not default) and name or nil
end

---The statusline's mark for a view shown from a perspective other than
---its root homes: ":the perspective of tracy", say, there, ""
---elsewhere. The client draws no statusline of its own; put
---'%{v:lua.require'skg.buffer'.perspective_mode_line()}' in
---yours (Emacs's mode name reads "SKG:the perspective of tracy", say).
---@param buf integer|nil default the current buffer
---@return string
function M.perspective_mode_line (buf)
  local perspective = vim.b[buf or 0].skg_perspective
  if not perspective then return '' end
  return ':' .. (vim.b[buf or 0].skg_perspective_name or perspective)
end

---Record the normalized text from a successful server replacement.
---@param buf integer
function M.capture_clean_baseline (buf)
  vim.b[buf].skg_clean_baseline = M.text(buf)
  vim.b[buf].skg_clean_baseline_context =
    'skgrepo restriction unavailable'
end

-- ── lifecycle ──────────────────────────────────────────────────────

---Open a new buffer named after BUFFER_NAME ('generate_contentView_buffer'),
---fill it with ORG_TEXT, mark it as an skg view (view_id = VIEW_ID or
---a fresh UUID), enable heralds, arm the lifecycle autocmds, switch to
---it, act on the fold and focus atoms ORG_TEXT carries as a save's
---redraw does ('act_on_fold_and_focus_atoms'), and clear the modified
---flag. The text without those atoms becomes its baseline
---('capture_clean_baseline'). A search run again, whose view ID is
---the same, refills its own buffer, as Emacs's does. The port of
---'skg-open-org-buffer-from-text'.
---@param org_text string
---@param buffer_name string
---@param view_id string|nil
---@return integer bufnr
function M.open_org_buffer_from_text (org_text, buffer_name, view_id)
  local view_id = view_id or M.generate_uuid()
  local skgrepo = M.content_view_repo_name(org_text)
  local same_view = M.buffer_named(buffer_name)
  local buf = (same_view and vim.b[same_view].skg_view_id == view_id)
    and same_view
    or M.generate_contentView_buffer(buffer_name, skgrepo)
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                             vim.split(org_text, '\n'))
  -- A fresh view is drawn from its root homes, even in a search's
  -- buffer that an earlier search of the same terms switched to
  -- another perspective.
  M.set_perspective(buf, nil, nil)
  vim.b[buf].skg_contentView_initialRoot_repo = skgrepo
  M.configure_view_buffer(buf, view_id)
  vim.api.nvim_set_current_buf(buf)
  M.act_on_fold_and_focus_atoms(buf, nil)
  vim.bo[buf].modified = false
  M.capture_clean_baseline(buf)
  return buf
end

---Act on the fold and focus atoms in BUF's text, removing them: move
---the cursor to the focused headline (the first line when none is),
---fold what the 'folded' and 'bodyFolded' atoms mark, then call
---PLACE_CURSOR, when given, with the cursor on the focused headline.
---Folds live on windows, so this runs in the first window showing BUF;
---an undisplayed buffer still loses its atoms, having no fold state to
---restore them into.
---@param buf integer
---@param place_cursor fun()|nil
function M.act_on_fold_and_focus_atoms (buf, place_cursor)
  local focus = require('skg.focus')
  local folds = require('skg.folds')
  local window = M.first_window_showing(buf)
  local function act_on_atoms ()
    folds.show_all()
    -- Focus first, while everything is visible.
    focus.goto_focused_headline()
    focus.remove_focused_metadata()
    local cursor = vim.api.nvim_win_get_cursor(0)
    folds.fold_marked_headlines()
    folds.remove_folded_metadata()
    vim.api.nvim_win_set_cursor(0, cursor)
    if place_cursor then place_cursor() end
  end
  if window then
    vim.api.nvim_win_call(window, act_on_atoms)
  else
    vim.api.nvim_buf_call(buf, act_on_atoms)
  end
end

---The first window, in 'nvim_list_wins' order, showing BUF, or nil.
---A whole redraw sets the folds of this one.
---@param buf integer
---@return integer|nil
function M.first_window_showing (buf)
  for _, window in ipairs(vim.api.nvim_list_wins()) do
    if vim.api.nvim_win_get_buf(window) == buf then return window end end
  return nil
end

---Buffer-local setup shared by every server-fed view.
---@param buf integer
---@param view_id string
function M.configure_view_buffer (buf, view_id)
  vim.b[buf].skg_view_id = view_id
  vim.b[buf].skg_content_view = true
  vim.bo[buf].buftype = 'acwrite'
  vim.bo[buf].swapfile = false
  vim.bo[buf].bufhidden = 'hide'
  vim.bo[buf].filetype = 'org'
  -- The server owns this text's shape; never let an indent expression
  -- reflow it (the analog of setting org-adapt-indentation to nil).
  vim.bo[buf].indentexpr = ''
  vim.bo[buf].autoindent = false
  heralds.enable(buf)
  -- Ask for a skgrepo after org's insert-heading actions.
  require('skg.sexpr_edit').wrap_org_insert_heading_actions()
  -- Keep the metadata through org's TODO commands.
  require('skg.metadata').wrap_org_todo_actions()
  require('skg.link_annotations').enable(buf)
  require('skg.keymaps').attach_content_view(buf)
  do -- The skg fold model, on every window that shows this buffer.
    local folds = require('skg.folds')
    for _, win in ipairs(vim.api.nvim_list_wins()) do
      if vim.api.nvim_win_get_buf(win) == buf then
        folds.set_up_window(win) end
    end
  end
  if not vim.b[buf].skg_lifecycle_autocmds then
    vim.b[buf].skg_lifecycle_autocmds = true
    vim.api.nvim_create_autocmd('BufWinEnter', {
      buffer = buf,
      callback = function ()
        require('skg.folds').set_up_window(
          vim.api.nvim_get_current_win())
      end })
    vim.api.nvim_create_autocmd({ 'BufDelete', 'BufWipeout' }, {
      buffer = buf,
      callback = function () M.send_close_view(buf) end })
    -- on_lines, unlike the BufModifiedSet autocmd, fires for every
    -- edit to every buffer, not only the current one.
    vim.api.nvim_buf_attach(buf, false, {
      on_lines = function ()
        if not vim.b[buf].skg_dirtiness_check_scheduled then
          vim.b[buf].skg_dirtiness_check_scheduled = true
          vim.schedule(function ()
            if vim.api.nvim_buf_is_valid(buf) then
              vim.b[buf].skg_dirtiness_check_scheduled = false
              M.confirm_before_dirtying_another_view(buf) end
          end) end
      end })
    vim.api.nvim_create_autocmd('BufWriteCmd', {
      buffer = buf,
      callback = function ()
        local ok, save = pcall(require, 'skg.save')
        if ok then
          require('skg.keymaps').call_showing_refusal(
            save.request_save_buffer)
        else vim.notify('skg: save is not available: '
                        .. tostring(save)) end
      end })
  end
end

---Run soon after any edit to BUF. If BUF has become dirty since it
---was last clean, and another view already has unsaved edits, ask
---Emacs's question; no restores BUF's clean baseline. The nearest
---Neovim has to Emacs's first-change-hook confirmation, which refuses
---the edit, asks, and replays it on yes: nvim has no hook that can
---refuse an edit before it happens, so this asks after it, and undoes
---it on no. Skg's own rewrites of view text end clean, so they never
---ask.
---@param buf integer
function M.confirm_before_dirtying_another_view (buf)
  if not vim.bo[buf].modified then
    vim.b[buf].skg_dirtiness_vetted = false
    return end
  if vim.b[buf].skg_dirtiness_vetted
     or vim.b[buf].skg_view_id == nil then
    return end
  vim.b[buf].skg_dirtiness_vetted = true -- ask at most once per dirty spell
  if #M.unsaved_view_buffers(buf) == 0 then return end
  local keep = vim.fn.confirm(
    'WARNING: Another buffer has unsaved edits. If you edit this one'
    .. ' as well, your edits could clobber each other. Edit anyway?',
    '&Yes\n&No', 2) == 1
  if not keep then M.revert_to_clean_baseline(buf) end
end

---Replace BUF's text with its clean baseline and mark it unmodified,
---keeping the cursor as near as possible to where it was.
---@param buf integer
function M.revert_to_clean_baseline (buf)
  local baseline = vim.b[buf].skg_clean_baseline
  if baseline == nil then
    vim.notify('skg: cannot cancel the edit: this view has no clean'
               .. ' baseline. Undo it by hand.', vim.log.levels.ERROR)
    return end
  if vim.api.nvim_get_current_buf() == buf then vim.cmd('stopinsert') end
  local cursors = {}
  for _, win in ipairs(vim.api.nvim_list_wins()) do
    if vim.api.nvim_win_get_buf(win) == buf then
      cursors[win] = vim.api.nvim_win_get_cursor(win) end
  end
  vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                             vim.split(baseline, '\n'))
  vim.bo[buf].modified = false
  vim.b[buf].skg_dirtiness_vetted = false
  local line_count = vim.api.nvim_buf_line_count(buf)
  for win, cursor in pairs(cursors) do
    pcall(vim.api.nvim_win_set_cursor, win,
          { math.min(cursor[1], line_count), cursor[2] })
  end
  vim.notify('Edit cancelled')
end

---Tell the server to drop BUF's view. Fire-and-forget; a dead
---connection makes it a no-op.
---@param buf integer
function M.send_close_view (buf)
  M.send_close_view_id(vim.api.nvim_buf_is_valid(buf)
                       and vim.b[buf].skg_view_id or nil)
end

---Tell the server to drop the view VIEW_ID. Fire-and-forget; a dead
---connection makes it a no-op.
---@param view_id string|nil
function M.send_close_view_id (view_id)
  if view_id and state.tcp and not state.tcp:is_closing() then
    local request = sexpr.to_string({
      sexpr.pair(sexpr.symbol('request'), 'close view'),
      sexpr.pair(sexpr.symbol('view-id'), view_id) }) .. '\n'
    pcall(function () state.tcp:write(request) end)
  end
end

---Kill all skg view buffers (see buffer_p for what counts), clearing
---each one's modified flag first -- stale views are not worth saving.
---Each kill triggers send_close_view via the lifecycle autocmd. No
---window closes ('kill_buffer').
function M.close_all_skg_buffers ()
  local bufs = M.all_skg_buffers()
  for _, buf in ipairs(bufs) do
    vim.bo[buf].modified = false
    M.kill_buffer(buf)
  end
  vim.notify(string.format('Closed %d skg buffer(s).', #bufs))
end

---Wipe BUF, discarding its edits, as Emacs's 'kill-buffer' kills one:
---the layout stays, each window that showed it showing another buffer
---('replacement_buffer').
---@param buf integer
function M.kill_buffer (buf)
  for _, window in ipairs(vim.fn.win_findbuf(buf)) do
    vim.api.nvim_win_set_buf(window, M.replacement_buffer(window, buf)) end
  vim.api.nvim_buf_delete(buf, { force = true })
end

---The buffer WINDOW shows once BUF is killed, as Emacs's
---'switch-to-prev-buffer' picks it: the window's alternate buffer,
---else the listed buffer used most recently, else a new empty one.
---@param window integer
---@param buf integer
---@return integer
function M.replacement_buffer (window, buf)
  local function usable (other)
    return other > 0 and other ~= buf and vim.api.nvim_buf_is_valid(other)
           and vim.bo[other].buflisted end
  local alternate = vim.api.nvim_win_call(window, function ()
    return vim.fn.bufnr('#') end)
  if usable(alternate) then return alternate end
  local most_recent, last_used = nil, -1
  for _, info in ipairs(vim.fn.getbufinfo({ buflisted = 1 })) do
    if usable(info.bufnr) and info.lastused > last_used then
      most_recent, last_used = info.bufnr, info.lastused end end
  return most_recent or vim.api.nvim_create_buf(true, false)
end

---A v4-format UUID, the analog of org-id-uuid. Built from OS-level
---randomness (an unseeded math.random would repeat across editor
---processes, and view IDs must not collide between clients).
---@return string
function M.generate_uuid ()
  local bytes = { vim.uv.random(16):byte(1, 16) }
  bytes[7] = bytes[7] % 16 + 64  -- version 4
  bytes[9] = bytes[9] % 64 + 128 -- variant 10
  local hex = {}
  for _, byte in ipairs(bytes) do
    table.insert(hex, string.format('%02x', byte)) end
  local s = table.concat(hex)
  return string.format('%s-%s-%s-%s-%s',
    s:sub(1, 8), s:sub(9, 12), s:sub(13, 16), s:sub(17, 20),
    s:sub(21, 32))
end

return M
