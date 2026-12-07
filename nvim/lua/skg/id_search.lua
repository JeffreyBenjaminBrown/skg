-- PURPOSE: Find the ID at or near the cursor, hop between IDs, and
-- go to one's node. <localleader>gg (':SkgGotoMostFocused',
-- 'goto_most_focused') visits the nearest ID on the line
-- ('nearest_id': a UUID, headline metadata, an [[id:..]] link or a
-- .skg filename), or, with the cursor on an Org link of another type,
-- opens that file or web link ('open_non_id_link'). It goes to the
-- node where an open content view shows it nearest a root, and opens
-- a view of it only when none shows it; <localleader>gl
-- (':SkgGotoLeastFocused', 'goto_least_focused') goes to where one
-- shows it farthest from a root; <localleader>gr (':SkgGotoAsRoot',
-- 'goto_as_root') goes to a view that has it as a root, opening one
-- if none does. <localleader>gi ('goto_by_id') visits a typed ID, as
-- 'goto_most_focused' would; with 'G' for 'g'
-- ('goto_most_focused_and_close_this', 'goto_as_root_and_close_this',
-- 'goto_by_id_and_close_this') each also closes the buffer left
-- behind, once the goto has sent a request, asking before the goto if
-- that buffer has unsaved edits ('goto_then_close').
-- <localleader>ni / ]i and <localleader>pi / [i ('id_next',
-- 'id_prev') hop between IDs; <localleader>gv ('goto_viewnode_id')
-- moves to the headline a message names by its viewnode ID. Requesting
-- the view is skg.single_root_content_view's; the linkstack is
-- skg.linkstack's. The Lua port of elisp/skg-id-search.el.
--
-- Positions are (1-based line, 0-based byte column) cursor pairs;
-- matches are byte ranges from Lua patterns.

local content_view = require('skg.single_root_content_view')
local metadata = require('skg.metadata')
local picker = require('skg.picker')
local sexpr = require('skg.sexpr.parse')

local M = {}

---Lua pattern matching [[id:X][label]] links, with captures. The
---label runs to the first ']]' after it, so it may hold a single ']',
---as in [[id:X][[Claude] a title]]: Org and the server read it so.
M.link_pattern = '%[%[id:([^%]]+)%]%[(..-)%]%]'

---TEXT with each [[id:X][LABEL]] replaced by LABEL. Mirrors the
---Rust-side 'replace_each_link_with_its_label'.
---@param text string
---@return string
function M.replace_links_with_labels (text)
  return (text:gsub(M.link_pattern, '%2'))
end

---UUID v4 (any-case hex), as a Lua pattern.
M.uuid_v4_pattern =
  '%x%x%x%x%x%x%x%x%-%x%x%x%x%-4%x%x%x%-[89abAB]%x%x%x%-'
  .. '%x%x%x%x%x%x%x%x%x%x%x%x'

---A .skg filename: valid ID characters ending in '.skg'.
M.skg_filename_pattern = '([%w_%-]+)%.skg'

-- ── what is point on? ──────────────────────────────────────────────

---Scan LINE for PATTERN matches; return the first whose byte range
---contains POS (1-based, inclusive of the end when INCLUSIVE_END).
---@param line string
---@param pattern string
---@param pos integer
---@param inclusive_end boolean|nil
---@return integer|nil start
---@return integer|nil finish
---@return any captures...
function M.match_containing (line, pattern, pos, inclusive_end)
  local search_from = 1
  while true do
    local results = { line:find(pattern, search_from) }
    local start, finish = results[1], results[2]
    if not start then return nil end
    local past_end = inclusive_end and (finish + 1) or finish
    if pos >= start and pos <= past_end then
      return unpack(results) end
    search_from = start + 1
  end
end

---@return table|nil {id, label} when point is in an [[id:..]] link
function M.point_in_link_p ()
  local line = metadata.line_text()
  local pos = vim.api.nvim_win_get_cursor(0)[2] + 1
  local start, _, gnid, label =
    M.match_containing(line, M.link_pattern, pos, false)
  if start then return { id = gnid, label = label } end
  return nil
end

---@return table|nil {id, label} when point is on a bare UUID v4
function M.point_on_uuid_p ()
  local line = metadata.line_text()
  local pos = vim.api.nvim_win_get_cursor(0)[2] + 1
  local start, finish =
    M.match_containing(line, M.uuid_v4_pattern, pos, true)
  if start then
    local gnid = line:sub(start, finish)
    return { id = gnid, label = gnid } end
  return nil
end

---@return table|nil {id, label} when point is on a .skg filename
---(the basename is the id)
function M.point_on_skg_filename_p ()
  local line = metadata.line_text()
  local pos = vim.api.nvim_win_get_cursor(0)[2] + 1
  local search_from = 1
  while true do
    local start, finish, basename =
      line:find(M.skg_filename_pattern, search_from)
    if not start then return nil end
    -- Word-boundary check on the right, as the elisp \b demanded: in
    -- Org, '-' and '_' are no word characters, so 'a.skg-x' ends one.
    local following = line:sub(finish + 1, finish + 1)
    if (following == '' or not following:match('%w'))
       and pos >= start and pos <= finish + 1 then
      return { id = basename, label = line:sub(start, finish) } end
    search_from = start + 1
  end
end

---@param sexp any
---@return boolean does SEXP contain an id under a known shape?
function M.metadata_sexp_contains_id_p (sexp)
  return M.extract_id_from_metadata_sexp(sexp) ~= nil
end

---The kinds whose headline bears an id and a skgrepo: an
---Occurrence and a ghost. Each keeps its id in '(gnid X)' and
---its skgrepo in '(skgRepos (nodeRepo R))', beside its kind atom.
local id_bearing_kinds = { 'node', 'ghost' }

---The first atom at PATH in SEXP, if SEXP is of one of the
---id-bearing kinds; else nil.
---@param sexp any
---@param path string[]
---@return string|nil
local function first_atom_at_path_of_id_bearing_kind (sexp, path)
  if not sexpr.is_list(sexp) then return nil end
  local id_bearing = false
  for _, kind in ipairs(id_bearing_kinds) do
    for i = 2, #sexp do
      if sexp[i] == sexpr.symbol(kind) then id_bearing = true end
    end
  end
  if not id_bearing then return nil end
  return metadata.first_value_at_path(sexp, path)
end

---The id from SEXP, accepting the occurrence and ghost
---shapes. Nil when absent.
---@param sexp any
---@return string|nil
function M.extract_id_from_metadata_sexp (sexp)
  return first_atom_at_path_of_id_bearing_kind(sexp, { 'skg', 'gnid' })
end

---The skgrepo from SEXP, same shapes as the id extractor.
---@param sexp any
---@return string|nil
function M.extract_repo_from_metadata_sexp (sexp)
  return first_atom_at_path_of_id_bearing_kind(
    sexp, { 'skg', 'skgRepos', 'nodeRepo' })
end

---If LINE_NUMBER's line has metadata bearing an id, the 0-based byte
---column of its opening paren; else nil.
---@param line_number integer
---@return integer|nil
function M.metadata_start_on_line (line_number)
  local line = metadata.line_text(line_number)
  local stars = line:match('^(%*+ )%(skg')
  if not stars then return nil end
  local sexp = metadata.metadata_sexp_at_line_or_nil(line_number)
  if sexp and M.metadata_sexp_contains_id_p(sexp) then
    return #stars end
  return nil
end

---@return table|nil {id, label} when point is within id-bearing
---metadata (the label is the headline title)
function M.point_in_metadata_p ()
  local line_number = metadata.current_line_number()
  local start_col = M.metadata_start_on_line(line_number)
  if not start_col then return nil end
  local split = metadata.split_as_stars_metadata_title(
    metadata.line_text(line_number))
  if not split then return nil end
  local pos = vim.api.nvim_win_get_cursor(0)[2] -- 0-based
  local metadata_end = start_col + #split.metadata
  if pos >= start_col and pos < metadata_end then
    local sexp = metadata.metadata_sexp_at_line_or_nil(line_number)
    local gnid = sexp and M.extract_id_from_metadata_sexp(sexp)
    if gnid then return { id = gnid, label = split.title } end
  end
  return nil
end

---@return table|nil {id, label} when point is on any recognized id
function M.id_at_point ()
  return M.point_on_uuid_p()
         or M.point_in_metadata_p()
         or M.point_in_link_p()
         or M.point_on_skg_filename_p()
end

---What 'nearest_id' returns in a .skg file when IDs stand on both
---sides of the cursor.
M.ambiguous = 'ambiguous'

---Whether the current buffer visits a .skg file: the buffers Emacs
---gives 'skg-file-minor-mode'.
---@return boolean
function M.in_skg_file_buffer ()
  return vim.api.nvim_buf_get_name(0):match('%.skg$') ~= nil
end

---Each v4 UUID on the current line, in order, with the 0-based byte
---column where it starts and the one just past its end.
---@return table[] {id, start, finish}
function M.uuid_occurrences_on_line ()
  local line = metadata.line_text()
  local occurrences, from = {}, 1
  while true do
    local start, finish = line:find(M.uuid_v4_pattern, from)
    if not start then return occurrences end
    table.insert(occurrences, { id = line:sub(start, finish),
                                start = start - 1, finish = finish })
    from = finish + 1
  end
end

---The 'nearest_id' rule for a .skg file, whose IDs are the line's bare
---UUIDs: an ID at the cursor wins; a line of one ID needs no proximity;
---when every ID stands on one side of the cursor, the closest; IDs on
---both sides are 'M.ambiguous'. Mirrors
---skg--nearest-uuid-on-line-by-proximity.
---@return table|string|nil
function M.nearest_uuid_on_line_by_proximity ()
  local at_point = M.id_at_point()
  if at_point then return at_point end
  local occurrences = M.uuid_occurrences_on_line()
  local pos = vim.api.nvim_win_get_cursor(0)[2]
  local left, right = {}, {}
  for _, occurrence in ipairs(occurrences) do
    if occurrence.finish <= pos then table.insert(left, occurrence) end
    if occurrence.start >= pos then table.insert(right, occurrence) end
  end
  local function id_of (occurrence)
    return { id = occurrence.id, label = occurrence.id } end
  if #occurrences == 0 then return nil end
  if #occurrences == 1 then return id_of(occurrences[1]) end
  if #right == 0 then return id_of(left[#left]) end
  if #left == 0 then return id_of(right[1]) end
  return M.ambiguous
end

---{id, label} for the nearest id on the current line, or nil, or
---'M.ambiguous'. In a .skg file, the nearest by proximity
---('nearest_uuid_on_line_by_proximity'). Elsewhere: point itself
---first, then the next id (if it stays on this line), then the
---previous. The cursor is always restored.
---@return table|string|nil
function M.nearest_id ()
  if M.in_skg_file_buffer() then
    return M.nearest_uuid_on_line_by_proximity() end
  local result = M.id_at_point()
  if result then return result end
  local saved = vim.api.nvim_win_get_cursor(0)
  local line = saved[1]
  M.id_next()
  local after = vim.api.nvim_win_get_cursor(0)
  if (after[1] ~= saved[1] or after[2] ~= saved[2])
     and after[1] == line then
    result = M.id_at_point() end
  vim.api.nvim_win_set_cursor(0, saved)
  if not result then
    M.id_prev()
    if vim.api.nvim_win_get_cursor(0)[1] == line then
      result = M.id_at_point() end
    vim.api.nvim_win_set_cursor(0, saved)
  end
  return result
end

-- ── motion ─────────────────────────────────────────────────────────

---Move point to the next ID occurrence: the opening paren of
---id-bearing (skg ...) metadata, or the opening bracket of an
---[[id:...]] link, whichever comes first.
function M.id_next ()
  local cursor = vim.api.nvim_win_get_cursor(0)
  local last = vim.api.nvim_buf_line_count(0)
  local candidates = {}
  do -- the next link
    for line_number = cursor[1], last do
      local line = metadata.line_text(line_number)
      local from = line_number == cursor[1] and cursor[2] + 2 or 1
      local start = line:find(M.link_pattern, from)
      if start then
        table.insert(candidates, { line_number, start - 1 })
        break end
    end
  end
  do -- the next metadata
    for line_number = cursor[1], last do
      local col = M.metadata_start_on_line(line_number)
      if col and (line_number > cursor[1] or col > cursor[2]) then
        table.insert(candidates, { line_number, col })
        break end
    end
  end
  local best = M.first_position(candidates)
  if best then vim.api.nvim_win_set_cursor(0, best) end
end

---Move point to the previous ID occurrence. A link counts only if it
---ends before the cursor's character, as Emacs's backward search from
---before point finds it: from inside a link, or just after it, the
---cursor goes to the ID before that link.
function M.id_prev ()
  local cursor = vim.api.nvim_win_get_cursor(0)
  local candidates = {}
  do -- the previous link
    for line_number = cursor[1], 1, -1 do
      local line = metadata.line_text(line_number)
      local limit = line_number == cursor[1] and cursor[2] - 1 or #line
      local found = nil
      local from = 1
      while true do
        local start, finish = line:find(M.link_pattern, from)
        if not start or finish > limit then break end
        found = start - 1
        from = start + 1
      end
      if found then
        table.insert(candidates, { line_number, found })
        break end
    end
  end
  do -- the previous metadata
    for line_number = cursor[1], 1, -1 do
      local col = M.metadata_start_on_line(line_number)
      if col and (line_number < cursor[1] or col < cursor[2]) then
        table.insert(candidates, { line_number, col })
        break end
    end
  end
  local best = M.last_position(candidates)
  if best then vim.api.nvim_win_set_cursor(0, best) end
end

---@param positions table[] {line, col} pairs
---@return table|nil the earliest
function M.first_position (positions)
  local best = nil
  for _, position in ipairs(positions) do
    if not best or position[1] < best[1]
       or (position[1] == best[1] and position[2] < best[2]) then
      best = position end
  end
  return best
end

---@param positions table[] {line, col} pairs
---@return table|nil the latest
function M.last_position (positions)
  local best = nil
  for _, position in ipairs(positions) do
    if not best or position[1] > best[1]
       or (position[1] == best[1] and position[2] > best[2]) then
      best = position end
  end
  return best
end

-- ── goto ───────────────────────────────────────────────────────────

---The target of the Org bracket link ('[[TARGET]]' or
---'[[TARGET][LABEL]]') whose brackets enclose the cursor, when its
---type is not id; else nil.
---@return string|nil
function M.non_id_bracket_link_target_at_point ()
  local line = metadata.line_text()
  local pos = vim.api.nvim_win_get_cursor(0)[2] + 1
  local start, _, inner =
    M.match_containing(line, '%[%[(.-)%]%]', pos, false)
  if not start then return nil end
  local target = inner:match('^([^%]]*)')
  if target:match('^id:') then return nil end
  return target
end

---Whether TARGET, an Org link's target without a type, names a path,
---as Org reads one: it starts with '/', '~', './' or '../'. Any other
---untyped target ('*Heading', fuzzy text) is a search, not a path.
---@param target string
---@return boolean
function M.untyped_target_is_path (target)
  return target:match('^[/~]') ~= nil or target:match('^%.%.?/') ~= nil
end

---The folder a relative file link in the current buffer is read
---against, as Emacs reads it against the buffer's 'default-directory':
---the folder of the file the buffer visits, else the current one.
---@return string
function M.relative_link_folder ()
  local name = vim.api.nvim_buf_get_name(0)
  if vim.bo.buftype == '' and name ~= '' then
    return vim.fn.fnamemodify(name, ':p:h') end
  return vim.fn.getcwd()
end

---Open TARGET, an Org link's target that is not an id: a 'file:' link
---or an untyped path ('untyped_target_is_path') with ':edit' (a
---relative one from the buffer's folder, 'relative_link_folder'), an
---'http:' or 'https:' URL with 'vim.ui.open'. Anything else (another
---type, or an untyped search such as '*Heading') is refused with a
---message.
---@param target string
---@return boolean opened whether it opened something
function M.open_non_id_link (target)
  local link_type, rest = target:match('^(%a[%w+.-]*):(.*)$')
  if link_type == 'http' or link_type == 'https' then
    vim.ui.open(target)
    return true end
  if link_type == 'file'
     or (link_type == nil and M.untyped_target_is_path(target)) then
    local path = vim.fs.normalize((
      (link_type == 'file' and rest or target)
        :gsub('::.*$', '') )) -- Org's 'file:PATH::SEARCH'
    if not path:match('^/') then
      path = M.relative_link_folder() .. '/' .. path end
    vim.cmd.edit(vim.fn.fnameescape(vim.fs.normalize(path)))
    return true end
  vim.notify('skg follows id:, file: and web links only.')
  return false
end

---Go to the node of the nearest ID on the current line, where an
---open content view shows it nearest a root: the occurrence fewest
---levels below a root, in any open content view (a line among a
---node's containers does not count, and neither does a buffer of the
---diff view). When no open content view shows the node, open a view of
---it, in which the node itself is the raw root; recursive content may
---still use mirror substitution. In a .skg file, IDs on both sides of
---the cursor are ambiguous: it says so and visits nothing. When the
---cursor is inside an Org bracket link whose type is not id (a file:
---or https: link, say), in an Org buffer, open that link instead
---('open_non_id_link').
---@return boolean sent whether it sent a request or opened a link
function M.goto_most_focused ()
  return M.goto_reusing('most-focused')
end

---Like M.goto_most_focused, but go to where an open content view
---shows the node farthest from a root.
---@return boolean sent whether it sent a request or opened a link
function M.goto_least_focused ()
  return M.goto_reusing('least-focused')
end

---Like M.goto_most_focused, but go to the node only where it is a
---root of an open content view, and open a view of it when it is a
---root of none, however many views show it elsewhere.
---@return boolean sent whether it sent a request or opened a link
function M.goto_as_root ()
  return M.goto_reusing(nil)
end

---What the three gotos share: open the non-id link at the cursor, or
---else go to the node of the nearest ID on the line, asking the server
---to reuse REUSE_OCCURRENCE
---(skg.single_root_content_view's
---'request_single_root_content_view_from_id').
---@param reuse_occurrence string|nil 'most-focused', 'least-focused', or nil
---@return boolean sent whether it sent a request or opened a link
function M.goto_reusing (reuse_occurrence)
  local link_target = vim.bo.filetype == 'org'
    and M.non_id_bracket_link_target_at_point()
  if link_target then return M.open_non_id_link(link_target) end
  local result = M.nearest_id()
  if result == M.ambiguous then
    vim.notify('Point sits between IDs; move onto (or nearer to) one.')
    return false end
  if result then
    vim.notify('Visiting node: ' .. result.id)
    content_view.request_single_root_content_view_from_id(
      result.id, nil, nil, nil, reuse_occurrence)
    return true
  end
  vim.notify('No ID found on this line')
  return false
end

---Go to the node ID, prompting when not given, as
---M.goto_most_focused goes to the node of an ID at the cursor; with
---AS_ROOT, as M.goto_as_root does. A blank ID, or Esc at the prompt,
---sends nothing.
---@param gnid string|nil
---@param as_root boolean|nil
---@return boolean sent whether it sent a request
function M.goto_by_id (gnid, as_root)
  gnid = gnid or picker.read_string('Node ID: ')
  if gnid == nil or vim.trim(gnid) == '' then return false end
  vim.notify('Visiting node: ' .. gnid)
  content_view.request_single_root_content_view_from_id(
    gnid, nil, nil, nil, (not as_root) and 'most-focused' or nil)
  return true
end

---Open a view rooted at GNID, prompting when not given, even where an
---open view shows it: only a view already rooted at it is reused.
---Mirrors skg-goto-by-id-as-root.
---@param gnid string|nil
---@return boolean whether it sent a request
function M.goto_by_id_as_root (gnid)
  return M.goto_by_id(gnid, true)
end

---Move the cursor to the headline carrying VIEWNODE_ID, prompting
---when not given. A message names a headline by its viewnode ID, which
---the headline's metadata carries as '(vnid X)'. The search reads the
---buffer text, so it finds the ID while heralds conceal the metadata.
---Mirrors skg-goto-viewnode-id.
---@param viewnode_id string|nil
---@return integer|nil the headline's line (1-based), or nil when no headline carries the ID
function M.goto_viewnode_id (viewnode_id)
  viewnode_id = viewnode_id or picker.read_string('Viewnode ID: ')
  if viewnode_id == nil then return nil end -- Esc, as C-g in Emacs
  viewnode_id = vim.trim(viewnode_id)
  local needle = '(vnid ' .. viewnode_id .. ')'
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  for line_number, line in ipairs(lines) do
    if line:match('^%*+ %(skg ') and line:find(needle, 1, true) then
      vim.cmd("normal! m'") -- so that '' returns
      vim.api.nvim_win_set_cursor(0, { line_number, 0 })
      vim.cmd('silent! normal! zv') -- open the folds hiding it
      return line_number
    end
  end
  vim.notify('No headline here carries viewnode ID ' .. viewnode_id)
  return nil
end

---If point is on an [[id:..][label]] link, visit that id.
function M.visit_link ()
  local hit = M.point_in_link_p()
  if hit then
    vim.notify('Visiting node: ' .. hit.id)
    content_view.request_single_root_content_view_from_id(hit.id)
  else
    vim.notify('Point not on a link')
  end
end

---Run GOTO_FN; when it returns true (it sent a request), close the
---buffer it was called from, if that is still valid. When that buffer
---has unsaved edits, ask BEFORE the goto whether to close it, so that
---no view arrives while the question waits; on no, the goto still runs
---and the buffer stays; Esc at the question, as C-g in Emacs, does
---neither. When the goto went nowhere, the buffer stays, and the
---goto's own message says why. The '*_and_close_this' functions here
---and in skg.goto_git use it.
---@param goto_fn fun(): boolean the goto to run before closing this buffer
function M.goto_then_close (goto_fn)
  local buf = vim.api.nvim_get_current_buf()
  local window = vim.api.nvim_get_current_win()
  local close = M.may_close_buffer(buf)
  if close == nil then return end
  require('skg.state').goto_window = nil
  if goto_fn() then
    if close then
      M.close_buffer(buf)
      require('skg.state').goto_window = window
    else vim.notify('Kept ' .. M.buffer_name_for_messages(buf)
                    .. ': it has unsaved edits') end
  end
end

---BUF's name as a message names it, as Emacs's 'buffer-name' would: a
---file's name without its folder; any other buffer's whole name.
---@param buf integer
---@return string
function M.buffer_name_for_messages (buf)
  local name = vim.api.nvim_buf_get_name(buf)
  if vim.bo[buf].buftype == '' and name ~= '' then
    return vim.fn.fnamemodify(name, ':t') end
  return name
end

---Whether BUF may be closed: true when it has no unsaved edits worth
---asking about, else the answer to a 'yes_or_no' question, nil on
---Esc. Only a view or a buffer visiting a file has edits to lose;
---another buffer can be modified with nothing to save, and is not
---asked about.
---@param buf integer
---@return boolean|nil
function M.may_close_buffer (buf)
  if not vim.bo[buf].modified then return true end
  local is_view = vim.b[buf].skg_view_id ~= nil
  local visits_file = vim.bo[buf].buftype == ''
    and vim.api.nvim_buf_get_name(buf) ~= ''
  if not (is_view or visits_file) then return true end
  return picker.yes_or_no('This ' .. (is_view and 'view' or 'buffer')
                          .. ' has unsaved edits. Close it anyway? ')
end

---Close BUF if it is valid, discarding its edits; no window closes.
---@param buf integer
function M.close_buffer (buf)
  if not vim.api.nvim_buf_is_valid(buf) then return end
  vim.bo[buf].modified = false
  require('skg.buffer').kill_buffer(buf)
end

function M.goto_most_focused_and_close_this ()
  M.goto_then_close(M.goto_most_focused)
end

function M.goto_as_root_and_close_this ()
  M.goto_then_close(M.goto_as_root)
end

---Ask for the ID first (when not given), then, as 'goto_then_close'
---says, about closing; Esc at the ID prompt does nothing.
---@param gnid string|nil
function M.goto_by_id_and_close_this (gnid)
  gnid = gnid or picker.read_string('Node ID: ')
  if gnid == nil then return end
  M.goto_then_close(function () return M.goto_by_id(gnid) end)
end

return M
