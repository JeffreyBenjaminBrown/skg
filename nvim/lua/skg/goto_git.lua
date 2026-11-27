-- PURPOSE: From a node in a view, jump to git's picture of its .skg
-- file. <localleader>gm (':SkgGotoInGit', 'goto_in_git') asks the
-- server for the file's path ('request_file_path'), opens neogit's
-- status on that skgrepo's gitrepo, and lands on the file in the first
-- section that lists it, saying which, as magit's does
-- ('open_git_status_at_file'). <localleader>gM (':SkgGotoInGitParent',
-- 'goto_in_git_parent') shows the first section of the parent's file
-- instead, as a plain diff buffer, and lands on the first hunk line
-- holding this node's ID ('show_parent_section_at_id').
-- <localleader>Gm and <localleader>GM also close the buffer they were
-- called from. The sections, as magit's, are the file's unstaged,
-- staged and untracked changes, read from 'git status'
-- ('git_sections'). The Lua port of elisp/skg-request-file-path.el,
-- re-targeted: neogit (baked into the docker image) plays magit for
-- the status jump; the parent variant's land-on-the-ID-line has no
-- neogit API, so it opens a plain buffer of the section's diff and
-- searches there -- same information, different chrome
-- ('docs/nvim-client-deviations.org', "The git jumps").

local client = require('skg.client')
local config = require('skg.config')
local id_search = require('skg.id_search')
local metadata = require('skg.metadata')
local payload = require('skg.payload')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---{id, repo} for the node on the current line, or nil with a
---message.
---@return table|nil
function M.node_info_at_point ()
  local sexp = metadata.metadata_sexp_at_line_or_nil(nil)
  if not sexp then
    vim.notify('No metadata sexp found on this line.')
    return nil end
  local gnid = id_search.extract_id_from_metadata_sexp(sexp)
  if not gnid then
    vim.notify("No id in this line's metadata.")
    return nil end
  local skgrepo = id_search.extract_repo_from_metadata_sexp(sexp)
  if not skgrepo then
    vim.notify('Could not extract id or repo from metadata.')
    return nil end
  return { id = gnid, repo = skgrepo }
end

---{id, repo} for the parent headline's node, or nil with a message.
---@return table|nil
function M.parent_info_at_point ()
  local line = metadata.current_line_number()
  local level = metadata.at_headline_p(line)
                and metadata.outline_level(line) or 999
  local parent = metadata.parent_headline_line(line, level)
  if not parent then
    vim.notify('No parent headline found.')
    return nil end
  local sexp = metadata.metadata_sexp_at_line_or_nil(parent)
  local gnid = sexp and id_search.extract_id_from_metadata_sexp(sexp)
  if not gnid then
    vim.notify('Parent headline has no node metadata.')
    return nil end
  local skgrepo = id_search.extract_repo_from_metadata_sexp(sexp)
  if not (gnid and skgrepo) then
    vim.notify('Could not extract id or repo from parent.')
    return nil end
  return { id = gnid, repo = skgrepo }
end

---Request the on-disk path for ID within REPO; HANDLER receives the
---resolved absolute path (or is not called, with a message shown).
---@param gnid string
---@param skgrepo string
---@param handler fun(resolved_path: string)
function M.request_file_path (gnid, skgrepo, handler)
  state.register_response_handler('get-file-path',
    function (_payload_text, response)
      local content = payload.field_text(response, 'content')
      local path = content and vim.trim(content) or nil
      if not path then
        vim.notify('No path received')
        return end
      if path:sub(1, 5) == 'Error' then
        vim.notify(path)
        return end
      local config_dir =
        vim.fn.fnamemodify(config.config_file_path or '', ':h')
      local resolved = path
      if not path:match('^/') then
        resolved = config_dir .. '/' .. path end
      handler(resolved)
    end, true)
  state.lp_reset()
  client.send_string(sexpr.to_string({
    sexpr.pair(sexpr.symbol('request'), 'get file path'),
    sexpr.pair(sexpr.symbol('id'), gnid),
    sexpr.pair(sexpr.symbol('repo'), skgrepo) }) .. '\n')
end

---The kinds of section, in the order magit's are searched, and the
---heading each has in a status buffer.
M.section_headings = { unstaged = 'Unstaged changes',
                       staged = 'Staged changes',
                       untracked = 'Untracked files' }

---The sections of git status that list the file RESOLVED_PATH, in
---the order Emacs searches magit's: unstaged, staged, untracked. Each
---is {kind, diff}, DIFF the section's diff of the file ('' for an
---untracked file, whose section has no hunks).
---@param resolved_path string
---@return table[]
function M.git_sections (resolved_path)
  local dir = vim.fn.fnamemodify(resolved_path, ':h')
  local file = vim.fn.fnamemodify(resolved_path, ':t')
  local status = vim.fn.systemlist({ 'git', '-C', dir, 'status',
    '--porcelain=v1', '--untracked-files=all', '--', file })
  if vim.v.shell_error ~= 0 then return {} end
  local unstaged, staged, untracked = false, false, false
  for _, line in ipairs(status) do
    local index, worktree = line:sub(1, 1), line:sub(2, 2)
    if index == '?' then untracked = true
    else
      if worktree ~= ' ' then unstaged = true end
      if index ~= ' ' then staged = true end
    end
  end
  local function diff (args)
    local command = { 'git', '-C', dir, 'diff' }
    vim.list_extend(command, args)
    vim.list_extend(command, { '--', file })
    return vim.fn.system(command)
  end
  local sections = {}
  if unstaged then
    table.insert(sections, { kind = 'unstaged', diff = diff({}) }) end
  if staged then
    table.insert(sections, { kind = 'staged', diff = diff({ '--cached' }) }) end
  if untracked then
    table.insert(sections, { kind = 'untracked', diff = '' }) end
  return sections
end

---SECTIONS' kinds, comma-separated, as Emacs lists them.
---@param sections table[]
---@return string
function M.section_kinds (sections)
  return table.concat(vim.tbl_map(function (section)
    return section.kind end, sections), ', ')
end

---What 'goto_in_git' says of the file F, listed in SECTIONS, as
---Emacs's 'skg--magit-goto-handle-response' says it; TOOL names the
---status buffer's program.
---@param file string
---@param sections table[]
---@param tool string
---@return string
function M.goto_in_git_message (file, sections, tool)
  if #sections == 0 then
    return string.format('%s: %s has not changed.', tool, file) end
  if #sections == 1 then
    return string.format('Point is on %s changes.', sections[1].kind) end
  return string.format(
    'Warning: file appears in %d sections (%s); point is on the first (%s).',
    #sections, M.section_kinds(sections), sections[1].kind)
end

---Open a git status view (neogit) for the skgrepo holding RESOLVED_PATH,
---say at once which sections list the file ('goto_in_git_message'),
---and, once neogit has drawn, land on the file in the first. Without
---neogit, show that section as 'show_section' does.
---@param resolved_path string
function M.open_git_status_at_file (resolved_path)
  local dir = vim.fn.fnamemodify(resolved_path, ':h')
  local file = vim.fn.fnamemodify(resolved_path, ':t')
  local sections = M.git_sections(resolved_path)
  local ok, neogit = pcall(require, 'neogit')
  if not ok then
    if #sections > 0 then M.show_section(resolved_path, sections[1]) end
    vim.notify(M.goto_in_git_message(file, sections, 'git'))
    return end
  neogit.open({ cwd = dir, kind = 'tab' })
  vim.notify(M.goto_in_git_message(file, sections, 'neogit'))
  -- Neogit draws asynchronously; land on the file once it has.
  local heading = sections[1] and M.section_headings[sections[1].kind]
  local deadline = vim.uv.now() + 5000
  local function try_focus ()
    if vim.bo.filetype:lower():find('neogit') then
      require('skg.readable_ids').enable(vim.api.nvim_get_current_buf())
      if not heading then return end
      local position = M.line_holding_after(heading, file)
      if position then
        vim.api.nvim_win_set_cursor(0, position)
        return end
    end
    if vim.uv.now() < deadline then vim.defer_fn(try_focus, 100) end
  end
  vim.defer_fn(try_focus, 100)
end

---The {line, col} of the first line of the current buffer holding
---NEEDLE after the first line that begins with HEADING; nil if none.
---@param heading string
---@param needle string
---@return table|nil
function M.line_holding_after (heading, needle)
  local seen_heading = false
  for row, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
    if seen_heading then
      local start = line:find(needle, 1, true)
      if start then return { row, start - 1 } end
    elseif line:sub(1, #heading) == heading then
      seen_heading = true end
  end
  return nil
end

---Show SECTION of the file RESOLVED_PATH in the scratch buffer
---'skg://git-diff/FILE', readable ids on: its heading, as magit heads
---it, then its diff. The cursor is on the heading, which stands for
---magit's file section. Returns the buffer.
---@param resolved_path string
---@param section table {kind, diff}
---@return integer
function M.show_section (resolved_path, section)
  local file = vim.fn.fnamemodify(resolved_path, ':t')
  local name = 'skg://git-diff/' .. file
  local buf = nil
  for _, existing in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_get_name(existing) == name then
      buf = existing break end
  end
  if not buf then
    buf = vim.api.nvim_create_buf(true, true)
    vim.api.nvim_buf_set_name(buf, name)
  end
  local lines = { M.section_headings[section.kind] .. ': ' .. file }
  local diff = section.diff:gsub('\n$', '')
  if diff ~= '' then vim.list_extend(lines, vim.split(diff, '\n')) end
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  vim.bo[buf].filetype = 'diff'
  vim.bo[buf].modifiable = false
  vim.bo[buf].modified = false
  vim.api.nvim_set_current_buf(buf)
  require('skg.readable_ids').enable(buf)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  return buf
end

---Each line (1-based) of the current buffer's hunks, the lines from
---the first '@@' on, holding GNID, once per occurrence, as Emacs
---counts them in magit's hunks.
---@param gnid string
---@return integer[]
function M.hunk_lines_holding (gnid)
  local found, in_hunks = {}, false
  for row, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
    if line:sub(1, 2) == '@@' then in_hunks = true end
    if in_hunks then
      local from = 1
      while true do
        local start, finish = line:find(gnid, from, true)
        if not start then break end
        table.insert(found, row)
        from = finish + 1
      end
    end
  end
  return found
end

---Show the first section of the parent's file RESOLVED_PATH and land
---on the first hunk line holding NODE_ID, saying what Emacs's
---'skg--magit-goto-in-parent-handle-response' says: the section,
---several appearances, other sections, or that the ID is not there.
---@param resolved_path string
---@param node_id string
function M.show_parent_section_at_id (resolved_path, node_id)
  local file = vim.fn.fnamemodify(resolved_path, ':t')
  local sections = M.git_sections(resolved_path)
  if #sections == 0 then
    vim.notify(string.format(
      'Parent file %s has no unstaged, staged, or untracked changes.', file))
    return end
  local first = sections[1]
  M.show_section(resolved_path, first)
  local found = M.hunk_lines_holding(node_id)
  if #found == 0 then
    vim.notify(string.format(
      "%s not found in parent's %s section; point is on the parent file section.%s",
      node_id, first.kind,
      #sections > 1 and string.format(' Parent also appears in: %s.',
        M.section_kinds(vim.list_slice(sections, 2))) or ''))
    return end
  vim.api.nvim_win_set_cursor(0, { found[1], 0 })
  local warnings = {}
  if #found > 1 then
    table.insert(warnings, string.format('ID appears %d times in the %s section',
                                         #found, first.kind)) end
  if #sections > 1 then
    table.insert(warnings, string.format('parent has %d sections (%s)',
                                         #sections, M.section_kinds(sections))) end
  if #warnings > 0 then
    vim.notify(string.format('Point on first appearance. Warning: %s.',
                             table.concat(warnings, '; ')))
  else
    vim.notify(string.format(
      "Point is on first appearance of %s in parent's %s section.",
      node_id, first.kind))
  end
end

---Open the git status view for the node at point's file.
---@return boolean sent whether it sent a request
function M.goto_in_git ()
  local info = M.node_info_at_point()
  if not info then return false end
  M.request_file_path(info.id, info.repo,
                      M.open_git_status_at_file)
  return true
end

---Show the parent's file's first section at the first hunk line
---holding this node's id ('show_parent_section_at_id').
---@return boolean sent whether it sent a request
function M.goto_in_git_parent ()
  local node = M.node_info_at_point()
  if not node then return false end
  local parent = M.parent_info_at_point()
  if not parent then return false end
  M.request_file_path(parent.id, parent.repo, function (path)
    M.show_parent_section_at_id(path, node.id)
  end)
  return true
end

function M.goto_in_git_and_close_this ()
  id_search.goto_then_close(M.goto_in_git)
end

function M.goto_in_git_parent_and_close_this ()
  id_search.goto_then_close(M.goto_in_git_parent)
end

return M
