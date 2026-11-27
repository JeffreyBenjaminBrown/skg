-- PURPOSE: Turn a branch into a link, or a link into a branch, then
-- save; and jump to the biggest branch. <localleader>ml (':SkgReplaceContentWithLink',
-- 'replace_content_with_link') replaces the branch at point with a
-- link to its root; <localleader>mc (':SkgReplaceLinkWithContent',
-- 'replace_link_with_content') replaces a leaf holding one ID link
-- with a headline of the linked node, requesting its editable view.
-- Both require an owned, editable viewparent ('check_container').
-- <localleader>gb (':SkgGotoBiggestBranch', 'goto_biggest_branch')
-- only moves the cursor, to the sibling or child with the most
-- viewdescendants. 'immediate_viewchildren' also serves
-- skg.processed. The Lua port of elisp/skg-modify-graph.el.

local config = require('skg.config')
local focus = require('skg.focus')
local id_search = require('skg.id_search')
local metadata = require('skg.metadata')

local M = {}

---Org bracket link in a headline title, target and optional label
---captured. (The general form, not only id links.)
M.headline_org_link_pattern = '%[%[([^%]]+)%]%[?([^%]]*)%]?%]'

-- ── goto-biggest-branch ────────────────────────────────────────────

---Go to the sibling, or child, with the most viewdescendants: if the
---node at point has siblings, consider the node and its siblings;
---otherwise its immediate children. Intentionally an org outline
---heuristic, not a precise graph-content query.
function M.goto_biggest_branch ()
  local candidates = M.biggest_branch_candidates()
  local best_line, best_count = nil, -1
  for _, line in ipairs(candidates) do
    local count = M.org_descendant_count(line)
    if count > best_count then
      best_line, best_count = line, count end
  end
  vim.api.nvim_win_set_cursor(0, { best_line, 0 })
  vim.notify(string.format('Biggest branch has %d viewdescendant(s).',
                           best_count))
end

---@return integer[] candidate headline lines
function M.biggest_branch_candidates ()
  local line = focus.owning_headline_line()
  if not line then error('Not in an org headline or body') end
  local level = metadata.outline_level(line)
  local siblings = M.same_level_headlines_in_parent_subtree(line, level)
  if #siblings > 1 then return siblings end
  local children = M.headlines_with_level_between(
    level + 1, line, M.subtree_end(line))
  if #children == 0 then
    error('This branch has no siblings or children') end
  return children
end

---The lines of the headlines one level below the one at LINE, its
---immediate viewchildren. Mirrors skg--immediate-viewchildren.
---@param line integer
---@return integer[]
function M.immediate_viewchildren (line)
  return M.headlines_with_level_between(
    metadata.outline_level(line) + 1, line, M.subtree_end(line))
end

---The last line of the subtree rooted at LINE (inclusive).
---@param line integer
---@return integer
function M.subtree_end (line)
  local after = metadata.next_headline_after_subtree(line)
  if after then return after - 1 end
  return vim.api.nvim_buf_line_count(0)
end

---@param line integer a headline
---@param level integer its level
---@return integer[] headlines of LEVEL within the parent's subtree
---(or the whole buffer when there is no parent)
function M.same_level_headlines_in_parent_subtree (line, level)
  local parent = metadata.parent_headline_line(line, level)
  local first, last
  if parent then
    first = parent
    last = M.subtree_end(parent)
  else
    first = 1
    last = vim.api.nvim_buf_line_count(0) end
  return M.headlines_with_level_between(level, first, last)
end

---@param level integer
---@param first integer
---@param last integer
---@return integer[]
function M.headlines_with_level_between (level, first, last)
  local lines = {}
  for line = first, last do
    if metadata.outline_level(line) == level then
      table.insert(lines, line) end
  end
  return lines
end

---@param line integer a headline
---@return integer how many viewdescendant headlines sit under it
function M.org_descendant_count (line)
  local count = 0
  for candidate = line + 1, M.subtree_end(line) do
    if metadata.at_headline_p(candidate) then count = count + 1 end
  end
  return count
end

-- ── shared guards for the two replacements ─────────────────────────

---Metadata of the viewparent of the headline at LINE; errors when
---there is none or it is not an occurrence.
---@param line integer
---@return any
function M.container_data (line)
  local level = metadata.outline_level(line)
  local parent = metadata.parent_headline_line(line, level)
  if not parent then
    error('Cannot replace this branch with a link:'
          .. ' node has no container') end
  local sexp = metadata.metadata_sexp_at_line_or_nil(parent)
  if not metadata.occurrence_sexp_p(sexp) then
    error('Cannot replace this branch with a link:'
          .. ' container is not an occurrence') end
  return sexp
end

---Error unless CONTAINER_SEXP is an editable container: it has a skgrepo,
---is owned, and is editable.
---@param container_sexp any
function M.check_container (container_sexp)
  local skgrepo = metadata.node_repo(container_sexp)
  if not skgrepo then
    error('Cannot replace this branch with a link:'
          .. ' container has no repo') end
  local owned = config.owned_repos() or {}
  local is_owned = false
  for _, name in ipairs(owned) do
    if name == skgrepo then is_owned = true break end
  end
  if not is_owned then
    error('Cannot replace this branch with a link:'
          .. ' container repo is not owned: ' .. skgrepo) end
  if metadata.node_write_protected_p(container_sexp) then
    error('Cannot replace this branch with a link:'
          .. ' container is write-protected') end
end

-- ── replace content with link ──────────────────────────────────────

---What M.replace_content_with_link asks before replacing a branch
---whose root's title already contains a link.
M.link_title_into_link_question =
  "Are you sure you want to make that title, which contains a link, into a link? (There's nothing wrong with that, and sometimes it's appropriate, but it can be confusing.)"

---Replace the branch at point with a link to its former root, then
---save. The root must be an existing occurrence with an ID; its
---viewparent must be an editable, owned occurrence. Asks before
---proceeding when the title already contains a link.
function M.replace_content_with_link ()
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline') end
  vim.api.nvim_win_set_cursor(0, { line, 0 })
  local sexp = metadata.metadata_sexp_at_line_or_nil(line)
  if not metadata.occurrence_sexp_p(sexp) then
    error('Cannot replace this branch with a link:'
          .. ' it is not an occurrence') end
  local gnid = metadata.node_id(sexp)
  if not gnid then
    error('Cannot replace this branch with a link:'
          .. ' node has no ID') end
  M.check_container(M.container_data(line))
  local split = metadata.split_as_stars_metadata_title(
    metadata.line_text(line))
  if split.title:find(M.headline_org_link_pattern) then
    if #vim.api.nvim_list_uis() > 0 then
      local answer = require('skg.picker').y_or_n(M.link_title_into_link_question)
      if answer == nil then return end -- Esc, as C-g in Emacs
      if not answer then error('Canceled') end
    end
  end
  local label = M.read_link_label(
    M.replace_headline_links_with_labels(split.title))
  if label == nil then return end
  local replacement = string.format('%s[[id:%s][%s]]',
                                    split.stars, gnid, label)
  vim.api.nvim_buf_set_lines(0, line - 1, M.subtree_end(line), false,
                             { replacement })
  require('skg.save').request_save_buffer()
end

---TITLE with each org bracket link replaced by its label (or target
---when label-less).
---@param title string
---@return string
function M.replace_headline_links_with_labels (title)
  return (title:gsub('%[%[([^%]]+)%]%[([^%]]+)%]%]', '%2')
              :gsub('%[%[([^%]]+)%]%]', '%1'))
end

-- What 'vim.fn.input' gives when Esc leaves it.
local input_cancelled = '\0skg: cancelled'

---Prompt for a link label, the input starting as DEFAULT_LABEL, as
---Emacs's 'read-string' with it as the initial input; headless runs
---take the default. Nil when Esc leaves the prompt, as C-g quits the
---Emacs command.
---@param default_label string
---@return string|nil
function M.read_link_label (default_label)
  if #vim.api.nvim_list_uis() == 0 then return default_label end
  local answer = vim.fn.input({ prompt = 'Link label: ',
                                default = default_label,
                                cancelreturn = input_cancelled })
  if answer == input_cancelled then return nil end
  return answer
end

-- ── replace link with content ──────────────────────────────────────

---Replace the leaf at point with content linked from that leaf, then
---save. The leaf must have exactly one org bracket link in its title
---plus body, no viewdescendants, and an editable, owned occurrence
---viewparent; the link must be an id link. Warns when the leaf
---already had an ID (the old node may become an orphan graphnode).
function M.replace_link_with_content ()
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline') end
  vim.api.nvim_win_set_cursor(0, { line, 0 })
  local container = M.container_data(line)
  local node_gnid = metadata.node_id(
    metadata.metadata_sexp_at_line_or_nil(line) or {})
  local link = M.single_link_in_leaf(line)
  M.check_container(container)
  if node_gnid then
    vim.notify(string.format(
      'Warning: replacing existing node %s may have created an orphan graphnode',
      node_gnid))
  end
  local split = metadata.split_as_stars_metadata_title(
    metadata.line_text(line))
  local replacement = string.format(
    '%s(skg node (gnid %s) writeProtected (viewRequests editableView)) %s',
    split.stars, link.id, link.label or link.id)
  vim.api.nvim_buf_set_lines(0, line - 1, M.subtree_end(line), false,
                             { replacement })
  require('skg.save').request_save_buffer()
end

---Every org bracket link in TEXT, in order, each { target, label },
---the label nil when the link has none: as Emacs's 'skg--links-in-text'
---finds them, a repeated link counted each time it stands.
---@param text string
---@return table[]
function M.links_in_text (text)
  local links = {}
  local position = 1
  while true do
    local start = text:find('[[', position, true)
    if not start then return links end
    local target, label, after =
      text:match('^%[%[([^%]]+)%]%[([^%]]+)%]%]()', start)
    if not target then
      target, after = text:match('^%[%[([^%]]+)%]%]()', start) end
    if target then
      table.insert(links, { target = target, label = label })
      position = after
    else
      position = start + 1 end
  end
end

---The single org bracket link in the leaf at LINE; errors when the
---node has descendants, when there is not exactly one link, or when
---it is not an id link.
---@param line integer
---@return table {id, label}
function M.single_link_in_leaf (line)
  local level = metadata.outline_level(line)
  local next_headline = metadata.next_headline_line(line)
  if next_headline and next_headline <= M.subtree_end(line)
     and (metadata.outline_level(next_headline) or 0) > level then
    error('Cannot replace link with content:'
          .. ' node has viewdescendants') end
  local split = metadata.split_as_stars_metadata_title(
    metadata.line_text(line))
  local body_lines = vim.api.nvim_buf_get_lines(
    0, line, M.subtree_end(line), false)
  local links = M.links_in_text(
    split.title .. '\n' .. table.concat(body_lines, '\n'))
  if #links ~= 1 then
    error(string.format(
      'Cannot replace link with content:'
      .. ' expected exactly one link, found %d', #links)) end
  local link = links[1]
  if link.target:sub(1, 3) ~= 'id:' then
    error('Cannot replace link with content:'
          .. ' the link is not an id link') end
  return { id = link.target:sub(4), label = link.label }
end

return M
