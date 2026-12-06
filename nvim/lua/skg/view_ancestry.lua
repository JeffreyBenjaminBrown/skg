-- PURPOSE: 'view_ancestry' (':SkgViewAncestry', '<localleader>va'):
-- show, in a new view, only the outline ancestry of the headline at
-- point (parent, grandparent, ... to the root, plus the headline
-- itself). The view, 'skg://Ancestry: TITLE' (or 'skg://Ancestry
-- (vnid X): TITLE', numbered when taken), is an ordinary skg view,
-- opened as an empty one is (skg.buffer's 'open_org_buffer_from_text'),
-- with each node in it write-protected ('write_protected'), so a save
-- there changes nothing of them. Each of its headlines is its source's
-- without TODO keyword, priority, COMMENT or tags, as org's
-- 'org-get-heading' gives it ('bare_heading'). It works from any org
-- buffer; a headline with no metadata stands in the view as a new one
-- would, which a save there would create. The Lua port of
-- elisp/skg-view-ancestry.el.

local buffer = require('skg.buffer')
local focus = require('skg.focus')
local sexpr = require('skg.sexpr.parse')
local metadata = require('skg.metadata')

local M = {}

---The TODO keywords org knows: nvim-orgmode's, else org's default.
---@return string[]
function M.todo_keywords ()
  local ok, keywords = pcall(function ()
    return require('orgmode.config'):get_todo_keywords():keys() end)
  return (ok and type(keywords) == 'table') and keywords
    or { 'TODO', 'DONE' }
end

---The heading of HEADLINE (a headline's text, stars included) as
---'org-get-heading' gives it with each of its NO-* arguments set: no
---leading TODO keyword (one of TODO_KEYWORDS), priority cookie or
---COMMENT, and no trailing tags. Org reads a keyword only right after
---the stars, so one after skg's metadata stays.
---@param headline string
---@param todo_keywords string[]
---@return string
function M.bare_heading (headline, todo_keywords)
  local rest = headline:match('^%*+(.*)$')
  local tags = '[ \t]+:[%w_@#%%:\128-\255]+:[ \t]*$'
  rest = rest:gsub(tags, ''):gsub('[ \t]+$', '')
  for _, keyword in ipairs(todo_keywords) do
    local after = rest:match('^ +' .. vim.pesc(keyword) .. '( .*)$')
      or (rest:match('^ +' .. vim.pesc(keyword) .. '$') and '')
    if after then rest = after break end
  end
  rest = rest:gsub('^ +%[#.%]', '', 1)
  local heading = rest:gsub('^ +', '')
  return (heading:gsub('^COMMENT ?', '', 1))
end

---The name of the ancestry buffer of the headline HEADLINE: 'skg://Ancestry
---(vnid X): TITLE' when its skg metadata carries (vnid X), else
---'skg://Ancestry: TITLE'. TITLE excludes the metadata; it is the
---whole line where the metadata does not close. Mirrors
---skg-view-ancestry--buffer-name.
---@param headline string
---@return string
function M.buffer_name (headline)
  local split = metadata.split_as_stars_metadata_title(headline)
  local title = split and split.title or headline
  local metadata_sexp = metadata.metadata_on_line(headline)
  local vnid = metadata_sexp and metadata.metadata_vnid(metadata_sexp)
  if vnid then
    return string.format('skg://Ancestry (vnid %s): %s', vnid, title) end
  return 'skg://Ancestry: ' .. title
end

---HEADING, the text of a headline after its stars, with the atom
---'writeProtected' in its metadata, where the server writes it, when
---that metadata names a node. Any other headline's text is returned as
---it is. Mirrors skg-view-ancestry--write-protected.
---@param heading string
---@return string
function M.write_protected (heading)
  local split = metadata.split_as_stars_metadata_title('* ' .. heading)
  if not split or split.metadata == '' then return heading end
  local ok, sexp = pcall(metadata.read_metadata, split.metadata)
  if not (ok and sexpr.is_list(sexp) and sexp[1] == sexpr.symbol('skg')) then
    return heading end
  local node, protected = false, false
  for i = 2, #sexp do
    node = node or sexp[i] == sexpr.symbol('node')
    protected = protected or sexp[i] == sexpr.symbol('writeProtected')
  end
  if not node or protected then return heading end
  return metadata.print_metadata(metadata.metadata_with_part_at_its_rank(
    sexp, sexpr.symbol('writeProtected'))) .. ' ' .. split.title
end

function M.view_ancestry ()
  if vim.bo.filetype ~= 'org' then
    error('Not in an org-mode buffer') end
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline') end
  local todo_keywords = M.todo_keywords()
  local ancestry = {}
  local current = line
  while current do
    local level = metadata.outline_level(current)
    table.insert(ancestry, 1, string.rep('*', level) .. ' '
      .. M.write_protected(
           M.bare_heading(metadata.line_text(current), todo_keywords)))
    current = metadata.parent_headline_line(current, level)
  end
  buffer.open_org_buffer_from_text(
    table.concat(ancestry, '\n'), M.buffer_name(metadata.line_text(line)), nil)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
end

return M
