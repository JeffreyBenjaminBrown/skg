-- PURPOSE: Read and edit the '(skg ...)' metadata a view's headline
-- carries after its stars, and the commands that are only such an
-- edit, each asking the next save to do something, none saving:
-- 'delete' (':SkgDelete', <localleader>dd), 'delete_recursive'
-- (':SkgDeleteRecursive', dR), 'strip_attribution'
-- (':SkgStripAttribution') and 'request_merge'
-- (':SkgRequestMerge', sm). Also
-- 'view_without_metadata' (':SkgViewWithoutMetadata', vw: the
-- selection, metadata stripped, in a new buffer), 'beginning_of_line'
-- ('^': line start or title start) and 'todo_cycle' ('cit', 'ciT').
--
-- For code: 'split_as_stars_metadata_title' and
-- 'metadata_sexp_at_line_or_nil' read a headline's metadata;
-- 'edit_metadata_at_line' merges an edit (skg.sexpr.edit_dsl) into it,
-- each part it adds landing where the server writes it;
-- 'write_edit_request_at_line' sets its edit request, and
-- 'metadata_with_processed_request' its processed request (for
-- skg.processed); 'ancestor_headline_indices_in_lines' and
-- 'descendant_headline_indices_in_lines' find the headlines around one.
--
-- Elsewhere: detaching and attaching (':SkgDetach', ':SkgAttach') and
-- the pending detachment the heralds draw are skg.detach_attach's;
-- moving a node to another skgrepo (':SkgRequestRepo',
-- ':SkgRequestRepoRecursive') is skg.request_repo's; reading the '(diff ...)'
-- change facts is skg.change_facts'; the diff view's restore requests
-- (':SkgRestoreDeletedNode', ':SkgRestoreRemovedMembership') are
-- skg.restore_requests'; the relRepo gestures (':SkgRequestRelRepo',
-- ':SkgRequestRelRepoRecursive') are skg.relRepo_info's. Marking a change
-- processed is skg.processed's; editing the metadata as an org tree
-- (':SkgViewMetadata') is skg.sexpr_edit's; drawing it as heralds is
-- skg.heralds'; the s-expression reader is skg.sexpr.parse.
-- The Lua port of elisp/skg-metadata.el.
--
-- The elisp file's biggest hazard -- org-fold's fragility check
-- crashing on programmatic edits to folded headline lines, worked
-- around by 'skg-replace-current-line' -- does not exist here:
-- replacing a line with nvim_buf_set_lines (M.replace_line) is always
-- safe, and vim folds recompute from the foldexpr.
--
-- A command that would do nothing at the headline at point, or write
-- what the save refuses (a node's request on a ghost, say), refuses
-- through 'refuse_at_this_headline' (or 'require_occurrence_at_line'),
-- which <localleader>ic counts as a skip.
--
-- Cursor-and-line conventions: like the elisp, the commands operate
-- on the current buffer around the cursor. Lines are 1-based.

local compare = require('skg.sexpr.compare')
local edit_dsl = require('skg.sexpr.edit_dsl')
local metadata_fields = require('skg.sexpr.metadata_fields')
local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')

local M = {}

local SKG = sexpr.symbol('skg')
local NODE = sexpr.symbol('node')

-- ── reading the parts of a list ─────────────────────────────────────

---The head symbol's name of a list, or nil.
---@param value any
---@return string|nil
function M.head_name (value)
  if sexpr.is_list(value) and value[1] ~= nil
     and not sexpr.is_list(value[1]) then
    return sexpr.atom_text(value[1]) end
  return nil
end

---The element of LIST, after its head, whose head is KEY, or nil.
---@param list any
---@param key string
---@return any|nil
function M.child_with_head (list, key)
  for i = 2, #list do
    if M.head_name(list[i]) == key then return list[i] end
  end
  return nil
end

---The atoms after the head of FORM, as strings.
---@param form any|nil
---@return string[]
function M.arguments (form)
  local result = {}
  if form then
    for i = 2, #form do
      if not sexpr.is_list(form[i]) then
        table.insert(result, sexpr.atom_text(form[i])) end
    end
  end
  return result
end

---The form at PATH (heads after the metadata's own) in METADATA_SEXP,
---each step the first child with that head (M.child_with_head), or
---nil.
---@param metadata_sexp any
---@param path string[]
---@return any|nil
function M.form_at_path (metadata_sexp, path)
  local form = metadata_sexp
  for _, key in ipairs(path) do
    if not sexpr.is_list(form) then return nil end
    form = M.child_with_head(form, key)
  end
  return form
end

-- ── line-level primitives ──────────────────────────────────────────

---@return integer the cursor's 1-based line number
function M.current_line_number ()
  return vim.api.nvim_win_get_cursor(0)[1]
end

---@param line_number integer|nil defaults to the cursor line
---@return string that line's text
function M.line_text (line_number)
  local row = (line_number or M.current_line_number()) - 1
  return vim.api.nvim_buf_get_lines(0, row, row + 1, false)[1] or ''
end

---The level of the headline LINE, a buffer line's text (its star
---count), or nil when LINE is no headline: stars and then whitespace.
---The one test of a headline. Mirrors skg--headline-level-on-line.
---@param line string|nil
---@return integer|nil
function M.headline_level_on_line (line)
  local stars = line and line:match('^(%*+)%s')
  return stars and #stars or nil
end

---@param line_number integer|nil defaults to the cursor line
---@return boolean is that line an org headline?
function M.at_headline_p (line_number)
  return M.headline_level_on_line(M.line_text(line_number)) ~= nil
end

---@param line_number integer|nil
---@return integer|nil the headline's level (star count), or nil
function M.outline_level (line_number)
  return M.headline_level_on_line(M.line_text(line_number))
end

---The current headline in its entirety, including asterisks and
---metadata, without the trailing newline. Assumes point is on a
---headline; does not move point.
---@return string
function M.get_current_headline_text ()
  return M.line_text()
end

---@param line_number integer
---@param new_content string
function M.replace_line (line_number, new_content)
  vim.api.nvim_buf_set_lines(0, line_number - 1, line_number, false,
                             { new_content })
end

---Set, in NAMESPACE, a mark on the headline at LINE_NUMBER of BUF that
---stays with that headline while a server answers or a menu waits, as
---an Emacs marker does: just after its first star, with left gravity,
---so that lines inserted above move it down, and a rewrite of the
---headline's line keeps it on that line. Returns the mark's ID.
---@param buf integer
---@param namespace integer
---@param line_number integer
---@return integer
function M.set_headline_extmark (buf, namespace, line_number)
  return vim.api.nvim_buf_set_extmark(buf, namespace, line_number - 1, 1,
                                      { right_gravity = false })
end

---Call FN with BUF the current buffer, raising what FN raises as FN
---raised it: 'nvim_buf_call' alone would turn a refusal into a
---"Lua: ..." error with a traceback.
---@param buf integer
---@param fn function
function M.call_in_buffer (buf, fn)
  local ok, err
  vim.api.nvim_buf_call(buf, function () ok, err = pcall(fn) end)
  if not ok then error(err, 0) end
end

---The 1-based line of the next headline after LINE_NUMBER, or nil.
---The stand-in for outline-next-heading.
---@param line_number integer
---@return integer|nil
function M.next_headline_line (line_number)
  local last = vim.api.nvim_buf_line_count(0)
  for candidate = line_number + 1, last do
    if M.at_headline_p(candidate) then return candidate end
  end
  return nil
end

---The 1-based line of the nearest headline before LINE_NUMBER, or
---nil. The stand-in for outline-previous-heading.
---@param line_number integer
---@return integer|nil
function M.previous_headline_line (line_number)
  for candidate = line_number - 1, 1, -1 do
    if M.at_headline_p(candidate) then return candidate end
  end
  return nil
end

---The 1-based line of the nearest headline at or above LINE_NUMBER
---whose level is below LEVEL, or nil. The stand-in for
---org-up-heading-safe.
---@param line_number integer
---@param level integer
---@return integer|nil
function M.parent_headline_line (line_number, level)
  for candidate = line_number - 1, 1, -1 do
    local candidate_level = M.outline_level(candidate)
    if candidate_level and candidate_level < level then
      return candidate end
  end
  return nil
end

---The line after the subtree rooted at LINE_NUMBER (exclusive scan by
---level), or nil at buffer end. The stand-in for
---skg--goto-next-headline-after-subtree.
---@param line_number integer
---@return integer|nil
function M.next_headline_after_subtree (line_number)
  local prune_level = M.outline_level(line_number)
  local candidate = M.next_headline_line(line_number)
  while candidate
        and (M.outline_level(candidate) or 0) > prune_level do
    candidate = M.next_headline_line(candidate)
  end
  return candidate
end

-- ── headline splitting and reconstruction ──────────────────────────

---How a headline's '(skg ...)' metadata opens, after the stars, as a
---Lua pattern: '(skg' then a space or the closing parenthesis, so that a
---title such as '(skgrepos are cool)' is not read as metadata. Mirrors
---skg--metadata-opening-regexp.
M.metadata_opening_pattern = '^%(skg[ )]'

---Split HEADLINE_TEXT into { stars, metadata, title }, where metadata
---is the complete (skg ...) sexp text or '' when na. Returns nil
---when HEADLINE_TEXT is not a headline. Handles nested parens.
---@param headline_text string
---@return table|nil
function M.split_as_stars_metadata_title (headline_text)
  local trimmed = headline_text:gsub('^%s+', '')
  local stars = trimmed:match('^(%*+%s+)')
  if not stars then return nil end
  local after_stars = trimmed:sub(#stars + 1)
  if after_stars:match(M.metadata_opening_pattern) then
    local sexp_end = sexpr.find_sexp_end(after_stars)
    if not sexp_end then return nil end
    return { stars = stars,
             metadata = after_stars:sub(1, sexp_end),
             title = vim.trim(after_stars:sub(sexp_end + 1)) }
  end
  return { stars = stars, metadata = '', title = after_stars }
end

---Format a headline from STARS, METADATA (a complete (skg ...) sexp
---text, or ''), and TITLE.
---@param stars string
---@param metadata string
---@param title string
---@return string
function M.format_headline (stars, metadata, title)
  if metadata == '' then
    return string.format('%s(skg) %s', stars, title) end
  return string.format('%s%s %s', stars, metadata, title)
end

-- ── metadata reading helpers ───────────────────────────────────────

---The parsed metadata sexp of the headline at LINE_NUMBER of the
---current buffer, or nil (M.metadata_on_line). Mirrors
---skg--metadata-sexp-at-point-or-nil.
---@param line_number integer|nil
---@return any|nil
function M.metadata_sexp_at_line_or_nil (line_number)
  return M.metadata_on_line(M.line_text(line_number))
end

---TEXT, an '(skg ...)' metadata, read. Its viewnode ID reads as the
---symbol it is written as: the reader, as Emacs's, would read 01 as the
---number 1, which the server takes for another viewnode, since it
---compares viewnode IDs as text. M.print_metadata prints it back as
---written. Mirrors skg--read-metadata.
---@param text string
---@return any
function M.read_metadata (text)
  return (sexpr.read((text:gsub('%(vnid ([^\\])', '(vnid \\%1'))))
end

---SEXP, an '(skg ...)' metadata, as the text the server reads: as
---sexpr.to_string prints it, but a viewnode ID that would read as a
---number (M.read_metadata) is written bare, as the server wrote it.
---Mirrors skg--print-metadata.
---@param sexp any
---@return string
function M.print_metadata (sexp)
  return (sexpr.to_string(sexp):gsub('%(vnid \\', '(vnid '))
end

---The parsed metadata sexp of LINE, a buffer line's text, when it is
---a headline carrying metadata that reads; else nil. The one headline
---reader; the twin of skg--metadata-on-line, which also gives where
---the metadata stands, since Emacs's heralds need it.
---@param line string|nil
---@return any|nil
function M.metadata_on_line (line)
  if not M.headline_level_on_line(line) then return nil end
  local split = M.split_as_stars_metadata_title(line)
  if not split or split.metadata == '' then return nil end
  local ok, sexp = pcall(M.read_metadata, split.metadata)
  return ok and sexp or nil
end

---The parsed metadata of the headline at point; errors if na.
---@return any
function M.current_headline_metadata_sexp ()
  if not M.at_headline_p() then error('Not on a headline') end
  local sexp = M.metadata_sexp_at_line_or_nil(nil)
  if not sexp then error('Headline has no skg metadata') end
  return sexp
end

---@param metadata_sexp any
---@return boolean does METADATA_SEXP describe an occurrence?
function M.occurrence_sexp_p (metadata_sexp)
  return metadata_sexp ~= nil
         and compare.subtree_p(metadata_sexp, { SKG, NODE })
end

---The values after LABEL-PATH in SEXP, as in skg-sexp-cdr-at-path.
---@param sexp any
---@param path string[] label names
---@return any[]|nil
function M.sexp_cdr_at_path (sexp, path)
  if not sexpr.is_list(sexp) or #sexp == 0
     or sexpr.is_list(sexp[1])
     or sexpr.atom_text(sexp[1]) ~= path[1] then
    return nil end
  if #path == 1 then -- nothing after the label is nil, as in elisp
    if #sexp == 1 then return nil end
    local rest = {}
    for i = 2, #sexp do table.insert(rest, sexp[i]) end
    return rest end
  local subpath = {}
  for i = 2, #path do table.insert(subpath, path[i]) end
  for i = 2, #sexp do
    local element = sexp[i]
    if sexpr.is_list(element) then
      local found = M.sexp_cdr_at_path(element, subpath)
      if found then return found end
    end
  end
  return nil
end

---The first value after PATH in SEXP (M.sexp_cdr_at_path), as text,
---or nil.
---@param sexp any
---@param path string[]
---@return string|nil
function M.first_value_at_path (sexp, path)
  local values = M.sexp_cdr_at_path(sexp, path)
  if values and values[1] ~= nil then
    return sexpr.atom_text(values[1]) end
  return nil
end

---@param metadata_sexp any
---@return string|nil the node's skgrepo, if METADATA_SEXP is a node's
function M.node_repo (metadata_sexp)
  if not M.occurrence_sexp_p(metadata_sexp) then return nil end
  return M.first_value_at_path(metadata_sexp,
                             { 'skg', 'skgRepos', 'nodeRepo' })
end

---@param metadata_sexp any
---@return string|nil METADATA_SEXP's '(gnid X)' value, whatever the
---headline's kind. Mirrors skg--metadata-gnid.
function M.metadata_gnid (metadata_sexp)
  return M.first_value_at_path(metadata_sexp, { 'skg', 'gnid' })
end

---@param metadata_sexp any
---@return string|nil METADATA_SEXP's '(vnid X)' value, its viewnode
---ID. Mirrors skg--metadata-vnid.
function M.metadata_vnid (metadata_sexp)
  return M.first_value_at_path(metadata_sexp, { 'skg', 'vnid' })
end

---@param metadata_sexp any
---@return string|nil the node's id, if METADATA_SEXP is a node's
function M.node_id (metadata_sexp)
  if not M.occurrence_sexp_p(metadata_sexp) then return nil end
  return M.metadata_gnid(metadata_sexp)
end

---@return string|nil the ID of the unknown graphnode whose unknown
---viewnode is the headline at point. Acts at the cursor, as its twin
---skg--unknown-node-id-at-point acts at point.
function M.unknown_node_id_at_point ()
  local metadata_sexp = M.metadata_sexp_at_line_or_nil(nil)
  if not (metadata_sexp and compare.subtree_p(
            metadata_sexp, { SKG, sexpr.symbol('unknown') })) then
    return nil end
  return M.metadata_gnid(metadata_sexp)
end

---@param metadata_sexp any
---@return boolean does it lack the bare noClaim atom: does the headline
---claim membership of its parent's list, where its parent reads claims
---(skg.detach_attach.reads_claims_p)?
function M.claims_membership_p (metadata_sexp)
  return not compare.subtree_p(metadata_sexp,
    { SKG, sexpr.symbol('noClaim') })
end

---@param metadata_sexp any
---@return boolean does it request an editable view?
function M.node_requests_editable_view_p (metadata_sexp)
  return compare.subtree_p(metadata_sexp,
    { SKG, { sexpr.symbol('viewRequests'),
             sexpr.symbol('editableView') } })
end

---@param metadata_sexp any
---@return boolean does it carry the bare write-protected atom?
function M.node_write_protected_p (metadata_sexp)
  return compare.subtree_p(metadata_sexp,
    { SKG, sexpr.symbol('writeProtected') })
end

---@param metadata_sexp any|nil
---@return boolean is it an occurrence's that is not write-protected?
---Mirrors skg--editable-occurrence-sexp-p.
function M.editable_occurrence_sexp_p (metadata_sexp)
  return M.occurrence_sexp_p(metadata_sexp)
         and not M.node_write_protected_p(metadata_sexp)
end

---@param metadata_sexp any
---@return boolean does the view omit a body the node has: does
---METADATA_SEXP carry '(view omittedBody)'?
function M.omitted_body_p (metadata_sexp)
  return compare.subtree_p(metadata_sexp,
    { SKG, { sexpr.symbol('view'), sexpr.symbol('omittedBody') } })
end

---@return boolean has the headline at point no skg metadata?
function M.headline_metadata_empty_p ()
  local split = M.split_as_stars_metadata_title(
    M.get_current_headline_text())
  return split == nil or split.metadata == ''
end

-- ── the central edit primitive ─────────────────────────────────────

---Use EDITS (a sexp for the edit DSL) to edit the metadata of the
---headline at point: merged into existing metadata, a part the merge
---adds landing where the server writes it
---(M.metadata_with_new_parts_at_their_ranks), or created fresh when
---there is none. No effect off a headline.
---@param edits any
function M.edit_metadata_at_point (edits)
  M.edit_metadata_at_line(M.current_line_number(), edits)
end

---@param line_number integer
---@param edits any
function M.edit_metadata_at_line (line_number, edits)
  if not M.at_headline_p(line_number) then return end
  local headline_text = M.line_text(line_number)
  local split = M.split_as_stars_metadata_title(headline_text)
  if split and split.metadata ~= '' then
    local host_sexp = M.read_metadata(split.metadata)
    local merged = M.metadata_with_new_parts_at_their_ranks(
      host_sexp, edit_dsl.edit_nested_sexp(host_sexp, edits))
    M.replace_line(line_number,
      M.format_headline(split.stars, M.print_metadata(merged),
                        split.title))
  else
    local stars, title = headline_text:match('^(%*+%s+)(.*)$')
    if stars then
      M.replace_line(line_number,
        M.format_headline(stars, M.print_metadata(edits), title))
    end
  end
end

---Rewrite the metadata of the headline at LINE_NUMBER as REWRITE, a
---function of the metadata sexp, gives it. KIND, when given, is the
---kind atom a headline without metadata gets. Off a headline, does
---nothing. Mirrors skg--rewrite-metadata-at-point.
---@param line_number integer
---@param rewrite fun(metadata_sexp: any): any
---@param kind string|nil
function M.rewrite_metadata_at_line (line_number, rewrite, kind)
  if not M.at_headline_p(line_number) then return end
  local split = M.split_as_stars_metadata_title(M.line_text(line_number))
  if not split then return end
  local metadata_sexp = { SKG }
  if split.metadata ~= '' then metadata_sexp = M.read_metadata(split.metadata)
  elseif kind then table.insert(metadata_sexp, sexpr.symbol(kind)) end
  M.replace_line(line_number, M.format_headline(
    split.stars, M.print_metadata(rewrite(metadata_sexp)), split.title))
end

---The position in 'shared/metadata-fields.json''s 'parts' list of the
---name it gives PART, a part of '(skg ...)': a list's head, or an
---atom's name, a kind's atom standing at 'KIND''s
---(metadata_fields.part_rank). Nil when the list does not name it.
---Mirrors skg--metadata-part-rank.
---@param part any
---@return integer|nil
function M.metadata_part_rank (part)
  local name
  if sexpr.is_list(part) then
    name = part[1] ~= nil and not sexpr.is_list(part[1])
           and sexpr.atom_text(part[1]) or nil
  else
    name = sexpr.atom_text(part)
  end
  if not name then return nil end
  local rank = metadata_fields.part_rank(name)
  -- that function ranks an unlisted name after every listed one
  return rank <= #shared.metadata_parts and rank or nil
end

---METADATA_SEXP with PART, a part of '(skg ...)' it lacks, where the
---server writes it ('parts' in 'shared/metadata-fields.json'): before
---the first part the server writes after it, else last. The one
---placement every writer of a part uses. Mirrors
---skg--metadata-with-part-at-its-rank.
---@param metadata_sexp any
---@param part any
---@return any
function M.metadata_with_part_at_its_rank (metadata_sexp, part)
  local part_rank = M.metadata_part_rank(part)
  local result = { metadata_sexp[1] }
  for i = 2, #metadata_sexp do
    local element = metadata_sexp[i]
    local element_rank = M.metadata_part_rank(element)
    if part and part_rank and element_rank and element_rank > part_rank then
      table.insert(result, part)
      part = nil end
    table.insert(result, element)
  end
  if part then table.insert(result, part) end
  return result
end

---EDITED_SEXP, an edit of HOST_SEXP, with each part HOST_SEXP lacked
---moved to where the server writes it
---(M.metadata_with_part_at_its_rank), since the edit appends a part it
---adds. A part HOST_SEXP had keeps its place, and so does an element
---'shared/metadata-fields.json' does not name. Mirrors
---skg--metadata-with-new-parts-at-their-ranks.
---@param host_sexp any
---@param edited_sexp any
---@return any
function M.metadata_with_new_parts_at_their_ranks (host_sexp, edited_sexp)
  if not sexpr.is_list(edited_sexp) then return edited_sexp end
  local host_ranks = {}
  for i = 2, #host_sexp do
    local rank = M.metadata_part_rank(host_sexp[i])
    if rank then host_ranks[rank] = true end
  end
  local function new_part_p (element)
    local rank = M.metadata_part_rank(element)
    return rank ~= nil and not host_ranks[rank]
  end
  local result = { edited_sexp[1] }
  local new_parts = {}
  for i = 2, #edited_sexp do
    table.insert(new_part_p(edited_sexp[i]) and new_parts or result,
                 edited_sexp[i]) end
  for _, part in ipairs(new_parts) do
    result = M.metadata_with_part_at_its_rank(result, part) end
  return result
end

---@param request any a part of an '(editRequest ...)'
---@return boolean is it a processed request, '(processed OBJECT...)' or
---'(unprocessed OBJECT...)'?
function M.processed_request_p (request)
  local head = M.head_name(request)
  return head == 'processed' or head == 'unprocessed'
end

---METADATA_SEXP with its '(editRequest ...)' holding the requests
---REQUESTS_FROM returns when given those it holds (none when the
---headline has no such form). An '(editRequest ...)' left empty goes. A
---headline without the form gets one, where the server writes it:
---before its '(viewRequests ...)', '(view ...)' and '(diff ...)'.
---@param metadata_sexp any
---@param requests_from fun(requests: any[]): any[]
---@return any
local function metadata_with_editRequest_parts (metadata_sexp, requests_from)
  local old_form = M.child_with_head(metadata_sexp, 'editRequest')
  local new_form = { sexpr.symbol('editRequest') }
  for _, request in ipairs(requests_from(
                             old_form and { unpack(old_form, 2) } or {})) do
    table.insert(new_form, request) end
  if #new_form == 1 then new_form = nil end
  if not old_form then
    return new_form
           and M.metadata_with_part_at_its_rank(metadata_sexp, new_form)
           or metadata_sexp end
  local result = { metadata_sexp[1] }
  for i = 2, #metadata_sexp do
    local element = metadata_sexp[i]
    if element ~= old_form then table.insert(result, element)
    elseif new_form then table.insert(result, new_form) end
  end
  return result
end

---METADATA_SEXP with PROCESSED_REQUEST, '(processed OBJECT...)' or
---'(unprocessed OBJECT...)', in its '(editRequest ...)' in place of any
---processed request there, after the headline's other request if it
---has one. A headline without the form gets one, where the server
---writes it: before its '(viewRequests ...)', '(view ...)' and '(diff
---...)'.
---@param metadata_sexp any
---@param processed_request any
---@return any
function M.metadata_with_processed_request (metadata_sexp, processed_request)
  return metadata_with_editRequest_parts(metadata_sexp, function (requests)
    local kept = vim.tbl_filter(
      function (request) return not M.processed_request_p(request) end,
      requests)
    table.insert(kept, processed_request)
    return kept end)
end

---METADATA_SEXP with EDIT_REQUEST as the edit request of its
---'(editRequest ...)': any edit request there replaced, its processed
---request kept after it. A nil EDIT_REQUEST removes the edit request,
---and with it an '(editRequest ...)' left empty. A headline without the
---form gets one, where M.metadata_with_processed_request puts it. The
---counterpart of M.metadata_with_processed_request.
---@param metadata_sexp any
---@param edit_request any|nil
---@return any
function M.metadata_with_edit_request (metadata_sexp, edit_request)
  return metadata_with_editRequest_parts(metadata_sexp, function (requests)
    local kept = vim.tbl_filter(M.processed_request_p, requests)
    if edit_request ~= nil then table.insert(kept, 1, edit_request) end
    return kept end)
end

---Make REQUEST the edit request of the headline at LINE_NUMBER,
---replacing any it holds and keeping the processed request its
---'(editRequest ...)' holds (M.metadata_with_edit_request). A nil
---REQUEST removes the edit request. KIND, when given, is the kind atom
---a headline without metadata gets. Mirrors skg--write-edit-request.
---@param line_number integer
---@param request any|nil
---@param kind string|nil
function M.write_edit_request_at_line (line_number, request, kind)
  M.rewrite_metadata_at_line(line_number, function (metadata_sexp)
    return M.metadata_with_edit_request(metadata_sexp, request) end,
    kind)
end

---M.write_edit_request_at_line at the cursor's headline.
---@param request any|nil
---@param kind string|nil
function M.write_edit_request (request, kind)
  M.write_edit_request_at_line(M.current_line_number(), request, kind)
end

---Whether METADATA_SEXP is an occurrence's that already holds an edit
---request: a part of its '(editRequest ...)' that is neither a
---relRepo request nor a processed request. Mirrors
---skg--node-edit-request-p.
---@param metadata_sexp any|nil
---@return boolean
function M.node_edit_request_p (metadata_sexp)
  if not M.occurrence_sexp_p(metadata_sexp) then return false end
  for _, part in ipairs(M.sexp_cdr_at_path(
                          metadata_sexp, { 'skg', 'editRequest' }) or {}) do
    local head = sexpr.is_list(part) and sexpr.atom_text(part[1]) or nil
    if not (head == 'relRepo'
            or M.processed_request_p(part)) then
      return true end
  end
  return false
end

-- ── refusing at one headline ───────────────────────────────────────

---True while an iteration (skg.iterate) runs a command: a refusal
---through M.refuse_at_this_headline then raises a table the iteration
---counts as a skipped headline, instead of a message, which would
---stop it. Mirrors skg--headline-refusals-skip.
M.headline_refusals_skip = false

---Refuse the command at the headline at point, before it edits
---anything, because it would do nothing there, or write what the save
---would refuse. By hand, raise MESSAGE. Under an iteration
---(M.headline_refusals_skip), raise '{ skg_skip = SKIP_PHRASE }',
---SKIP_PHRASE completing "skipped N ..." in what the iteration says
---when it ends. Mirrors skg--refuse-at-this-headline.
---@param skip_phrase string
---@param message string
function M.refuse_at_this_headline (skip_phrase, message)
  if M.headline_refusals_skip then
    error({ skg_skip = skip_phrase }, 0) end
  error(message, 0)
end

---Refuse (M.refuse_at_this_headline) unless the headline at
---LINE_NUMBER (nil: the cursor's line) is a node's occurrence, or
---carries no metadata yet (which the command writes as an
---occurrence's). A ghost, an unknown or a restricted viewnode, a
---folder or an alias takes no request of a node's: the save refuses a
---headline that names two kinds, or a request its kind does not take.
---VERB_PHRASE completes "Only a node's occurrence can ...". Mirrors
---skg--require-occurrence-at-point.
---@param line_number integer|nil
---@param verb_phrase string
function M.require_occurrence_at_line (line_number, verb_phrase)
  local kind = metadata_fields.kind_of_sexp(
    M.metadata_sexp_at_line_or_nil(line_number) or { SKG })
  if kind.kind ~= 'occurrence' then
    M.refuse_at_this_headline(
      'that cannot ' .. verb_phrase,
      string.format("Only a node's occurrence can %s; this headline's kind is %s",
                    verb_phrase, kind.kind)) end
end

-- ── user commands ──────────────────────────────────────────────────

---Mark the headline at point for deletion: 'delete' becomes its edit
---request (M.write_edit_request). Then moves the cursor to the next
---line, as skg-delete does. Does not save. Its recursive form is its own
---command, M.delete_recursive, where Emacs takes a prefix argument.
function M.delete ()
  M.require_occurrence_at_line(nil, 'be deleted')
  M.write_edit_request(sexpr.symbol('delete'), 'node')
  do -- as Emacs's 'forward-line': the next line's start, or on the
     -- last line, its end
    local line = M.current_line_number()
    if line < vim.api.nvim_buf_line_count(0) then
      vim.api.nvim_win_set_cursor(0, { line + 1, 0 })
    else
      vim.api.nvim_win_set_cursor(0, { line, #M.line_text(line) }) end
  end
  vim.notify(
    'This change will only be applied when you save the buffer.')
end

---Ask the next save to remove the attribution of the node at point:
---'stripAttribution' becomes its edit request (M.write_edit_request).
---Does not save. Mirrors skg-strip-attribution.
function M.strip_attribution ()
  if not M.at_headline_p() then error('Not on a headline') end
  M.require_occurrence_at_line(nil, 'have its attribution stripped')
  M.write_edit_request(sexpr.symbol('stripAttribution'), 'node')
  vim.notify('The attribution goes when you save the buffer.')
end

-- A recursive gesture (delete_recursive, request_repo_recursive, the
-- recursive processed marks) reaches the headlines below the one at
-- point content-ward, and follower-ward and followee-ward through the
-- followed-and-followers folders, whoever owns what stands between; each also passes
-- through the folders it always passed through. Where it passes
-- through a followed-and-followers folder, M.recursive_reach_enters_mirror_p alone
-- says.

---Does a recursive gesture pass follower-ward or followee-ward into what
---stands below the headline with METADATA_SEXP, whose viewparent's
---metadata is PARENT_SEXP? It does a followed-and-followers folder, and an editable
---occurrence standing directly in one (a mirror of the folder's
---viewparent, which shows its content there) that is not a removed
---member (a follower only HEAD has). A write-protected member of a followed-and-followers
---folder holds its containerward chain or nothing, so no gesture
---passes below it, though each may act on it by its own rule.
---Mirrors skg--recursive-reach-enters-mirror-p.
---@param metadata_sexp any|nil
---@param parent_sexp any|nil
---@return boolean
function M.recursive_reach_enters_mirror_p (metadata_sexp, parent_sexp)
  if M.folder_atom(metadata_sexp) == 'followsFolder' then return true end
  return M.folder_atom(parent_sexp) == 'followsFolder'
         and M.occurrence_sexp_p(metadata_sexp)
         and not M.node_write_protected_p(metadata_sexp)
         and not M.relationship_removed_p(metadata_sexp)
end

---Call FN(LINE, METADATA_SEXP, ABOVE) on the headline at START_LINE and
---on each headline below it, in buffer order: METADATA_SEXP is its
---metadata or nil, ABOVE the metadata of the headlines above it up to
---the one at START_LINE, nearest first. Where FN returns false, skip
---what stands below that headline. Mirrors
---skg--walk-subtree-with-ancestors.
---@param start_line integer
---@param fn fun(line: integer, metadata_sexp: any, above: any[]): boolean
function M.walk_subtree_with_ancestors (start_line, fn)
  local start_level = M.outline_level(start_line)
  local above = {} -- { { level, metadata_sexp }, ... }, nearest last
  local pruned_level = nil
  local line = start_line
  while line and (line == start_line
                  or (M.outline_level(line) or 0) > start_level) do
    local level = M.outline_level(line) or 0
    if not (pruned_level and level > pruned_level) then
      pruned_level = nil
      while #above > 0 and above[#above][1] >= level do
        table.remove(above) end
      local metadata_sexp = M.metadata_sexp_at_line_or_nil(line)
      local nearest_first = {}
      for i = #above, 1, -1 do table.insert(nearest_first, above[i][2]) end
      if fn(line, metadata_sexp, nearest_first) then
        table.insert(above, { level, metadata_sexp })
      else
        pruned_level = level end
    end
    line = M.next_headline_line(line)
  end
end

---Does a headline whose ABOVE (from M.walk_subtree_with_ancestors,
---the gesture's own headline last) pass a followed-and-followers folder below the
---gesture's headline: is it a mirror, or under one? Mirrors
---skg--reached-through-mirror-p.
---@param above any[]
---@return boolean
function M.reached_through_mirror_p (above)
  for i = 1, #above - 1 do
    if M.recursive_reach_enters_mirror_p(above[i], above[i + 1]) then
      return true end
  end
  return false
end

---Does a headline whose ABOVE is as for M.reached_through_mirror_p
---stand, below the gesture's headline, in a containers folder or a
---containerward chain: under a containerFolder, or under a
---write-protected occurrence standing directly in a folder (a partner
---folder's member, which holds its chain)? Mirrors
---skg--stands-containerward-p.
---@param above any[]
---@return boolean
function M.stands_containerward_p (above)
  for i = 1, #above - 1 do
    if M.folder_atom(above[i]) == 'containerFolder'
       or (M.node_write_protected_p(above[i])
           and M.folder_atom(above[i + 1]) ~= nil) then
      return true end
  end
  return false
end

---Does a recursive delete stop above the headline with METADATA_SEXP,
---whose ABOVE is as for M.reached_through_mirror_p, neither marking
---it nor going below it: a containers folder, a mentioners folder or
---a hiders folder, which show what contains, links to or hides the
---note above them; and a headline of a containerward chain
---(M.stands_containerward_p)? A delete goes only from a note to what
---it contains or hides, and through follows. Mirrors
---skg--recursive-delete-stops-above-p.
---@param metadata_sexp any
---@param above any[]
---@return boolean
function M.recursive_delete_stops_above_p (metadata_sexp, above)
  local folder = M.folder_atom(metadata_sexp)
  return folder == 'containerFolder' or folder == 'mentionerFolder'
    or folder == 'hiderFolder' or M.stands_containerward_p(above)
end

---The IDs of the occurrences this buffer shows outside the subtree at
---START_LINE, as a set. Mirrors skg--gnids-shown-outside-subtree.
---@param start_line integer
---@return table<string, boolean>
function M.gnids_shown_outside_subtree (start_line)
  local after = M.next_headline_after_subtree(start_line)
  local gnids = {}
  for line = 1, vim.api.nvim_buf_line_count(0) do
    if (line < start_line or (after and line >= after))
       and M.at_headline_p(line) then
      local gnid = M.node_id(M.metadata_sexp_at_line_or_nil(line))
      if gnid then gnids[gnid] = true end
    end
  end
  return gnids
end

---COUNT and NOUN, made plural unless COUNT is one: "1 note", "2 notes".
---Mirrors skg--count-noun.
---@param count integer
---@param noun string
---@return string
function M.count_noun (count, noun)
  return string.format('%d %s%s', count, noun, count == 1 and '' or 's')
end

---The question a recursive gesture asks before it acts on COUNT notes,
---VERB_PHRASE saying how ("Mark %s for deletion"), when PARTS, its
---{ count, words } of the cases a careful user might not expect, holds
---a count above zero; else nil. Mirrors skg--recursive-reach-question.
---@param verb_phrase string
---@param count integer
---@param parts table[]
---@return string|nil
function M.recursive_reach_question (verb_phrase, count, parts)
  local named = {}
  for _, part in ipairs(parts) do
    if part[1] > 0 then
      table.insert(named, string.format('%d %s', part[1], part[2])) end
  end
  if #named == 0 then return nil end
  return string.format(verb_phrase, M.count_noun(count, 'note'))
         .. '? Of them, ' .. table.concat(named, '; ') .. '. '
end

M.RECURSIVE_REACH_THROUGH_MIRROR_WORDS =
  'reached through a followed-and-followers folder (a mirror, or what stands under one)'
M.RECURSIVE_REACH_OUTSIDE_SUBTREE_WORDS =
  'also shown in this buffer outside this subtree'

---How many of ITEMS PREDICATE holds for.
---@param items any[]
---@param predicate fun(item: any): boolean
---@return integer
local function count_where (items, predicate)
  local count = 0
  for _, item in ipairs(items) do
    if predicate(item) then count = count + 1 end
  end
  return count
end
M.count_where = count_where

---What delete_recursive marks from the headline at START_LINE: the
---targets, each { line, gnid, through_mirror,
---write_protected }, in buffer order -- that headline, and each
---occurrence the walk reaches below it
---(M.recursive_delete_stops_above_p says where it stops) of a note
---that is not foreign, but a
---write-protected one whose node an editable target stands for --
---and how many foreign occurrences it passes through. Mirrors
---skg--recursive-delete-reach.
---@param start_line integer
---@return table[], integer
function M.recursive_delete_reach (start_line)
  local foreign = {}
  for _, skgrepo in ipairs(require('skg.config').foreign_repos() or {}) do
    foreign[skgrepo] = true end
  local candidates = {}
  local foreign_count = 0
  M.walk_subtree_with_ancestors(start_line, function (line, metadata_sexp, above)
    if line ~= start_line
       and M.recursive_delete_stops_above_p(metadata_sexp, above) then
      return false end
    if M.occurrence_sexp_p(metadata_sexp) then
      local skgrepo = M.node_repo(metadata_sexp)
      if line ~= start_line and skgrepo and foreign[skgrepo] then
        foreign_count = foreign_count + 1
      else
        table.insert(candidates, {
          line = line,
          gnid = M.node_id(metadata_sexp),
          through_mirror = M.reached_through_mirror_p(above),
          write_protected = M.node_write_protected_p(metadata_sexp) })
      end
    end
    return true
  end)
  local editable_gnids = {}
  for _, target in ipairs(candidates) do
    if not target.write_protected and target.gnid then
      editable_gnids[target.gnid] = true end
  end
  local targets = {}
  for _, target in ipairs(candidates) do
    if not (target.write_protected and editable_gnids[target.gnid]) then
      table.insert(targets, target) end
  end
  return targets, foreign_count
end

---Mark the headline at point for deletion, and every occurrence below
---it of a note you own that the walk reaches by going from a note to
---what it contains, from a note to what it hides,
---and through each followed-and-followers folder to the mirrors and what stands under
---them (M.recursive_reach_enters_mirror_p). It enters no containers
---folder, containerward chain, mentioners folder or hiders folder
---(M.recursive_delete_stops_above_p). A foreign occurrence is
---passed through untouched, and a write-protected one whose node the
---walk marks at an editable occurrence is skipped, the delete standing
---there. Other headlines (ghosts, folders, ...) are skipped. Before
---marking, asks yes or no when among the notes are some a careful user
---might not expect: reached through a followed-and-followers folder, or also shown in
---the buffer outside the subtree. Does not save.
---Mirrors skg-delete-recursive.
function M.delete_recursive ()
  if not M.at_headline_p() then error('Not on a headline') end
  local start_line = M.current_line_number()
  M.require_occurrence_at_line(start_line, 'be deleted')
  local targets, foreign_count = M.recursive_delete_reach(start_line)
  local outside = M.gnids_shown_outside_subtree(start_line)
  local question = M.recursive_reach_question(
    'Mark %s for deletion', #targets,
    { { count_where(targets, function (target)
                      return target.through_mirror end),
        M.RECURSIVE_REACH_THROUGH_MIRROR_WORDS },
      { count_where(targets, function (target)
                      return target.gnid ~= nil and outside[target.gnid] == true end),
        M.RECURSIVE_REACH_OUTSIDE_SUBTREE_WORDS } })
  if question and require('skg.picker').yes_or_no(question) ~= true then
    vim.notify('Nothing marked for deletion.')
    return end
  for _, target in ipairs(targets) do
    M.write_edit_request_at_line(target.line, sexpr.symbol('delete'), 'node') end
  local message = 'Marked ' .. M.count_noun(#targets, 'note') .. ' for deletion'
  if foreign_count > 0 then
    message = message .. '; '
      .. M.count_noun(foreign_count, 'foreign note') .. ' passed through untouched' end
  local write_protected = count_where(targets, function (target)
                                         return target.write_protected end)
  if write_protected > 0 then
    message = message .. string.format(
      '; %d of them write-protected here, which the save refuses', write_protected) end
  vim.notify(message
    .. '. This change will only be applied when you save the buffer.')
end

---Copy the visual selection exactly, as Emacs copies the region, to a
---new org buffer, 'skg://skg-without-metadata' (numbered when taken),
---stripping skg metadata. Outside visual mode, the last selection,
---by its marks and 'visualmode()'. Without one, does nothing.
function M.view_without_metadata ()
  local mode = vim.fn.mode()
  local in_visual = mode == 'v' or mode == 'V' or mode == '\022'
  local start_position = vim.fn.getpos(in_visual and 'v' or "'<")
  local end_position = vim.fn.getpos(in_visual and '.' or "'>")
  if start_position[2] == 0 or end_position[2] == 0 then return end
  local selection_type = in_visual and mode or vim.fn.visualmode()
  local text = table.concat(vim.fn.getregion(
    start_position, end_position,
    { type = selection_type ~= '' and selection_type or 'v' }), '\n')
  local stripped = M.strip_metadata_from_org_text(text)
  local buf = require('skg.buffer').generate_new_buffer(
    'skg://skg-without-metadata', true)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                             vim.split(stripped, '\n'))
  vim.bo[buf].filetype = 'org'
  vim.bo[buf].modified = false
  vim.api.nvim_set_current_buf(buf)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
end

---ORG_TEXT with all skg headline metadata removed.
---@param org_text string
---@return string
function M.strip_metadata_from_org_text (org_text)
  local lines = {}
  for _, line in ipairs(vim.split(org_text, '\n')) do
    local split = M.split_as_stars_metadata_title(line)
    if split and split.metadata ~= '' then
      table.insert(lines, split.stars .. split.title)
    else
      table.insert(lines, line) end
  end
  return table.concat(lines, '\n')
end

---Mark the node at point to merge ACQUIREE_ID_OR_LINK (a bare id or
---an [[id:ID][label]] link), prompting when not given. Run from the
---acquirer. Does not save.
---@param acquiree_id_or_link string|nil
function M.request_merge (acquiree_id_or_link)
  local cancelled = '\0skg: cancelled'
  local answer = acquiree_id_or_link
                 or vim.fn.input({ prompt = 'Acquiree ID or link: ',
                                   cancelreturn = cancelled })
  if answer == cancelled then return end -- Esc, as Emacs's C-g
  if answer == nil or answer == '' then
    error('Acquiree ID cannot be empty') end
  local acquiree_gnid = metadata_fields.extract_id_from_text(answer)
  if acquiree_gnid == '' then
    error('Acquiree ID cannot be empty') end
  M.write_edit_request(
    { sexpr.symbol('merge'), sexpr.symbol(acquiree_gnid) }, 'node')
  vim.notify(string.format(
    'Merge request set for acquiree %s. Save to apply.', acquiree_gnid))
end

---@param metadata_sexp any
---@return boolean does its '(diff ...)' say its relationship was
---removed, by a '(rel removed)'?
function M.relationship_removed_p (metadata_sexp)
  local rel = M.sexp_cdr_at_path(metadata_sexp,
                                 { 'skg', 'diff', 'rel' })
  return rel ~= nil and #rel == 1
         and sexpr.atom_text(rel[1]) == 'removed'
end

---@param metadata_sexp any
---@return string|nil the folder's atom if METADATA_SEXP is a folder's
---(a kind 'folder' in 'shared/metadata-fields.json'). A folder is
---always its bare atom.
function M.folder_atom (metadata_sexp)
  if not sexpr.is_list(metadata_sexp) then return nil end
  for i = 2, #metadata_sexp do
    local item = metadata_sexp[i]
    if sexpr.is_symbol(item) then
      local atom = sexpr.atom_text(item)
      local kind = shared.metadata_kind(atom)
      if kind and kind.kind == 'folder' then return atom end
    end
  end
  return nil
end

---The atoms of the property folders, whose members are a node's
---aliases, IDs and flags. Every other folder is a partner folder.
M.property_folder_atoms = {
  aliasFolder = true, idFolder = true, flagsFolder = true }

---@param metadata_sexp any
---@return string|nil the partner folder's atom if METADATA_SEXP is a
---partner folder's (M.folder_atom, but for the property folders)
function M.partner_folder_atom (metadata_sexp)
  local folder = M.folder_atom(metadata_sexp)
  if folder and not M.property_folder_atoms[folder] then
    return folder end
  return nil
end

-- ── the headlines around a headline, read from lines ──────────────

---The metadata of the COUNT nearest ancestor headlines of the
---headline LINES[INDEX], nearest first: element N is nil where the
---Nth ancestor has no metadata or there is none.
---@param lines string[]
---@param index integer
---@param count integer
---@return table
function M.ancestor_metadata_sexps_in_lines (lines, index, count)
  local ancestors = {}
  for generation, ancestor_index
      in ipairs(M.ancestor_headline_indices_in_lines(lines, index, count)) do
    ancestors[generation] =
      M.metadata_on_line(lines[ancestor_index]) end
  return ancestors
end

---The indices in LINES of the COUNT nearest ancestor headlines of the
---headline LINES[INDEX], nearest first; fewer when it has fewer.
---LINES are a buffer's lines, 1-based.
---@param lines string[]
---@param index integer
---@param count integer
---@return integer[]
function M.ancestor_headline_indices_in_lines (lines, index, count)
  local ancestor_indices = {}
  local level = M.headline_level_on_line(lines[index])
  local ancestor_index = index
  for _ = 1, count do
    if not (level and level > 1) then break end
    repeat ancestor_index = ancestor_index - 1
    until ancestor_index < 1
          or (M.headline_level_on_line(lines[ancestor_index]) or level) < level
    if ancestor_index < 1 then break end
    level = M.headline_level_on_line(lines[ancestor_index])
    table.insert(ancestor_indices, ancestor_index)
  end
  return ancestor_indices
end

---The indices in LINES of the folders, read from their metadata,
---among the two nearest ancestor headlines of the headline
---LINES[INDEX], nearest first: the folders whose herald reads that
---headline's metadata. Mirrors skg--folder-ancestor-starts-on-line.
---@param lines string[]
---@param index integer
---@return integer[]
function M.folder_ancestor_indices_in_lines (lines, index)
  return vim.tbl_filter(
    function (ancestor_index)
      return M.folder_atom(M.metadata_on_line(lines[ancestor_index])) ~= nil
    end,
    M.ancestor_headline_indices_in_lines(lines, index, 2))
end

---The indices in LINES of the headlines at most DEPTH levels below the
---headline LINES[INDEX], in order: those of its subtree, which ends at
---the next headline of its level or above. Empty when LINES[INDEX] is
---no headline. LINES are a buffer's lines, 1-based. The twin of
---M.ancestor_headline_indices_in_lines; mirrors
---skg--descendant-headline-starts-on-line.
---@param lines string[]
---@param index integer
---@param depth integer
---@return integer[]
function M.descendant_headline_indices_in_lines (lines, index, depth)
  local descendant_indices = {}
  local level = M.headline_level_on_line(lines[index])
  if not level then return descendant_indices end
  for descendant_index = index + 1, #lines do
    local line = lines[descendant_index]
    local line_level = line:byte(1) == 42 -- '*'
                       and M.headline_level_on_line(line)
    if line_level then
      if line_level <= level then break end
      if line_level <= level + depth then
        table.insert(descendant_indices, descendant_index) end
    end
  end
  return descendant_indices
end

---@param metadata_sexp any
---@return boolean is it a gnid-only vognode's, one that shows only
---its gnid: an unknown viewnode or a restricted viewnode?
---Either takes a relRepo request, as a relationship member. Mirrors
---skg--gnid-only-vognode-sexp-p.
function M.gnid_only_vognode_sexp_p (metadata_sexp)
  if not sexpr.is_list(metadata_sexp) then return false end
  for _, head in ipairs({ 'unknown', 'restricted' }) do
    if compare.subtree_p(metadata_sexp,
                         { SKG, sexpr.symbol(head) }) then
      return true end
  end
  return false
end

---@param metadata_sexp any
---@return boolean is it a vognode's: an occurrence, a gnid-only
---vognode or a ghost?
function M.vognode_sexp_p (metadata_sexp)
  if not sexpr.is_list(metadata_sexp) then return false end
  return M.occurrence_sexp_p(metadata_sexp)
    or M.gnid_only_vognode_sexp_p(metadata_sexp)
    or compare.subtree_p(metadata_sexp, { SKG, sexpr.symbol('ghost') })
end

---@param line_number integer
---@return integer|nil the line of the headline's viewparent
function M.parent_line (line_number)
  local level = M.outline_level(line_number)
  if not level then return nil end
  return M.parent_headline_line(line_number, level)
end

---HOST_SEXP with the 'follow' symbol removed from its
---(viewRequests ...) form, dropping that form entirely if it becomes
---empty. The result equals HOST_SEXP when there was no follow request.
---@param host_sexp any
---@return any
function M.remove_follow_from_viewrequests (host_sexp)
  local FOLLOW = sexpr.symbol('follow')
  local VIEWREQUESTS = sexpr.symbol('viewRequests')
  local result = { host_sexp[1] }
  for i = 2, #host_sexp do
    local element = host_sexp[i]
    if sexpr.is_list(element) and element[1] == VIEWREQUESTS then
      local kept = { VIEWREQUESTS }
      for k = 2, #element do
        if element[k] ~= FOLLOW then
          table.insert(kept, element[k]) end
      end
      if #kept > 1 then table.insert(result, kept) end
    else
      table.insert(result, element) end
  end
  return result
end

---Remove every follower viewRequest from the buffer's headlines. Used on
---follow-decline so a lingering explicit-follow atom does not silently
---re-follow on the next save.
function M.strip_follow_requests_in_buffer ()
  local last = vim.api.nvim_buf_line_count(0)
  for line_number = 1, last do
    if M.at_headline_p(line_number) then
      local split = M.split_as_stars_metadata_title(
        M.line_text(line_number))
      if split and split.metadata ~= '' then
        local ok, sexp = pcall(M.read_metadata, split.metadata)
        if ok then
          local stripped = M.remove_follow_from_viewrequests(sexp)
          if not compare.values_equal(stripped, sexp) then
            M.replace_line(line_number, M.format_headline(
              split.stars, M.print_metadata(stripped), split.title))
          end
        end
      end
    end
  end
end

---Toggle the cursor between the start of the line and the start of
---the title (the text after stars and metadata). On a non-headline,
---just move to the beginning of the line.
function M.beginning_of_line ()
  local split = M.at_headline_p()
    and M.split_as_stars_metadata_title(M.get_current_headline_text())
    or nil
  if split then
    local line = M.line_text()
    local prefix_length = #split.stars + #split.metadata
    local rest = line:sub(prefix_length + 1)
    local spaces = #(rest:match('^[ \t]*') or '')
    local title_col = prefix_length + spaces -- 0-based byte column
    local current_col = vim.api.nvim_win_get_cursor(0)[2]
    if current_col ~= title_col then
      vim.api.nvim_win_set_cursor(0,
        { M.current_line_number(), title_col })
      return end
  end
  vim.api.nvim_win_set_cursor(0, { M.current_line_number(), 0 })
end

-- ── a headline's org parts: TODO keyword, priority, tags ───────────

---nvim-orgmode's TODO keywords (an OrgTodoKeywords), or nil without
---nvim-orgmode, when 'TODO' and 'DONE' stand for them.
---@return table|nil
function M.org_todo_keywords ()
  local ok, keywords = pcall(function ()
    return require('orgmode.config'):get_todo_keywords() end)
  return ok and keywords or nil
end

---The TODO keywords' names, in order.
---@return string[]
function M.todo_keyword_names ()
  local keywords = M.org_todo_keywords()
  return keywords and keywords:all_values() or { 'TODO', 'DONE' }
end

---TEXT, a headline's text after its stars and metadata, in the parts
---org gives it: { todo, priority, comment, title, tags }, where each
---part but the title is what precedes or follows it, spacing
---included, or ''. A TODO keyword is one of M.todo_keyword_names
---followed by a space or the end; a priority '[#X] '; 'COMMENT '; tags
---':a:b:' at the end after whitespace. The title is what org's
---'org-get-heading' with all four arguments returns, untrimmed.
---@param text string
---@return table
function M.org_heading_parts (text)
  local parts = { todo = '', priority = '', comment = '', tags = '' }
  local rest = text
  for _, keyword in ipairs(M.todo_keyword_names()) do
    if rest == keyword or vim.startswith(rest, keyword .. ' ') then
      parts.todo = rest:match('^' .. vim.pesc(keyword) .. ' *')
      rest = rest:sub(#parts.todo + 1)
      break end
  end
  parts.priority = rest:match('^%[#%w%] *') or ''
  rest = rest:sub(#parts.priority + 1)
  parts.comment = rest:match('^COMMENT +') or (rest == 'COMMENT' and rest) or ''
  rest = rest:sub(#parts.comment + 1)
  local before_tags, tags = rest:match('^(.-)(%s+:[%w_@#%%:]+:%s*)$')
  if before_tags and before_tags ~= '' then
    parts.tags, rest = tags, before_tags end
  parts.title = rest
  return parts
end

---Cycle the TODO keyword of the headline at or above the cursor
---(org's closest headline) by DIRECTION, 1 or -1, as org's TODO
---commands do, keeping its metadata: the keyword goes after the
---metadata, before the title. Through nvim-orgmode's keyword sequence
---and its fast-access prompt where configured, else none, TODO, DONE.
---The analog of the elisp org-todo advice, which, unlike this, writes
---the keyword before the metadata when point is on a body line.
---@param direction integer 1 or -1
function M.todo_cycle (direction)
  local line_number = M.current_line_number()
  while line_number >= 1 and not M.at_headline_p(line_number) do
    line_number = line_number - 1 end
  if line_number < 1 then return end
  local split = M.split_as_stars_metadata_title(M.line_text(line_number))
  local parts = M.org_heading_parts(split.title)
  local current = vim.trim(parts.todo)
  local new_keyword = M.next_todo_keyword(current, direction)
  if new_keyword == nil or new_keyword == current then return end
  local prefix = split.metadata ~= '' and (split.metadata .. ' ') or ''
  M.replace_line(line_number, split.stars .. prefix
    .. (new_keyword ~= '' and (new_keyword .. ' ') or '')
    .. parts.priority .. parts.comment .. parts.title .. parts.tags)
end

---The TODO keyword after CURRENT ('' for none) going DIRECTION, as
---nvim-orgmode cycles them, or nil when its fast-access prompt was
---left; without nvim-orgmode, through none, TODO, DONE.
---@param current string
---@param direction integer
---@return string|nil
function M.next_todo_keyword (current, direction)
  local keywords = M.org_todo_keywords()
  if not keywords then
    local cycle = { '', 'TODO', 'DONE' }
    for index, keyword in ipairs(cycle) do
      if keyword == current then
        return cycle[(index - 1 + direction) % #cycle + 1] end
    end
    return 'TODO' end
  local TodoState = require('orgmode.objects.todo_state')
  local todo_state = TodoState:new({ current_state = current,
                                     todos = keywords })
  local next_state
  if todo_state:has_fast_access() then
    next_state = todo_state:open_fast_access()
  elseif direction >= 0 then
    next_state = todo_state:get_next()
  else
    next_state = todo_state:get_prev() end
  return next_state and next_state.value or nil
end

---Wrap nvim-orgmode's TODO commands ('org_todo', 'org_todo_prev', and
---whatever else runs 'todo_next_state' or 'todo_prev_state'), so that
---on a headline of a skg buffer, or on any headline carrying skg
---metadata, they run M.todo_cycle, which keeps the metadata: the
---analog of the elisp advice on org-todo, which covers every way into
---it. nvim-orgmode's own commands corrupt the metadata, and in a view,
---which is no file, find no headline at all. The wrap is on the
---class, so it reaches every buffer. Idempotent; a no-op without
---nvim-orgmode.
function M.wrap_org_todo_actions ()
  local ok, org_mappings = pcall(require, 'orgmode.org.mappings')
  if not ok or org_mappings.skg_wraps_todo then return end
  org_mappings.skg_wraps_todo = true
  for method, direction in pairs({ todo_next_state = 1,
                                   todo_prev_state = -1 }) do
    local original = org_mappings[method]
    org_mappings[method] = function (...)
      if not M.skg_todo_cycle_applies_p() then return original(...) end
      M.todo_cycle(direction)
    end
  end
end

---Does M.todo_cycle stand in for org's TODO commands here: in a skg
---buffer (named 'skg://...'), or at a headline carrying skg metadata?
---@return boolean
function M.skg_todo_cycle_applies_p ()
  if vim.startswith(vim.api.nvim_buf_get_name(0), 'skg://') then
    return true end
  local line_number = M.current_line_number()
  while line_number >= 1 and not M.at_headline_p(line_number) do
    line_number = line_number - 1 end
  return line_number >= 1
         and M.split_as_stars_metadata_title(M.line_text(line_number))
               .metadata ~= ''
end

return M
