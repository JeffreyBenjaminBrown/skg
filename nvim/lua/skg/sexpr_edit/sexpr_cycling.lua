-- PURPOSE: S-left / S-right in the metadata editor (skg.sexpr_edit):
-- replace the field value at point with the previous or next value
-- the field may take, prompting for the arguments of one that takes
-- them. Dispatch is based on the parent headline text; what a field's
-- cycle runs through comes from 'shared/metadata-fields.json'
-- (skg.sexpr.metadata_fields), a nodeRepo's from the owned skgrepos.
-- The Lua port of elisp/skg-sexpr-edit/skg-sexpr-cycling.el.
--
-- ENTRY POINTS: 'cycle_left', 'cycle_right'.

local config = require('skg.config')
local fields = require('skg.sexpr.metadata_fields')
local metadata = require('skg.metadata')
local picker = require('skg.picker')
local restore_requests = require('skg.restore_requests')
local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')

local M = {}

---The values to cycle through for FIELD_NAME, or nil when the field
---is not cycleable. The nodeRepo cycles through the owned skgrepos;
---every other field cycles as 'shared/metadata-fields.json' says
---for the kind of the headline being edited: a value offered only to
---an editable headline is left out when the edit buffer sets
---writeProtected to true or to the request for an editable view, and
---one offered only to a removed member when the headline's metadata
---lacks '(diff (rel removed))'. On a headline write-protected when the
---editor opened, writeProtected cycles between 'true' and that request,
---never off (skg.sexpr.metadata_fields's 'cycle_values'). The diff
---view's restore requests are described in 'docs/diff-view.org',
---"Restoring what a change removed". Mirrors
---skg-sexp-edit--cycle-values-for-field.
---@param field_name string
---@return string[]|nil
function M.cycle_values_for_field (field_name)
  if field_name == 'nodeRepo' then -- from the config
    local skgrepos = config.owned_repos()
    if skgrepos and #skgrepos > 0 then return skgrepos end
    return nil end
  local source_sexp = M.source_sexp()
  return fields.cycle_values(M.edit_buffer_kind(), field_name,
                             M.editable_p(),
                             restore_requests.removed_membership_p(source_sexp),
                             source_sexp ~= nil
                               and metadata.node_write_protected_p(source_sexp))
end

---The kind of the headline the current edit buffer edits, from
---'shared/metadata-fields.json', or nil.
---@return table|nil
function M.edit_buffer_kind ()
  local kind_atom = vim.b.skg_edit_kind_atom
  return kind_atom and shared.metadata_kind(kind_atom) or nil
end

---Is the headline being edited editable: does the current edit buffer
---set its writeProtected field neither to true nor to the request for
---an editable view, which keeps the mark until the server redraws it?
---@return boolean
function M.editable_p ()
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  for i, line in ipairs(lines) do
    local stars = line:match('^(%*+) writeProtected$')
    if stars then
      return lines[i + 1] ~= stars .. '* true'
        and lines[i + 1] ~= stars .. '* ' .. fields.editable_view_request end
  end
  return true
end

---Prompt for ARGUMENT of the field value VALUE, as
---'shared/metadata-fields.json' describes it: an id (a pasted link is
---accepted), a skgrepo, or one of a fixed list.
---@param value string
---@param argument table
---@return string|nil
function M.read_argument (value, argument)
  if argument.of == 'id' then
    return vim.fn.input(value .. ': ID (or paste a link): ') end
  if argument.of == 'skgrepo' then
    local names = config.repo_names() or {}
    return picker.completing_read_with_cycle(
      value .. ': skgrepo: ', names, { cycle_values = names }) end
  return picker.completing_read_with_cycle(
    value .. ': ', argument.one_of,
    { require_match = true, cycle_values = argument.one_of })
end

---The metadata sexp the current edit buffer was opened on, as its
---source buffer still holds it, or nil.
---@return any
function M.source_sexp ()
  local source_buf = vim.b.skg_edit_source_buf
  if not source_buf or not vim.api.nvim_buf_is_valid(source_buf) then
    return nil end
  local line = vim.api.nvim_buf_get_lines(
    source_buf, vim.b.skg_edit_line - 1, vim.b.skg_edit_line, false)[1]
  if not line then return nil end
  local ok, parsed = pcall(sexpr.read,
    line:sub(vim.b.skg_edit_start + 1,
             vim.b.skg_edit_start + vim.b.skg_edit_length))
  if ok then return parsed end
  return nil
end

---Cycle the headline value at point by DIRECTION (1 or -1); dispatch
---is based on the parent headline text. Choosing a value that takes
---arguments prompts for each; a blank answer leaves the value without
---arguments, and a blank 'Repo:' changes nothing, as in Emacs.
---FIELD_VALUE is found among the values whole, or by its first word
---when it carries arguments ('merge ID'). A TODO keyword, a priority
---or tags typed on the value's headline, or on its field's, are no
---part of either, and the new value keeps them, as Emacs's
---'org-get-heading' and 'org-edit-headline' do.
---@param direction integer
function M.cycle (direction)
  if not metadata.at_headline_p() then error('Not on a headline') end
  local line = metadata.current_line_number()
  local split = metadata.split_as_stars_metadata_title(
    metadata.line_text(line))
  local parts = metadata.org_heading_parts(
    split.title ~= '' and split.title or split.metadata)
  local field_value = vim.trim(parts.title)
  local level = metadata.outline_level(line)
  local parent_line = metadata.parent_headline_line(line, level)
  if not parent_line then error('Cannot determine parent field') end
  local parent = vim.trim(metadata.org_heading_parts(
    metadata.split_as_stars_metadata_title(
      metadata.line_text(parent_line)).title).title)
  ---Replace the value's text with TEXT, keeping a TODO keyword, a
  ---priority and tags typed around it, as org's 'org-edit-headline'.
  local function edit_value (text)
    metadata.replace_line(line, string.rep('*', level) .. ' ' .. parts.todo
      .. parts.priority .. parts.comment .. text .. parts.tags)
  end
  local values = M.cycle_values_for_field(parent)
  if values then
    local index = nil
    for i, value in ipairs(values) do
      if value == field_value then index = i break end
    end
    if not index then
      local first_word = field_value:match('^(%S+)')
      for i, value in ipairs(values) do
        if value == first_word then index = i break end
      end
    end
    local new_value =
      values[((index or 1) - 1 + direction) % #values + 1]
    edit_value(new_value)
    local arguments = fields.value_arguments(
      M.edit_buffer_kind(), parent, new_value)
    if arguments then
      local texts = { new_value }
      for _, argument in ipairs(arguments) do
        local answer = M.read_argument(new_value, argument)
        if not answer or vim.trim(answer) == '' then return end
        table.insert(texts, vim.trim(answer))
      end
      edit_value(table.concat(texts, ' '))
    end
  elseif parent == 'nodeRepo' then
    local answer = vim.trim(vim.fn.input('Repo: ', field_value))
    if answer ~= '' then edit_value(answer) end
  else
    error(string.format("Field '%s' is not cycleable", parent))
  end
end

---Cycle the value at point to the previous one. Mirrors
---skg-sexp-edit-cycle-left.
function M.cycle_left ()
  M.cycle(-1)
end

---Cycle the value at point to the next one. Mirrors
---skg-sexp-edit-cycle-right.
function M.cycle_right ()
  M.cycle(1)
end

return M
