-- PURPOSE: The metadata editor. 'view_metadata' (':SkgViewMetadata',
-- <localleader>vm) opens the metadata of the headline at point as an
-- org tree in a buffer of its own, each field the user may set shown,
-- at its default where unset; <localleader>cc ('apply') writes the
-- edited tree back into the headline without saving the view, leaving
-- the cursor at the metadata's end; ':bd' cancels; S-left/S-right
-- cycle a field's values
-- (skg.sexpr_edit.sexpr_cycling). Each headline shows, in
-- parentheses, the herald its path produces, redrawn after each change
-- to the buffer's text. On a headline without
-- metadata it first asks for a skgrepo. Also asks for a skgrepo after
-- org's insert-heading-respect-content when the new headline cannot
-- inherit one ('wrap_org_insert_heading_actions', run by skg.buffer). Which
-- fields a kind has, and filling in and stripping their defaults, are
-- skg.sexpr.metadata_fields'; turning a sexp into org text and back is
-- skg.sexpr.org_bijection's. The Lua port of elisp/skg-sexpr-edit.el.
--
-- DEVIATION: the elisp made the display-only title group read-only
-- with text properties; nvim has no per-range read-only text, so
-- title edits are simply discarded at apply (the strip step drops
-- the title group whatever it holds).

local bijection = require('skg.sexpr.org_bijection')
local fields = require('skg.sexpr.metadata_fields')
local herald_rules = require('skg.herald_rules')
local heralds = require('skg.heralds')
local lens = require('skg.sexpr.lens')
local metadata = require('skg.metadata')
local picker = require('skg.picker')
local sexpr = require('skg.sexpr.parse')
local sexpr_cycling = require('skg.sexpr_edit.sexpr_cycling')
local request_repo = require('skg.request_repo')
local shared = require('skg.shared')

local M = {}

M.help_text =
  'Press <localleader>cc to save, :bd to cancel,'
  .. ' S-left/S-right to cycle values.'

---Edit the metadata sexp on the current headline. With no metadata,
---populates a minimal (skg node (skgRepos (nodeRepo X))) in place and
---opens the
---empty-node view over it: skgrepo pre-filled, the other editable
---fields childless, so an untouched apply yields just the skgrepo. A
---processed request in its '(editRequest ...)' is shown beside the
---other request, so that deleting it there clears it.
function M.view_metadata ()
  if not metadata.at_headline_p() then error('Not on a headline') end
  local source_buf = vim.api.nvim_get_current_buf()
  local line_number = metadata.current_line_number()
  local split = metadata.split_as_stars_metadata_title(
    metadata.get_current_headline_text())
  if not split then error('Not on a headline') end
  if split.metadata == '' then
    M.open_empty_node_view(source_buf, line_number, split)
    return end
  local sexp = sexpr.read(split.metadata)
  M.open_edit_buffer(M.org_text_to_show(sexp, split.title),
                     source_buf, line_number,
                     #split.stars, #split.metadata,
                     fields.kind_of_sexp(sexp))
  M.goto_field_value('nodeRepo')
end

---The org text the edit buffer shows for METADATA_SEXP, a headline's
---metadata, whose title is TITLE: each field its kind may set filled
---in, under a display-only title group when it is an occurrence's.
---@param metadata_sexp any
---@param title string|nil
---@return string
function M.org_text_to_show (metadata_sexp, title)
  local kind = fields.kind_of_sexp(metadata_sexp)
  local org_text = bijection.sexp_to_org(metadata_sexp)
  if not kind then return org_text end
  return fields.fillIn_defaults_in_org(
    org_text, kind,
    metadata.occurrence_sexp_p(metadata_sexp) and title or nil)
end

---Populate minimal metadata on the metadata-less headline, then open
---its metadata view with the chosen skgrepo pre-filled and every other
---editable field childless.
---@param source_buf integer
---@param line_number integer
---@param split table
function M.open_empty_node_view (source_buf, line_number, split)
  local skgrepo = request_repo.populate_minimal_node_metadata()
  if not skgrepo then return end
  local new_split = metadata.split_as_stars_metadata_title(
    metadata.line_text(line_number))
  M.open_edit_buffer(
    M.empty_node_org_text(skgrepo, split.title),
    source_buf, line_number,
    #new_split.stars, #new_split.metadata,
    shared.metadata_kind('node'))
  M.goto_field_value('nodeRepo')
end

---Org text for the empty-node metadata view: SKGREPO pre-filled;
---TITLE, if non-blank, under a display-only title group; every other
---editable field childless, so the strip step drops the ones the user
---never populates.
---@param skgrepo string
---@param title string
---@return string
function M.empty_node_org_text (skgrepo, title)
  local headlines = {}
  table.insert(headlines, { level = 1, text = 'title' })
  if title and not title:match('^%s*$') then
    table.insert(headlines, { level = 2, text = title }) end
  table.insert(headlines, { level = 1, text = 'skg' })
  table.insert(headlines, { level = 2, text = 'node' })
  table.insert(headlines, { level = 2, text = 'skgRepos' })
  table.insert(headlines, { level = 3, text = 'nodeRepo' })
  table.insert(headlines, { level = 4, text = skgrepo })
  for _, name in ipairs(fields.field_names(shared.metadata_kind('node'))) do
    table.insert(headlines, { level = 2, text = name })
  end
  return fields.headlines_to_org(headlines)
end

---Open the edit buffer over ORG_TEXT, remembering where the metadata
---lives in the source buffer (line + byte range) so apply can splice it.
---@param org_text string
---@param source_buf integer
---@param line_number integer
---@param metadata_start integer 0-based byte column
---@param metadata_length integer
---@param kind table|nil the headline's kind, from 'shared/metadata-fields.json'
function M.open_edit_buffer (org_text, source_buf, line_number,
                             metadata_start, metadata_length, kind)
  local buf = require('skg.buffer').generate_new_buffer(
    'skg://skg-metadata-edit')
  local lines = { M.help_text, '' }
  for _, line in ipairs(vim.split(org_text, '\n')) do
    table.insert(lines, line) end
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  -- No file: ':w' writes nothing, as Emacs's C-x C-s there applies
  -- nothing, and ':bd' cancels without asking, as Emacs's C-x k does.
  vim.bo[buf].buftype = 'nofile'
  vim.bo[buf].swapfile = false
  vim.bo[buf].filetype = 'org'
  vim.bo[buf].modified = false
  vim.b[buf].skg_edit_source_buf = source_buf
  vim.b[buf].skg_edit_line = line_number
  vim.b[buf].skg_edit_start = metadata_start
  vim.b[buf].skg_edit_length = metadata_length
  -- The kind is kept by its first atom, a string, since a buffer
  -- variable holds a copy of what it is given.
  vim.b[buf].skg_edit_kind_atom = kind and kind.atoms[1] or nil
  local call_showing_refusal = require('skg.keymaps').call_showing_refusal
  vim.keymap.set('n', '<localleader>cc',
                 function () call_showing_refusal(M.apply, buf) end,
                 { buffer = buf,
                   desc = 'Apply the edited metadata' })
  vim.keymap.set('n', '<S-Left>',
                 function () call_showing_refusal(sexpr_cycling.cycle_left) end,
                 { buffer = buf, desc = 'Cycle this value left' })
  vim.keymap.set('n', '<S-Right>',
                 function () call_showing_refusal(sexpr_cycling.cycle_right) end,
                 { buffer = buf, desc = 'Cycle this value right' })
  vim.api.nvim_set_current_buf(buf)
  M.decorate_with_heralds(buf)
  vim.api.nvim_create_autocmd({ 'TextChanged', 'TextChangedI' }, {
    buffer = buf,
    callback = function () M.redraw_heralds(buf) end })
end

-- ── herald hints ───────────────────────────────────────────────────

M.herald_hints_namespace =
  vim.api.nvim_create_namespace('skg-metadata-edit-herald-hints')

---Append, per headline of BUF, the herald its metadata path produces:
---colored per herald rules, inside (uncolored) parentheses, after the
---rest of the title. Implemented as virtual text, so the hints never
---become buffer text -- applying reads titles, and a herald baked into
---a title would corrupt the sexp. A no-op without a rule table (e.g.
---no server connection). Each change to the buffer's text redraws
---them ('redraw_heralds', on TextChanged and TextChangedI). Mirrors
---skg-sexp-edit--decorate-with-heralds.
---@param buf integer
function M.decorate_with_heralds (buf)
  if not herald_rules.get_rules() then return end
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local kind_atoms = M.kind_atoms_in_lines(lines)
  local path = {} -- { level, title } entries, outermost first
  for row, line in ipairs(lines) do
    local stars, title = line:match('^(%*+) (.*)$')
    if stars then
      local level = #stars
      while #path > 0 and path[#path].level >= level do
        table.remove(path) end
      table.insert(path, { level = level, title = vim.trim(title) })
      local labels = {}
      for _, entry in ipairs(path) do table.insert(labels, entry.title) end
      local chunks = M.herald_for_label_path(labels, kind_atoms)
      if chunks then
        local virt_text = { { ' (', 'Normal' } }
        for _, chunk in ipairs(chunks) do table.insert(virt_text, chunk) end
        table.insert(virt_text, { ')', 'Normal' })
        vim.api.nvim_buf_set_extmark(buf, M.herald_hints_namespace,
                                     row - 1, 0,
                                     { virt_text = virt_text,
                                       virt_text_pos = 'eol' })
      end
    end
  end
end

---Clear BUF's herald hints and draw them anew, so they show the
---values as they stand. Mirrors skg-sexp-edit--redraw-heralds.
---@param buf integer
function M.redraw_heralds (buf)
  vim.api.nvim_buf_clear_namespace(buf, M.herald_hints_namespace, 0, -1)
  M.decorate_with_heralds(buf)
end

---The kind atoms the metadata view in LINES shows: each level-2
---headline whose title is an atom of a kind in
---'shared/metadata-fields.json'. The heralds of a kind's parts fire
---only beside its atom, so each hint's object carries them. Mirrors
---skg-sexp-edit--kind-atoms-in-buffer.
---@param lines string[]
---@return string[]
function M.kind_atoms_in_lines (lines)
  local atoms = {}
  for _, line in ipairs(lines) do
    local title = line:match('^%*%* (.*)$')
    if title and shared.metadata_kind(vim.trim(title)) then
      table.insert(atoms, vim.trim(title)) end
  end
  return atoms
end

---The herald display chunks for the metadata-view headline whose
---label path from the buffer's root is LABELS (title strings,
---outermost first), or nil when that path produces none. Builds a
---minimal object sexp along the path, with KIND_ATOMS beside it at the
---top level, and runs the same lens engine the heralds view uses, so
---the hint matches what the content view would show. Mirrors
---skg-sexp-edit--herald-for-label-path.
---@param labels string[]
---@param kind_atoms string[]|nil
---@return table[]|nil
function M.herald_for_label_path (labels, kind_atoms)
  local rules = herald_rules.get_rules()
  if not rules or #labels == 0 then return nil end
  local path_object = M.nest_label_path(labels)
  local object = { path_object[1] }
  for _, atom in ipairs(kind_atoms or {}) do
    local in_path = false
    for i = 2, #path_object do
      if path_object[i] == sexpr.symbol(atom) then in_path = true end
    end
    if not in_path then table.insert(object, sexpr.symbol(atom)) end
  end
  for i = 2, #path_object do table.insert(object, path_object[i]) end
  local ok, tokens = pcall(lens.transform_sexp_flat, object, rules)
  if not ok or not tokens then return nil end
  return heralds.tokens_to_chunks_with_rels(tokens, nil)
end

---Nest LABELS (title strings, outermost first) into an object sexp:
---the labels skg, writeProtected, true become (skg (writeProtected
---true)). Mirrors skg-sexp-edit--nest-label-path.
---@param labels string[]
---@return any[]
function M.nest_label_path (labels)
  local nested = sexpr.symbol(labels[#labels])
  for i = #labels - 1, 1, -1 do
    nested = { sexpr.symbol(labels[i]), nested } end
  if sexpr.is_list(nested) then return nested end
  return { nested }
end

---Move the cursor to the first child headline under FIELD_NAME.
---@param field_name string
function M.goto_field_value (field_name)
  for line = 1, vim.api.nvim_buf_line_count(0) do
    local text = metadata.line_text(line)
    if text:match('^%*+ ' .. field_name .. '$') then
      local child = metadata.next_headline_line(line)
      vim.api.nvim_win_set_cursor(0, { child or line, 0 })
      return
    end
  end
end

---Apply the edit buffer back into the source headline's metadata,
---then kill the edit buffer and return to the source buffer, the
---cursor just after the metadata, where Emacs leaves point.
---@param buf integer
function M.apply (buf)
  local source_buf = vim.b[buf].skg_edit_source_buf
  local line_number = vim.b[buf].skg_edit_line
  local start_col = vim.b[buf].skg_edit_start
  local length = vim.b[buf].skg_edit_length
  if not source_buf or not vim.api.nvim_buf_is_valid(source_buf) then
    error('The buffer this metadata came from is no longer open') end
  local kind_atom = vim.b[buf].skg_edit_kind_atom
  local new_text = M.metadata_text_to_save(
    table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n'),
    kind_atom and shared.metadata_kind(kind_atom) or nil)
  vim.bo[buf].modified = false
  vim.api.nvim_buf_delete(buf, { force = true })
  vim.api.nvim_set_current_buf(source_buf)
  vim.api.nvim_buf_set_text(
    source_buf, line_number - 1, start_col,
    line_number - 1, start_col + length, { new_text })
  vim.api.nvim_win_set_cursor(0, { line_number, start_col + #new_text })
end

---The metadata text that applying the edit buffer's ORG_TEXT writes
---into the source headline: ORG_TEXT stripped of the fields of KIND (a
---kind from 'shared/metadata-fields.json', or nil) at their defaults,
---as a sexp.
---@param org_text string
---@param kind table|nil
---@return string
function M.metadata_text_to_save (org_text, kind)
  if kind then org_text = fields.strip_defaults_from_org(org_text, kind) end
  return sexpr.to_string(bijection.org_to_sexp(org_text))
end

-- ── a skgrepo for a new headline ───────────────────────────────────

---Whether the save can give the headline at LINE_NUMBER a skgrepo by
---inheritance, as the server's walk rootward decides
---('skgrepo_of_nearest_occurrence_ancestor'): it passes through
---gnid-only vognodes, ghosts, tombstones and folders, and through
---headlines without
---metadata, which inherit the same way; the first other ancestor must
---be an occurrence. A root cannot inherit, nor can a
---headline whose walk ends at an alias, an ID, a flag or a change
---viewnode, or meets no occurrence.
---Mirrors skg--headline-can-inherit-skgrepo-p.
---@param line_number integer
---@return boolean
function M.headline_can_inherit_skgrepo_p (line_number)
  local line = line_number
  while true do
    local level = metadata.outline_level(line)
    line = level and metadata.parent_headline_line(line, level)
    if not line then return false end
    local metadata_sexp = metadata.metadata_sexp_at_line_or_nil(line)
    local kind = fields.kind_of_sexp(metadata_sexp)
    local kind_name = kind and kind.kind
    if kind_name == 'occurrence' then return true end
    if not (kind_name == nil or kind_name == 'ghost'
            or kind_name == 'tombstone' or kind_name == 'folder'
            or metadata.gnid_only_vognode_sexp_p(metadata_sexp)) then
      return false end
  end
end

---After one of org's insert-heading actions, give the new headline a
---skgrepo if it cannot inherit one. Acts only in a content view, on a
---new, empty headline, when M.headline_can_inherit_skgrepo_p says no.
---Routes through request_repo.request_repo, which on a metadata-less headline
---prompts for an owned skgrepo (picker.prompt_for_owned_repo, no
---prompt when only one is owned) and writes minimal node metadata
---(request_repo.populate_minimal_node_metadata) -- the quick path, no edit
---buffer. (The full metadata view is reserved for an explicit
---<localleader>vm.) Mirrors skg-sexp-edit--after-insert-headline.
function M.after_insert_headline ()
  if vim.b.skg_content_view ~= true then return end
  local line = metadata.current_line_number()
  if not metadata.line_text(line):match('^%*+%s*$') then return end
  if M.headline_can_inherit_skgrepo_p(line) then return end
  require('skg.keymaps').call_showing_refusal(request_repo.request_repo)
end

---Wrap nvim-orgmode's 'org_insert_heading_respect_content' so that it
---runs M.after_insert_headline after it: the analog of the elisp
---advice on org-insert-heading-respect-content, which only that
---command, not M-RET's org-meta-return, runs. In a skg buffer, which
---nvim-orgmode cannot read as a file, the insertion itself is
---M.insert_heading_respect_content's. The wrap is on the class, so it
---reaches every buffer. Idempotent; a no-op without nvim-orgmode.
function M.wrap_org_insert_heading_actions ()
  local ok, org_mappings = pcall(require, 'orgmode.org.mappings')
  if not ok or org_mappings.skg_wraps_insert_heading then return end
  org_mappings.skg_wraps_insert_heading = true
  local original = org_mappings.insert_heading_respect_content
  org_mappings.insert_heading_respect_content = function (self, suffix)
    local result
    if vim.startswith(vim.api.nvim_buf_get_name(0), 'skg://')
       and M.insert_heading_respect_content(suffix) then
      result = true
    else
      result = original(self, suffix) end
    M.after_insert_headline()
    return result
  end
end

---Insert a headline at the level of the one at or above the cursor,
---after that headline's subtree, SUFFIX (default none) after its
---stars, and enter insert mode at its end, as org's
---insert-heading-respect-content does. False, inserting nothing, when
---no headline is at or above the cursor.
---@param suffix string|nil
---@return boolean
function M.insert_heading_respect_content (suffix)
  local line = metadata.current_line_number()
  while line >= 1 and not metadata.at_headline_p(line) do
    line = line - 1 end
  if line < 1 then return false end
  local subtree_end = (metadata.next_headline_after_subtree(line)
                       or vim.api.nvim_buf_line_count(0) + 1) - 1
  vim.api.nvim_buf_set_lines(0, subtree_end, subtree_end, false,
    { string.rep('*', metadata.outline_level(line)) .. ' ' .. (suffix or '') })
  vim.api.nvim_win_set_cursor(0, { subtree_end + 1, 0 })
  vim.cmd('startinsert!')
  return true
end

return M
