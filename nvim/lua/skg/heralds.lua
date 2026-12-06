-- PURPOSE: Draw the heralds -- the short colored tokens a view shows
-- in place of each headline's '(skg ...)' metadata -- and keep them
-- current while the user edits. skg.buffer turns them on in every
-- view ('enable'); ':SkgHeraldsToggle' ('<localleader>vh', 'toggle')
-- turns them off and on. 'apply_to_line' draws one headline's heralds
-- from 'chunks_from_metadata', and 'reapply_to_line' clears and
-- redraws them; 'watch_buffer' redraws the lines an
-- edit touches, and the folders above them. The view faces (the
-- colors of the view's own text) are defined here too.
-- The rule table, which skg.herald_rules fetches from the server
-- (server/heralds.rs), places the tokens other than the relationship
-- heralds, through skg.sexpr.lens; this client renders the
-- relationship heralds and property counts itself, from the semantic
-- facts of '(view ...)' (skg.heralds_relationships), and this module
-- puts them where the rule table's sentinel stands
-- ('tokens_to_chunks_with_rels'). Three heralds need what
-- the headline's own metadata cannot say, so this client supplies it:
-- a 'repoBoundary' gets its skgrepo's label
-- ('with_repoBoundary_label'), a pending detachment the atom
-- 'pendingDetachment' ('sexp_for_lens'), and a changed folder its
-- label in place of the lens's ('changed_folder_chunks').
-- Saying what each herald means is skg.describe_heralds's. Covering
-- what a followed-and-followers-folder member restates is skg.follow_dedup's, which this
-- module refreshes beside its own. Rewriting only the changed
-- headlines is skg.redraw_delta's, which edits inside
-- 'call_without_watching' and re-heralds the lines itself.
-- A window's options for the buffer it shows ('set_up_window': a
-- view's faces and truncated lines, the conceal of heralds and
-- readable IDs) are set here too, whenever a buffer enters a window.
-- The Lua port of elisp/heralds-minor-mode.el.
--
-- DISPLAY MECHANISM. Where Emacs uses an overlay with a 'display'
-- property (the metadata text stays in the buffer but is shown as the
-- herald string), here one extmark per headline conceals the metadata
-- extent and renders the heralds as inline virtual text whose chunk
-- list carries per-chunk highlight groups. The buffer text is
-- untouched either way, so saves round-trip the full metadata.
-- Concealment needs window-local options ('conceallevel' 2), which
-- 'set_up_window' gives every window showing a heralded buffer; its
-- 'concealcursor' names every mode, so that, as Emacs's overlay, the
-- conceal never reveals the metadata, not even on the cursor line.
--
-- The elisp version's orphaned-overlay guard (overlays surviving a
-- major-mode switch that killed the tracking variable) has no analog:
-- extmarks live in a namespace, and clearing the namespace is always
-- complete.

local herald_rules = require('skg.herald_rules')
local heralds_relationships = require('skg.heralds_relationships')
local lens = require('skg.sexpr.lens')
local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')

local M = {}

local styled = heralds_relationships.styled
local assq = heralds_relationships.assq

---skg.metadata, required late: it requires modules that require this
---one.
---@return table
local function metadata ()
  return require('skg.metadata')
end

---skg.change_facts, required late, since it requires skg.metadata.
---@return table
local function change_facts ()
  return require('skg.change_facts')
end

---skg.detach_attach, required late, since it requires skg.metadata.
---@return table
local function detach_attach ()
  return require('skg.detach_attach')
end

M.namespace = vim.api.nvim_create_namespace('skg-heralds')

-- The placeholder token the server's `rels` and `props` rules emit
-- (RELS_SPANS_SENTINEL in server/heralds.rs). The relationship heralds
-- are per-character styled spans -- more than the rule table's
-- atom-level coloring can express -- so the rule only positions them by
-- emitting this sentinel, which `chunks_from_metadata' replaces with the
-- spans it renders from the semantic '(rels ...)', '(props ...)' and
-- '(birth ...)' facts of '(view ...)'. The analog of
-- `heralds--rels-sentinel' in elisp.
M.RELS_SENTINEL = '__RELS_SPANS__'

---Define the highlight group SkgHeraldSTYLE for each style in
---'shared/herald-styles.json' (see shared.style_highlight_group).
function M.define_highlight_groups ()
  for name, look in pairs(shared.herald_styles.styles) do
    vim.api.nvim_set_hl(0, shared.style_highlight_group(name),
      { fg = look.foreground, bg = look.background,
        underline = look.underline, default = true })
  end
end
M.define_highlight_groups()

---Call DEFINE, which defines highlight groups, again after each
---':colorscheme', which clears every group, so that skg's colours
---survive a colorscheme, as Emacs's faces survive 'load-theme'. NAME
---names the autocmd's group, which loading the module again replaces.
---@param name string
---@param define fun()
function M.define_again_after_colorscheme (name, define)
  vim.api.nvim_create_autocmd('ColorScheme', {
    group = vim.api.nvim_create_augroup(name, { clear = true }),
    callback = define })
end

-- ── view faces ──────────────────────────────────────────────────────
-- Skg dictates every face in a view: the view_faces of
-- shared/herald-styles.json (which the Emacs client reads too) define
-- the highlight groups SkgViewNAME, and a view window's 'winhighlight'
-- maps the groups the view uses (Normal, the org headline levels,
-- links, ...) to them. Colors and weights only, not the typeface.

---The highlight group of view face NAME: 'headline_level_1' ->
---'SkgViewHeadlineLevel1'.
---@param name string
---@return string
function M.view_face_group (name)
  return 'SkgView' .. ('_' .. name):gsub('_(%w)', string.upper)
end

---Whether a view draws each headline level in its own color, the
---headline_level_N view faces. When false, a headline's stars and text
---take the default view face; the heralds keep their colors.
---':SkgToggleRainbowHeadlines' (M.toggle_rainbow_headlines) flips it.
M.rainbow_headlines = true

---Define the SkgViewNAME highlight groups. A face with no background
---gets the default's, so nothing of the user's theme shows through.
---While M.rainbow_headlines is false, the headline levels take the
---default face. FORCE replaces groups already defined, as a toggle
---must; without it a user's own definition of a group stays.
---@param force boolean|nil
function M.define_view_face_groups (force)
  local default_entry = nil
  for _, entry in ipairs(shared.herald_styles.view_faces) do
    if entry.name == 'default' then default_entry = entry end
  end
  local default_background = default_entry and default_entry.background
  for _, entry in ipairs(shared.herald_styles.view_faces) do
    local look = entry
    if not M.rainbow_headlines
       and entry.name:sub(1, #'headline_level_') == 'headline_level_' then
      look = default_entry end
    vim.api.nvim_set_hl(0, M.view_face_group(entry.name),
      { fg = look.foreground, bg = look.background or default_background,
        bold = look.weight == 'bold', underline = look.underline,
        default = not force })
  end
end
M.define_view_face_groups()

---Turn the rainbow of headline colors off in every view, or back on
---(M.rainbow_headlines).
function M.toggle_rainbow_headlines ()
  M.rainbow_headlines = not M.rainbow_headlines
  M.define_view_face_groups(true)
  vim.notify('skg: rainbow headlines '
             .. (M.rainbow_headlines and 'on' or 'off'))
end

M.define_again_after_colorscheme('skg_heralds_highlights', function ()
  M.define_highlight_groups()
  M.define_view_face_groups()
end)

---The 'winhighlight' value for a view window.
M.view_winhighlight = (function ()
  local pairs_list = {}
  for _, entry in ipairs(shared.herald_styles.view_faces) do
    for _, group in ipairs(entry.nvim) do
      table.insert(pairs_list, group .. ':' .. M.view_face_group(entry.name))
    end
  end
  return table.concat(pairs_list, ',')
end)()

---@param style table|nil a lens style keyword symbol, e.g. GO
---@return string|nil highlight group name, or nil if it names no style
function M.style_highlight_group (style)
  if style == nil then return nil end
  local name = sexpr.atom_text(style):lower()
  if shared.herald_styles.styles[name] == nil then return nil end
  return shared.style_highlight_group(name)
end


-- ── tokens -> display chunks ───────────────────────────────────────

---Is CHARACTER in the keep-class of the structural-colon rule?
---(Alphanumerics, '+', ' ' and '-' keep an adjacent colon, since they
---often appear as label values or separators. A colon after '⌂' stays
---too, as in "⌂:LABEL", and one before '~', as in "request:~NAME",
---which M.strip_structural_colons sees to.)
---@param character string|nil one character, possibly multibyte
---@return boolean
function M.keeps_adjacent_colon (character)
  if character == nil then return false end
  if character == '+' or character == ' ' or character == '-' then
    return true end
  return M.alphanumeric_p(character)
end

---Is CHARACTER a letter or a digit, in any script, as Emacs's
---'[[:alnum:]]' reads one? In ASCII and Latin-1 the letters and
---digits ('ª', 'µ' and 'º' among them); beyond, what Neovim's
---'charclass' calls a word character or puts in a class of its own
---(the CJK scripts), which leaves out punctuation, symbols such as
---'☮' and '⟳', and emoji. (Unlike Emacs, it also leaves out the
---letter-like numbers, such as 'Ⅻ'.)
---@param character string one character, possibly multibyte
---@return boolean
function M.alphanumeric_p (character)
  local code = vim.fn.char2nr(character)
  if code < 0x80 then return character:match('^%w$') ~= nil end
  if code < 0x100 then
    return code == 0xaa or code == 0xb5 or code == 0xba
           or (code >= 0xc0 and code ~= 0xd7 and code ~= 0xf7) end
  local class = vim.fn.charclass(character)
  return class == 2 or class >= 0x100
end

---TOKEN's characters as a flat list of {character, style} cells.
---@param token table a lens token
---@return table[]
function M.token_character_cells (token)
  local cells = {}
  for _, chunk in ipairs(token.chunks) do
    for _, character in ipairs(vim.fn.split(chunk.text, '\\zs')) do
      table.insert(cells, { character = character,
                            style = chunk.style }) end
  end
  return cells
end

---Remove structural colons from CELLS: a colon is structural when
---the character before or after it is outside the keep-class, unless
---the character before it is '⌂' (as in "⌂:LABEL") or the one after
---it is '~' (as in "request:~NAME"). The scan mirrors the elisp regex's
---two alternatives, left to right and non-overlapping ('(X):' -> X,
---then ':(Y)' -> Y).
---@param cells table[]
---@return table[]
function M.strip_structural_colons (cells)
  local kept = {}
  local i = 1
  while i <= #cells do
    local previous = cells[i - 1]
    local this = cells[i]
    local following = cells[i + 1]
    if following and following.character == ':'
       and this.character ~= ':' and this.character ~= '⌂'
       and not M.keeps_adjacent_colon(this.character) then
      table.insert(kept, this)
      i = i + 2
    elseif this.character == ':' and following
           and not (previous and previous.character == '⌂')
           and following.character ~= '~'
           and not M.keeps_adjacent_colon(following.character) then
      table.insert(kept, following)
      i = i + 2
    else
      table.insert(kept, this)
      i = i + 1 end
  end
  return kept
end

---@param chunks table[]|nil
---@return string the display text of CHUNKS
function M.chunks_text (chunks)
  local pieces = {}
  for _, chunk in ipairs(chunks or {}) do
    table.insert(pieces, chunk[1]) end
  return table.concat(pieces)
end

---Concatenate a lens TOKEN's chunk texts (to recognize the sentinel).
---@param token table
---@return string
function M.token_text (token)
  local pieces = {}
  for _, chunk in ipairs(token.chunks) do
    table.insert(pieces, chunk.text) end
  return table.concat(pieces)
end

---Convert lens TOKENS to virtual-text chunks: tokens separated by a
---space, except tokens marked abut, which join the preceding token
---with no separator; structural colons stripped; styles mapped to
---highlight groups, with consecutive same-style characters grouped;
---nil when there is nothing to show (no herald, no extmark). The first
---sentinel token is replaced by REL_CHUNKS (the rendered
---relationship-herald spans), and any later one is dropped: the rule table emits the sentinel from both
---the 'rels' and the 'props' rule, so a headline with both carries
---two. When REL_CHUNKS is nil every sentinel -- which should then be
---absent -- is dropped.
---@param tokens table[]
---@param rel_chunks table[]|nil
---@return table[]|nil
function M.tokens_to_chunks_with_rels (tokens, rel_chunks)
  if #tokens == 0 then return nil end
  local chunks = {}
  local emitted = false
  local rel_chunks_placed = false
  local function sep_if_needed (abut)
    if emitted and not abut then
      table.insert(chunks, { ' ', 'Normal' }) end
  end
  for _, token in ipairs(tokens) do
    if M.token_text(token) == M.RELS_SENTINEL then
      if rel_chunks and #rel_chunks > 0 and not rel_chunks_placed then
        sep_if_needed(token.abut)
        for _, c in ipairs(rel_chunks) do
          table.insert(chunks, c) end
        emitted = true
        rel_chunks_placed = true
      end
    else
      local cells = M.strip_structural_colons(
        M.token_character_cells(token))
      if #cells > 0 then
        sep_if_needed(token.abut)
        local cur_text, cur_style = nil, nil
        local function flush ()
          if cur_text and #cur_text > 0 then
            table.insert(chunks,
              { cur_text,
                M.style_highlight_group(cur_style) or 'Normal' }) end
        end
        for _, cell in ipairs(cells) do
          if cur_text ~= nil and cell.style == cur_style then
            cur_text = cur_text .. cell.character
          else
            flush(); cur_text = cell.character
            cur_style = cell.style end
        end
        flush()
        emitted = true
      end
    end
  end
  if #chunks == 0 then return nil end
  return chunks
end

---SEXP, a headline's metadata, as the lens reads it: its
---'repoBoundary' labeled (M.with_repoBoundary_label), and, when
---PENDING_DETACHMENT says it is a pending detachment
---(skg.detach_attach.pending_detachment_p), the atom 'pendingDetachment'
---appended, which the rule table renders as a request.
---@param sexp any
---@param pending_detachment boolean|nil
---@return any
function M.sexp_for_lens (sexp, pending_detachment)
  local result = M.with_repoBoundary_label(sexp)
  if pending_detachment then
    table.insert(result, sexpr.symbol('pendingDetachment')) end
  return result
end

---A copy of SEXP, a headline's metadata, with the atom 'repoBoundary'
---in its '(view ...)' replaced by '(repoBoundary (HOME LABEL))': LABEL
---is the label skg.herald_rules.get_skgrepo_labels gives the nodeRepo
---of its '(skgRepos ...)', or that nodeRepo when the table lacks it,
---and HOME is 'home', or 'foreignHome' when the user does not own that
---skgrepo (skg.herald_rules.is_foreign). On an attributed follower, whose
---'(view ...)' holds '(attribution NAME [unverified])', it is
---'(repoBoundary (HOME "<LABEL") (ORIGINAL "/ORIG>"))': ORIG is NAME's
---label, followed by "?" when unverified, and ORIGINAL is 'original'
---or 'foreignOriginal' by NAME's owner. The rule renders
---"⌂:<LABEL/ORIG>", each part styled by its own skgrepo
---('docs/heralds.org'). A headline naming no nodeRepo keeps the bare
---atom, which renders "⌂" alone.
---@param sexp any
---@return any
function M.with_repoBoundary_label (sexp)
  local node_repo_form = assq(assq(sexp, 'skgRepos'), 'nodeRepo')
  local node_repo = node_repo_form and node_repo_form[2] ~= nil
    and sexpr.atom_text(node_repo_form[2])
  local labels = herald_rules.get_skgrepo_labels()
  local label = node_repo and (labels[node_repo] or node_repo)
  local home = node_repo and sexpr.symbol(
    herald_rules.is_foreign(node_repo) and 'foreignHome' or 'home')
  local result = {}
  for _, part in ipairs(sexp) do
    if label and sexpr.is_list(part) and part[1] == sexpr.symbol('view') then
      local boundary = { sexpr.symbol('repoBoundary'), { home, label } }
      local attribution = assq(part, 'attribution')
      if attribution and attribution[2] ~= nil then
        local original = sexpr.atom_text(attribution[2])
        local unverified = attribution[3] == sexpr.symbol('unverified')
        boundary = { sexpr.symbol('repoBoundary'),
          { home, '<' .. label },
          { sexpr.symbol(herald_rules.is_foreign(original)
                           and 'foreignOriginal' or 'original'),
            '/' .. (labels[original] or original)
              .. (unverified and '?' or '') .. '>' } } end
      local labeled_view = {}
      for _, fact in ipairs(part) do
        table.insert(labeled_view,
          fact == sexpr.symbol('repoBoundary') and boundary or fact) end
      part = labeled_view end
    table.insert(result, part)
  end
  return result
end

local folder_heralds = shared.herald_styles.folder_heralds

---The label 'shared/herald-styles.json' gives FOLDER, a folder's atom,
---when the diff view shows it because of a change, or nil.
---@param folder string
---@return string|nil
function M.changed_folder_label (folder)
  return folder_heralds.changed_labels[folder]
end

---TEXT as a chunk in the style 'node_heralds' in
---'shared/herald-styles.json' gives KEY.
---@param text string
---@param key string
---@return table
local function node_herald_chunk (text, key)
  return styled(text, shared.herald_styles.node_heralds[key])
end

---The herald chunks of FOLDER, a folder's atom, shown because a
---member's relationship changed: its ☮ when it is write-protected, its
---changed label styled as its ordinary one, then ✓ when FOLDER_CHANGE
---(as skg.change_facts.folder_change_processed_in_lines gives it) says it is processed.
---@param folder string
---@param folder_change table
---@return table[]
function M.changed_folder_chunks (folder, folder_change)
  local chunks = {}
  if vim.tbl_contains(folder_heralds.write_protected, folder) then
    table.insert(chunks, node_herald_chunk('☮', 'writeProtected'))
    table.insert(chunks, { ' ', 'Normal' }) end
  table.insert(chunks,
               node_herald_chunk(M.changed_folder_label(folder), folder))
  if folder_change.processed then
    table.insert(chunks, node_herald_chunk('✓', 'processed')) end
  return chunks
end

---Display chunks for METADATA_TEXT (a string beginning '(skg'). A
---folder FOLDER_CHANGE says is changed, and to which
---'shared/herald-styles.json' gives a changed label, gets
---M.changed_folder_chunks; any other headline the lens's, of
---M.sexp_for_lens, PENDING_DETACHMENT saying whether it is a pending
---detachment. Returns nil if it does not parse as an (skg ...) form or
---the rules produce no tokens. The analog of 'heralds-from-metadata'.
---@param metadata_text string
---@param folder_change table|nil
---@param pending_detachment boolean|nil
---@return table[]|nil
function M.chunks_from_metadata (metadata_text, folder_change,
                                 pending_detachment)
  local ok, sexp = pcall(sexpr.read, metadata_text)
  if not ok or not sexpr.is_list(sexp)
     or sexp[1] ~= sexpr.symbol('skg') then
    return nil end
  local folder = folder_change and metadata().folder_atom(sexp)
  if folder and M.changed_folder_label(folder) then
    return M.changed_folder_chunks(folder, folder_change) end
  local rules = herald_rules.get_rules()
  if not rules then return nil end
  local tokens = lens.transform_sexp_flat(
    M.sexp_for_lens(sexp, pending_detachment), rules)
  return M.tokens_to_chunks_with_rels(
    tokens, heralds_relationships.render_rel_facts(sexp))
end

-- ── per-buffer application ─────────────────────────────────────────

---@param buf integer
---@return boolean
function M.enabled_p (buf)
  return vim.b[buf].skg_heralds == true
end

---Enable heralds in BUF. If the rule table is missing, first try to
---self-heal by re-fetching (bounded retries); on failure show an
---informative message and stay off, mirroring the elisp mode.
---@param buf integer
---@return boolean whether heralds are now on
function M.enable (buf)
  buf = buf ~= 0 and buf or vim.api.nvim_get_current_buf()
  M.set_up_windows_showing(buf) -- a view's faces need no heralds
  if not M.ensure_rules_with_message() then return false end
  vim.b[buf].skg_heralds = true
  M.apply_to_buffer(buf)
  M.watch_buffer(buf)
  M.set_up_windows_showing(buf)
  return true
end

---@param buf integer
function M.disable (buf)
  buf = buf ~= 0 and buf or vim.api.nvim_get_current_buf()
  vim.b[buf].skg_heralds = false
  vim.api.nvim_buf_clear_namespace(buf, M.namespace, 0, -1)
  vim.api.nvim_buf_clear_namespace(
    buf, require('skg.follow_dedup').namespace, 0, -1)
end

---@param buf integer
function M.toggle (buf)
  buf = buf ~= 0 and buf or vim.api.nvim_get_current_buf()
  if M.enabled_p(buf) then M.disable(buf) else M.enable(buf) end
end

---True when the rule table is available, self-healing if needed.
---Never errors. The analog of 'heralds--ensure-rules'.
---@return boolean
function M.ensure_rules_with_message ()
  if herald_rules.get_rules() then return true end
  local ok, rules = pcall(herald_rules.ensure_rules)
  if ok and rules then return true end
  if ok then
    vim.notify('Heralds disabled: the skg server sent no herald rule'
               .. ' table after repeated attempts.')
  else
    vim.notify('Heralds disabled: could not fetch the herald rule'
               .. ' table: ' .. require('skg.keymaps').refusal_line(rules))
  end
  return false
end

---@param buf integer
function M.apply_to_buffer (buf)
  vim.api.nvim_buf_clear_namespace(buf, M.namespace, 0, -1)
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  for row = 0, #lines - 1 do M.apply_to_line(buf, row, lines) end
  require('skg.follow_dedup').refresh_buffer(buf, lines)
end

---Lens the first (skg ...) occurrence on 0-based line ROW of BUF into
---one conceal+virtual-text extmark (at most). A folder's herald
---depends on its members' metadata
---(skg.change_facts.folder_change_processed_in_lines),
---and a 'noClaim' headline's on its parents'
---(skg.detach_attach.pending_detachment_in_lines), read from LINES, BUF's
---lines, when given.
---@param buf integer
---@param row integer
---@param lines string[]|nil
function M.apply_to_line (buf, row, lines)
  local line = vim.api.nvim_buf_get_lines(buf, row, row + 1, false)[1]
  if not line then return end
  local start_index = line:find('(skg', 1, true)
  if not start_index then return end
  local end_index = sexpr.find_sexp_end(line, start_index)
  if not end_index then return end
  local function buffer_lines ()
    lines = lines or vim.api.nvim_buf_get_lines(buf, 0, -1, false)
    return lines
  end
  local folder_change = nil
  if line:find('Folder', 1, true) then
    folder_change = change_facts().folder_change_processed_in_lines(
      buffer_lines(), row + 1) end
  local pending_detachment = false
  if line:find('noClaim', 1, true) then
    pending_detachment = detach_attach().pending_detachment_in_lines(
      buffer_lines(), row + 1) end
  local chunks = M.chunks_from_metadata(
    line:sub(start_index, end_index), folder_change, pending_detachment)
  if not chunks then return end
  vim.api.nvim_buf_set_extmark(buf, M.namespace, row, start_index - 1, {
    end_col = end_index,
    conceal = '',
    virt_text = chunks,
    virt_text_pos = 'inline',
    right_gravity = false })
end

---Redraw the heralds of 0-based line ROW of BUF: clear its extmarks,
---then M.apply_to_line. LINES, BUF's lines, as there. Mirrors
---heralds-reapply-to-line.
---@param buf integer
---@param row integer
---@param lines string[]|nil
function M.reapply_to_line (buf, row, lines)
  vim.api.nvim_buf_clear_namespace(buf, M.namespace, row, row + 1)
  M.apply_to_line(buf, row, lines)
end

---Re-render the heralds of the folders whose herald reads the
---headline at or above 0-based line ROW of LINES (BUF's lines): that
---headline, when it is a folder, and the folders among its two
---nearest ancestors (skg.metadata.folder_ancestor_indices_in_lines),
---since a folder's herald depends on its members and on their
---children, so an edit after ROW can change it.
---@param buf integer
---@param row integer
---@param lines string[]
function M.reapply_to_folder_ancestors (buf, row, lines)
  local headline_index = math.min(row, #lines - 1) + 1 -- 1-based
  while headline_index >= 1
        and not metadata().headline_level_on_line(lines[headline_index]) do
    headline_index = headline_index - 1 end
  if headline_index < 1 then return end -- also when ROW < 0
  local indices = metadata().folder_ancestor_indices_in_lines(
    lines, headline_index)
  if metadata().folder_atom(metadata().metadata_on_line(
       lines[headline_index])) then
    table.insert(indices, 1, headline_index) end
  for _, index in ipairs(indices) do
    M.reapply_to_line(buf, index - 1, lines) end
end

---The buffers whose edits M.watch_buffer leaves alone, set by
---M.call_without_watching: their editor re-heralds what it touched.
---@type table<integer, boolean>
M.buffers_edited_unwatched = {}

---Call EDIT, whose edits to BUF M.watch_buffer does not re-herald: it
---would schedule one refresh per edit, each reading the whole buffer
---and every folder above the edit, where the caller can re-herald each
---line it touched once. Errors from EDIT pass through.
---@param buf integer
---@param edit fun()
function M.call_without_watching (buf, edit)
  M.buffers_edited_unwatched[buf] = true
  local ok, err = pcall(edit)
  M.buffers_edited_unwatched[buf] = nil
  if not ok then error(err, 0) end
end

-- The lines of a buffer as of one changedtick, which the refreshes
-- M.watch_buffer schedules share: a gesture edits many lines one by
-- one, and each edit's refresh, run after them all, would otherwise
-- read the whole buffer again.
local lines_at_tick = { buf = nil, tick = nil, lines = nil }

---BUF's lines, read once per changedtick. Callers only read them.
---@param buf integer
---@return string[]
function M.lines_at_current_tick (buf)
  local tick = vim.api.nvim_buf_get_changedtick(buf)
  if lines_at_tick.buf ~= buf or lines_at_tick.tick ~= tick then
    lines_at_tick.buf, lines_at_tick.tick = buf, tick
    lines_at_tick.lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false) end
  return lines_at_tick.lines
end

---Refresh heralds on the lines an edit touched, and on the folders
---above them, via nvim_buf_attach. Detaches (by returning true from
---the callback) once heralds are disabled or the buffer is gone.
---Edits made inside M.call_without_watching are left alone.
---@param buf integer
function M.watch_buffer (buf)
  if vim.b[buf].skg_heralds_watched then return end
  vim.b[buf].skg_heralds_watched = true
  vim.api.nvim_buf_attach(buf, false, {
    on_lines = function (_event, _buf, _tick, first, _old_last,
                         new_last)
      if not vim.api.nvim_buf_is_valid(buf)
         or not M.enabled_p(buf) then
        if vim.api.nvim_buf_is_valid(buf) then
          vim.b[buf].skg_heralds_watched = false end
        return true -- detach
      end
      if M.buffers_edited_unwatched[buf] then return end
      vim.schedule(function ()
        if not vim.api.nvim_buf_is_valid(buf)
           or not M.enabled_p(buf) then return end
        local lines = M.lines_at_current_tick(buf)
        local last = math.min(new_last, #lines)
        vim.api.nvim_buf_clear_namespace(
          buf, M.namespace, first, last)
        for row = first, last - 1 do M.apply_to_line(buf, row, lines) end
        M.reapply_to_folder_ancestors(buf, first - 1, lines)
        require('skg.follow_dedup').refresh_region(
          buf, first, last - 1, lines)
      end)
    end })
end

-- ── the windows ────────────────────────────────────────────────────
-- Emacs keeps these settings in the buffer; Neovim keeps them in the
-- window, for the buffer it shows ('setlocal', which a window showing
-- another buffer does not inherit), so each window gets them when a
-- buffer enters it.

---Give WINDOW the options BUF, the buffer it shows, needs. A view
---(skg.buffer's 'vim.b.skg_content_view') or the follow confirmation
---buffer (skg.save.confirmations's 'vim.b.skg_follow_source'), which
---Emacs shows in its view mode too, gets, heralds on or off, the view
---faces ('winhighlight' M.view_winhighlight) and truncated lines
---('wrap' off), as Emacs's org-mode truncates them; no other buffer
---gets them.
---A buffer whose heralds or readable IDs (skg.readable_ids) conceal
---text gets the conceal, in every mode, so that it never reveals what
---it covers, as Emacs's overlays never do. Readable IDs turn wrapping
---on, as Emacs's turn truncation off.
---@param window integer
---@param buf integer
function M.set_up_window (window, buf)
  local options = vim.wo[window][0]
  if vim.b[buf].skg_content_view or vim.b[buf].skg_follow_source ~= nil then
    options.winhighlight = M.view_winhighlight
    options.wrap = false end
  if M.enabled_p(buf) or vim.b[buf].skg_readable_ids then
    options.conceallevel = 2
    options.concealcursor = 'nvic' end
  if vim.b[buf].skg_readable_ids then options.wrap = true end
end

---M.set_up_window on each window showing BUF.
---@param buf integer
function M.set_up_windows_showing (buf)
  for _, window in ipairs(vim.api.nvim_list_wins()) do
    if vim.api.nvim_win_get_buf(window) == buf then
      M.set_up_window(window, buf) end
  end
end

vim.api.nvim_create_autocmd('BufWinEnter', {
  group = vim.api.nvim_create_augroup('skg_heralds_windows', { clear = true }),
  callback = function (event)
    local window = vim.api.nvim_get_current_win()
    if vim.api.nvim_win_get_buf(window) == event.buf then
      M.set_up_window(window, event.buf) end
  end })

return M
