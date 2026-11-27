-- PURPOSE: The linkstack, 'state.linkstack', a stack of trees of
-- {id, label} notes (M.tree). <localleader>u ('push_id') pushes the
-- link or headline at the cursor as a tree of one; 'push_ancestry'
-- (skg.push_ancestry, <localleader>U) pushes a chain.
-- <localleader>o then 'i', 'l' or 'n' ('paste_id', 'paste_link',
-- 'paste_node') inserts the top's ID, a link (a chain of links for a
-- tree), or a write-protected headline; <localleader>O ('pop_id',
-- 'pop_link', 'pop_node') does the same and pops. A chain pastes with
-- a fork shown by one side where a content step follows it, "N / M
-- ~/ O" (M.chain_display); a tree that is no chain (not connected,
-- or not a line) is refused (M.tree_malformation).
-- <localleader>vs ('view_linkstack') opens the stack as the editable
-- buffer 'skg://linkstack', each note a headline of ordinary metadata
-- (its ID, writeProtected, and its one relation to the headline above
-- it, in '(view (rels ...))') drawn by skg.heralds, whose ':w'
-- ('save_linkstack_buffer') replaces the stack. Finding the ID at the
-- cursor is skg.id_search's. The Lua port of elisp/skg-linkstack.el.
--
-- Paste/pop work in ordinary buffers (inserting at the cursor), in
-- terminal buffers (sending the text to the terminal's job, the
-- analog of Emacs's shell-mode bindings) and in command-line prompts
-- (inserting into the command line; <C-x>i, l, I, L, mapped in
-- 'nvim/plugin/skg.lua'), the analog of the elisp minibuffer
-- bindings. In a prompt, the top tree is pasted with its leaf's own
-- label, unasked, as elisp does under minibufferp.

local heralds = require('skg.heralds')
local id_search = require('skg.id_search')
local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---Push an ID and its title/label onto the stack, as a tree of one
---note: an inline link's id and label when point is on one, else the
---headline's metadata id and title. 'push_ancestry'
---(skg.push_ancestry) pushes the headline's whole view-ancestry.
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

-- ── the linkstack's trees ──────────────────────────────────────────

---A tree of the linkstack: the note GNID labelled LABEL, joined to
---its tree-parent by EDGE (nil at a root), with the trees CHILDREN.
---An edge is a list, the relation and then its sides: {'contains',
---'in'}, {'forks', 'in', 'out'}. Missing parts are left out, so a
---tree of one note is {GNID, LABEL}.
---@param gnid string
---@param label string
---@param edge string[]|nil
---@param children table[]|nil
---@return table
function M.tree (gnid, label, edge, children)
  local tree = { gnid, label }
  tree[3] = edge
  if children and #children > 0 then tree[4] = children end
  return tree
end

---@param tree table
---@return string[]|nil the edge joining TREE's root to its tree-parent
function M.tree_edge (tree)
  return tree[3]
end

---@param tree table
---@return table[] the trees under TREE's root
function M.tree_children (tree)
  return tree[4] or {}
end

---TREE's chain: its root, then each first child, down to a leaf.
---@param tree table
---@return table[]
function M.tree_chain (tree)
  local chain = {}
  local node = tree
  while node do
    table.insert(chain, node)
    node = M.tree_children(node)[1]
  end
  return chain
end

---The last note of TREE's chain: the one its push started from.
---@param tree table
---@return table
function M.tree_leaf (tree)
  local chain = M.tree_chain(tree)
  return chain[#chain]
end

---The relations an ancestry edge can be, in the order
---skg.push_ancestry's 'ancestry_edge' prefers them when no birth fact
---chooses one: those M.edge_text has a text for.
M.ancestry_relations = { 'contains', 'forks', 'linksTo', 'hides' }

---What EDGE, joining a tree-parent (written first) to its child, reads
---as between their links in a pasted chain: "/" the parent contains
---the child, "\" the child contains the parent; "~" one forks the
---other; "->" the parent links to the child, "<-" the child to the
---parent; "hides" the parent hides the child, "is hidden by" the
---child hides the parent.
---@param edge string[]
---@return string
function M.edge_text (edge)
  local in_side = vim.tbl_contains({ unpack(edge, 2) }, 'in')
  local relation = edge[1]
  if relation == 'contains' then return in_side and '/' or '\\' end
  if relation == 'forks' then return '~' end
  if relation == 'linksTo' then return in_side and '->' or '<-' end
  if relation == 'hides' then
    return in_side and 'hides' or 'is hidden by' end
  error('No text for the relation ' .. tostring(relation), 0)
end

---Whether CHAIN[INDEX], a chain's note joined to the note before it by
---a fork, is followed by notes joined by forks alone and then by one
---its predecessor contains ("/"): the notes a chain's display leaves
---out (M.chain_display).
---@param chain table[]
---@param index integer
---@return boolean
function M.forks_lead_to_content_p (chain, index)
  local rest = index + 1
  while chain[rest] and (M.tree_edge(chain[rest]) or {})[1] == 'forks' do
    rest = rest + 1 end
  local edge = chain[rest] and M.tree_edge(chain[rest])
  return edge ~= nil and M.edge_text(edge) == '/'
end

---TREE's chain as a paste shows it: a list of {note, joiner}, the root
---first, joiner the text before the note's link (nil at the root, ''
---where the note records no edge). A run of forks followed by a note
---its predecessor contains shows only the run's first note, then a
---"~" for each fork and the "/": "N / M ~ M' / O" shows as "N / M ~/
---O", "M ~ M' ~ M'' / O" as "M ~~/ O". A fork that ends the chain, or
---is followed by another edge, shows both its sides. TREE keeps every
---note; only the display shortens.
---@param tree table
---@return table[]
function M.chain_display (tree)
  local chain = M.tree_chain(tree)
  local shown = { { chain[1], nil } }
  local forks = ''
  for index = 2, #chain do
    local node = chain[index]
    local edge = M.tree_edge(node)
    if edge and edge[1] == 'forks'
       and M.forks_lead_to_content_p(chain, index) then
      forks = forks .. '~'
    else
      table.insert(shown, { node, forks .. (edge and M.edge_text(edge) or '') })
      forks = ''
    end
  end
  return shown
end

---TREE as a paste inserts it: each note its display shows
---(M.chain_display) a link, joined by its edge's text (M.edge_text),
---the root first, the leaf labelled LEAF_LABEL. A tree of one note is
---just its link.
---@param tree table
---@param leaf_label string
---@return string
function M.tree_text (tree, leaf_label)
  local leaf = M.tree_leaf(tree)
  local pieces = {}
  for _, step in ipairs(M.chain_display(tree)) do
    local node, joiner = step[1], step[2]
    local link = string.format('[[id:%s][%s]]', node[1],
                               node == leaf and leaf_label or node[2])
    table.insert(pieces, (joiner and #joiner > 0)
                           and (joiner .. ' ' .. link) or link)
  end
  return table.concat(pieces, ' ')
end

---TREE's displayed chain (M.chain_display) but its leaf, as labels and
---edge texts, ending in the leaf's edge text and a space: "a / b ~ ".
---Empty for a tree of one note.
---@param tree table
---@return string
function M.tree_prefix_for_prompt (tree)
  local leaf = M.tree_leaf(tree)
  local pieces = {}
  for _, step in ipairs(M.chain_display(tree)) do
    local node, joiner = step[1], step[2]
    table.insert(pieces,
      ((joiner and #joiner > 0) and (joiner .. ' ') or '')
      .. (node == leaf and '' or (node[2] .. ' ')))
  end
  return table.concat(pieces)
end

-- ── refusing a malformed chain ─────────────────────────────────────

---Why TREE is no chain a paste can insert, or nil when it is one. A
---chain is connected (its root records no edge, as nothing is above
---it, and every other note records one, to the note above it) and a
---line (no note has more than one note below it, and no note appears
---twice). Only a hand-edited stack (M.view_linkstack) or an ancestry
---that revisits a note (skg.push_ancestry) holds anything else.
---@param tree table
---@return string|nil
function M.tree_malformation (tree)
  if M.tree_edge(tree) then
    return string.format(
      'it is not connected: its first note, "%s", records a relation'
      .. ' to a note above it, which the stack does not hold', tree[2]) end
  local seen = {}
  local above = nil
  local node = tree
  while node do
    local children = M.tree_children(node)
    if above and not M.tree_edge(node) then
      return string.format(
        'it is not connected: "%s" records no relation to "%s", the note above it',
        node[2], above[2]) end
    if seen[node[1]] then
      return string.format('it is not a line: it reaches %s ("%s") twice',
                           node[1], node[2]) end
    if #children > 1 then
      return string.format('it is not a line: %d notes are below "%s"',
                           #children, node[2]) end
    seen[node[1]] = true
    above = node
    node = children[1]
  end
  return nil
end

---Refuse, naming what is wrong, when TREE is malformed
---(M.tree_malformation), WHAT saying what is refused: "paste" or
---"push this ancestry".
---@param tree table
---@param what string
function M.require_chain (tree, what)
  local problem = M.tree_malformation(tree)
  if problem then
    error(string.format('Cannot %s: %s%s', what, problem,
                        what == 'paste'
                          and ' (<localleader>vs edits the stack)' -- the only remedy
                          or ''), 0) end
end

-- ── choosing the tree to paste, and its leaf's label ───────────────

---@return boolean is a command-line prompt active?
function M.in_cmdline_p ()
  return vim.fn.getcmdtype() ~= ''
end

---The prompt for the leaf label of the INDEXth tree of the stack (1 is
---the top): its position when the stack holds more than one, then its
---chain but the leaf (M.tree_prefix_for_prompt).
---@param index integer
---@return string
function M.label_prompt (index)
  local count = #state.linkstack
  return 'Link label'
         .. (count > 1
               and string.format(' (%d/%d; S-left/right: another tree)',
                                 index, count)
               or '')
         .. ': '
         .. M.tree_prefix_for_prompt(state.linkstack[index])
end

---What cancelling the label prompt returns.
M.label_prompt_cancelled = '\127'

---The direction (-1 or 1) a cycle key pressed in the label prompt
---asks for, or nil.
M.pending_cycle = nil

---Read, in a command-line prompt, the leaf label of the INDEXth tree of
---the stack, its own as the default. S-Left and S-Right end the prompt
---asking for the tree above or below it. Returns the label, or nil and
---the direction (-1 or 1) of a cycle key, or nil when cancelled.
---@param index integer
---@return string|nil label
---@return integer|nil direction
function M.read_leaf_label (index)
  M.pending_cycle = nil
  local function cycle_key (direction)
    return function ()
      M.pending_cycle = direction
      return '<CR>' end
  end
  vim.keymap.set('c', '<S-Left>', cycle_key(-1), { expr = true })
  vim.keymap.set('c', '<S-Right>', cycle_key(1), { expr = true })
  local ok, answer = pcall(vim.fn.input, {
    prompt = M.label_prompt(index),
    default = M.tree_leaf(state.linkstack[index])[2],
    cancelreturn = M.label_prompt_cancelled })
  pcall(vim.keymap.del, 'c', '<S-Left>')
  pcall(vim.keymap.del, 'c', '<S-Right>')
  local direction = M.pending_cycle
  M.pending_cycle = nil
  if direction then return nil, direction end
  if not ok or answer == M.label_prompt_cancelled then return nil end
  return answer
end

---Which tree of the stack to paste (1 is the top) and its leaf's
---label, or nil when the prompt is cancelled. In a command-line
---prompt, the top tree and its leaf's own label, unasked. Elsewhere it
---asks for the label, starting at the top tree; S-Left and S-Right
---show the tree above or below it, cycling, and start the label over
---from that tree's leaf.
---@return integer|nil index
---@return string|nil label
function M.choose_tree_and_label ()
  if M.in_cmdline_p() then
    return 1, M.tree_leaf(state.linkstack[1])[2] end
  local index = 1
  while true do
    local label, direction = M.read_leaf_label(index)
    if label then return index, label end
    if not direction then return nil end
    index = (index - 1 + direction) % #state.linkstack + 1
  end
end

---The leaf {id, label} of the top tree of the stack (for a tree of one
---note, that note), or nil, saying so, when the stack is empty.
---Refuses a malformed top tree (M.require_chain).
---@return table|nil
function M.top_or_message ()
  local top = state.linkstack[1]
  if not top then
    vim.notify('Linkstack is empty')
    return nil end
  M.require_chain(top, 'paste')
  return M.tree_leaf(top)
end

---Insert at point a tree of the stack as links (M.tree_text), asking
---which tree and its leaf's label (M.choose_tree_and_label). If POP,
---remove that tree from the stack. Refuses a malformed tree, changing
---nothing (M.require_chain).
---@param pop boolean
function M.insert_link_from_stack (pop)
  local index, label = M.choose_tree_and_label()
  if not index then return end
  local tree = state.linkstack[index]
  M.require_chain(tree, 'paste')
  local text = -- before the pop, so that a tree whose text cannot be
               -- made stays on the stack
    M.tree_text(tree, label)
  if pop then table.remove(state.linkstack, index) end
  M.insert_text(text)
end

---Insert TEXT at the cursor, into the active command line, or, in a
---terminal buffer, into the terminal's job, as typed.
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
  if vim.bo.buftype == 'terminal' then
    vim.api.nvim_chan_send(vim.bo.channel, text)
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

---Headline stars for inserting a node at point: the current
---headline's level, else one star.
---@return string
function M.org_stars_for_node_insertion ()
  local line = require('skg.focus').owning_headline_line()
  if line then
    return string.rep('*', metadata.outline_level(line) or 1) end
  return '*'
end

---Insert a write-protected occurrence headline from ENTRY, an {id,
---title} pair. In a view whose buffer has no editable occurrence of
---the node, the headline also requests an editable view, so the next
---save makes it writable with its real title, body and content.
---(Saving a bare writable headline would instead erase that body and
---content.) If point is already just after headline stars at the
---start of a line, insert only the metadata and title; otherwise
---insert a full same-level headline.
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

---Insert the ID of the leaf of the top tree at point. Does not modify
---the stack.
function M.paste_id ()
  local entry = M.top_or_message()
  if entry then M.insert_text(entry[1]) end
end

---Insert a link at point from the top tree, asking its label (its
---leaf's title first). A tree that skg.push_ancestry pushed pastes as
---a chain of links, the root first, joined by what joins them in the
---graph, a fork shown by one side where a content step follows it,
---"M ~/ O" (M.tree_text); only the last link's label is asked for. In
---the prompt, S-Left and S-Right paste another tree of the stack
---instead (M.choose_tree_and_label). A malformed tree is refused
---(M.tree_malformation). Does not modify the stack.
function M.paste_link ()
  if #state.linkstack == 0 then
    vim.notify('Linkstack is empty')
    return end
  M.insert_link_from_stack(false)
end

---Insert a write-protected occurrence headline from the leaf of the top
---tree (M.insert_node_from_entry). Does not modify the stack.
function M.paste_node ()
  local entry = M.top_or_message()
  if entry then M.insert_node_from_entry(entry) end
end

---Pop the top tree and insert its leaf's ID at point.
function M.pop_id ()
  local entry = M.top_or_message()
  if entry then
    table.remove(state.linkstack, 1)
    M.insert_text(entry[1]) end
end

---Like M.paste_link, and pop the tree pasted.
function M.pop_link ()
  if #state.linkstack == 0 then
    vim.notify('Linkstack is empty')
    return end
  M.insert_link_from_stack(true)
end

---Pop the top tree and insert a write-protected occurrence headline
---of its leaf.
function M.pop_node ()
  local entry = M.top_or_message()
  if entry then
    table.remove(state.linkstack, 1)
    M.insert_node_from_entry(entry) end
end

-- ── the editable stack buffer ──────────────────────────────────────

---The metadata of the stack buffer's headline for the note GNID,
---joined to its parent by EDGE (nil at a root): only its ID, that it
---is write-protected, and EDGE as the one relation of its '(view (rels
---...))', the parent its ancestor 1. So {'contains', 'in'}, the parent
---contains it, is '(contains (in 1 (ancestors 1)))', which heralds
---draw as aC; {'forks', 'in', 'out'}, a mutual fork, draws as aKa.
---@param gnid string
---@param edge string[]|nil
---@return string
function M.element_metadata (gnid, edge)
  local rels = ''
  if edge then
    local sides = {}
    for index = 2, #edge do
      table.insert(sides, string.format('(%s 1 (ancestors 1))', edge[index]))
    end
    rels = string.format(' (view (rels (%s %s)))', edge[1],
                         table.concat(sides, ' '))
  end
  return string.format('(skg node (gnid %s) writeProtected%s)', gnid, rels)
end

---TREE as M.format_linkstack_as_org writes it, its root a headline of
---LEVEL.
---@param tree table
---@param level integer
---@return string
function M.format_tree_as_org (tree, level)
  local lines = { string.format('%s %s %s', string.rep('*', level),
                                M.element_metadata(tree[1], M.tree_edge(tree)),
                                tree[2]) }
  for _, child in ipairs(M.tree_children(tree)) do
    table.insert(lines, M.format_tree_as_org(child, level + 1)) end
  return table.concat(lines, '\n')
end

---The stack as org text: each tree's note a headline of its ordinary
---metadata (M.element_metadata) and its label, a child's headline one
---level below its parent's; the head of the stack is at the top.
---@return string
function M.format_linkstack_as_org ()
  local blocks = {}
  for _, tree in ipairs(state.linkstack) do
    table.insert(blocks, M.format_tree_as_org(tree, 1)) end
  return table.concat(blocks, '\n')
end

---The first of ELEMENTS (a list, its head included or not) that is a
---list headed by KEY's symbol, or nil: elisp's 'assq'.
---@param elements any
---@param key string
---@return any|nil
local function first_form_headed (elements, key)
  if not sexpr.is_list(elements) then return nil end
  for _, element in ipairs(elements) do
    if metadata.head_name(element) == key then return element end
  end
  return nil
end

---The sides, of 'in' and 'out', of RELATION_FORM, one relation's form
---in a '(view (rels ...))' such as '(contains (in 1 (ancestors 1)))',
---that name GENERATION among their ancestors (any ancestor, when
---GENERATION is nil).
---@param relation_form any|nil
---@param generation integer|nil
---@return string[]
function M.rels_sides_naming (relation_form, generation)
  local sides = {}
  for _, side in ipairs({ 'in', 'out' }) do
    local side_form = relation_form
                      and first_form_headed({ unpack(relation_form, 2) }, side)
    local ancestors = side_form
                      and first_form_headed({ unpack(side_form, 2) }, 'ancestors')
    local named = false
    for index = 2, ancestors and #ancestors or 0 do
      if generation == nil or ancestors[index] == generation then
        named = true end
    end
    if named then table.insert(sides, side) end
  end
  return sides
end

---The '(rels ...)' relation forms of SEXP's '(view ...)'.
---@param sexp any
---@return any[]
function M.rels_forms (sexp)
  local rels = first_form_headed(
    metadata.sexp_cdr_at_path(sexp, { 'skg', 'view' }), 'rels')
  return rels and { unpack(rels, 2) } or {}
end

---The edges {relation, side...} of the relations in SEXP's '(view
---(rels ...))' whose sides name the ancestor GENERATION levels up, or,
---when GENERATION is nil, any ancestor. A side is 'in' where the
---ancestor relates to the headline's note and 'out' the reverse, as
---skg.push_ancestry's 'ancestry_edge' reads them.
---@param sexp any
---@param generation integer|nil
---@return string[][]
function M.relations_naming (sexp, generation)
  local edges = {}
  for _, relation_form in ipairs(M.rels_forms(sexp)) do
    local relation = metadata.head_name(relation_form)
    local sides = relation and M.rels_sides_naming(relation_form, generation) or {}
    if #sides > 0 then
      table.insert(edges, { relation, unpack(sides) }) end
  end
  return edges
end

---The trees of HEADLINES, {level, id, label, edge} in buffer order,
---from index FIRST to LAST, each headline the child of the nearest one
---above it at a lesser level.
---@param headlines table[]
---@param first integer|nil
---@param last integer|nil
---@return table[]
function M.forest_of_headlines (headlines, first, last)
  local trees = {}
  local index = first or 1
  last = last or #headlines
  while index <= last do
    local headline = headlines[index]
    local below_last = index
    while below_last < last and headlines[below_last + 1][1] > headline[1] do
      below_last = below_last + 1 end
    table.insert(trees, M.tree(headline[2], headline[3], headline[4],
      M.forest_of_headlines(headlines, index + 1, below_last)))
    index = below_last + 1
  end
  return trees
end

---Read BUF, the stack buffer (M.view_linkstack), as the stack. Each
---headline is an element: ordinary metadata naming its note, (skg node
---(gnid ID) ...), then its label. A headline below another is a child
---of the nearest one above it at a lesser level, and the one relation
---its metadata records to it, in the '(view (rels ...))' heralds draw
---(an ancestor generation, 'ancestors', counting levels, as in a view;
---M.relations_naming), is its edge. Whether the trees so read are
---chains is asked only when one is pasted (M.tree_malformation).
---Returns true and the trees, the first top-level headline's first;
---or false and why, if the buffer holds anything else: text before the
---first headline or below one, a headline naming no note or with no
---label, or one recording more than one relation to the headline above
---it, or a relation no paste prints (none of M.ancestry_relations).
---The whole buffer is read, whatever is folded.
---@param buf integer
---@return boolean ok
---@return any
function M.validate_linkstack_buffer (buf)
  local headlines = {}
  for _, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    local stars = line:match('^(%*+)%s') or line:match('^(%*+)$')
    if stars then
      local level = #stars
      local parent = nil
      for index = #headlines, 1, -1 do
        if headlines[index][1] < level then
          parent = headlines[index] break end
      end
      local split = metadata.split_as_stars_metadata_title(line)
      local title = split and split.title or ''
      local sexp = metadata.metadata_on_line(line)
      local gnid = metadata.node_id(sexp)
      local edges = gnid and M.relations_naming(
                               sexp, parent and (level - parent[1])) or {}
      if title == '' then
        return false, 'headline with empty title' end
      if not gnid then
        return false, string.format(
          "headline '%s' names no note: its metadata must be"
          .. ' (skg node (gnid ID) ...)', title) end
      if #edges > 1 then
        return false, string.format(
          "headline '%s' records %d relations to the headline above it;"
          .. ' an element records one', title, #edges) end
      if edges[1] and not vim.tbl_contains(M.ancestry_relations, edges[1][1]) then
        return false, string.format(
          "headline '%s' records the relation %s to the headline above it;"
          .. " a chain's relation is one of %s",
          title, edges[1][1], table.concat(M.ancestry_relations, ', ')) end
      table.insert(headlines, { level, gnid, title, edges[1] })
    elseif vim.trim(line) ~= '' then
      if #headlines == 0 then
        return false, 'content before first headline' end
      return false, string.format(
        "headline '%s' has text below it; an element is its headline alone",
        headlines[#headlines][3])
    end
  end
  return true, M.forest_of_headlines(headlines)
end

---". Item N will not paste: WHY" for each of TREES, the stack, that no
---paste would take (M.tree_malformation), N counting from 1 at the
---top; "" when every one would paste.
---@param trees table[]
---@return string
function M.malformations_text (trees)
  local pieces = {}
  for position, tree in ipairs(trees) do
    local problem = M.tree_malformation(tree)
    if problem then
      table.insert(pieces, string.format('. Item %d will not paste: %s',
                                         position, problem)) end
  end
  return table.concat(pieces)
end

---Replace the stack from BUF's contents, or report why not; name each
---tree so read that no paste would take (M.tree_malformation), keeping
---it. Run by ':w' in the stack buffer.
---@param buf integer
function M.save_linkstack_buffer (buf)
  local ok, result = M.validate_linkstack_buffer(buf)
  if ok then
    state.linkstack = result
    vim.bo[buf].modified = false
    vim.notify(string.format('Linkstack updated (%d items)%s',
                             #result, M.malformations_text(result)))
  else
    vim.notify('Invalid ID buffer: ' .. tostring(result))
  end
end

---The name of the stack buffer.
M.buffer_name = 'skg://linkstack'

---Open a buffer to view and edit the stack (M.format_linkstack_as_org),
---its metadata drawn as heralds (skg.heralds), as in a view, which
---<localleader>vh toggles; ':w' validates and updates it without
---touching disk. When the buffer is open with unsaved edits, asks
---before redrawing it over them.
function M.view_linkstack ()
  local buf = nil
  for _, existing in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(existing)
       and vim.api.nvim_buf_get_name(existing) == M.buffer_name then
      buf = existing break end
  end
  if not buf then
    buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_name(buf, M.buffer_name)
  end
  vim.api.nvim_set_current_buf(buf)
  if vim.bo[buf].modified
     and vim.fn.confirm('The linkstack buffer has unsaved edits. Discard them?',
                        '&Yes\n&No', 2) ~= 1 then
    vim.notify("Kept the linkstack buffer's unsaved edits. :w saves them.")
    return end
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_lines(buf, 0, -1, false,
    vim.split(M.format_linkstack_as_org(), '\n'))
  vim.bo[buf].buftype = 'acwrite'
  vim.bo[buf].swapfile = false
  vim.bo[buf].filetype = 'org'
  vim.bo[buf].modified = false
  if not vim.b[buf].skg_linkstack_buffer then
    vim.b[buf].skg_linkstack_buffer = true
    vim.api.nvim_create_autocmd('BufWriteCmd', {
      buffer = buf,
      callback = function () M.save_linkstack_buffer(buf) end })
    require('skg.keymaps').apply_bindings(buf, { { 'vh', 'HeraldsToggle' } })
  end
  heralds.enable(buf)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  vim.notify('Edit the linkstack. :w to save changes.')
end

return M
