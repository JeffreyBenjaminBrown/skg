-- PURPOSE: 'push_ancestry' (':SkgPushAncestry', '<localleader>U')
-- pushes the view-ancestry of the headline at the cursor to the
-- linkstack, as a tree of the notes above it, each joined to the next
-- by the graph edge that justifies its place in the view
-- ('ancestry_edge', read from the headline's '(view (birth ...) (rels
-- ...))' metadata). Folder headlines are skipped. A mirror shown in
-- place of a note (its '(inPlaceOf N)') is joined to the note above it
-- through N, which the tree gains ('steps_through_the_original'). It
-- refuses, naming the two notes, when a note has no edge to the note
-- above it, and refuses a chain that reaches a note twice, which no
-- paste takes (skg.linkstack's 'require_chain').
-- 'paste_link' (<localleader>ol) then pastes the tree as a chain of
-- links joined by those edges, a follower shown by one side where a
-- content step follows (skg.linkstack's 'chain_display'). The
-- linkstack's trees, and pasting them, are skg.linkstack's. The pushed
-- tree records the graph when it was pushed; it is not kept current.
-- The Lua port of elisp/skg-push-ancestry.el.
--
-- DATA USED/ASSUMED: See docs/api-and-formats.org, "Stats metadata".

local focus = require('skg.focus')
local id_search = require('skg.id_search')
local linkstack = require('skg.linkstack')
local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---Push to the linkstack the view-ancestry of the headline at the
---cursor: a tree whose root is the view's top-level note above it,
---and whose chain runs down through each note above it to the
---headline's own, folder headlines skipped. Each note is joined to the
---one above it by the graph edge its metadata records between them
---(M.ancestry_edge); a mirror shown in place of a note N is joined to
---it through N (M.steps_through_the_original). Refuses, naming the two
---notes, when some note has no edge to the note above it, and, naming
---it, when the chain reaches a note twice, as an ancestry through a
---cycle or back to a note's own follow partner does
---(linkstack.tree_malformation), since no paste would take it.
function M.push_ancestry ()
  local tree = M.ancestry_tree_at_point()
  linkstack.require_chain(tree, 'push this ancestry')
  table.insert(state.linkstack, 1, tree)
  vim.notify('pushed to stack: ' .. linkstack.tree_prefix_for_prompt(tree)
             .. linkstack.tree_leaf(tree)[2])
end

---The tree M.push_ancestry pushes from the headline at the cursor.
---@return table
function M.ancestry_tree_at_point ()
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline', 0) end
  local note = M.ancestry_note_at_line(line)
  if not note then error('No ID in metadata on this headline', 0) end
  local chain = -- each {note, edge}, the root's first once complete;
                -- each edge joins its note to the note before it
    { { note = note } }
  local found = M.nearest_note_above(line)
  while found do
    M.extend_chain_up_to(chain, found.note, found.generation)
    found = M.nearest_note_above(found.line)
  end
  return M.tree_of_chain(chain, 1)
end

---Extend CHAIN up to ABOVE, the nearest note above its first note,
---GENERATION levels up (M.nearest_note_above): the first note gets the
---edge joining it to ABOVE, or, shown in place of a note, the steps
---through that note (M.steps_through_the_original); then ABOVE, with
---no edge yet, comes first. Refuses, naming the two notes, when
---nothing joins them.
---@param chain table[]
---@param above table
---@param generation integer
function M.extend_chain_up_to (chain, above, generation)
  local below = chain[1].note
  local through_the_original =
    M.steps_through_the_original(below, generation)
  local edge = through_the_original and through_the_original.edge
               or M.ancestry_edge(below[3], generation)
  if not edge then
    error(string.format(
      'Cannot push this ancestry: no edge of the graph joins "%s" to "%s",'
      .. ' the note above it in this view', below[2], above[2]), 0) end
  chain[1].edge = edge
  if through_the_original then
    table.insert(chain, 1, { note = through_the_original.original,
                             edge = { 'contains', 'in' } }) end
  table.insert(chain, 1, { note = above })
end

---For NOTE (as M.ancestry_note_at_line gives it) shown in place of a
---note N, the steps joining it to its viewparent through N: {edge,
---original}, edge the follower joining NOTE to N, read from its birth fact
---({'follows', 'out'} where NOTE follows N, {'follows', 'in'} where N follows
---it), and original N as a note, which the viewparent contains: only
---content stands in another's place (docs/mirrors.org, "Mirror
---substitution"). N's title is not in the buffer, so N is labelled
---with NOTE's, the title shown where N stands. Nil when NOTE stands for
---itself, when the note above it, GENERATION levels up, is not its
---viewparent, or when no one follower joins NOTE to N (a mirror reaching N
---only through other mirrors has no birth fact).
---@param note table
---@param generation integer
---@return table|nil
function M.steps_through_the_original (note, generation)
  local sexp = note[3]
  local original = metadata.first_value_at_path(sexp, { 'skg', 'inPlaceOf' })
  local follow_birth = nil
  for _, fact in ipairs(M.birth_facts(sexp)) do
    if metadata.head_name(fact) == 'follows' and fact[3] == nil then
      follow_birth = fact break end
  end
  if original and follow_birth and follow_birth[2] ~= nil and generation == 1 then
    return { edge = { 'follows', sexpr.atom_text(follow_birth[2]) },
             original = { original, note[2] } } end
  return nil
end

---{id, title, metadata sexp} of the headline at LINE, or nil if its
---metadata names no node.
---@param line integer
---@return table|nil
function M.ancestry_note_at_line (line)
  local sexp = metadata.metadata_sexp_at_line_or_nil(line)
  local gnid = sexp and id_search.extract_id_from_metadata_sexp(sexp)
  if not gnid then return nil end
  local split = metadata.split_as_stars_metadata_title(metadata.line_text(line))
  return { gnid, split and split.title or '', sexp }
end

---From the headline at LINE, the nearest ancestor headline that names
---a node: {note, generation, line}, note as M.ancestry_note_at_line
---gives it, generation how many headline levels up it is (folders and
---other headlines that name no node count, as ancestor generations do
---in metadata). Nil at the top.
---@param line integer
---@return table|nil
function M.nearest_note_above (line)
  local generation = 0
  local current = line
  while true do
    current = metadata.parent_headline_line(
      current, metadata.outline_level(current))
    if not current then return nil end
    generation = generation + 1
    local note = M.ancestry_note_at_line(current)
    if note then
      return { note = note, generation = generation, line = current } end
  end
end

---The linkstack tree (linkstack.tree) of CHAIN from INDEX down, CHAIN a
---list of {note, edge}, the root's first.
---@param chain table[]
---@param index integer
---@return table
function M.tree_of_chain (chain, index)
  local step = chain[index]
  return linkstack.tree(step.note[1], step.note[2], step.edge,
                        chain[index + 1] and { M.tree_of_chain(chain, index + 1) })
end

---The '(birth ...)' facts of SEXP's '(view ...)'.
---@param sexp any
---@return any[]
function M.birth_facts (sexp)
  return metadata.sexp_cdr_at_path(sexp, { 'skg', 'view', 'birth' }) or {}
end

---The edge {relation, side...} that joins the headline whose metadata
---is SEXP to its ancestor GENERATION levels up, read from its '(view
---(birth ...) (rels ...))' (docs/api-and-formats.org, "Stats
---metadata"); nil if none does. A side is 'in' where the ancestor
---relates to the headline's note (it contains, follows, links to or
---hides it) and 'out' where the note relates to the ancestor. A birth
---fact for that GENERATION, the relation that put the note there,
---chooses the relation; otherwise the first of
---linkstack.ancestry_relations whose '(rels ...)' sides name
---GENERATION among their ancestors. Only followers keeps both sides, a
---mutual follower; another relation holding both ways keeps the side its
---birth fact names, else 'in'.
---@param sexp any
---@param generation integer
---@return string[]|nil
function M.ancestry_edge (sexp, generation)
  local born = nil
  for _, fact in ipairs(M.birth_facts(sexp)) do
    if sexpr.is_list(fact) and fact[3] == generation then
      born = fact break end
  end
  local born_side = born and born[2] ~= nil and sexpr.atom_text(born[2])
  local relation = born and metadata.head_name(born)
  if not relation then
    for _, candidate in ipairs(linkstack.ancestry_relations) do
      if #M.ancestry_sides(sexp, candidate, generation) > 0 then
        relation = candidate break end
    end
  end
  if not relation then return nil end
  local sides = M.ancestry_sides(sexp, relation, generation)
  if #sides == 0 then sides = { born_side or nil } end
  if #sides == 0 then return nil end
  if relation == 'follows' then return { relation, unpack(sides) } end
  if born_side then return { relation, born_side } end
  return { relation, sides[1] }
end

---The sides, of 'in' and 'out', of RELATION in SEXP's '(view (rels
---...))' that name GENERATION among their ancestors
---(linkstack.rels_sides_naming).
---@param sexp any
---@param relation string
---@param generation integer
---@return string[]
function M.ancestry_sides (sexp, relation, generation)
  for _, relation_form in ipairs(linkstack.rels_forms(sexp)) do
    if metadata.head_name(relation_form) == relation then
      return linkstack.rels_sides_naming(relation_form, generation) end
  end
  return {}
end

return M
