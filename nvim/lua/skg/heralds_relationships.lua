-- PURPOSE: Render the relationship heralds and property counts of a
-- headline from the semantic facts the server writes in its
-- '(view ...)': its '(rels ...)', '(birth ...)' and '(props ...)'.
-- 'render_rel_facts' turns them into virtual-text chunks;
-- skg.heralds ('chunks_from_metadata', 'tokens_to_chunks_with_rels')
-- puts them where the rule table's sentinel stands, and borrows
-- 'styled' and 'assq'. The Lua port of elisp/heralds-relationships.el.
--
-- All presentation lives here (letters, styles, order, count-omission,
-- fractions); the server sends only facts. The letters and order come
-- from shared/relations.json, and the tiers and floors from
-- shared/herald-styles.json, which the elisp renderer
-- (heralds--render-rel-facts et al.) reads too; the two mirror each
-- other. docs/heralds.org states the rules: a side's tier is shown by
-- its carrier, which is its numeral if it shows one, else its ancestor
-- flags; every other glyph shows its floor, except the slash, which
-- shows the side's tier.

local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')

local M = {}

local relationship_styles = shared.herald_styles.relationship_heralds

---Relation names in display order, from 'shared/relations.json'.
local REL_ORDER = {}
for _, relation in ipairs(shared.relations_in_display_order()) do
  table.insert(REL_ORDER, relation.name) end

---The display letter for relation REL, from 'shared/relations.json'.
local function rel_letter (rel)
  local relation = shared.relation(rel)
  return relation and relation.letter or '?'
end

---The greater of tiers A and B, per tier_order.
local function max_tier (a, b)
  local rank = {}
  for i, tier in ipairs(shared.herald_styles.tier_order) do rank[tier] = i end
  return rank[a] > rank[b] and a or b
end

---TEXT as a chunk in the highlight group of STYLE (e.g. 'high').
local function styled (text, style)
  return { text, shared.style_highlight_group(style) }
end

---The child of SEXP (from index 2) whose head is the symbol NAME, or nil.
local function assq (sexp, name)
  if not sexpr.is_list(sexp) then return nil end
  for i = 2, #sexp do
    local child = sexp[i]
    if sexpr.is_list(child) and child[1] == sexpr.symbol(name) then
      return child end
  end
  return nil
end

---Whether SEXP has the bare atom NAME among its elements (from index 2).
local function has_atom (sexp, name)
  if not sexpr.is_list(sexp) then return false end
  for i = 2, #sexp do
    if sexp[i] == sexpr.symbol(name) then return true end
  end
  return false
end

---The first number among SEXP's elements (from index 2), or nil.
local function first_number (sexp)
  for i = 2, #sexp do
    if type(sexp[i]) == 'number' then return sexp[i] end
  end
  return nil
end

---Ancestor generations of an (ancestors ...) sub-form inside SIDE, else {}.
local function ancestors_of (side)
  local anc = assq(side, 'ancestors')
  if not anc then return {} end
  local gens = {}
  for i = 2, #anc do table.insert(gens, anc[i]) end
  return gens
end

---GENS sorted and distinct.
local function distinct_gens (gens)
  local seen, sorted = {}, {}
  for _, g in ipairs(gens) do
    if not seen[g] then seen[g] = true; table.insert(sorted, g) end
  end
  table.sort(sorted)
  return sorted
end

---Ancestor-flag chunks for GENS (1 -> a, 2 -> b, ...). Each shows its
---floor, or the greater of its floor and CARRIER_TIER when the flags
---carry a tier.
local function ancestor_chunks (gens, carrier_tier)
  local out = {}
  for _, g in ipairs(distinct_gens(gens)) do
    local letter = (type(g) == 'number' and g >= 1 and g <= 26)
      and string.char(96 + g) or '{' .. tostring(g) .. '}'
    local floor = g == 1 and relationship_styles.floors.ancestor_a
                         or relationship_styles.floors.ancestor_b_and_higher
    table.insert(out, styled(letter, carrier_tier
                                     and max_tier(floor, carrier_tier)
                                     or floor))
  end
  return out
end

---COUNT then its ancestor flags GENS, carrying TIER. The numeral is
---omitted when it equals the number of ancestor members, MEMBERS_GENS
---(default GENS); then the flags carry the tier.
local function part_chunks (count, gens, tier, members_gens)
  local chunks = {}
  local show_numeral = count ~= #distinct_gens(members_gens or gens)
  if show_numeral then table.insert(chunks, styled(tostring(count), tier)) end
  for _, c in ipairs(ancestor_chunks(gens, not show_numeral and tier or nil)) do
    table.insert(chunks, c) end
  return chunks
end

---Chunks for a side with COUNT members and ancestor flags GENS, at TIER.
local function side_chunks (count, gens, tier)
  if count == 0 and #gens == 0 then return {} end
  return part_chunks(count, gens, tier)
end

---Chunks for a side with a subset of its own tier: NUMERATOR (with
---flags NUMERATOR_GENS, at SUBSET_TIER) of TOTAL (with flags TOTAL_GENS,
---at SIDE_TIER). The slash shows SIDE_TIER.
local function fraction_chunks (total, total_gens, numerator,
                                numerator_gens, side_tier, subset_tier)
  if numerator > total then
    error(string.format('herald subset %s exceeds total %s',
                        numerator, total)) end
  if total == 0 then return {} end
  if numerator == 0 then
    return side_chunks(total, total_gens, side_tier) end
  total_gens = distinct_gens(total_gens)
  numerator_gens = distinct_gens(numerator_gens)
  local numerator_set = {}
  for _, g in ipairs(numerator_gens) do numerator_set[g] = true end
  local remaining_gens = {}
  for _, g in ipairs(total_gens) do
    if not numerator_set[g] then table.insert(remaining_gens, g) end end
  local chunks = part_chunks(numerator, numerator_gens, subset_tier)
  table.insert(chunks, styled('/', side_tier))
  if numerator ~= total then
    for _, c in ipairs(part_chunks(total, remaining_gens, side_tier,
                                   total_gens)) do
      table.insert(chunks, c) end
  end
  return chunks
end

---Whether the side's only members are ancestors that BIRTH, a list of
---{relation, side, ancestor_generation} facts, already accounts for.
local function birth_explained (rel, side, count, gens, birth)
  gens = distinct_gens(gens)
  if #gens == 0 or count ~= #gens then return false end
  for _, g in ipairs(gens) do
    local accounted = false
    for _, fact in ipairs(birth) do
      if fact.relation == rel and fact.side == side
         and fact.ancestor_generation == g then accounted = true end
    end
    if not accounted then return false end
  end
  return true
end

---Chunks for relation REL's SIDE ('in' or 'out') from FORM.
local function rel_side_chunks (rel, side, form, birth, write_protected)
  local s = assq(form, side)
  if not s then return {} end
  local count, gens = first_number(s) or 0, ancestors_of(s)
  local tiers = relationship_styles.side_tiers[rel]
  local tier
  if birth_explained(rel, side, count, gens, birth) then
    tier = relationship_styles.birth_explained_side
  elseif rel == 'contains' and side == 'out' and write_protected then
    tier = tiers.out_write_protected
  else tier = tiers[side] end
  local subset_key, subset_tier = nil, nil
  if rel == 'contains' and side == 'out' then
    subset_key, subset_tier = 'unintegrated', tiers.out_unintegrated
  elseif rel == 'linksTo' and side == 'in' then
    subset_key, subset_tier = 'substantive', tiers.in_substantive end
  local subset = subset_key and assq(s, subset_key) or nil
  local chunks
  if subset then
    chunks = fraction_chunks(count, gens, first_number(subset) or 0,
                             ancestors_of(subset), tier, subset_tier)
  else chunks = side_chunks(count, gens, tier) end
  -- 'usersGraph': a note of the user's graph is among the side's
  -- members (on contains, one but the note the headline stands under).
  if has_atom(s, 'usersGraph') then
    table.insert(chunks, styled('•', relationship_styles.users_graph)) end
  return chunks
end

---Chunks for relation REL's token from FORM, or nil if it shows nothing.
local function rel_chunks (rel, form, birth, write_protected, in_place_of)
  local in_c = rel_side_chunks(rel, 'in', form, birth, write_protected)
  local out_c = rel_side_chunks(rel, 'out', form, birth, write_protected)
  local shows_in_place_of = rel == 'forks' and in_place_of
  if #in_c == 0 and #out_c == 0 and not shows_in_place_of then return nil end
  local born = false
  for _, fact in ipairs(birth) do
    if fact.relation == rel then born = true end end
  local chunks = {}
  for _, c in ipairs(in_c) do table.insert(chunks, c) end
  table.insert(chunks, styled(rel_letter(rel),
    born and relationship_styles.birth_letter or relationship_styles.letter))
  if shows_in_place_of then
    table.insert(chunks, styled('ĥ', relationship_styles.in_place_of)) end
  for _, c in ipairs(out_c) do table.insert(chunks, c) end
  return chunks
end

---Render the relationship facts of SEXP's '(view ...)' to
---virtual-text chunks: the relation tokens from its '(rels ...)',
---styled by its '(birth ...)', then the property counts from its
---'(props ...)'. Nil if it has none or they produce nothing. Tokens
---are the relations in display order (C L K H), then the property
---counts A I F, space-separated. 'writeProtected' and
---'(inPlaceOf O)' stand at the top level of SEXP.
---@param sexp any
---@return table[]|nil
function M.render_rel_facts (sexp)
  local view = assq(sexp, 'view')
  if not view then return nil end
  local rels = assq(view, 'rels')
  local props = assq(view, 'props')
  if not (rels or props) then return nil end
  local in_place_of = assq(sexp, 'inPlaceOf') ~= nil
  local write_protected = has_atom(sexp, 'writeProtected')
  local birth = {}
  local birth_form = assq(view, 'birth')
  if birth_form then
    -- each birth fact is (RELATION SIDE [GEN])
    for i = 2, #birth_form do
      local fact = birth_form[i]
      table.insert(birth, { relation = sexpr.atom_text(fact[1]),
                            side = sexpr.atom_text(fact[2]),
                            ancestor_generation = fact[3] }) end
  end
  local chunks = {}
  local function add_token (tok)
    if tok then
      if #chunks > 0 then table.insert(chunks, { ' ', 'Normal' }) end
      for _, c in ipairs(tok) do table.insert(chunks, c) end
    end
  end
  for _, rel in ipairs(REL_ORDER) do
    local form = rels and assq(rels, rel)
    if form or (rel == 'forks' and in_place_of) then
      add_token(rel_chunks(rel, form, birth, write_protected, in_place_of))
    end
  end
  for _, count in ipairs({ { 'aliases', 'A' }, { 'extraIds', 'I' },
                           { 'flags', 'F' } }) do
    local form = props and assq(props, count[1])
    if form then
      add_token({ styled(count[2] .. tostring(first_number(form)),
                         relationship_styles.property_counts) })
    end
  end
  if #chunks == 0 then return nil end
  return chunks
end

-- skg.heralds draws its other chunks in the herald styles, and reads
-- the repoBoundary's skgrepo, through these two.
M.styled = styled
M.assq = assq

return M
