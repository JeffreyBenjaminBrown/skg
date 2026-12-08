-- PURPOSE: Transform s-expressions using an abstract, declarative set
-- of pattern-matching rules: how a headline's '(skg ...)' metadata
-- becomes the heralds drawn in its place (skg.heralds), and the
-- herald hint beside each field in the metadata editor
-- (skg.sexpr_edit). Entry point: 'transform_sexp_flat'. The rule
-- table comes from the server (skg.herald_rules); mapping a token's
-- styles to highlight groups is skg.heralds'.
-- The Emacs client's heralds are drawn by the herald schemes
-- (heralds/Skg/Herald/Default.hs), held to the same shared cases.
--
-- TOKENS. The elisp engine (since removed) emitted propertized strings: an 'skg-style'
-- text property on character ranges, and an 'skg-abut' property on a
-- token's first character. Lua strings carry no properties, so here a
-- token is a table
--     { chunks = { { text = STRING, style = STYLE|nil }, ... },
--       abut = BOOLEAN }
-- which is exactly the shape nvim virtual text wants (a chunk list
-- with per-chunk highlights); the herald renderer maps styles to
-- highlight groups at display time. Rule semantics are unchanged:
-- see the elisp docstring of 'skg-transform-sexp-flat', reproduced in
-- spirit across the functions below, and the test suite, which
-- demonstrates the rule grammar perhaps better than any explanation.
--
-- The directive WHEN ('(WHEN KIND... RULE...)') applies its rules to an
-- object only when one of the object's elements is labeled KIND. The
-- herald rule table needs it because a headline's parts stand beside
-- its kind atom, and a part such as '(diff ...)' reads differently by
-- kind. Its full semantics are in the module header of
-- 'server/heralds.rs';
-- 'docs/heralds.org' says how the table uses it, and the Rust
-- conformance tests check that each WHEN names only kind atoms and
-- carries no style.

local parse = require('skg.sexpr.parse')
local compare = require('skg.sexpr.compare')

local M = {}

local ANY = parse.symbol('ANY')
local IT = parse.symbol('IT')
local ABUT = parse.symbol('ABUT')
local INTERC = parse.symbol('INTERC')
local WHEN = parse.symbol('WHEN')

---The style keywords: each style name in 'shared/herald-styles.json',
---in capitals, as the served rule table spells it.
local style_keywords = {}
for _, name in ipairs(require('skg.shared').style_names()) do
  style_keywords[parse.symbol(name:upper())] = true end

---@param value any
---@return boolean
function M.is_style_keyword (value)
  return style_keywords[value] == true
end

-- ── tokens ─────────────────────────────────────────────────────────

---@param text string
---@param style table|nil a style keyword symbol
---@return table a single-chunk token
function M.token_of (text, style)
  return { chunks = { { text = text, style = style } }, abut = false }
end

---@param token table
---@return string the token's full text, styles dropped
function M.token_text (token)
  local pieces = {}
  for _, chunk in ipairs(token.chunks) do
    table.insert(pieces, chunk.text) end
  return table.concat(pieces)
end

---The style at 1-based byte position POSITION of TOKEN, or nil.
---(The test-suite analog of elisp's get-text-property on skg-style;
---the herald renderer iterates chunks directly instead.)
---@param token table
---@param position integer
---@return table|nil
function M.style_at (token, position)
  local passed = 0
  for _, chunk in ipairs(token.chunks) do
    if position <= passed + #chunk.text then return chunk.style end
    passed = passed + #chunk.text
  end
  return nil
end

---@param tokens table[]
---@return string[] just the texts, for equal-like comparisons
function M.token_texts (tokens)
  local texts = {}
  for _, token in ipairs(tokens) do
    table.insert(texts, M.token_text(token)) end
  return texts
end

-- ── the engine ─────────────────────────────────────────────────────

---Apply RULES to OBJECT, generating a list of output tokens. No side
---effects. Both OBJECT and RULES are nested sexps whose first element
---at any level is an atom (the 'label'), except that a style
---directive may precede a rule's label. See the file header and the
---test suite for the rule grammar (ANY, IT, ABUT, INTERC, WHEN,
---styles).
---@param object any
---@param rules any
---@return table[] tokens
function M.transform_sexp_flat (object, rules)
  local header = parse.is_list(rules) and M.rule_header(rules) or nil
  if not parse.is_list(object)
     or not header
     or not compare.values_equal(object[1], header.label) then
    return {} end
  return M.transform_from(object, header, nil)
end

---Parse RULE once and classify it.
---Grammar:
---  rule        ::= when-body | [style] (interc-body | simple-body)
---  interc-body ::= INTERC sep [label] [child...]
---  when-body   ::= WHEN label... [child...]
---  simple-body ::= label [ABUT] [child...]
---  child       ::= "literal" | IT | rule
---The notation is explained in 'server/heralds.rs'.
---A WHEN body's labels are the symbols after WHEN, up to the first
---list or string; its kind is 'when' (see 'apply_when').
---Classification for simple bodies: 'non_leaf' if any child is a
---list; 'any_leaf' if the label is ANY (and it is a leaf);
---'atomic_leaf' otherwise.
---@param rule any[]
---@return table header {kind, style, label, labels, separator, abut, children}
function M.rule_header (rule)
  local index = 1
  if rule[index] == WHEN then
    index = index + 1
    local labels = {}
    while parse.is_symbol(rule[index]) do
      table.insert(labels, rule[index])
      index = index + 1 end
    return { kind = 'when', style = nil, label = nil, labels = labels,
             separator = nil, abut = false,
             children = M.elements_from(rule, index) }
  end
  local style = nil
  if M.is_style_keyword(rule[index]) then
    style = rule[index]
    index = index + 1 end
  if rule[index] == INTERC then
    local separator = rule[index + 1]
    index = index + 2
    local label = nil
    local candidate = rule[index]
    if parse.is_symbol(candidate)
       and not M.is_style_keyword(candidate) then
      label = candidate
      index = index + 1 end
    return { kind = 'interc', style = style, label = label,
             separator = separator, abut = false,
             children = M.elements_from(rule, index) }
  end
  local label = rule[index]
  index = index + 1
  local abut = false
  if rule[index] == ABUT then
    abut = true
    index = index + 1 end
  local children = M.elements_from(rule, index)
  local kind = 'atomic_leaf'
  for _, child in ipairs(children) do
    if parse.is_list(child) then
      kind = 'non_leaf'
      break end
  end
  if kind == 'atomic_leaf' and label == ANY then kind = 'any_leaf' end
  return { kind = kind, style = style, label = label,
           separator = nil, abut = abut, children = children }
end

---Transform OBJECT using HEADER (a parsed rule) with CURRENT_COLOR.
---String-literal children of the header are collected into a prefix.
---When any list child fires, the prefix is concatenated (no
---separator) before each of its outputs. When no list child fires but
---the prefix is non-empty, the prefix is emitted alone -- so rules
---like (CRUCIAL label "☮" (part)) serve as a label for the structure
---even when their sub-rules are vacuous.
---@param object any[]
---@param header table
---@param current_style table|nil
---@return table[] tokens
function M.transform_from (object, header, current_style)
  local new_style = header.style or current_style
  local prefix = M.string_children_concatenated(header.children)
  local results = {}
  for _, rule_child in ipairs(header.children) do
    if parse.is_list(rule_child) then
      for _, token in ipairs(
          M.dispatch(object, rule_child, new_style)) do
        table.insert(results, token) end
    end
  end
  if prefix == '' then return results end
  if #results == 0 then
    return { M.token_of(prefix, new_style) } end
  local prefixed = {}
  for _, token in ipairs(results) do
    table.insert(prefixed, M.with_prefix(token, prefix, new_style)) end
  return prefixed
end

---PREFIX prepended to TOKEN as a colored chunk. The result loses any
---abut flag, matching elisp, where concatenation moved the skg-abut
---property off the first character and renderers read only that.
---@param token table
---@param prefix string
---@param style table|nil
---@return table
function M.with_prefix (token, prefix, style)
  local chunks = { { text = prefix, style = style } }
  for _, chunk in ipairs(token.chunks) do table.insert(chunks, chunk) end
  return { chunks = chunks, abut = false }
end

---Dispatch RULE_CHILD application to OBJECT with CURRENT_COLOR.
---@param object any
---@param rule_child any
---@param current_style table|nil
---@return table[] tokens
function M.dispatch (object, rule_child, current_style)
  if not parse.is_list(rule_child) then return {} end
  local header = M.rule_header(rule_child)
  if header.kind == 'when' then
    return M.apply_when(object, header, current_style) end
  if header.kind == 'interc' then
    return M.apply_interc(object, header, current_style) end
  if header.kind == 'any_leaf' then
    return M.apply_any_leaf(object, header, current_style) end
  if header.kind == 'atomic_leaf' then
    return M.apply_ordinary_leaf(object, header, current_style) end
  return M.apply_non_leaf(object, header, current_style)
end

---Apply a WHEN HEADER, '(WHEN LABEL... CHILDREN...)', to OBJECT.
---When OBJECT holds an element labeled one of the LABELs -- that atom
---itself, or a list headed by it ('(flag noSearchMatching)') -- the
---CHILDREN apply to OBJECT itself, as an INTERC rule without a label
---applies its sub-rules, and their outputs are emitted in order (a
---literal-string child is a prefix, as in any rule). Otherwise
---nothing is emitted. This lets one '(skg ...)' table hold rules
---that fire only for one kind of headline, whose parts stand beside
---its kind atom: '(WHEN ghost (gnid) (skgRepos (nodeRepo)))'.
---@param object any[]
---@param header table
---@param current_style table|nil
---@return table[] tokens
function M.apply_when (object, header, current_style)
  for _, label in ipairs(header.labels) do
    if M.object_holds_label(object, label) then
      return M.transform_from(object, header, current_style) end
  end
  return {}
end

---Whether OBJECT has, among its elements from index 2, the atom LABEL
---or a list headed by LABEL.
---@param object any[]
---@param label any
---@return boolean
function M.object_holds_label (object, label)
  return #M.object_atomic_matches(object, label) > 0
    or #M.object_children_with_label(object, label) > 0
end

---Apply an INTERC HEADER to OBJECT. With a LABEL: one combined token
---per child of OBJECT matching the label. Without one: the sub-rules
---run against OBJECT itself, at most one token. Each list sub-rule
---contributes one slot (the concatenation of its outputs, possibly
---empty); nonempty slots are joined with SEPARATOR; a literal-string prefix is
---prepended; the token is suppressed if every slot is empty. The
---separator and prefix take the rule's inherited style context;
---each slot preserves its sub-rule's own styles per chunk.
---@param object any[]
---@param header table
---@param current_style table|nil
---@return table[] tokens
function M.apply_interc (object, header, current_style)
  local new_style = header.style or current_style
  local prefix = M.string_children_concatenated(header.children)
  local targets
  if header.label then
    targets = M.object_children_with_label(object, header.label)
  else
    targets = { object } end
  local results = {}
  for _, target in ipairs(targets) do
    local slots = {}
    local any_slot_nonempty = false
    for _, rule_child in ipairs(header.children) do
      if parse.is_list(rule_child) then
        local slot_chunks = {}
        for _, token in ipairs(
            M.dispatch(target, rule_child, new_style)) do
          for _, chunk in ipairs(token.chunks) do
            table.insert(slot_chunks, chunk) end
        end
        table.insert(slots, slot_chunks)
        for _, chunk in ipairs(slot_chunks) do
          if #chunk.text > 0 then any_slot_nonempty = true end end
      end
    end
    if any_slot_nonempty then
      table.insert(results,
        M.interc_token(prefix, header.separator, slots, new_style))
    end
  end
  return results
end

---Build an INTERC token: PREFIX + JOIN(SLOTS, SEPARATOR), skipping empty
---slots. PREFIX and SEPARATOR both carry STYLE; each slot's own chunk
---styles survive.
---@param prefix string
---@param separator string
---@param slots table[][] chunk lists
---@param style table|nil
---@return table
function M.interc_token (prefix, separator, slots, style)
  local chunks = {}
  if #prefix > 0 then
    table.insert(chunks, { text = prefix, style = style }) end
  local joined = 0
  for _, slot_chunks in ipairs(slots) do
    local slot_text = ''
    for _, chunk in ipairs(slot_chunks) do slot_text = slot_text .. chunk.text end
    if #slot_text > 0 then
      joined = joined + 1
      if joined > 1 and #separator > 0 then
        table.insert(chunks, { text = separator, style = style }) end
      for _, chunk in ipairs(slot_chunks) do
        table.insert(chunks, chunk) end
    end
  end
  return { chunks = chunks, abut = false }
end

---@param object any[]
---@param header table
---@param current_style table|nil
---@return table[] tokens
function M.apply_non_leaf (object, header, current_style)
  local results = {}
  for _, match in ipairs(
      M.object_children_with_label(object, header.label)) do
    for _, token in ipairs(
        M.transform_from(match, header, current_style)) do
      table.insert(results, token) end
  end
  return results
end

---@param object any[]
---@param header table
---@param current_style table|nil
---@return table[] tokens
function M.apply_ordinary_leaf (object, header, current_style)
  local style = header.style or current_style
  local results = {}
  if #header.children == 0 then return results end
  for _ in ipairs(
      M.object_atomic_matches(object, header.label)) do
    local token = M.joined_token(header.children, style)
    token.abut = header.abut
    table.insert(results, token)
  end
  return results
end

---@param object any[]
---@param header table
---@param current_style table|nil
---@return table[] tokens
function M.apply_any_leaf (object, header, current_style)
  local style = header.style or current_style
  local tokens = header.children
  if #tokens == 0 then return {} end
  local uses_it = false
  for _, token in ipairs(tokens) do
    if token == IT then uses_it = true break end
  end
  if not uses_it then
    local token = M.joined_token(tokens, style)
    token.abut = header.abut
    return { token } end
  local results = {}
  for i = 2, #object do
    local tail_value = object[i]
    local substituted = {}
    for _, token in ipairs(tokens) do
      table.insert(substituted, token == IT and tail_value or token) end
    local token = M.joined_token(substituted, style)
    token.abut = header.abut
    table.insert(results, token)
  end
  return results
end

---Join rule-child atoms with ':' into one STYLE-colored token.
---@param values any[]
---@param style table|nil
---@return table
function M.joined_token (values, style)
  local pieces = {}
  for _, value in ipairs(values) do
    table.insert(pieces, M.value_display_text(value)) end
  return M.token_of(table.concat(pieces, ':'), style)
end

---Symbols and strings are common (rule child labels); numbers reach
---here via ANY/IT matches on numeric atoms in the input (e.g. counts
---like '(containers 3)'). Anything else renders as its sexp text.
---@param value any
---@return string
function M.value_display_text (value)
  if parse.is_symbol(value) then return value.name end
  if type(value) == 'string' then return value end
  if type(value) == 'number' then return parse.number_to_text(value) end
  local ok, rendered = pcall(parse.to_string, value)
  return ok and rendered or vim.inspect(value)
end

---@param children any[]
---@return string the concatenation of the string literals
function M.string_children_concatenated (children)
  local pieces = {}
  for _, child in ipairs(children) do
    if type(child) == 'string' then table.insert(pieces, child) end
  end
  return table.concat(pieces)
end

---@param object any[]
---@param label any
---@return any[][] the list children of OBJECT headed by LABEL
function M.object_children_with_label (object, label)
  local matches = {}
  for i = 2, #object do
    local element = object[i]
    if parse.is_list(element)
       and compare.values_equal(element[1], label) then
      table.insert(matches, element) end
  end
  return matches
end

---@param object any[]
---@param label any
---@return any[] the atom elements of OBJECT equal to LABEL
function M.object_atomic_matches (object, label)
  local matches = {}
  for i = 2, #object do
    local element = object[i]
    if not parse.is_list(element)
       and compare.values_equal(element, label) then
      table.insert(matches, element) end
  end
  return matches
end

---@param list any[]
---@param from integer
---@return any[] the elements of LIST from index FROM on
function M.elements_from (list, from)
  local result = {}
  for i = from, #list do table.insert(result, list[i]) end
  return result
end

return M
