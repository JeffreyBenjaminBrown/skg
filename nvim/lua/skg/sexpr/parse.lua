-- PURPOSE: An s-expression reader and printer: every request to and
-- answer from the server, and the '(skg ...)' metadata on a view's
-- headlines, pass through here. 'read' parses text, 'to_string'
-- prints a value, 'symbol' makes an atom; 'find_sexp_end' finds where
-- a headline's metadata ends (skg.metadata, skg.heralds). The Lua
-- stand-in for the elisp built-ins 'read' and 'prin1-to-string', which
-- the Emacs client leans on for every server payload and every
-- '(skg ...)' metadata block. Picking a field out of a parsed answer
-- is skg.payload's.
--
-- The grammar matched here is pinned by the two peers, not by full
-- elisp:
-- - what the server emits: 'quote_sexp_string' (server/sexp_string.rs)
--   escapes only backslash and double-quote inside strings; bare atoms
--   may contain any non-delimiter bytes (e.g. '⌂:public'); counts
--   are bare integers; dotted notation appears in a few responses
--   (busy-initializing, titles-by-ids).
-- - what the server parses: the Rust 'sexp' crate (Cargo.toml), which
--   has strings, integers, floats, symbols and lists.
-- Beyond those, it reads and prints as Emacs's 'read' and
-- 'prin1-to-string' do, so that what either client writes the other
-- reads alike: a backslash escapes a symbol's character, as in
-- 'my\ repo', and the printer escapes what Emacs's escapes; ';'
-- begins a comment; strings take Emacs's escapes; '##' is the empty
-- symbol. Emacs's other syntaxes ("'x", '`x', ',x', '#...', '[...]')
-- are not read: here those characters are ordinary atom characters,
-- as nothing on the wire holds them outside strings, and the printer
-- escapes them in a symbol, as Emacs does.
--
-- VALUE REPRESENTATION
-- - proper list  -> plain Lua array table
-- - symbol       -> interned table {name = ...}; interning makes '=='
--                   behave like elisp 'eq', and 'assert.are.same' work
-- - string       -> Lua string
-- - number       -> Lua number (integers and floats), except two Lua
--                   cannot carry as Emacs does: a float with a whole
--                   value ('1.0') is M.whole_float, so that it prints
--                   with its point; an integer beyond 2^53 is
--                   M.big_integer, its digits kept. Both are interned,
--                   so '==' compares them.
-- - dotted pair  -> M.pair(car, cdr); '(a b . c)' right-folds to
--                   pair(a, pair(b, c)), true cons semantics. On the
--                   wire pairs only ever appear as 2-element alist
--                   entries like '(request . "text search")'.
-- - nil / '()'   -> M.NIL, one shared empty list. Do not mutate it.
--
-- Lua strings are byte sequences, so UTF-8 atoms and strings pass
-- through untouched; all positions in this file are byte positions.

local M = {}

local symbol_metatable = {
  __tostring = function (self) return self.name end }

local pair_metatable = {
  __tostring = function (self)
    return '(' .. tostring(self.car) .. ' . '
               .. tostring(self.cdr) .. ')' end }

local interned_symbols = {}

-- A number Lua's one number type cannot carry as Emacs does: a float
-- whose value is whole, or an integer too big for a double. Its 'text'
-- is how Emacs prints it.
local number_box_metatable = {
  __tostring = function (self) return self.text end }

local interned_number_boxes = {}

---The interned box of a number Lua cannot carry, printed as TEXT;
---VALUE is its nearest Lua number.
---@param text string
---@param value number
---@return table
local function number_box (text, value)
  local existing = interned_number_boxes[text]
  if existing then return existing end
  local fresh = setmetatable({ text = text, value = value },
                             number_box_metatable)
  interned_number_boxes[text] = fresh
  return fresh
end

---The float VALUE, whose value is whole, as Emacs prints it ('1.0').
---@param value number
---@return table
function M.whole_float (value)
  return number_box(M.float_text(value), value)
end

---The integer whose decimal digits are DIGITS, too big for a double.
---@param digits string
---@return table
function M.big_integer (digits)
  return number_box(digits, tonumber(digits))
end

---@param value any
---@return boolean is it M.whole_float's or M.big_integer's box?
function M.is_number_box (value)
  return type(value) == 'table'
         and getmetatable(value) == number_box_metatable
end

---The interned symbol named NAME. Two calls with the same name return
---the same table, so '==' compares like elisp 'eq'.
---@param name string
---@return table
function M.symbol (name)
  local existing = interned_symbols[name]
  if existing then return existing end
  local fresh = setmetatable({ name = name }, symbol_metatable)
  interned_symbols[name] = fresh
  return fresh
end

---A cons pair, printed '(car . cdr)'.
---@param car any
---@param cdr any
---@return table
function M.pair (car, cdr)
  return setmetatable({ car = car, cdr = cdr }, pair_metatable)
end

---The empty list, also the reading of the atom 'nil'. Shared; never
---mutate it.
M.NIL = setmetatable({}, { __newindex = function ()
  error('skg.sexpr: attempted to mutate the shared NIL') end })

---@param value any
---@return boolean
function M.is_symbol (value)
  return type(value) == 'table'
         and getmetatable(value) == symbol_metatable
end

---@param value any
---@return boolean
function M.is_pair (value)
  return type(value) == 'table'
         and getmetatable(value) == pair_metatable
end

---True for proper lists (plain arrays), including NIL.
---@param value any
---@return boolean
function M.is_list (value)
  if type(value) ~= 'table' then return false end
  local mt = getmetatable(value)
  return mt == nil or value == M.NIL
end

---True for NIL and for any empty list.
---@param value any
---@return boolean
function M.is_nil (value)
  return M.is_list(value) and next(value) == nil
end

---The text of an atom: a symbol's name, a number rendered as the
---server rendered it, or a string as-is. The analog of the server's
---'atom_to_string'. Errors on lists and pairs.
---@param value any
---@return string
function M.atom_text (value)
  if M.is_symbol(value) then return value.name end
  if type(value) == 'string' then return value end
  if type(value) == 'number' then return M.number_to_text(value) end
  if M.is_number_box(value) then return value.text end
  error('skg.sexpr.atom_text: not an atom: ' .. vim.inspect(value))
end

-- ── Reading ────────────────────────────────────────────────────────

---Read the first s-expression (or atom) in TEXT, starting at byte
---START_POSITION (default 1). Returns the value and the byte position
---just after it. Errors on malformed input, like elisp 'read'.
---@param text string
---@param start_position integer|nil
---@return any value
---@return integer position_after
function M.read (text, start_position)
  local position = M.skip_whitespace(text, start_position or 1)
  if position > #text then
    error('skg.sexpr.read: nothing to read') end
  return M.read_value(text, position)
end

---Dispatch on the byte at POSITION: list, string, or atom.
---@param text string
---@param position integer
---@return any value
---@return integer position_after
function M.read_value (text, position)
  local byte = text:sub(position, position)
  if byte == '(' then return M.read_list(text, position + 1) end
  if byte == ')' then
    error('skg.sexpr.read: unexpected ) at byte ' .. position) end
  if byte == '"' then return M.read_string(text, position + 1) end
  return M.read_atom(text, position)
end

---Read list elements until ')'. POSITION is just after the '('.
---A delimited '.' token introduces a dotted tail: exactly one value
---then ')', right-folded into pairs.
---@param text string
---@param position integer
---@return any value
---@return integer position_after
function M.read_list (text, position)
  local elements = {}
  while true do
    position = M.skip_whitespace(text, position)
    if position > #text then
      error('skg.sexpr.read: unterminated list') end
    local byte = text:sub(position, position)
    if byte == ')' then
      if #elements == 0 then return M.NIL, position + 1 end
      return elements, position + 1 end
    if M.dot_token_at(text, position) then
      if #elements == 0 then
        error('skg.sexpr.read: dotted tail with no preceding element') end
      local tail
      tail, position = M.read(text, position + 1)
      position = M.skip_whitespace(text, position)
      if text:sub(position, position) ~= ')' then
        error('skg.sexpr.read: expected ) after dotted tail') end
      local folded = tail
      for i = #elements, 1, -1 do
        folded = M.pair(elements[i], folded) end
      return folded, position + 1 end
    local value
    value, position = M.read_value(text, position)
    table.insert(elements, value)
  end
end

---Read a string body. POSITION is just after the opening quote.
---Escapes follow the elisp reader (M.string_escape). A literal newline
---inside a string also passes through, which is how the server sends
---multi-line content.
---@param text string
---@param position integer
---@return string
---@return integer
function M.read_string (text, position)
  local chunks = {}
  while true do
    if position > #text then
      error('skg.sexpr.read: unterminated string') end
    local byte = text:sub(position, position)
    if byte == '"' then
      return table.concat(chunks), position + 1 end
    if byte == '\\' then
      if position + 1 > #text then
        error('skg.sexpr.read: dangling backslash in string') end
      local character
      character, position = M.string_escape(text, position + 1)
      table.insert(chunks, character)
    else
      table.insert(chunks, byte)
      position = position + 1 end
  end
end

-- The characters a backslash and a letter stand for in an elisp string.
local string_escape_letters = {
  a = '\a', b = '\b', t = '\t', n = '\n', v = '\v', f = '\f',
  r = '\r', e = '\27', s = ' ', d = '\127' }

---The character the escape at POSITION, just after a string's
---backslash, stands for, and the position after the escape, as the
---elisp reader reads it: a letter of 'string_escape_letters'; a
---backslashed newline or space, nothing; octal digits, '\xHEX',
---'\uHHHH', '\UHHHHHHHH' and '\N{U+HEX}', that code point; '\^C' and
---'\C-C', the control character; any other byte, itself.
---@param text string
---@param position integer
---@return string
---@return integer
function M.string_escape (text, position)
  local byte = text:sub(position, position)
  if string_escape_letters[byte] then
    return string_escape_letters[byte], position + 1 end
  if byte == '\n' or byte == ' ' then return '', position + 1 end
  local function code_point (digits, base, after)
    return vim.fn.nr2char(tonumber(digits, base)), after
  end
  local octal = text:match('^[0-7][0-7]?[0-7]?', position)
  if octal then return code_point(octal, 8, position + #octal) end
  local hex = text:match('^x(%x+)', position)
  if hex then return code_point(hex, 16, position + 1 + #hex) end
  local four = text:match('^u(%x%x%x%x)', position)
  if four then return code_point(four, 16, position + 5) end
  local eight = text:match('^U(%x%x%x%x%x%x%x%x)', position)
  if eight then return code_point(eight, 16, position + 9) end
  local named = text:match('^N{U%+(%x+)}', position)
  if named then return code_point(named, 16, position + 5 + #named) end
  local control_of = text:match('^%^(.)', position)
    or text:match('^C%-(.)', position)
  if control_of then
    local after = position + (byte == '^' and 2 or 3)
    if control_of == '?' then return '\127', after end
    return string.char(control_of:upper():byte() % 32), after end
  return byte, position + 1
end

---Read a bare atom: a number if the whole token is one
---(M.token_as_number), else a symbol. A backslash takes the byte after
---it into the symbol, delimiter or not, and makes the token a symbol
---whatever it reads like; '##' is the empty symbol.
---@param text string
---@param position integer
---@return any
---@return integer
function M.read_atom (text, position)
  local chunks, escaped = {}, false
  local token_end = position
  while token_end <= #text do
    local byte = text:sub(token_end, token_end)
    if byte == '\\' then
      if token_end == #text then
        error('skg.sexpr.read: dangling backslash in a symbol') end
      table.insert(chunks, text:sub(token_end + 1, token_end + 1))
      escaped = true
      token_end = token_end + 2
    elseif M.is_delimiter(byte) then break
    else
      table.insert(chunks, byte)
      token_end = token_end + 1 end
  end
  local token = table.concat(chunks)
  if escaped then return M.symbol(token), token_end end
  if token == '' then
    error('skg.sexpr.read: empty atom at byte ' .. position) end
  if token == '##' then return M.symbol(''), token_end end
  if token == 'nil' then return M.NIL, token_end end
  local number = M.token_as_number(token)
  if number ~= nil then return number, token_end end
  return M.symbol(token), token_end
end

---TOKEN as a number when Emacs reads it as one, else nil: an optional
---sign, then digits with an optional trailing point (an integer), or
---digits with a fractional part or an exponent (a float), or
---'1.0e+INF' and '0.0e+NaN'. Hexadecimal and the like stay symbols,
---as do UUID-shaped tokens like '3861db2c-...'. An integer beyond
---2^53 is a M.big_integer, a float with a whole value a M.whole_float.
---@param token string
---@return any|nil
function M.token_as_number (token)
  local sign, rest = token:match('^([+-]?)(.*)$')
  local integer_digits = rest:match('^(%d+)%.?$')
  if integer_digits then
    local digits = integer_digits:gsub('^0+(%d)', '%1')
    local signed = (sign == '-' and digits ~= '0') and ('-' .. digits) or digits
    if #digits >= 16 and tonumber(digits) >= 2^53 then
      return M.big_integer(signed) end
    return tonumber(signed) end
  local special = rest:match('^%d+%.%d+e%+(%a+)$')
  if special == 'INF' then return sign == '-' and -math.huge or math.huge end
  if special == 'NaN' then return 0 / 0 end
  local mantissa, exponent = rest:match('^(%d*%.?%d*)([eE][+-]?%d+)$')
  if not mantissa then mantissa, exponent = rest, '' end
  if not (mantissa:match('^%d+%.?%d*$') or mantissa:match('^%.%d+$')) then
    return nil end
  if exponent == '' and not mantissa:match('%.%d') then return nil end
  local value = tonumber((sign == '-' and '-' or '') .. mantissa .. exponent)
  if value == nil then return nil end
  if value == math.floor(value) and math.abs(value) ~= math.huge then
    return M.whole_float(value) end
  return value
end

---Is BYTE a token delimiter?
---@param byte string
---@return boolean
function M.is_delimiter (byte)
  return byte == '(' or byte == ')' or byte == '"' or byte == ';'
         or byte == ' ' or byte == '\t'
         or byte == '\n' or byte == '\r'
end

---Is a delimited '.' (the dotted-pair marker) at POSITION?
---@param text string
---@param position integer
---@return boolean
function M.dot_token_at (text, position)
  if text:sub(position, position) ~= '.' then return false end
  local following = text:sub(position + 1, position + 1)
  return following == '' or M.is_delimiter(following)
end

---@param text string
---@param position integer
---@return integer
function M.skip_whitespace (text, position)
  while true do
    local after = text:find('[^ \t\n\r]', position)
    if not after then return #text + 1 end
    if text:sub(after, after) ~= ';' then return after end
    local line_end = text:find('\n', after, true)
    if not line_end then return #text + 1 end
    position = line_end + 1
  end
end

-- ── Printing ───────────────────────────────────────────────────────

---Render VALUE as s-expression text the server's parser (and Emacs
---'read') accepts, as 'prin1-to-string' does, a chain of pairs as
---'(a b . c)'; but the empty list as '()', not elisp's 'nil', since
---the server reads 'nil' as a symbol, where it wants a list (Emacs's
---save envelope writes '()' for that reason).
---@param value any
---@return string
function M.to_string (value)
  if M.is_symbol(value) then return M.symbol_text(value.name) end
  if M.is_number_box(value) then return value.text end
  if type(value) == 'string' then return M.quote_string(value) end
  if type(value) == 'number' then return M.number_to_text(value) end
  if M.is_pair(value) then
    local rendered = {}
    local rest = value
    while M.is_pair(rest) do
      table.insert(rendered, M.to_string(rest.car))
      rest = rest.cdr end
    if not M.is_nil(rest) then
      table.insert(rendered, '.')
      table.insert(rendered, M.to_string(rest)) end
    return '(' .. table.concat(rendered, ' ') .. ')' end
  if M.is_nil(value) then return '()' end
  if M.is_list(value) then
    local rendered = {}
    for _, element in ipairs(value) do
      table.insert(rendered, M.to_string(element)) end
    return '(' .. table.concat(rendered, ' ') .. ')' end
  error('skg.sexpr.to_string: unrepresentable value: '
        .. vim.inspect(value))
end

---Quote and escape a string exactly as the server's
---'quote_sexp_string' (server/sexp_string.rs) does: backslash and
---double-quote only.
---@param text string
---@return string
function M.quote_string (text)
  return '"' .. text:gsub('\\', '\\\\'):gsub('"', '\\"') .. '"'
end

---A symbol named NAME as Emacs's 'prin1' prints it: a backslash before
---each character the reader would otherwise take for syntax ('"', '\',
---"'", ';', '#', '(', ')', ',', '`', '[', ']', a space, a control
---character, a no-break space), and before the first character of a
---name that would read as a number, or that begins with '?' or '.';
---the empty name as '##'.
---@param name string
---@return string
function M.symbol_text (name)
  if name == '' then return '##' end
  local confusing = M.token_as_number(name) ~= nil
    or name:sub(1, 1) == '?' or name:sub(1, 1) == '.'
  local escaped = name:gsub('[%z\1-\127\194-\244][\128-\191]*',
    function (character)
      local escape = confusing
        or (#character == 1
            and (character:byte() <= 32
                 or ('"\\\';#(),`[]'):find(character, 1, true) ~= nil))
        or character == '\194\160'
      confusing = false
      return escape and ('\\' .. character) or character
    end)
  return escaped
end

---NUMBER as Emacs prints it: an integer without a point; a float with
---the fewest digits (15 to 17) that read back as it, a point added
---when they have none and no exponent ('100000.0'); infinities and
---NaN as '1.0e+INF', '-1.0e+INF' and '0.0e+NaN'. A Lua number whose
---value is whole prints as an integer: a float read with its point
---is a M.whole_float.
---@param number number
---@return string
function M.number_to_text (number)
  if number == math.floor(number)
     and math.abs(number) ~= math.huge then
    return string.format('%.0f', number) end
  return M.float_text(number)
end

---The float NUMBER as Emacs prints it (M.number_to_text), its point
---kept when its value is whole.
---@param number number
---@return string
function M.float_text (number)
  if number ~= number then return '0.0e+NaN' end
  if number == math.huge then return '1.0e+INF' end
  if number == -math.huge then return '-1.0e+INF' end
  local text
  for precision = 15, 17 do
    text = string.format('%.' .. precision .. 'g', number)
    if tonumber(text) == number then break end
  end
  if not text:find('[.e]') then text = text .. '.0' end
  return text
end

-- ── Line-level scanning ────────────────────────────────────────────

---The 1-based byte index of the final byte (the closing paren) of the
---first complete s-expression in TEXT at or after START_POSITION
---(default 1), or nil if no complete sexp is found. The port of
---'skg-find-sexp-end' (whose 0-based result-plus-one equals this
---1-based inclusive index; callers slice text:sub(1, result)).
---One deliberate improvement: parens inside double-quoted strings are
---not counted, where the elisp paren counter counts blindly. Herald
---strings like "2(1,1)L" are balanced so the two agree on real data;
---on a string with unbalanced parens the elisp version corrupts and
---this one does not.
---@param text string
---@param start_position integer|nil
---@return integer|nil
function M.find_sexp_end (text, start_position)
  local depth = 0
  local inside_string = false
  local position = start_position or 1
  while position <= #text do
    local byte = text:sub(position, position)
    if inside_string then
      if byte == '\\' then position = position + 1
      elseif byte == '"' then inside_string = false end
    elseif byte == '\\' then position = position + 1 -- an escaped character
    elseif byte == '"' then inside_string = true
    elseif byte == '(' then depth = depth + 1
    elseif byte == ')' then
      depth = depth - 1
      if depth == 0 then return position end
    end
    position = position + 1
  end
  return nil
end

return M
