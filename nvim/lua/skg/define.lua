-- PURPOSE: Go to where the docs define a term. <localleader>hd
-- (':SkgDefine', 'define') asks for a term, completing over every term
-- the docs define, and opens that doc at the line that defines it, its
-- folds opened. The terms ('candidates') are each comma-separated name
-- in a headline of docs/glossary.org, each term set in bold there
-- ('*stale*'), and each key and command name in a headline of
-- docs/COMMANDS.org, the terms Emacs offers ('C-c f i',
-- 'skg-search-interactive'), then of its Neovim twin,
-- docs/COMMANDS-nvim.org ('<localleader>fi', ':SkgSearchInteractive').
-- Typed text that is no candidate is matched ignoring case: a term
-- equal to it, or else one containing it, is visited; several are
-- offered again, a choice among them required; none is said. The Lua
-- port of elisp/skg-define.el.
--
-- Lines are 1-based; columns are 0-based bytes, as the cursor's.

local picker = require('skg.picker')
local text_search = require('skg.text_search')

local M = {}

M.glossary_file = 'docs/glossary.org'

---@class skg.DefinedTerm
---@field name string
---@field file string relative to the repo root
---@field line integer 1-based
---@field column integer 0-based byte column

---How TERM is offered: its name, then its file in parentheses.
---@param term skg.DefinedTerm
---@return string
function M.display (term)
  return string.format('%s (%s)', term.name,
                       vim.fn.fnamemodify(term.file, ':t'))
end

---The command references, relative to the repo root: Emacs's, which
---Emacs's define reads, and its Neovim twin. Server messages name
---Emacs's keys, so a Neovim user may look one up.
M.commands_files = { 'docs/COMMANDS.org', 'docs/COMMANDS-nvim.org' }

---Open the doc that defines PHRASE, at the line that defines it,
---asking for PHRASE when not given (completing over 'candidates').
---A PHRASE that is no candidate is matched as 'matches' says: one
---match is visited, several are offered again, none is said.
---@param phrase string|nil
function M.define (phrase)
  local candidates = M.candidates()
  if not phrase then
    local shown = {}
    for _, term in ipairs(candidates) do
      table.insert(shown, M.display(term)) end
    phrase = picker.completing_read_with_cycle('Define: ', shown)
    if not phrase then return end
  end
  M.visit_match(phrase, candidates)
end

---Visit the one term of CANDIDATES that PHRASE matches; when several
---match, ask again among them; when none, say so.
---@param phrase string
---@param candidates skg.DefinedTerm[]
function M.visit_match (phrase, candidates)
  local matches = M.matches(phrase, candidates)
  if #matches == 0 then
    vim.notify('No term in the glossary or COMMANDS.org matches '
               .. phrase)
  elseif #matches == 1 then
    M.visit(matches[1])
  else
    local shown = {}
    for _, term in ipairs(matches) do
      table.insert(shown, M.display(term)) end
    local chosen = picker.completing_read_with_cycle(
      'Define: ', shown, { require_match = true })
    if chosen then M.visit_match(chosen, matches) end
  end
end

---The terms of CANDIDATES that PHRASE names: the one shown as PHRASE,
---else those whose name equals PHRASE ignoring case, else those whose
---shown form contains PHRASE ignoring case.
---@param phrase string
---@param candidates skg.DefinedTerm[]
---@return skg.DefinedTerm[]
function M.matches (phrase, candidates)
  local wanted = vim.trim(phrase):lower()
  local function those (keep)
    local kept = {}
    for _, term in ipairs(candidates) do
      if keep(term) then table.insert(kept, term) end
    end
    return kept
  end
  for _, keep in ipairs({
      function (term) return M.display(term) == phrase end,
      function (term) return term.name:lower() == wanted end,
      function (term)
        return M.display(term):lower():find(wanted, 1, true) ~= nil end,
  }) do
    local kept = those(keep)
    if #kept > 0 then return kept end
  end
  return {}
end

---Open TERM's file, the folds hiding the line opened, with the cursor where TERM is
---defined.
---@param term skg.DefinedTerm
function M.visit (term)
  vim.cmd.edit(vim.fn.fnameescape(
    text_search.repo_root() .. '/' .. term.file))
  local line = M.defining_line(term)
  local text = vim.api.nvim_buf_get_lines(0, line - 1, line, false)[1] or ''
  vim.api.nvim_win_set_cursor(0, { line, math.min(term.column, #text) })
  vim.cmd('silent! normal! zv') -- open the folds hiding it
end

---The line (1-based) of the current buffer, which visits TERM's file,
---that defines TERM. TERM's line is the file's on disk; when the buffer
---is modified, it is the line, of those with the same text as that
---line on disk, nearest that number, if any is. Mirrors
---skg-define--defining-line-start.
---@param term skg.DefinedTerm
---@return integer
function M.defining_line (term)
  local count = vim.api.nvim_buf_line_count(0)
  if vim.bo.modified then
    local text = M.file_lines(term.file)[term.line]
    local best = nil
    for index, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
      if line == text and (best == nil
           or math.abs(index - term.line) < math.abs(best - term.line)) then
        best = index end
    end
    if best then return best end
  end
  return math.min(term.line, count)
end

---Every term the glossary and the command references define, glossary
---first, each name shown once per file.
---@return skg.DefinedTerm[]
function M.candidates ()
  local all = M.glossary_terms(M.glossary_file)
  for _, file in ipairs(M.commands_files) do
    vim.list_extend(all, M.commands_terms(file)) end
  local shown, unique = {}, {}
  for _, term in ipairs(all) do
    local display = M.display(term)
    if not shown[display] then
      shown[display] = true
      table.insert(unique, term) end
  end
  return unique
end

---The lines of FILE, relative to the repo root.
---@param file string
---@return string[]
function M.file_lines (file)
  local path = text_search.repo_root() .. '/' .. file
  if vim.fn.filereadable(path) == 0 then
    error('Doc not found: ' .. path) end
  return vim.fn.readfile(path)
end

---Each term set in Org bold in LINE ('*stale*'), with the 0-based
---byte column of its opening star: the stars enclose text that begins
---and ends with neither a star nor a space, and neither star touches a
---letter, digit or another star outside them.
---@param line string
---@return table[] {name, column} pairs
function M.bold_terms_in_line (line)
  local found = {}
  local from = 1
  while true do
    local start, finish, name = line:find('%*([^%*%s][^%*]*)%*', from)
    if not start then return found end
    local before = line:sub(start - 1, start - 1)
    local after = line:sub(finish + 1, finish + 1)
    if not name:match('%s$')
       and not before:match('[%w%*]') and not after:match('[%w%*]') then
      table.insert(found, { name = name, column = start - 1 })
      from = finish + 1
    else
      from = start + 1 end
  end
end

---The terms FILE (the glossary) defines: each comma-separated name in
---each headline, without its quotation marks, then each term set in
---bold in its text, each where it stands. A headline's name comes
---before the same name in bold.
---@param file string
---@return skg.DefinedTerm[]
function M.glossary_terms (file)
  local headline_terms, bold_terms = {}, {}
  for line_number, line in ipairs(M.file_lines(file)) do
    local title = line:match('^%*+ (.*)$')
    if title then
      for name in title:gmatch('[^,]+') do
        name = name:gsub('"', ''):gsub("^[%s']+", ''):gsub("[%s']+$", '')
        if name ~= '' then
          table.insert(headline_terms, { name = name, file = file,
                                         line = line_number, column = 0 })
        end
      end
    else
      for _, bold in ipairs(M.bold_terms_in_line(line)) do
        table.insert(bold_terms, { name = bold.name, file = file,
                                   line = line_number,
                                   column = bold.column }) end
    end
  end
  return vim.list_extend(headline_terms, bold_terms)
end

---The first word of TEXT (after any 'M-x '), when it names a command
---('skg-' in Emacs, ':Skg' in Neovim); else nil.
---@param text string
---@return string|nil
function M.command_name_starting (text)
  local word = (text:gsub('^M%-x ', '')):match('^(%S+)')
  if word and (word:match('^skg%-') or word:match('^:Skg')) then
    return word end
  return nil
end

---The keys and command names the headlines of FILE (the command
---reference) name: in 'KEY : TEXT', the key, and the command TEXT
---begins with, if any; in any other headline, the command it begins
---with, if any (':SkgReload').
---@param file string
---@return skg.DefinedTerm[]
function M.commands_terms (file)
  local terms = {}
  for line_number, line in ipairs(M.file_lines(file)) do
    local title = line:match('^%*+ (.*)$')
    if title then
      title = vim.trim(title)
      local key, rest = title:match('^(.-)%s+:%s+(.*)$')
      local names = {}
      if key then table.insert(names, key) end
      local command = M.command_name_starting(rest or title)
      if command then table.insert(names, command) end
      for _, name in ipairs(names) do
        table.insert(terms, { name = name, file = file,
                              line = line_number, column = 0 }) end
    end
  end
  return terms
end

return M
