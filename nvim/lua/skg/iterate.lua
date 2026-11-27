-- PURPOSE: Run a command at each child, or each sibling, of the
-- headline at point. 'iterate_over_children' (':SkgIterateOverChildren',
-- '<localleader>ic') reads the next key sequence, a '<localleader>'
-- key of a view, and runs its command once at each child of the
-- headline at point; 'iterate_over_siblings' (':SkgIterateOverSiblings',
-- '<localleader>is') runs it at each sibling, the headline at point
-- among them. Given a command name (':SkgIterateOverChildren
-- SetEditable'), either runs that command instead of reading keys. So
-- '<localleader>ic<localleader>se' makes every write-protected node
-- child the editable occurrence of its node at the next save (and
-- extends an editable one's content, as SetEditable there does). The
-- rules are
-- docs/COMMANDS.org's, "C-c i c"; in short:
-- - The targets are the vognode headlines (metadata.vognode_sexp_p)
--   among the direct children (or the siblings), in buffer order;
--   folders, aliases and change viewnodes are skipped, not looked
--   through. On a folder's headline the targets are its members:
--   '<localleader>ic<localleader>se' on the mirrored-content folder
--   ('<localleader>lu') marks each member, passing over the folder of
--   those the note hides.
-- - Each target is named by its viewnode ID, found before the first
--   run and looked for again before each, so that a run that changes
--   the buffer (a save's redraw) cannot misdirect the next. A target
--   no longer found is skipped and counted. A target with no viewnode
--   ID yet (pasted since the last save) refuses the whole iteration
--   before anything runs.
-- - Only a command whose 'iterate' field in skg.keymaps' 'M.commands'
--   is set runs; any other is refused. An 'edit' command only edits
--   the buffer; after a 'save' command the iteration waits until its
--   save is over (lock.stream_in_progress), and stops unless the save
--   left the view saved.
-- - A command that refuses at a target as it would by hand, before
--   editing anything (metadata.refuse_at_this_headline: a ghost for
--   SetEditable, say), skips that target, counted in the closing
--   message. Any other error, or an interrupt, stops the iteration;
--   the message says how many ran, of how many.
-- - While another view has unsaved edits, it refuses when a run's edit
--   would ask: in a view without unsaved edits, and for a command that
--   saves.
-- - After the iteration's keys, ':' reads a command's name, as M-x
--   does after Emacs's. Escape or Ctrl-C, there or at the keys, runs
--   nothing, as C-g quits Emacs's.
-- The Lua port of elisp/skg-iterate.el. DEVIATION: Emacs passes a
-- prefix argument on to the command; Neovim has none to pass, and
-- each prefix form is a command of its own, with a key of its own
-- (DeleteRecursive, '<localleader>dR'), which the iteration runs.

local lock = require('skg.lock')
local metadata = require('skg.metadata')

local M = {}

---How long, in milliseconds, the iteration waits for one run's save.
M.save_wait_timeout_ms = 10 * 60 * 1000

---Read keys, or take COMMAND_NAME, and run that command at each child
---of the headline at point.
---@param command_name string|nil
function M.iterate_over_children (command_name)
  local view_buf = vim.api.nvim_get_current_buf()
  local origin = M.headline_at_point()
  local lines = vim.api.nvim_buf_get_lines(view_buf, 0, -1, false)
  M.run('children', 'ic', command_name, M.child_lines(lines, origin))
end

---Read keys, or take COMMAND_NAME, and run that command at each
---sibling of the headline at point, that headline among them. The
---siblings of a view root are the roots.
---@param command_name string|nil
function M.iterate_over_siblings (command_name)
  local view_buf = vim.api.nvim_get_current_buf()
  local origin = M.headline_at_point()
  local lines = vim.api.nvim_buf_get_lines(view_buf, 0, -1, false)
  M.run('siblings', 'is', command_name,
        M.sibling_chain_lines(lines, origin))
end

---The line of the headline at point (the one whose body the cursor is
---in); refuses before the first headline.
---@return integer
function M.headline_at_point ()
  local line = require('skg.focus').owning_headline_line()
  if not line then error('Not on a headline', 0) end
  return line
end

---The lines of the direct children of the headline at line INDEX of
---LINES, in order: the sibling chain of the first headline below it,
---when that one is deeper. Mirrors skg-iterate--child-starts.
---@param lines string[]
---@param index integer
---@return integer[]
function M.child_lines (lines, index)
  local level = metadata.headline_level_on_line(lines[index])
  for candidate = index + 1, #lines do
    local candidate_level = metadata.headline_level_on_line(lines[candidate])
    if candidate_level then
      if candidate_level > level then
        return M.sibling_chain_lines(lines, candidate) end
      return {}
    end
  end
  return {}
end

---The lines of the sibling chain of the headline at line INDEX of
---LINES, it included, in order: the headlines of its level between
---its parent's other children, or, for a root, the roots. Mirrors
---skg-iterate--sibling-chain-starts (org-get-previous-sibling and
---org-get-next-sibling).
---@param lines string[]
---@param index integer
---@return integer[]
function M.sibling_chain_lines (lines, index)
  local level = metadata.headline_level_on_line(lines[index])
  local first = index
  for candidate = index - 1, 1, -1 do
    local candidate_level = metadata.headline_level_on_line(lines[candidate])
    if candidate_level then
      if candidate_level < level then break end
      if candidate_level == level then first = candidate end
    end
  end
  local chain = {}
  for candidate = first, #lines do
    local candidate_level = metadata.headline_level_on_line(lines[candidate])
    if candidate_level then
      if candidate_level < level then break end
      if candidate_level == level then table.insert(chain, candidate) end
    end
  end
  return chain
end

---Find the vognode targets among HEADLINE_LINES, take COMMAND_NAME or
---read the command from the next keys (KEY, under '<localleader>',
---named the iteration), and run it at each target. TARGETS_WORD,
---'children' or 'siblings', names the targets in what the user is
---told.
---@param targets_word string
---@param key string
---@param command_name string|nil
---@param headline_lines integer[]
function M.run (targets_word, key, command_name, headline_lines)
  if lock.stream_in_progress then
    error(string.format('skg: %s is in progress; try again when it ends',
                        lock.stream_in_progress), 0) end
  local view_buf = vim.api.nvim_get_current_buf()
  local target_vnids = M.target_viewnode_ids(headline_lines, targets_word)
  local origin_vnid = metadata.metadata_vnid(
    metadata.metadata_sexp_at_line_or_nil(M.headline_at_point()))
  local prefix = M.prefix_name(key)
  local name = command_name
    or M.read_command_name(prefix, targets_word, #target_vnids)
  if not name then return end -- Esc or Ctrl-C, as C-g quits in Emacs
  local kind = M.iterable_kind(name, prefix)
  M.refuse_if_a_run_would_ask(view_buf, kind)
  M.run_at_each(view_buf, name, kind, target_vnids, targets_word,
                origin_vnid)
end

---Refuse when another view has unsaved edits and a run's edit would
---make VIEW_BUF go from saved to unsaved, which asks whether to keep
---the edit (skg.buffer.confirm_before_dirtying_another_view), and
---a 'Cancel' would undo every run: when VIEW_BUF is saved, or when the
---command, of KIND, saves it after each run. In a buffer with view
---keys that is no view (the fork confirmation), no edit asks, and a
---command of KIND 'save' is refused: such a buffer is not saved.
---Mirrors skg-iterate--refuse-if-a-run-would-ask.
---@param view_buf integer
---@param kind string
function M.refuse_if_a_run_would_ask (view_buf, kind)
  if vim.b[view_buf].skg_view_id == nil then
    if kind == 'save' then
      error('<localleader>ic runs a saving command only in a view', 0) end
    return end
  if (not vim.bo[view_buf].modified or kind == 'save')
     and #require('skg.buffer').unsaved_view_buffers(view_buf) > 0 then
    error('Another skg view has unsaved edits: save or revert it first', 0)
  end
end

---How the iteration of KEY is named in what the user is told.
---@param key string
---@return string
function M.prefix_name (key)
  return '<localleader>' .. key
end

---The viewnode ID of each vognode headline among HEADLINE_LINES, in
---order. Refuses when there is none, and when one has no viewnode ID:
---it could not be found again after a run changed the buffer.
---@param headline_lines integer[]
---@param targets_word string
---@return string[]
function M.target_viewnode_ids (headline_lines, targets_word)
  local vnids, unnamed, count = {}, 0, 0
  for _, line in ipairs(headline_lines) do
    local sexp = metadata.metadata_sexp_at_line_or_nil(line)
    if sexp and metadata.vognode_sexp_p(sexp) then
      count = count + 1
      local vnid = metadata.metadata_vnid(sexp)
      if vnid then table.insert(vnids, vnid)
      else unnamed = unnamed + 1 end
    end
  end
  if count == 0 then
    error(string.format('No %s here to run a command on', targets_word), 0)
  end
  if unnamed > 0 then
    error(string.format(
      'Save first: %d of the %d %s have no viewnode ID yet, so they'
      .. ' could not be found again after each run',
      unnamed, count, targets_word), 0) end
  return vnids
end

---Read keys typed after the iteration's own, up to one that is a whole
---'<localleader>' key of a view (BINDINGS, by default skg.keymaps'
---'content_view_bindings'; in zippy (skg.zippy), with or without the
---'<localleader>'), and return its command name; or, after
---':', read a command's name, as Emacs's M-x there does. Refuses keys
---that begin no binding. Nil after Escape or an interrupt, at the keys
---or at the name, as C-g quits Emacs's command. PREFIX, TARGETS_WORD
---and COUNT make the prompt.
---@param prefix string
---@param targets_word string
---@param count integer
---@param bindings table[]|nil
---@return string|nil
function M.read_command_name (prefix, targets_word, count, bindings)
  bindings = bindings or require('skg.keymaps').content_view_bindings
  local leader = vim.api.nvim_replace_termcodes(
    vim.g.maplocalleader or '\\', true, false, true)
  local zippy_here = require('skg.zippy').on_in_buffer(
    vim.api.nvim_get_current_buf())
  vim.api.nvim_echo({ { string.format(
    '%s: the command to run at each of %d %s: ',
    prefix, count, M.number_agreeing(targets_word, count)) } }, false, {})
  local typed = ''
  while true do
    local read, char = pcall(vim.fn.getcharstr)
    if not read or char == '\27' or char == '\3' then return nil end
    if typed == '' and char == ':' then
      local names = vim.tbl_keys(require('skg.keymaps').commands)
      table.sort(names)
      return require('skg.picker').completing_read_with_cycle(
        string.format('%s: the command to run at each of %d %s: :Skg',
                      prefix, count, M.number_agreeing(targets_word, count)),
        names) end
    typed = typed .. char
    local begins_some = false
    for _, binding in ipairs(bindings) do
      local key = vim.keycode(binding[1])
      -- In zippy a key is typed without the leader too.
      for _, keys in ipairs(zippy_here and { leader .. key, key }
                                       or { leader .. key }) do
        if keys == typed then return binding[2] end
        if vim.startswith(keys, typed) then begins_some = true end
      end
    end
    if not begins_some then
      error(string.format('%s is undefined', vim.fn.keytrans(typed)), 0)
    end
  end
end

---The 'iterate' kind of command NAME, 'edit' or 'save'; refuses an
---unknown name, the iterations themselves, and a command without one.
---PREFIX names the iteration.
---@param name string
---@param prefix string
---@return string
function M.iterable_kind (name, prefix)
  local spec = require('skg.keymaps').commands[name]
  if not spec then error(string.format('%s is undefined', name), 0) end
  if name == 'IterateOverChildren' or name == 'IterateOverSiblings' then
    error(string.format('%s cannot run IterateOverChildren or'
                        .. ' IterateOverSiblings', prefix), 0) end
  if not spec.iterate then
    error(string.format(
      '%s does not run %s: it runs only a command that acts on the'
      .. ' headline at point alone (docs/COMMANDS.org, "C-c i c")',
      prefix, name), 0) end
  return spec.iterate
end

---The names of the commands an iteration runs, sorted: the completion
---of ':SkgIterateOverChildren' and ':SkgIterateOverSiblings'.
---@return string[]
function M.iterable_command_names ()
  local names = {}
  for name, spec in pairs(require('skg.keymaps').commands) do
    if spec.iterate then table.insert(names, name) end
  end
  table.sort(names)
  return names
end

---Run command NAME, of KIND, at the headline of each of TARGET_VNIDS
---in VIEW_BUF in turn, looked for again before each run; then return
---the cursor to the headline of ORIGIN_VNID, if it is still there. A
---target no longer found is skipped. A run that raises an error, or
---an interrupt, stops the iteration. Says what happened, naming the
---targets TARGETS_WORD.
---@param view_buf integer
---@param name string
---@param kind string
---@param target_vnids string[]
---@param targets_word string
---@param origin_vnid string|nil
function M.run_at_each (view_buf, name, kind, target_vnids, targets_word,
                        origin_vnid)
  local spec = require('skg.keymaps').commands[name]
  local command = require(spec.module)[spec.fn]
  local total, ran, gone, stopped = #target_vnids, 0, 0, nil
  local skips = {} -- { phrase, count }, in the order first met
  for _, vnid in ipairs(target_vnids) do
    local line = M.headline_line_of(view_buf, vnid)
    if not line then
      gone = gone + 1
    else
      vim.api.nvim_win_set_cursor(0, { line, 0 })
      metadata.headline_refusals_skip = true
      local succeeded, err = pcall(function ()
        command(spec.pass_buf and view_buf or nil)
        M.wait_for_the_run(kind, view_buf)
      end)
      metadata.headline_refusals_skip = false
      if succeeded then
        ran = ran + 1
      elseif type(err) == 'table' and err.skg_skip then
        M.count_skip(skips, err.skg_skip)
      else
        stopped = M.stop_message(name, err, targets_word,
                                 ran + gone + M.skipped(skips) + 1,
                                 total, ran, lock.stream_in_progress ~= nil)
        break end
    end
  end
  if vim.api.nvim_buf_is_valid(view_buf) then
    if vim.api.nvim_get_current_buf() ~= view_buf then
      vim.api.nvim_set_current_buf(view_buf) end
    local origin_line = origin_vnid
      and M.headline_line_of(view_buf, origin_vnid)
    if origin_line then
      vim.api.nvim_win_set_cursor(0, { origin_line, 0 }) end
  end
  if stopped then
    vim.notify(stopped, vim.log.levels.WARN)
  else
    vim.notify(M.ran_message(name, ran, total, targets_word, gone, skips))
  end
end

---Count one more target skipped with PHRASE in SKIPS.
---@param skips table[] { phrase, count } pairs
---@param phrase string
function M.count_skip (skips, phrase)
  for _, skip in ipairs(skips) do
    if skip[1] == phrase then
      skip[2] = skip[2] + 1
      return end
  end
  table.insert(skips, { phrase, 1 })
end

---How many targets SKIPS counts.
---@param skips table[]
---@return integer
function M.skipped (skips)
  local count = 0
  for _, skip in ipairs(skips) do count = count + skip[2] end
  return count
end

---What an iteration that ran to its end says: that NAME ran on RAN of
---TOTAL targets, named TARGETS_WORD, then how many were GONE when
---their turn came, and, for each { phrase, count } of SKIPS, how many
---it skipped. Mirrors skg-iterate--ran-message.
---@param name string
---@param ran integer
---@param total integer
---@param targets_word string
---@param gone integer
---@param skips table[]
---@return string
function M.ran_message (name, ran, total, targets_word, gone, skips)
  if gone == 0 and #skips == 0 then
    return string.format('Ran %s on %d %s', name, ran,
                         M.number_agreeing(targets_word, ran)) end
  local text = string.format('Ran %s on %d of %d %s',
                             name, ran, total, targets_word)
  if gone > 0 then
    text = text .. string.format(': %d %s gone when its turn came',
                                 gone, gone == 1 and 'was' or 'were') end
  if #skips > 0 then
    local parts = {}
    for _, skip in ipairs(skips) do
      table.insert(parts, string.format('%d %s', skip[2], skip[1])) end
    text = text .. '; skipped ' .. table.concat(parts, ', ') end
  return text
end

---What the user is told when the run of NAME at target POSITION of
---TOTAL, after RAN runs, raised ERR: an interrupt stops, anything else
---fails. An interrupt while the run's save is still IN_FLIGHT counts
---that run, and says so.
---@param name string
---@param err any
---@param targets_word string
---@param position integer
---@param total integer
---@param ran integer
---@param in_flight boolean|nil
---@return string
function M.stop_message (name, err, targets_word, position, total, ran,
                         in_flight)
  local text = require('skg.keymaps').refusal_line(err)
  local singular = M.singular(targets_word)
  if text:match('Keyboard interrupt') then
    return string.format('Stopped at %s %d of %d, after %s ran on %d%s',
                         singular, position, total, name,
                         in_flight and ran + 1 or ran,
                         in_flight and '; its save is still running' or '')
  end
  return string.format('%s failed at %s %d of %d, after it ran on %d: %s',
                       name, singular, position, total, ran, text)
end

---The line of the headline in BUF carrying viewnode ID VNID, or nil.
---@param buf integer
---@param vnid string
---@return integer|nil
function M.headline_line_of (buf, vnid)
  local pattern = '^%*+ %(skg .*%(vnid ' .. vim.pesc(vnid) .. '%)'
  for index, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
    if line:match(pattern) then return index end
  end
  return nil
end

---Wait until no request a run began is in flight, so the next run
---sees the buffer it left. After a run of KIND 'save', raise an error
---unless VIEW_BUF is still there and saved: its save was refused, or
---ended in a confirmation.
---@param kind string
---@param view_buf integer
function M.wait_for_the_run (kind, view_buf)
  if lock.stream_in_progress then
    local over, why = vim.wait(M.save_wait_timeout_ms, function ()
      return lock.stream_in_progress == nil end, 20)
    if not over then
      if why == -2 then error('Keyboard interrupt', 0) end
      error('Its save did not end in time', 0) end
  end
  if not vim.api.nvim_buf_is_valid(view_buf) then
    error('Its buffer is gone', 0) end
  if vim.api.nvim_get_current_buf() ~= view_buf then
    vim.api.nvim_set_current_buf(view_buf) end
  if kind == 'save' and vim.bo[view_buf].modified then
    error('Its save did not finish (it was refused, or awaits a'
          .. ' confirmation)', 0) end
end

---'child' for 'children', 'sibling' for 'siblings'.
---@param targets_word string
---@return string
function M.singular (targets_word)
  return targets_word == 'children' and 'child' or 'sibling'
end

---TARGETS_WORD, or its singular when COUNT is 1.
---@param targets_word string
---@param count integer
---@return string
function M.number_agreeing (targets_word, count)
  return count == 1 and M.singular(targets_word) or targets_word
end

return M
