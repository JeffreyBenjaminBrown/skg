-- PURPOSE: The command-line prompts that ask the user for a skgrepo
-- or a rung of the skgrepo restriction, with TAB completion and
-- S-left/S-right cycling: 'prompt_for_owned_repo' (a new node's home,
-- an import's target), 'prompt_for_repo_change' ('<localleader>ss'),
-- 'prompt_for_repo_set' ('<localleader>vl', export), and the
-- 'completing_read_with_cycle' they share; and ':SkgViewRepoList'
-- ('view_repo_list'). Here too are the prompts every module asks
-- with, each Emacs's twin, Esc playing C-g: 'read_string'
-- ('read-string'), 'yes_or_no' ('yes-or-no-p') and 'y_or_n'
-- ('y-or-n-p'). Reading the config is skg.config's; switching
-- the skgrepo restriction is skg.repo_sets'.
-- The Lua port of elisp/skg-picker.el
-- ('skg--completing-read-with-cycle' and friends). The elisp built
-- them on completing-read with S-left/S-right cycling in the
-- minibuffer; here they ride vim.fn.input with TAB completion plus
-- temporary command-line mappings that cycle via setcmdline. One
-- deviation: the skgrepo-change prompt's key that lists every skgrepo
-- is '<C-x>?' ('repo_list_key'), where Emacs's is C-?, which few
-- terminals deliver.

local config = require('skg.config')
local messages = require('skg.messages')

local M = {}

---The collection the temporary completion function completes over.
---@type string[]
M.current_completion_collection = {}

---Completion hook for vim.fn.input; must be reachable from vimscript.
---@param arg_lead string
---@return string[]
function _G.__skg_picker_complete (arg_lead)
  local matches = {}
  for _, candidate in ipairs(M.current_completion_collection) do
    if candidate:sub(1, #arg_lead) == arg_lead then
      table.insert(matches, candidate) end
  end
  return matches
end

---What 'vim.fn.input' returns, in the prompts here, when the user
---presses Esc; no typed answer can equal it.
M.cancelled_input = '\127'

---Read a string after PROMPT, as Emacs's 'read-string' does: nil when
---the user cancels it with Esc (Emacs's C-g, which quits the command),
---DEFAULT_VALUE (when given) for an empty answer, else the answer.
---@param prompt string
---@param default_value string|nil
---@return string|nil
function M.read_string (prompt, default_value)
  local ok, answer = pcall(vim.fn.input, {
    prompt = prompt, cancelreturn = M.cancelled_input })
  if not ok or answer == M.cancelled_input then return nil end
  if answer == '' and default_value then return default_value end
  return answer
end

---Ask PROMPT, a question, until the answer is "yes" or "no", as
---Emacs's 'yes-or-no-p' does: true for yes, false for no, nil when
---the user cancels with Esc (Emacs's C-g, which quits the command).
---@param prompt string
---@return boolean|nil
function M.yes_or_no (prompt)
  if not prompt:match(' $') then prompt = prompt .. ' ' end
  local asked = prompt .. '(yes or no) '
  while true do
    local answer = M.read_string(asked)
    if answer == nil then return nil end
    answer = vim.trim(answer):lower()
    if answer == 'yes' then return true end
    if answer == 'no' then return false end
    asked = 'Please answer yes or no.  ' .. prompt .. '(yes or no) '
  end
end

---Ask PROMPT, a question, for one key, as Emacs's 'y-or-n-p' does: y,
---Y or Space answer yes (true); n, N or Backspace no (false); Esc or
---C-c cancels (nil, as C-g quits in Emacs); any other key asks again.
---@param prompt string
---@return boolean|nil
function M.y_or_n (prompt)
  if not prompt:match(' $') then prompt = prompt .. ' ' end
  local asked = prompt .. '(y or n) '
  while true do
    vim.api.nvim_echo({ { asked, 'Question' } }, false, {})
    local ok, key = pcall(vim.fn.getcharstr)
    vim.api.nvim_echo({ { '' } }, false, {})
    if not ok or key == '\27' or key == '\3' then return nil end
    if key == 'y' or key == 'Y' or key == ' ' then return true end
    if key == 'n' or key == 'N' or key == '\127' or key == '\8'
       or key == vim.keycode('<BS>') then
      return false end
    asked = 'Please answer y or n.  ' .. prompt .. '(y or n) '
  end
end

---The one candidate of COLLECTION that ANSWER is, or else the one it
---begins, as Emacs's completion completes it on RET; nil when there
---is none, or several begin with it.
---@param answer string
---@param collection string[]
---@return string|nil
function M.completed_match (answer, collection)
  local begun = {}
  for _, candidate in ipairs(collection) do
    if candidate == answer then return candidate end
    if candidate:sub(1, #answer) == answer then
      table.insert(begun, candidate) end
  end
  if #begun == 1 then return begun[1] end
  return nil
end

---Read a string with TAB completion over COLLECTION and S-left/S-right
---cycling through OPTS.cycle_values (replacing the whole prompt
---content), as Emacs's 'skg--completing-read-with-cycle' does over
---'completing-read'. OPTS.initial_input fills the input at the start;
---OPTS.default, which does not, is the answer when the input is left
---empty. Cycling starts from the input's place among the cycle values,
---else OPTS.initial_input's, else the first. With OPTS.require_match an
---answer that is no candidate, nor begins exactly one, is refused with
---"[No match]" and asked again, the answer kept in the input; an empty
---one is taken, as Emacs takes it. With OPTS.repo_list_key, M.repo_list_key
---shows every skgrepo (M.view_repo_list) while the prompt waits.
---@param prompt string
---@param collection string[]
---@param opts table|nil {initial_input, default, cycle_values, require_match, repo_list_key}
---@return string|nil nil when the user cancels with Esc
function M.completing_read_with_cycle (prompt, collection, opts)
  opts = opts or {}
  M.current_completion_collection = collection
  local cycle_values = opts.cycle_values or {}
  local made_cycle_maps = false
  if #cycle_values > 0 then
    made_cycle_maps = true
    local function cycle (direction)
      local current = vim.fn.getcmdline()
      local index = nil
      for i, value in ipairs(cycle_values) do
        if value == current then index = i break end
      end
      if not index and opts.initial_input then
        for i, value in ipairs(cycle_values) do
          if value == opts.initial_input then index = i break end
        end
      end
      index = ((index or 1) - 1 + direction) % #cycle_values + 1
      vim.fn.setcmdline(cycle_values[index])
      return ''
    end
    vim.keymap.set('c', '<S-Left>', function () return cycle(-1) end,
                   { expr = true })
    vim.keymap.set('c', '<S-Right>', function () return cycle(1) end,
                   { expr = true })
  end
  if opts.repo_list_key then
    vim.keymap.set('c', M.repo_list_key, function ()
      require('skg.keymaps').call_showing_refusal(M.view_repo_list)
      vim.cmd.redraw()
    end)
  end
  local asked, filled = prompt, opts.initial_input or ''
  local answer = nil
  while true do
    local ok, typed = pcall(vim.fn.input, {
      prompt = asked,
      default = filled,
      completion = 'customlist,v:lua.__skg_picker_complete',
      cancelreturn = M.cancelled_input })
    if not ok or typed == M.cancelled_input then break end
    if typed == '' and opts.default then answer = opts.default break end
    if not opts.require_match or typed == '' then answer = typed break end
    answer = M.completed_match(typed, collection)
    if answer then break end
    asked, filled = prompt .. '[No match] ', typed
  end
  if made_cycle_maps then
    pcall(vim.keymap.del, 'c', '<S-Left>')
    pcall(vim.keymap.del, 'c', '<S-Right>')
  end
  if opts.repo_list_key then pcall(vim.keymap.del, 'c', M.repo_list_key) end
  return answer
end

---Choose an owned skgrepo, cycling with S-arrows; no prompt when only
---one skgrepo is owned. Nil when none are configured or user aborts.
---@param prompt string|nil defaults to 'Repo: '
---@return string|nil
function M.prompt_for_owned_repo (prompt)
  local owned = config.owned_repos()
  if not owned or #owned == 0 then
    vim.notify('No owned skg repos found')
    return nil end
  if #owned == 1 then return owned[1] end
  return M.completing_read_with_cycle(prompt or 'Repo: ', owned, {
    require_match = true, cycle_values = owned })
end

---The key that shows every skgrepo in the skgrepo-change prompt, in
---Emacs's C-?'s place: few terminals deliver C-?, which many send for
---Backspace.
M.repo_list_key = '<C-x>?'

---Choose a skgrepo to replace CURRENT_REPO: free-typed names are
---accepted, S-arrows cycle owned skgrepos, TAB completes all names,
---and M.repo_list_key shows every skgrepo with its path.
---@param current_skgrepo string
---@return string|nil
function M.prompt_for_repo_change (current_skgrepo)
  local owned = config.owned_repos() or {}
  local names = config.repo_names() or {}
  return M.completing_read_with_cycle(
    'Repo (S-left/right cycle; press ' .. M.repo_list_key
      .. ' for a list of repos): ', names, {
      initial_input = current_skgrepo, cycle_values = owned,
      repo_list_key = true })
end

---The skgrepo restriction picker's foreign-repos choices, by label.
---Each is a table, so that no repo name can be mistaken for one.
M.foreign_repos_choices = {
  { label = 'foreign: shown',  foreign_repos = 'shown' },
  { label = 'foreign: hidden', foreign_repos = 'hidden' } }

---Choose the skgrepo restriction's rung, the most private owned repo
---to show, with completion and cycling. Each choice is shown by its
---name, the most private one with ' (no restriction)' appended, the
---default. With OPTS.offer_foreign_repos, when the config has a
---foreign repo, the choices also include 'foreign: shown' and
---'foreign: hidden', which return their entry of
---'foreign_repos_choices' instead of a name: foreign repos are shown
---or hidden apart from the rung.
---@param opts table|nil
---@return string|table|nil the chosen repo's name, or a foreign choice
function M.prompt_for_repo_set (opts)
  opts = opts or {}
  local names = config.repo_set_names()
  if not names or #names == 0 then
    vim.notify('No owned skg repos found')
    return nil end
  local rung_labels = vim.tbl_map(config.skgrepo_restriction_label, names)
  local foreign_choices =
    (opts.offer_foreign_repos and #(config.foreign_repos() or {}) > 0)
    and M.foreign_repos_choices or {}
  local labels = vim.list_extend(vim.list_extend({}, rung_labels),
    vim.tbl_map(function (choice) return choice.label end, foreign_choices))
  local label = M.completing_read_with_cycle(
    #foreign_choices > 0
      and 'Most private repo to show, or foreign: shown/hidden (S-left/right cycle): '
      or 'Most private repo to show (S-left/right cycle): ',
    labels, {
      require_match = true, cycle_values = labels,
      default = rung_labels[#rung_labels] })
  if not label then return nil end
  for _, choice in ipairs(foreign_choices) do
    if choice.label == label then return choice end
  end
  for i, candidate in ipairs(rung_labels) do
    if candidate == label then return names[i] end
  end
end

---Display an org buffer listing configured skgrepos and their paths,
---in another window, the current one staying selected, as Emacs's
---'display-buffer' shows it. Refuses when none is configured.
function M.view_repo_list ()
  local repo_paths = config.repo_paths()
  if not repo_paths or #repo_paths == 0 then
    error('No skg repos found', 0) end
  local lines = {}
  for _, entry in ipairs(repo_paths) do
    table.insert(lines,
      string.format('* %s\n%s', entry.name, entry.path))
  end
  local buf = messages.scratch_org_buffer('skg://skg-repos',
                                          table.concat(lines, '\n'))
  local window = vim.fn.bufwinid(buf)
  if window == -1 then
    local current = vim.api.nvim_get_current_win()
    window = vim.api.nvim_open_win(buf, false, { split = 'below', win = current })
  end
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
end

return M
