-- PURPOSE: The command-line prompts that ask the user for a skgrepo
-- or a rung of the skgrepo restriction, with TAB completion and
-- S-left/S-right cycling: 'prompt_for_owned_repo' (a new node's home,
-- an import's target), 'prompt_for_repo_change' ('<localleader>ss'),
-- 'prompt_for_repo_set' ('<localleader>vl', export), and the
-- 'completing_read_with_cycle' they share; and ':SkgViewRepoList'
-- ('view_repo_list'). Reading the config is skg.config's; switching
-- the skgrepo restriction is skg.repo_sets'.
-- The Lua port of elisp/skg-picker.el
-- ('skg--completing-read-with-cycle' and friends). The elisp built
-- them on completing-read with S-left/S-right cycling in the
-- minibuffer; here they ride vim.fn.input with TAB completion plus
-- temporary command-line mappings that cycle via setcmdline. One
-- deviation: the C-? list-all-repos helper key inside the prompt is
-- dropped (few terminals deliver C-?); :SkgViewRepoList shows the
-- same list.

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

---Read a string with TAB completion over COLLECTION and
---S-left/S-right cycling through CYCLE_VALUES (replacing the whole
---prompt content, as the elisp cycler did).
---@param prompt string
---@param collection string[]
---@param opts table|nil {initial_input, cycle_values, require_match}
---@return string|nil nil when the user aborts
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
  local ok, answer = pcall(vim.fn.input, {
    prompt = prompt,
    default = opts.initial_input or '',
    completion = 'customlist,v:lua.__skg_picker_complete',
    cancelreturn = '\127' })
  if made_cycle_maps then
    pcall(vim.keymap.del, 'c', '<S-Left>')
    pcall(vim.keymap.del, 'c', '<S-Right>')
  end
  if not ok or answer == '\127' then return nil end
  if opts.require_match then
    local found = false
    for _, candidate in ipairs(collection) do
      if candidate == answer then found = true break end
    end
    if not found then
      vim.notify(string.format('Not a valid choice: %s', answer))
      return nil end
  end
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

---Choose a skgrepo to replace CURRENT_REPO: free-typed names are
---accepted, S-arrows cycle owned skgrepos, TAB completes all names.
---@param current_skgrepo string
---@return string|nil
function M.prompt_for_repo_change (current_skgrepo)
  local owned = config.owned_repos() or {}
  local names = config.repo_names() or {}
  return M.completing_read_with_cycle(
    'Repo (S-left/right cycle, TAB completes): ', names, {
      initial_input = current_skgrepo, cycle_values = owned })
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
      initial_input = rung_labels[#rung_labels] })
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
  local buf = messages.scratch_org_buffer('skg://repos',
                                          table.concat(lines, '\n'))
  local window = vim.fn.bufwinid(buf)
  if window == -1 then
    local current = vim.api.nvim_get_current_win()
    window = vim.api.nvim_open_win(buf, false, { split = 'below', win = current })
  end
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
end

return M
