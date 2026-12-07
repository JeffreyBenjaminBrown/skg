-- PURPOSE: Fetch the herald rule table, which says how the heralds
-- read, from the server, and the skgrepo label table it serves beside
-- it. The table lives only in Rust (server/heralds.rs); the client
-- caches it here for the session ('get_rules'), and the labels with
-- it ('get_skgrepo_labels'). Each new connection sends the request
-- (skg.client.connect), so a restarted or rebuilt server's table
-- replaces the cached one, and the heralds of open buffers are redrawn
-- when it differs ('redraw_heralds_everywhere'). 'init' (':SkgInit')
-- also clears the table and calls 'ensure_rules', so it waits for the
-- current server's table. skg.heralds calls
-- 'ensure_rules' to self-heal a missing table when heralds are turned
-- on; a rebuild of the session-lifetime stores re-fetches with
-- 'request_herald_rules'. Drawing the heralds is skg.heralds's. The
-- Lua port of elisp/skg-request-herald-rules.el (whose caches live
-- in elisp/heralds-minor-mode.el; here this module owns both, and
-- skg.reload keeps them across a reload).
--
-- There is deliberately no user-facing command here. A missing table
-- is recovered automatically (see ensure_rules), and a hard failure
-- surfaces an informative message at that point.

local client = require('skg.client')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local M = {}

---How many times ensure_rules re-requests the table. After this many
---empty replies it gives up, so a silent or wedged server cannot
---freeze the editor with fruitless retries.
M.max_attempts = 3

---Milliseconds ensure_rules waits for the reply to each attempt.
M.attempt_timeout_ms = 1000

---The cached rule table (a parsed sexp), nil until fetched.
M.rules = nil

---@return any|nil the cached rule table
function M.get_rules ()
  return M.rules
end

---Install RULES, a list whose head is the symbol 'skg', as the
---session's rule table, or with nil forget it. Errors on anything else.
---@param rules any
function M.install_rules (rules)
  if rules ~= nil
     and not (sexpr.is_list(rules) and rules[1] == sexpr.symbol('skg')) then
    error('install_rules: not a rule table: ' .. vim.inspect(rules), 0) end
  M.rules = rules
end

---The cached skgrepo label table, a map from a skgrepo's name to its
---label, which the server sends beside the rule table as
---'(skgrepoLabels ("REPO" "LABEL")...)'. A 'repoBoundary' renders as
---"⌂:LABEL", LABEL looked up by the node's nodeRepo, or the nodeRepo
---itself when the table lacks it. Empty until fetched.
M.skgrepo_labels = {}

---The skgrepos the user does not own, a set of names: those whose
---entry in the label table ends in 'foreign'. A home herald styles the
---label of each 'foreignSkgrepo', and so does a link annotation.
---@type table<string, boolean>
M.foreign_skgrepos = {}

---@return table<string, string> the cached skgrepo label table
function M.get_skgrepo_labels ()
  return M.skgrepo_labels
end

---Install LABELS, a map from skgrepo name to label, as the session's
---skgrepo label table.
---@param labels table<string, string>
function M.set_skgrepo_labels (labels)
  M.skgrepo_labels = labels
end

---Install LABELS_FORM, '(skgrepoLabels (REPO LABEL [foreign])...)', as
---the skgrepo label table and M.foreign_skgrepos. Called with the rule table by the
---connect-time fetch, and by tests. Errors on any other form.
---@param labels_form any
function M.install_skgrepo_labels (labels_form)
  if not (sexpr.is_list(labels_form)
          and labels_form[1] == sexpr.symbol('skgrepoLabels')) then
    error('install_skgrepo_labels: not a label table: '
          .. vim.inspect(labels_form), 0) end
  local labels, foreign = {}, {}
  for i = 2, #labels_form do
    local entry = labels_form[i]
    local name = sexpr.atom_text(entry[1])
    labels[name] = sexpr.atom_text(entry[2])
    if entry[3] == sexpr.symbol('foreign') then foreign[name] = true end end
  M.set_skgrepo_labels(labels)
  M.foreign_skgrepos = foreign
end

---Whether the skgrepo named NAME is one the user does not own. A
---skgrepo a nonempty label table lacks counts as foreign: the config
---names every owned one.
---@param name string
---@return boolean
function M.is_foreign (name)
  if M.foreign_skgrepos[name] then return true end
  return next(M.skgrepo_labels) ~= nil and M.skgrepo_labels[name] == nil
end

---The element of RESPONSE whose head is the symbol NAME, or nil.
---@param response any
---@param name string
---@return any|nil
local function response_form (response, name)
  if not sexpr.is_list(response) then return nil end
  for _, element in ipairs(response) do
    if sexpr.is_list(element) and element[1] == sexpr.symbol(name) then
      return element end
  end
  return nil
end

---Send a rule-table request and install the reply, the rule table
---and then the skgrepo label table, asynchronously. A malformed reply
---installs what precedes the fault and says why. When the tables
---differ from those cached, the heralds of every open buffer are
---redrawn with them ('redraw_heralds_everywhere'). This is the
---low-level fetch, sent on each new connection; callers that need the
---table should go through ensure_rules.
function M.request_herald_rules ()
  client.connect() -- First, so that a failed connect registers nothing.
  -- A request already waiting for its reply asks enough: that reply
  -- installs the table. A second would replace the first's one-shot
  -- handler, leaving one reply with none. (A new connection sends one
  -- itself; a lost connection clears every handler.)
  if state.response_handler_map['herald-rules'] then return end
  state.register_response_handler('herald-rules',
    function (_payload, response)
      local ok, err = pcall(function ()
        local content =
          require('skg.payload').field(response, 'content')
        local before = { M.rules, M.skgrepo_labels, M.foreign_skgrepos }
        M.install_rules(sexpr.read(content))
        M.install_skgrepo_labels(response_form(response, 'skgrepoLabels'))
        if not vim.deep_equal(before, { M.rules, M.skgrepo_labels,
                                        M.foreign_skgrepos }) then
          M.redraw_heralds_everywhere() end
      end)
      if not ok then
        vim.notify('Heralds: could not parse the rule table from the'
                   .. ' server: '
                   .. require('skg.keymaps').refusal_line(err)) end
    end, true)
  -- PITFALL: no lp_reset here, unlike most request functions. This
  -- request is sent immediately after connection_verify during init;
  -- resetting the LP machine could drop a partially received
  -- verify-connection response.
  client.send_request_line('((request . "herald rules"))\n')
end

---Redraw the heralds of every loaded buffer that shows them, with the
---rule and label tables now installed.
function M.redraw_heralds_everywhere ()
  local heralds = require('skg.heralds')
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_loaded(buf) and heralds.enabled_p(buf) then
      heralds.apply_to_buffer(buf) end
  end
end

---Return the herald rule table, fetching it from the server if
---absent: up to max_attempts requests, each waited on for
---attempt_timeout_ms. Returns whatever is installed at the end (nil
---if every attempt came back empty). A connection failure propagates
---on the first attempt rather than being retried.
---@return any|nil
function M.ensure_rules ()
  if M.rules then return M.rules end
  local attempt = 0
  while M.rules == nil and attempt < M.max_attempts do
    attempt = attempt + 1
    M.request_herald_rules()
    vim.wait(M.attempt_timeout_ms,
             function () return M.rules ~= nil or state.tcp == nil end,
             50)
  end
  return M.rules
end

return M
