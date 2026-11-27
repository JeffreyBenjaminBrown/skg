-- Coverage for skg.herald_rules' fetch against the loopback fake
-- server: the order in which an answer installs its two tables, the
-- refusal of a table that is not a rule table, and a failed connect.
-- elisp/skg-request-herald-rules.el and 'heralds-install-rules' in
-- elisp/heralds-minor-mode.el have no test of these.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local herald_rules = require('skg.herald_rules')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

describe('skg.herald_rules', function ()
  local server, notified, real_notify

  before_each(function ()
    notified = {}
    real_notify = vim.notify
    vim.notify = function (message) table.insert(notified, message) end
    herald_rules.install_rules(nil)
    herald_rules.set_skgrepo_labels({})
  end)

  after_each(function ()
    vim.notify = real_notify
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.install_fixture_herald_rules()
  end)

  ---Serve the herald rules as ANSWER, a whole response.
  ---@param answer string
  local function serve (answer)
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('herald rules', 1, true) then
        respond(helpers.framed(answer)) end
    end)
  end

  it('installs the rules of an answer that carries no labels',
     function ()
    -- As Emacs does: the rules first, then the labels, whose absence
    -- it then reports.
    serve('((response-type herald-rules) (content "(skg (a))"))')
    herald_rules.request_herald_rules()
    vim.wait(2000, function () return #notified > 0 end, 10)
    assert.are.equal('(skg (a))',
                     sexpr.to_string(herald_rules.get_rules()))
    assert.are.equal('Heralds: could not parse the rule table from the'
                     .. ' server: install_skgrepo_labels: not a label'
                     .. ' table: nil', notified[1])
  end)

  it('refuses a table whose head is not skg', function ()
    local ok, err = pcall(herald_rules.install_rules,
                          sexpr.read('(rules (a))'))
    assert.is_false(ok)
    assert.is_truthy(err:find('^install_rules: not a rule table: '))
    assert.is_nil(herald_rules.get_rules())
  end)

  it('registers no handler when the connect fails', function ()
    require('skg.client').port = 1 -- nothing listens on 1
    assert.is_false(pcall(herald_rules.request_herald_rules))
    assert.are.same({}, state.response_handler_map)
    assert.are.equal(0, state.lp_pending_count)
  end)
end)
