-- Coverage for skg.herald_rules' fetch against the loopback fake
-- server: the order in which an answer installs its two tables, the
-- refusal of a table that is not a rule table, and a failed connect;
-- the fetch each new connection makes, which redraws open buffers when
-- it changes a table (as tests/elisp/test-heralds-minor-mode.el's
-- test-heralds-a-reply-that-changes-the-tables-redraws-open-buffers
-- does), and sends nothing while an earlier fetch awaits its reply.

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
    end, false) -- this spec answers the connect-time fetch itself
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

  it('a new connection fetches the table, and a reply that changes it'
     .. ' redraws the open buffers, once', function ()
    local asked, redraws = 0, 0
    local real_redraw = herald_rules.redraw_heralds_everywhere
    herald_rules.redraw_heralds_everywhere =
      function () redraws = redraws + 1 end
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('herald rules', 1, true) then
        asked = asked + 1
        respond(helpers.framed_fixture_herald_rules()) end
    end, false)
    require('skg.client').connect()
    herald_rules.request_herald_rules() -- the first awaits: sends nothing
    vim.wait(2000, function () return herald_rules.get_rules() ~= nil end, 10)
    assert.are.equal(1, asked)
    assert.are.equal(1, redraws)
    herald_rules.request_herald_rules() -- the same tables: no redraw
    vim.wait(2000, function () return asked == 2
      and state.response_handler_map['herald-rules'] == nil end, 10)
    assert.are.equal(2, asked)
    assert.are.equal(1, redraws)
    herald_rules.redraw_heralds_everywhere = real_redraw
  end)

  it('redrawing everywhere draws with the labels now installed', function ()
    helpers.install_fixture_herald_rules()
    local heralds = require('skg.heralds')
    local buf = helpers.buffer_with(
      '* (skg node (gnid x) (skgRepos (nodeRepo pub)) (view repoBoundary)) x')
    heralds.enable(buf)
    local function shown ()
      local texts = {}
      for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(
          buf, heralds.namespace, 0, -1, { details = true })) do
        for _, chunk in ipairs(mark[4].virt_text or {}) do
          table.insert(texts, chunk[1]) end
      end
      return table.concat(texts, ' ')
    end
    assert.is_truthy(shown():find('⌂:public', 1, true))
    herald_rules.set_skgrepo_labels({ pub = 'PUB' })
    herald_rules.redraw_heralds_everywhere()
    assert.is_truthy(shown():find('⌂:PUB', 1, true))
    assert.is_falsy(shown():find('⌂:public', 1, true))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)
end)
