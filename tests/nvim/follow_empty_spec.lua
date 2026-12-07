-- The empty follower. Mirrors tests/elisp/test-skg-follow-empty.el.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local client = require('skg.client')
local follow_empty = require('skg.follow_empty')
local keymaps = require('skg.keymaps')
local length_prefix = require('skg.length_prefix')
local picker = require('skg.picker')
local rerender = require('skg.rerender_all_views')
local single_root = require('skg.single_root_content_view')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

---A clean view of a shelf of yours holding someone's note N, under a
---followed-and-followers folder of nothing, current, the cursor in N's body.
local function shelf_view ()
  local buf = buffer.open_org_buffer_from_text(
    '* (skg node (gnid p) (skgRepos (nodeRepo mine))) my shelf\n'
    .. '** (skg followsFolder)\n'
    .. '*** (skg node (gnid n) (skgRepos (nodeRepo theirs))) their note\n'
    .. 'Its body.',
    'skg://shelf', 'shelf')
  vim.api.nvim_win_set_cursor(0, { 4, 0 })
  return buf
end

describe('skg.follow_empty', function ()
  local sent, shown
  local real_send, real_notify, real_read, real_open

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    helpers.reset_client_state()
    sent, shown = {}, {}
    real_send, real_notify, real_read, real_open =
      client.send_string, vim.notify, picker.completing_read_with_cycle,
      single_root.request_single_root_content_view_from_id
    client.send_string = function (text) table.insert(sent, text) end
    vim.notify = function (message) table.insert(shown, message) end
    rerender.after_empty_stream = nil
  end)

  after_each(function ()
    client.send_string, vim.notify, picker.completing_read_with_cycle,
      single_root.request_single_root_content_view_from_id =
      real_send, real_notify, real_read, real_open
    rerender.after_empty_stream = nil
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
  end)

  it('refuses a buffer with unsaved edits, sending nothing', function ()
    local buf = shelf_view()
    vim.bo[buf].modified = true
    local ok, err = pcall(follow_empty.follow_empty)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('unsaved edits', 1, true))
    assert.are.same({}, sent)
  end)

  it('sends the node of the headline above the cursor, and the node'
     .. ' above that, past the folder', function ()
    shelf_view()
    follow_empty.follow_empty()
    assert.are.equal(
      '((request . "follow-empty") (id . "n") (context . "p")'
      .. ' (exclude-view-ids))\n', sent[1])
    assert.is_truthy(state.response_handler_map['follow-empty'])
  end)

  it('asks for a skgrepo after the empty stream, as the follower'
     .. ' confirmation does, and sends again with it', function ()
    follow_empty.handler('n', 'their note', 'p', sexpr.read(
      '((response-type follow-empty) (refusal "Choose the skgrepo.")'
      .. ' (choose-skgrepo (mine mine-private)) (suggested-skgrepo mine-private))'))
    assert.are.same({}, sent)
    picker.completing_read_with_cycle = function (prompt, choices, opts)
      assert.are.equal('Repo for the clone "their note" (default mine-private): ',
                       prompt)
      assert.are.same({ 'mine', 'mine-private' }, choices)
      -- The input starts empty, as in Emacs, where Enter takes the
      -- default.
      assert.is_nil(opts.initial_input)
      return 'mine' end
    rerender.after_empty_stream()
    assert.is_truthy(sent[1]:find(
      '(id . "n") (into . "mine") (context . "p")', 1, true))
    require('skg.lock').end_stream()
    picker.completing_read_with_cycle = function (_prompt, _choices, opts)
      -- The picker answers an empty input with the default, and asks
      -- again after a wrong one.
      assert.is_true(opts.require_match)
      return opts.default end
    rerender.after_empty_stream()
    assert.is_truthy(sent[2]:find('(into . "mine-private")', 1, true))
  end)

  it('shows what it wrote, then opens the follower after the stream', function ()
    local opened = nil
    single_root.request_single_root_content_view_from_id =
      function (id) opened = id end
    follow_empty.handler('n', 'their note', nil, sexpr.read(
      '((response-type follow-empty) (preview false)'
      .. ' (lines ("Makes an empty follower." "Records it.")) (follow-id f1))'))
    assert.are.equal('Makes an empty follower.\nRecords it.', shown[1])
    rerender.after_empty_stream()
    assert.are.equal('f1', opened)
  end)

  it('shows a refusal without choices, and asks nothing', function ()
    follow_empty.handler('x', 'x', nil, sexpr.read(
      '((response-type follow-empty) (refusal "No note has the ID x."))'))
    assert.are.equal('skg follow-empty: No note has the ID x.', shown[1])
    assert.is_nil(rerender.after_empty_stream)
  end)

  it('dispatches the answer and the stream, unlocking the view', function ()
    local buf = shelf_view()
    local opened = nil
    single_root.request_single_root_content_view_from_id =
      function (id) opened = id end
    follow_empty.send('n', 'their note', 'p', 'mine')
    length_prefix.dispatch_by_type(
      '((response-type follow-empty) (preview false) (lines ("Made it."))'
      .. ' (follow-id f1))')
    length_prefix.dispatch_by_type(
      '((response-type rerender-lock) (lock-views (shelf)))')
    length_prefix.dispatch_by_type(
      '((response-type rerender-view) (view-id shelf)'
      .. ' (content "* (skg node (gnid p)) my shelf"))')
    length_prefix.dispatch_by_type(
      '((response-type rerender-done) (errors ()) (warnings ()))')
    assert.are.equal('Made it.', shown[1])
    assert.is_true(vim.bo[buf].modifiable)
    vim.wait(100, function () return opened ~= nil end)
    assert.are.equal('f1', opened)
  end)

  it('is on <localleader>mf, the twin of C-c m f', function ()
    local found = false
    for _, binding in ipairs(keymaps.content_view_bindings) do
      if binding[1] == 'mf' and binding[2] == 'FollowEmpty' then found = true end end
    assert.is_true(found)
    assert.are.equal('follow_empty', keymaps.commands.FollowEmpty.fn)
  end)
end)
