local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local flag = require('skg.flag_state')
local compare = require('skg.sexpr.compare')
local config = require('skg.config')
local metadata = require('skg.metadata')
local picker = require('skg.picker')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')
local client = require('skg.client')

local buffer_with = helpers.buffer_with

local function has_request (line, value)
  local meta = metadata.metadata_sexp_at_line_or_nil(line)
  return compare.subtree_p(meta, sexpr.read(string.format(
    '(skg node (editRequest (flag noSearchMatching %s)))', value)))
end

describe('skg.flag_state staging', function ()
  local real_owned_skgrepos = config.owned_repos
  local real_notify = vim.notify
  local real_send_string = client.send_string
  local real_picker = picker.completing_read_with_cycle

  before_each(function ()
    config.owned_repos = function () return { 'main' } end
    vim.notify = function () end
  end)

  after_each(function ()
    config.owned_repos = real_owned_skgrepos
    vim.notify = real_notify
    client.send_string = real_send_string
    picker.completing_read_with_cycle = real_picker
    state.response_handler_map['flag-state'] = nil
    state.lp_pending_count = 0
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('stamps the exact set and clear request shapes', function ()
    buffer_with({ '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
    flag._apply(1, true, false)
    assert.is_true(has_request(1, 'true'))

    buffer_with({ '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
    flag._apply(1, false, false)
    assert.is_true(has_request(1, 'false'))
  end)

  it('recurses only through true content and skips ineligible PIDs', function ()
    buffer_with({
      '* (skg node (gnid root) (skgRepos (nodeRepo main))) root',
      '** (skg node (gnid child) (skgRepos (nodeRepo main))) child',
      '** (skg node (gnid child) (skgRepos (nodeRepo main))) duplicate child',
      '** (skg node (gnid protected) (skgRepos (nodeRepo main)) writeProtected) protected',
      '** (skg node (gnid foreign) (skgRepos (nodeRepo elsewhere))) foreign',
      '** (skg node (gnid conflict) (skgRepos (nodeRepo main)) (editRequest delete)) conflict',
      '** (skg node (gnid link) (skgRepos (nodeRepo main)) noClaim) link',
      '*** (skg node (gnid under-link) (skgRepos (nodeRepo main))) under link',
      '** (skg aliasFolder) aliases',
      '*** (skg node (gnid under-folder) (skgRepos (nodeRepo main))) under folder',
      '* (skg node (gnid sibling) (skgRepos (nodeRepo main))) sibling' })

    flag._apply(1, true, true)

    assert.is_true(has_request(1, 'true'))
    assert.is_true(has_request(2, 'true'))
    assert.is_false(has_request(3, 'true'))
    for _, line in ipairs({ 4, 5, 6, 7, 8, 9, 10, 11 }) do
      assert.is_false(has_request(line, 'true'), 'line ' .. line)
    end
  end)

  it('lets a headline holding only a processed request take the flag'
     .. ' request', function ()
    -- Mirrors test-skg-flag-a-processed-request-takes-the-flag-request:
    -- such a headline holds no edit request
    -- (metadata.node_edit_request_p), so the command asks the server,
    -- and a recursive staging stamps it, keeping the processed request
    -- after the flag request.
    local sent
    client.send_string = function (text) sent = text end
    buffer_with({
      '* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (processed node))) root',
      '** (skg node (gnid child) (skgRepos (nodeRepo main)) (editRequest (unprocessed rel)) (diff (rel added))) child' })
    flag.request_flag_search_matching()
    assert.is_truthy(sent:find('(request . "flag state")', 1, true))
    flag._apply(1, true, true)
    assert.are.same({
      '* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (flag noSearchMatching true) (processed node))) root',
      '** (skg node (gnid child) (skgRepos (nodeRepo main)) (editRequest (flag noSearchMatching true) (unprocessed rel)) (diff (rel added))) child' },
      vim.api.nvim_buf_get_lines(0, 0, -1, false))
  end)

  it('uses server state, follows its extmark, and only stages', function ()
    local sent, initial
    client.send_string = function (text) sent = text end
    picker.completing_read_with_cycle = function (_prompt, _choices, opts)
      initial = opts.initial_input
      return 'no search matching'
    end
    local buf = buffer_with({
      '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
    flag._request(false)
    assert.is_truthy(sent:find('(request . "flag state")', 1, true))
    vim.api.nvim_buf_set_lines(buf, 0, 0, false, { 'preamble' })
    local handler = state.response_handler_map['flag-state'].handler
    handler('', sexpr.read(
      '((response-type flag-state) (id "root")'
      .. ' (flag "noSearchMatching") (value "false")'
      .. ' (repo "main") (owned "true"))'))
    assert.are.equal('search matching', initial)
    assert.is_true(has_request(2, 'true'))
  end)

  -- Mirrors test-skg-flag-state-response-seeds-prompt-and-never-saves.
  it('seeds the prompt from the value the server answered, and never'
     .. ' saves', function ()
    local save = require('skg.save')
    local real_save = save.request_save_buffer
    local save_count = 0
    save.request_save_buffer = function () save_count = save_count + 1 end
    client.send_string = function () end
    for _, case in ipairs({
        { 'false', 'search matching', 'no search matching', 'true' },
        { 'true', 'no search matching', 'search matching', 'false' } }) do
      local initial
      picker.completing_read_with_cycle = function (_prompt, _choices, opts)
        initial = opts.initial_input
        return case[3]
      end
      buffer_with({ '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
      flag._request(false)
      state.response_handler_map['flag-state'].handler('', sexpr.read(
        '((response-type flag-state) (id "root") (flag "noSearchMatching")'
        .. ' (value "' .. case[1] .. '") (repo "main") (owned "true"))'))
      assert.are.equal(case[2], initial)
      assert.is_true(has_request(1, case[4]))
    end
    save.request_save_buffer = real_save
    assert.are.equal(0, save_count)
  end)

  -- Mirrors test-skg-flag-state-response-refuses-a-vanished-buffer.
  it('refuses when its buffer or its headline vanished before the answer',
     function ()
    client.send_string = function () end
    local prompted = false
    picker.completing_read_with_cycle = function ()
      prompted = true
      return 'no search matching'
    end
    local answer = sexpr.read('((id "root") (value "false") (owned "true"))')
    local buf = buffer_with({
      '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
    flag._request(false)
    local handler = state.response_handler_map['flag-state'].handler
    vim.api.nvim_set_current_buf(vim.api.nvim_create_buf(true, false))
    vim.api.nvim_buf_delete(buf, { force = true })
    local ok, err = pcall(flag.request_flag_search_matching_from_state,
                          buf, 1, 'root', false, answer)
    assert.is_false(ok)
    assert.are.equal('skg: buffer vanished before the search-matching prompt',
                     err)
    -- The handler the request registered shows the same refusal.
    local shown = {}
    vim.notify = function (message) table.insert(shown, message) end
    handler('', answer)
    assert.are.same({ 'skg: buffer vanished before the search-matching'
                      .. ' prompt' }, shown)
    -- The headline's extmark gone, as Emacs's marker pointing nowhere.
    buf = buffer_with({
      '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
    flag._request(false)
    handler = state.response_handler_map['flag-state'].handler
    vim.api.nvim_buf_clear_namespace(
      buf, vim.api.nvim_create_namespace('skg-flag-request'), 0, -1)
    shown = {}
    handler('', answer)
    assert.are.same({ 'skg: headline vanished before the search-matching'
                      .. ' prompt' }, shown)
    assert.is_false(prompted)
    assert.is_false(has_request(1, 'true'))
  end)

  -- Mirrors test-skg-flag-root-refusals-and-key-bindings.
  it('refuses a root without a gnid, write-protected or holding an edit'
     .. ' request, and binds sx but not lb', function ()
    local sent = nil
    client.send_string = function (text) sent = text end
    for _, case in ipairs({
        { '* (skg node (skgRepos (nodeRepo main))) root',
          'Save the node first; it has no graph ID' },
        { '* (skg node (gnid root) (skgRepos (nodeRepo main)) writeProtected) root',
          'Cannot set search matching on a write-protected node' },
        { '* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest delete)) root',
          'This node already has an editRequest' } }) do
      buffer_with({ case[1] })
      local ok, err = pcall(flag._request, false)
      assert.is_false(ok)
      assert.are.equal(case[2], require('skg.keymaps').refusal_line(err))
    end
    assert.is_nil(sent)
    local bound = {}
    for _, binding in ipairs(require('skg.keymaps').content_view_bindings) do
      bound[binding[1]] = binding[2]
    end
    assert.are.equal('ShowFolderOfFlags', bound['lp'])
    assert.is_nil(bound['lb'])
    assert.are.equal('RequestFlagSearchMatching', bound['sx'])
  end)

  it('refuses off a headline', function ()
    -- Mirrors test-skg-flag-refuses-off-a-headline.
    local sent = nil
    client.send_string = function (text) sent = text end
    buffer_with({ '* (skg node (gnid root) (skgRepos (nodeRepo main))) root',
                  'body' }, 2)
    local ok, err = pcall(flag._request, false)
    assert.is_false(ok)
    assert.are.equal('Not on a headline',
                     require('skg.keymaps').refusal_line(err))
    assert.is_nil(sent)
  end)

  it("keeps to its headline when that headline's line is rewritten meanwhile",
     function ()
    client.send_string = function () end
    picker.completing_read_with_cycle = function () return 'no search matching' end
    local buf = buffer_with({
      '* (skg node (gnid root) (skgRepos (nodeRepo main))) root',
      '** (skg node (gnid next) (skgRepos (nodeRepo main))) next' })
    flag._request(false)
    vim.api.nvim_buf_set_lines(buf, 0, 1, false,
      { '* (skg node (gnid root) (skgRepos (nodeRepo main))) root, retitled' })
    state.response_handler_map['flag-state'].handler('', sexpr.read(
      '((response-type flag-state) (id "root") (flag "noSearchMatching")'
      .. ' (value "false") (repo "main") (owned "true"))'))
    assert.is_true(has_request(1, 'true'))
    assert.is_false(has_request(2, 'true'))
  end)

  it("shows a refusal after the server's answer as a refusal", function ()
    -- Emacs signals these as 'user-error's from its timer.
    client.send_string = function () end
    local shown = {}
    vim.notify = function (message, level)
      table.insert(shown, { message, level }) end
    buffer_with({ '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
    flag._request(false)
    state.response_handler_map['flag-state'].handler('', sexpr.read(
      '((response-type flag-state) (id "root") (flag "noSearchMatching")'
      .. ' (value "false") (repo "other") (owned "false"))'))
    assert.are.same({ { 'Cannot set search matching on a foreign node',
                        vim.log.levels.ERROR } }, shown)
  end)

  it('says when it replaced a pending relRepo request', function ()
    -- Mirrors test-skg-flag-says-it-replaced-a-pending-relRepo-request:
    -- once for the one headline, counted for the recursive form, and
    -- the plain message where there was none.
    local shown
    vim.notify = function (message) shown = message end
    buffer_with({
      '* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (relRepo priv))) root' })
    flag._apply(1, true, false)
    assert.are.equal('Search matching staged for 1 node; replaced a'
                     .. ' pending relRepo request. Save to apply.', shown)
    assert.are.same({
      '* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (flag noSearchMatching true))) root' },
      vim.api.nvim_buf_get_lines(0, 0, -1, false))
    for _, case in ipairs({
        { '** (skg node (gnid b) (skgRepos (nodeRepo main)) (editRequest (relRepo priv))) b',
          'Search matching staged for 3 nodes; replaced 2 pending relRepo'
          .. ' requests; skipped: none. Save to apply.' },
        { '** (skg node (gnid b) (skgRepos (nodeRepo main))) b',
          'Search matching staged for 3 nodes; replaced a pending relRepo'
          .. ' request; skipped: none. Save to apply.' } }) do
      buffer_with({
        '* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (relRepo priv))) root',
        case[1],
        '** (skg node (gnid c) (skgRepos (nodeRepo main))) c' })
      flag._apply(1, true, true)
      assert.are.equal(case[2], shown)
    end
    buffer_with({ '* (skg node (gnid root) (skgRepos (nodeRepo main))) root' })
    flag._apply(1, true, true)
    assert.are.equal(
      'Search matching staged for 1 node; skipped: none. Save to apply.',
      shown)
  end)
end)
