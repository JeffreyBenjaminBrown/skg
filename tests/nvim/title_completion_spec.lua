-- Coverage for skg.title_completion, the fast search and mention
-- (<localleader>ff, <localleader>ee), against the loopback fake server.
-- Mirrors tests/elisp/test-skg-title-completion.el.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local id_search = require('skg.id_search')
local keymaps = require('skg.keymaps')
local picker = require('skg.picker')
local tc = require('skg.title_completion')
local text_search = require('skg.text_search')

---Answer each request with the next of ANSWERS (payloads); record the
---requests in REQUESTS, oldest first.
local function serve (answers, requests)
  return helpers.connect_to_fake_server(function (line, respond)
    table.insert(requests, line)
    local answer = table.remove(answers, 1)
    if answer then respond(helpers.framed(answer)) end
  end)
end

local function stub (module, name, replacement)
  local original = module[name]
  module[name] = replacement
  return function () module[name] = original end
end

describe('skg.title_completion', function ()
  local server, restores

  before_each(function ()
    restores = {}
    vim.cmd('enew!')
  end)

  after_each(function ()
    for _, restore in ipairs(restores) do restore() end
    tc.close()
    if server then server.close() server = nil end
    helpers.reset_client_state()
  end)

  it('extends the text, lists the longer titles, and notes them', function ()
    local requests = {}
    server = serve({ '((response-type complete-title) (completed ax) (exact-ids (g0)) '
                     .. '(exact-title ax) (listed (axb "nj ax")) (offered-count "2"))' },
                   requests)
    tc.search_fast()
    tc.set_text('a')
    tc.complete()
    assert.are.equal('ax', tc.text())
    assert.are.equal('(Matched. C-f for yet more.)', tc.note())
    assert.are.same({ 'axb', 'nj ax' },
                    vim.api.nvim_buf_get_lines(tc.input.list_buf, 0, -1, false))
    assert.is_truthy(requests[1]:find('(request . "complete title")', 1, true))
    assert.is_truthy(requests[1]:find('(text . "a")', 1, true))
    assert.is_truthy(requests[1]:find('(extend . "true")', 1, true))
    -- C-n puts the first listed title in the input.
    tc.step(1)
    assert.are.equal('axb', tc.text())
    -- Typing erases the note.
    tc.set_note(tc.matched_note)
    vim.api.nvim_buf_set_lines(tc.input.buf, 0, -1, false, { 'axbc' })
    vim.api.nvim_exec_autocmds('TextChanged', { buffer = tc.input.buf })
    assert.is_nil(tc.note())
  end)

  it('says no match, in the nonstandard herald style', function ()
    server = serve({
      '((response-type complete-title) (completed ax) (exact-ids ()) '
        .. '(listed (axb axc)) (offered-count "2"))',
      '((response-type complete-title) (completed qq) (exact-ids ()) '
        .. '(listed ()) (offered-count "0"))' }, {})
    tc.search_fast()
    tc.set_text('a')
    tc.complete()
    assert.are.equal('(No match. C-f for yet more.)', tc.note())
    local mark = vim.api.nvim_buf_get_extmarks(
      tc.input.buf, tc.namespace, 0, -1, { details = true })[1]
    assert.are.equal('SkgHeraldNonstandard', mark[4].virt_text[2][2])
    tc.set_text('qq')
    tc.complete()
    assert.are.equal('(No match.)', tc.note())
    assert.is_nil(tc.input.list_win)
  end)

  it('says how many more titles there are', function ()
    server = serve({ '((response-type complete-title) (completed a) (exact-ids ()) '
                     .. '(listed (ab ac)) (offered-count "150"))' }, {})
    tc.search_fast()
    tc.set_text('a')
    tc.complete()
    assert.are.same({ 'ab', 'ac', '... and 148 more; type more of the title' },
                    vim.api.nvim_buf_get_lines(tc.input.list_buf, 0, -1, false))
  end)

  it('goes to the one node with the title, or links to it', function ()
    local visited = {}
    table.insert(restores, stub(id_search, 'goto_by_id',
      function (gnid) table.insert(visited, gnid) end))
    local answer = '((response-type complete-title) (completed AX) (exact-ids (g0)) '
      .. '(exact-title ax) (listed ()) (offered-count "0"))'
    local requests = {}
    server = serve({ answer, answer }, requests)
    tc.act('AX', nil)
    assert.are.same({ 'g0' }, visited)
    assert.is_truthy(requests[1]:find('(extend . "false")', 1, true))
    local buf = vim.api.nvim_get_current_buf()
    -- As skg.search_make_link's finish, before the character under the cursor.
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { 'see .' })
    tc.act('AX', { source_buf = buf, cursor = { 1, 4 } })
    assert.are.same({ 'see [[id:g0][ax]].' },
                    vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    assert.are.same({ 'g0' }, visited)
  end)

  it('searches a title several nodes share', function ()
    local searched = nil
    table.insert(restores, stub(text_search, 'search',
      function (terms) searched = terms end))
    server = serve({ '((response-type complete-title) (completed ax) '
                     .. '(exact-ids (g1 g2)) (exact-title ax) (listed ()) '
                     .. '(offered-count "0"))' }, {})
    tc.act('ax', nil)
    assert.are.equal('ax', searched)
  end)

  it('makes a node no node has the title of, asking for its skgrepo', function ()
    local visited, asked = {}, nil
    table.insert(restores, stub(id_search, 'goto_by_id',
      function (gnid) table.insert(visited, gnid) end))
    table.insert(restores, stub(picker, 'completing_read_with_cycle',
      function (prompt, choices, opts)
        asked = { prompt = prompt, choices = choices, default = opts.default }
        return '' end))
    local requests = {}
    server = serve({
      '((response-type complete-title) (completed "new one") (exact-ids ()) '
        .. '(listed ()) (offered-count "0"))',
      '((response-type create-titled-node) (refusal "Choose the skgrepo.") '
        .. '(choose-skgrepo (mine other)) (suggested-skgrepo mine))',
      '((response-type create-titled-node) (node-id n1))' }, requests)
    tc.act('new one', nil)
    assert.are.equal('Repo for the new node "new one" (default mine): ', asked.prompt)
    assert.are.same({ 'mine', 'other' }, asked.choices)
    assert.is_nil(requests[2]:find('into', 1, true))
    assert.is_truthy(requests[3]:find('(into . "mine")', 1, true))
    assert.are.same({ 'n1' }, visited)
  end)

  it('completes and goes there through the keys typed in the input', function ()
    local visited = {}
    table.insert(restores, stub(id_search, 'goto_by_id',
      function (gnid) table.insert(visited, gnid) end))
    server = serve({
      '((response-type complete-title) (completed ax) (exact-ids (g0)) '
        .. '(exact-title ax) (listed (axb)) (offered-count "1"))',
      '((response-type complete-title) (completed ax) (exact-ids (g0)) '
        .. '(exact-title ax) (listed (axb)) (offered-count "1"))' }, {})
    local source_win = vim.api.nvim_get_current_win()
    tc.search_fast()
    vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes(
      'ia<Tab>', true, false, true), 'xt', false)
    assert.are.equal('ax', tc.text())
    assert.are.equal(tc.matched_note, tc.note())
    vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes(
      'i<CR>', true, false, true), 'xt', false)
    vim.wait(2000, function () return #visited > 0 end, 10)
    assert.is_nil(tc.input)
    assert.are.equal(source_win, vim.api.nvim_get_current_win())
    assert.are.same({ 'g0' }, visited)
  end)

  it('binds the search and mention keys', function ()
    local function command_of (bindings, lhs)
      for _, binding in ipairs(bindings) do
        if binding[1] == lhs then return binding[2] end end end
    for _, bindings in ipairs({ keymaps.global_bindings,
                                keymaps.content_view_bindings,
                                keymaps.file_bindings }) do
      assert.are.equal('SearchFast', command_of(bindings, 'ff'))
      assert.are.equal('SearchMenu', command_of(bindings, 'fm'))
      assert.are.equal('SearchAdvanced', command_of(bindings, 'fa'))
      assert.are.equal('MentionFast', command_of(bindings, 'ee'))
      assert.are.equal('MentionMenu', command_of(bindings, 'el'))
    end
    assert.is_nil(command_of(keymaps.report_bindings, 'ee'))
  end)
end)
