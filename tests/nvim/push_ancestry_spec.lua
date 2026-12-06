-- Mirrors tests/elisp/test-skg-push-ancestry.el: pushing an ancestry,
-- the linkstack's trees, their pastes, the stack buffer that holds
-- them, and the refusals of a malformed chain.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local linkstack = require('skg.linkstack')
local push_ancestry = require('skg.push_ancestry')
local state = require('skg.state')

local buffer_text = helpers.buffer_text

---Jeff's example: a contains b, whose followed-and-followers folder holds c, which b
---follows; c contains d.
local example_buffer = {
  '* (skg node (gnid a)) a',
  '** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) b',
  '*** (skg followsFolder)',
  '**** (skg node (gnid c) (view (rels (follows (in 1 (ancestors 2)))) (birth (follows in 2)))) c',
  '***** (skg node (gnid d) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) d' }

local example_tree =
  { 'a', 'a', nil, { { 'b', 'b', { 'contains', 'in' },
                       { { 'c', 'c', { 'follows', 'in' } } } } } }

---r contains p, which contains n. n2, which follows n, is shown in n's
---place, and contains c. s, shown in place of t, is a mirror of t
---joined to it only through other mirrors: it has no birth fact.
local mirror_buffer = {
  '* (skg node (gnid r)) r',
  '** (skg node (gnid p) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) p',
  "*** (skg node (gnid n2) (inPlaceOf n) (view (rels (follows (out 1))) (birth (follows out)))) n's follower",
  '**** (skg node (gnid c) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) c',
  '*** (skg node (gnid s) (inPlaceOf t) (view (rels (follows (out 1))))) a sibling of t' }

---Push the ancestry of the first line of LINES holding SEARCH.
local function push_from (lines, search)
  helpers.buffer_with(lines)
  for index, line in ipairs(lines) do
    local start = line:find(search, 1, true)
    if start then
      vim.api.nvim_win_set_cursor(0, { index, start - 1 })
      return push_ancestry.push_ancestry() end
  end
  error('not found: ' .. search)
end

---The refusal ACTION raises, as its message.
local function refusal_of (action)
  local ok, refusal = pcall(action)
  assert.is_false(ok, 'expected a refusal')
  return refusal
end

---The linkstack tree of NOTES, a chain: each {id, label, edge}, the
---root first, its edge nil.
local function chain_of (notes)
  local tree = nil
  for index = #notes, 1, -1 do
    local note = notes[index]
    tree = linkstack.tree(note[1], note[2], note[3], tree and { tree })
  end
  return tree
end

---Run ACTION with vim.fn.input answering through RESPOND(opts), and
---vim.notify recorded; returns the last notification.
local function with_input (respond, action)
  local real_input, real_notify = vim.fn.input, vim.notify
  local said = nil
  vim.fn.input = respond
  vim.notify = function (message) said = message end
  local ok, err = pcall(action)
  vim.fn.input, vim.notify = real_input, real_notify
  if not ok then error(err, 0) end
  return said
end

describe('skg.push_ancestry', function ()
  after_each(function ()
    pcall(vim.api.nvim_buf_delete, vim.api.nvim_get_current_buf(),
          { force = true })
  end)

  it("pushes Jeff's example from c: a / b ~ c, the followed-and-followers folder skipped",
     function ()
    state.linkstack = { { 'old', 'old' } }
    push_from(example_buffer, 'gnid c')
    assert.are.same({ example_tree, { 'old', 'old' } }, state.linkstack)
  end)

  it('from a root pushes one note', function ()
    state.linkstack = {}
    push_from(example_buffer, 'gnid a')
    assert.are.same({ { 'a', 'a' } }, state.linkstack)
  end)

  it('refuses a step no edge joins, naming both notes', function ()
    state.linkstack = {}
    local refusal = refusal_of(function ()
      push_from({ '* (skg node (gnid a)) a',
                  '** (skg followsFolder)',
                  '*** (skg node (gnid m) (view (rels (follows (in 1))))) m' },
                'gnid m') end)
    assert.are.equal('Cannot push this ancestry: no edge of the graph joins'
                     .. ' "m" to "a", the note above it in this view', refusal)
    assert.are.same({}, state.linkstack)
  end)

  it('runs through a mirror shown in place of its original', function ()
    -- No edge joins n2 to p, but p contains n, which n2 follows: from c
    -- the chain runs r / p / n ~ n2 / c, n labelled with the title
    -- shown in its place, and pastes as r / p / n ~/ c. From n2 it
    -- ends at n2.
    state.linkstack = {}
    push_from(mirror_buffer, 'gnid c')
    push_from(mirror_buffer, 'gnid n2')
    assert.are.same({
      { 'r', 'r', nil,
        { { 'p', 'p', { 'contains', 'in' },
            { { 'n', "n's follower", { 'contains', 'in' },
                { { 'n2', "n's follower", { 'follows', 'out' } } } } } } } },
      { 'r', 'r', nil,
        { { 'p', 'p', { 'contains', 'in' },
            { { 'n', "n's follower", { 'contains', 'in' },
                { { 'n2', "n's follower", { 'follows', 'out' },
                    { { 'c', 'c', { 'contains', 'in' } } } } } } } } } } },
      state.linkstack)
    assert.are.equal("[[id:r][r]] / [[id:p][p]] / [[id:n][n's follower]] ~/ [[id:c][c]]",
                     linkstack.tree_text(state.linkstack[2], 'c'))
    assert.are.equal("[[id:r][r]] / [[id:p][p]] / [[id:n][n's follower]] ~ [[id:n2][n2]]",
                     linkstack.tree_text(state.linkstack[1], 'n2'))
  end)

  it('never pastes a link nested in a label', function ()
    -- Mirrors test-skg-linkstack-paste-never-nests-a-link.
    local title = 'Markets can aim [[id:s][selfishness]] toward efficiency.'
    assert.are.equal(
      '[[id:m][Markets can aim selfishness toward efficiency.]]',
      linkstack.tree_text(linkstack.tree('m', title), title))
  end)

  it('refuses a chain reaching a note twice, naming it', function ()
    state.linkstack = { { 'old', 'old' } }
    local refusal = refusal_of(function ()
      push_from({ '* (skg node (gnid a)) a',
                  '** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 1)))))) b',
                  '*** (skg node (gnid a) (view (rels (contains (in 1 (ancestors 1)))))) a again' },
                'a again') end)
    assert.are.equal('Cannot push this ancestry: it is not a line: it reaches'
                     .. ' a ("a again") twice', refusal)
    assert.are.same({ { 'old', 'old' } }, state.linkstack)
  end)

  it('refuses a mirror no one follower joins to its original', function ()
    state.linkstack = {}
    local refusal = refusal_of(function ()
      push_from(mirror_buffer, 'gnid s') end)
    assert.is_truthy(refusal:find('"a sibling of t" to "p"', 1, true))
    assert.are.same({}, state.linkstack)
  end)

  it('refuses a folder', function ()
    state.linkstack = {}
    assert.are.equal('No ID in metadata on this headline',
                     refusal_of(function ()
                       push_from(example_buffer, 'followsFolder') end))
    assert.are.same({}, state.linkstack)
  end)

  it('reads each kind of edge and direction from the ancestors', function ()
    local sexpr = require('skg.sexpr.parse')
    for _, case in ipairs({
        { '(contains (in 1 (ancestors 1)))', 1, { 'contains', 'in' } },
        { '(contains (out 1 (ancestors 2)))', 2, { 'contains', 'out' } },
        { '(linksTo (in 3 (ancestors 1) (substantive 1 (ancestors 1))))', 1, { 'linksTo', 'in' } },
        { '(linksTo (out 1 (ancestors 2)))', 2, { 'linksTo', 'out' } },
        { '(follows (in 1 (ancestors 2)))', 2, { 'follows', 'in' } },
        { '(follows (out 1 (ancestors 2)))', 2, { 'follows', 'out' } },
        { '(follows (in 1 (ancestors 2)) (out 1 (ancestors 2)))', 2, { 'follows', 'in', 'out' } },
        { '(hides (in 1 (ancestors 3)))', 3, { 'hides', 'in' } },
        { '(hides (out 1 (ancestors 2)))', 2, { 'hides', 'out' } },
        { '(contains (in 1 (ancestors 4)))', 2, nil } }) do
      assert.are.same(case[3], push_ancestry.ancestry_edge(
        sexpr.read('(skg node (gnid x) (view (rels ' .. case[1] .. ')))'),
        case[2]), case[1])
    end
  end)

  it('prefers the birth fact', function ()
    -- A member of a hidden-in-follow-partner folder: the partner two up
    -- contains it, the note four up hides it; at generation 2 the
    -- birth fact chooses contains over the relation order.
    local sexpr = require('skg.sexpr.parse')
    local sexp = sexpr.read('(skg node (gnid x) (view (rels (contains (in 1 (ancestors 2)))'
                            .. ' (hides (in 1 (ancestors 4)))) (birth (hides in 4) (contains in 2))))')
    assert.are.same({ 'contains', 'in' }, push_ancestry.ancestry_edge(sexp, 2))
    assert.are.same({ 'hides', 'in' }, push_ancestry.ancestry_edge(sexp, 4))
    assert.are.same({ 'linksTo', 'in' }, push_ancestry.ancestry_edge(
      sexpr.read('(skg node (gnid x) (view (rels (contains (in 1 (ancestors 1)))'
                 .. ' (linksTo (in 1 (ancestors 1)))) (birth (linksTo in 1))))'), 1))
  end)

  it('binds <localleader>U to PushAncestry where <localleader>u pushes',
     function ()
    local keymaps = require('skg.keymaps')
    for _, bindings in ipairs({ keymaps.content_view_bindings,
                                keymaps.report_bindings }) do
      local bound = {}
      for _, binding in ipairs(bindings) do bound[binding[1]] = binding[2] end
      assert.are.equal('PushAncestry', bound.U)
      assert.are.equal('PushId', bound.u)
    end
    assert.are.equal('push_ancestry', keymaps.commands.PushAncestry.fn)
  end)
end)

describe('skg.linkstack trees', function ()
  after_each(function ()
    pcall(vim.api.nvim_buf_delete, vim.api.nvim_get_current_buf(),
          { force = true })
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf) == linkstack.buffer_name then
        pcall(vim.api.nvim_buf_delete, buf, { force = true }) end
    end
  end)

  it("gives each edge its paste text and metadata, which reads back and"
     .. " heralds draw", function ()
    helpers.install_fixture_herald_rules()
    local heralds = require('skg.heralds')
    local metadata = require('skg.metadata')
    local sexpr = require('skg.sexpr.parse')
    for _, case in ipairs({
        { { 'contains', 'in' }, '/', 'aC' },
        { { 'contains', 'out' }, '\\', 'Ca' },
        { { 'linksTo', 'in' }, '->', 'aL' },
        { { 'linksTo', 'out' }, '<-', 'La' },
        { { 'follows', 'in' }, '~', 'aK' },
        { { 'follows', 'out' }, '~', 'Ka' },
        { { 'follows', 'in', 'out' }, '~', 'aKa' },
        { { 'hides', 'in' }, 'hides', 'aH' },
        { { 'hides', 'out' }, 'is hidden by', 'Ha' } }) do
      local text = linkstack.element_metadata('x', case[1])
      local sexp = sexpr.read(text)
      assert.are.equal(case[2], linkstack.edge_text(case[1]))
      assert.are.same({ case[1] }, linkstack.relations_naming(sexp, 1))
      assert.are.equal('x', metadata.node_id(sexp))
      assert.is_true(metadata.node_write_protected_p(sexp))
      local shown = ''
      for _, chunk in ipairs(heralds.chunks_from_metadata(text)) do
        shown = shown .. chunk[1] end
      assert.is_truthy(shown:find(case[3], 1, true), shown)
    end
  end)

  it('pastes a tree as a chain of links', function ()
    assert.are.equal('[[id:a][a]] / [[id:b][b]] ~ [[id:c][c, edited]]',
                     linkstack.tree_text(example_tree, 'c, edited'))
    assert.are.equal('[[id:x][y]]', linkstack.tree_text({ 'x', 'x' }, 'y'))
    assert.are.equal('a / b ~ ', linkstack.tree_prefix_for_prompt(example_tree))
  end)

  it('asks only the leaf label of a chain; a pop removes the tree pasted;'
     .. ' an ID paste uses the leaf', function ()
    state.linkstack = { example_tree, { 'x', 'x' } }
    local asked = {}
    helpers.buffer_with('')
    with_input(function (opts)
      table.insert(asked, { opts.prompt, opts.default })
      return 'c2' end,
      linkstack.paste_link)
    assert.are.equal('[[id:a][a]] / [[id:b][b]] ~ [[id:c][c2]]', buffer_text())
    assert.are.same({ { 'Link label (1/2; S-left/right: another tree): a / b ~ ', 'c' } },
                    asked)
    assert.are.equal(2, #state.linkstack)
    vim.api.nvim_buf_set_lines(0, 0, -1, false, { '' })
    with_input(function () return 'c2' end, linkstack.pop_link)
    assert.are.same({ { 'x', 'x' } }, state.linkstack)
    state.linkstack = { example_tree }
    vim.api.nvim_buf_set_lines(0, 0, -1, false, { '' })
    linkstack.paste_id()
    assert.are.equal('c', buffer_text())
  end)

  it('cycles the trees with S-Right and S-Left in the label prompt;'
     .. ' the tree pasted, and popped, is the one shown', function ()
    state.linkstack = { { 'x', 'x' }, example_tree, { 'y', 'y' } }
    local keys = -- to the 2nd, the 3rd, round to the 1st, back to the 3rd
      { '<S-Right>', '<S-Right>', '<S-Right>', '<S-Left>' }
    local prompts = {}
    helpers.buffer_with('')
    with_input(function (opts)
      table.insert(prompts, { opts.prompt, opts.default })
      local key = table.remove(keys, 1)
      if key then
        vim.fn.maparg(key, 'c', false, true).callback()
        return opts.default end
      return opts.default end,
      linkstack.pop_link)
    assert.are.equal('[[id:y][y]]', buffer_text())
    local defaults = {}
    for _, prompt in ipairs(prompts) do table.insert(defaults, prompt[2]) end
    assert.are.same({ 'x', 'c', 'y', 'x', 'y' }, defaults)
    assert.is_truthy(prompts[2][1]:find('(2/3; ', 1, true))
    assert.are.equal('a / b ~ ', prompts[2][1]:sub(-#'a / b ~ '))
    assert.are.same({ { 'x', 'x' }, example_tree }, state.linkstack)
    assert.are.equal('', vim.fn.maparg('<S-Left>', 'c'))
  end)

  it("the label prompt's S-Left and S-Right ask for another tree",
     function ()
    state.linkstack = { { 'x', 'x' } }
    local directions = {}
    with_input(function ()
      for _, key in ipairs({ '<S-Left>', '<S-Right>' }) do
        local answer = vim.fn.maparg(key, 'c', false, true).callback()
        table.insert(directions, { answer, linkstack.pending_cycle })
      end
      linkstack.pending_cycle = nil
      return 'x' end,
      function () linkstack.read_leaf_label(1) end)
    assert.are.same({ { '<CR>', -1 }, { '<CR>', 1 } }, directions)
  end)

  it('a cancelled label prompt pastes and pops nothing', function ()
    state.linkstack = { { 'x', 'x' } }
    helpers.buffer_with('before')
    with_input(function (opts) return opts.cancelreturn end, linkstack.pop_link)
    assert.are.equal('before', buffer_text())
    assert.are.same({ { 'x', 'x' } }, state.linkstack)
  end)

  it('draws a tree as nested headlines of ordinary metadata, which save'
     .. ' back as the same trees', function ()
    state.linkstack = { example_tree, { 'x', 'x' } }
    assert.are.equal(
      '* (skg node (gnid a) writeProtected) a\n'
      .. '** (skg node (gnid b) writeProtected (view (rels (contains (in 1 (ancestors 1)))))) b\n'
      .. '*** (skg node (gnid c) writeProtected (view (rels (follows (in 1 (ancestors 1)))))) c\n'
      .. '* (skg node (gnid x) writeProtected) x',
      linkstack.format_linkstack_as_org())
    local buf = helpers.buffer_with(linkstack.format_linkstack_as_org())
    local ok, result = linkstack.validate_linkstack_buffer(buf)
    assert.is_true(ok)
    assert.are.same(state.linkstack, result)
  end)

  it('draws the stack buffer with the heralds, the relation to the parent'
     .. ' among them, toggled by <localleader>vh', function ()
    helpers.install_fixture_herald_rules()
    local heralds = require('skg.heralds')
    state.linkstack = { example_tree }
    linkstack.view_linkstack()
    local buf = vim.api.nvim_get_current_buf()
    assert.is_true(heralds.enabled_p(buf))
    local toggle = vim.fn.maparg('<localleader>vh', 'n', false, true)
    assert.are.equal(require('skg.keymaps').commands.HeraldsToggle.desc,
                     toggle.desc)
    local marks = vim.api.nvim_buf_get_extmarks(
      buf, heralds.namespace, { 1, 0 }, { 1, -1 }, { details = true })
    local shown = ''
    for _, mark in ipairs(marks) do
      for _, chunk in ipairs(mark[4].virt_text or {}) do
        shown = shown .. chunk[1] end
    end
    assert.is_truthy(shown:find('aC', 1, true), shown)
  end)

  it('refuses at save what the stack cannot hold, a relation no paste'
     .. ' prints among it, and leaves chain shape to the paste', function ()
    for _, lines in ipairs({
        { '* a', 'a' },                               -- no metadata, an ID body
        { 'Hi', '* (skg node (gnid a)) a' },          -- text before the first headline
        { '* (skg node (gnid a)) a', 'body' },        -- text below a headline
        { '* (skg node (gnid a))' },                  -- no label
        { '* (skg folded) a' },                       -- names no note
        { '* (skg node (gnid a)) a',
          '** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 1)))'
          .. ' (linksTo (in 1 (ancestors 1)))))) b' } }) do
      local ok = linkstack.validate_linkstack_buffer(helpers.buffer_with(lines))
      assert.is_false(ok, vim.inspect(lines))
    end
    local ok, message = linkstack.validate_linkstack_buffer(helpers.buffer_with({
      '* (skg node (gnid a)) a',
      '** (skg node (gnid b) (view (rels (contain (in 1 (ancestors 1)))))) b' }))
    assert.is_false(ok)
    assert.are.equal("headline 'b' records the relation contain to the headline above it;"
                     .. " a chain's relation is one of contains, follows, linksTo, hides",
                     message)
    local result
    ok, result = linkstack.validate_linkstack_buffer(helpers.buffer_with({
      '* (skg node (gnid a)) a', '** (skg node (gnid b)) b' }))
    assert.is_true(ok)
    assert.are.same({ { 'a', 'a', nil, { { 'b', 'b' } } } }, result)
    -- two levels down: its relation must name its parent two levels up
    ok, result = linkstack.validate_linkstack_buffer(helpers.buffer_with({
      '* (skg node (gnid a)) a',
      '*** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 2)))))) b',
      '*** (skg node (gnid c) (view (rels (contains (in 1 (ancestors 1)))))) c' }))
    assert.is_true(ok)
    assert.are.same({ { 'a', 'a', nil, { { 'b', 'b', { 'contains', 'in' } },
                                         { 'c', 'c' } } } }, result)
  end)

  it('names at save each tree that will not paste, keeping it', function ()
    state.linkstack = {}
    local buf = helpers.buffer_with({ '* (skg node (gnid x)) x',
                                      '* (skg node (gnid a)) a',
                                      '** (skg node (gnid b)) b' })
    local said = with_input(nil, function ()
      linkstack.save_linkstack_buffer(buf) end)
    assert.are.same({ { 'x', 'x' }, { 'a', 'a', nil, { { 'b', 'b' } } } },
                    state.linkstack)
    assert.are.equal('Linkstack updated (2 items). Item 2 will not paste: it is not'
                     .. ' connected: "b" records no relation to "a", the note above it',
                     said)
  end)

  it('shortens a follower before content to one side, keeping both notes',
     function ()
    local tree = { 'n', 'N', nil,
                   { { 'm', 'M', { 'contains', 'in' },
                       { { 'm2', 'M', { 'follows', 'out' },
                           { { 'o', 'O', { 'contains', 'in' } } } } } } } }
    assert.are.equal('[[id:n][N]] / [[id:m][M]] ~/ [[id:o][O]]',
                     linkstack.tree_text(tree, 'O'))
    assert.are.equal('N / M ~/ ', linkstack.tree_prefix_for_prompt(tree))
    local gnids = {}
    for _, node in ipairs(linkstack.tree_chain(tree)) do
      table.insert(gnids, node[1]) end
    assert.are.same({ 'n', 'm', 'm2', 'o' }, gnids)
  end)

  it('shortens a follower followed by content, whatever the titles; a chain of'
     .. ' follows before content to one "~" a follower; not a follower that ends the'
     .. ' chain, nor one followed by another edge', function ()
    for _, case in ipairs({
        { chain_of({ { 'n', 'N' }, { 'm', 'M', { 'contains', 'in' } },
                     { 'm2', 'M two', { 'follows', 'in' } }, { 'o', 'O', { 'contains', 'in' } } }),
          '[[id:n][N]] / [[id:m][M]] ~/ [[id:o][O]]' },
        { chain_of({ { 'm', 'M' }, { 'm2', 'M', { 'follows', 'in' } },
                     { 'm3', 'M', { 'follows', 'in', 'out' } }, { 'o', 'O', { 'contains', 'in' } } }),
          '[[id:m][M]] ~~/ [[id:o][O]]' },
        { chain_of({ { 'n', 'N' }, { 'm', 'M', { 'contains', 'in' } },
                     { 'm2', 'M', { 'follows', 'out' } } }),
          '[[id:n][N]] / [[id:m][M]] ~ [[id:m2][M]]' },
        { chain_of({ { 'm', 'M' }, { 'm2', 'M', { 'follows', 'in' } },
                     { 'm3', 'M', { 'follows', 'in' } } }),
          '[[id:m][M]] ~ [[id:m2][M]] ~ [[id:m3][M]]' },
        { chain_of({ { 'm', 'M' }, { 'm2', 'M', { 'follows', 'in' } },
                     { 'o', 'O', { 'contains', 'out' } } }),
          '[[id:m][M]] ~ [[id:m2][M]] \\ [[id:o][O]]' },
        { chain_of({ { 'a', 'A' }, { 'b', 'B', { 'contains', 'in' } },
                     { 'b2', 'B', { 'follows', 'out' } }, { 'c', 'C', { 'contains', 'in' } },
                     { 'c2', 'C', { 'follows', 'out' } }, { 'd', 'D', { 'contains', 'in' } } }),
          '[[id:a][A]] / [[id:b][B]] ~/ [[id:c][C]] ~/ [[id:d][D]]' } }) do
      assert.are.equal(case[2], linkstack.tree_text(
        case[1], linkstack.tree_leaf(case[1])[2]))
    end
  end)

  it('names each way a chain fails to be connected and a line', function ()
    for _, case in ipairs({
        { { 'a', 'a' }, nil },
        { { 'a', 'a', nil, { { 'b', 'b', { 'contains', 'in' } } } }, nil },
        { { 'a', 'a', nil, { { 'b', 'b' } } },
          'it is not connected: "b" records no relation to "a", the note above it' },
        { { 'b', 'b', { 'contains', 'in' }, { { 'c', 'c', { 'follows', 'in' } } } },
          'it is not connected: its first note, "b", records a relation to a note'
          .. ' above it, which the stack does not hold' },
        { { 'a', 'a', nil, { { 'b', 'b', { 'contains', 'in' } },
                             { 'c', 'c', { 'contains', 'in' } } } },
          'it is not a line: 2 notes are below "a"' },
        { { 'a', 'a', nil, { { 'b', 'b', { 'contains', 'in' },
                               { { 'a', 'a, again', { 'contains', 'in' } } } } } },
          'it is not a line: it reaches a ("a, again") twice' } }) do
      assert.are.equal(case[2], linkstack.tree_malformation(case[1]))
    end
  end)

  it('refuses every paste and pop of a malformed tree, changing nothing',
     function ()
    local broken = { 'a', 'a', nil, { { 'b', 'b', { 'contains', 'in' } },
                                      { 'c', 'c', { 'contains', 'in' } } } }
    for _, command in ipairs({ 'paste_link', 'pop_link', 'paste_id', 'pop_id',
                               'paste_node', 'pop_node' }) do
      state.linkstack = { broken, { 'x', 'x' } }
      helpers.buffer_with('before')
      local refusal = refusal_of(function ()
        with_input(function () return 'label' end, linkstack[command]) end)
      assert.are.equal('Cannot paste: it is not a line: 2 notes are below "a"'
                       .. ' (<localleader>vs edits the stack)', refusal)
      assert.are.equal('before', buffer_text())
      assert.are.same({ broken, { 'x', 'x' } }, state.linkstack)
      vim.api.nvim_buf_delete(0, { force = true })
    end
  end)

  it('in a command-line prompt, a pop whose text cannot be made keeps the'
     .. ' tree', function ()
    -- a relation name typed by hand that the paste cannot print
    local tree = { 'a', 'a', nil, { { 'b', 'b', { 'contain', 'in' } } } }
    state.linkstack = { tree }
    local real_getcmdtype = vim.fn.getcmdtype
    vim.fn.getcmdtype = function () return ':' end
    local ok = pcall(linkstack.pop_link)
    vim.fn.getcmdtype = real_getcmdtype
    assert.is_false(ok)
    assert.are.same({ tree }, state.linkstack)
  end)

  it('keeps what a hand-edited stack holds and pastes only its chains',
     function ()
    -- Outdenting a chain's middle note splits it into a tree of one
    -- note and a tree whose first note records a relation to a note
    -- above it; deleting a relation disconnects a chain.
    state.linkstack = { example_tree }
    local lines = vim.split(linkstack.format_linkstack_as_org(), '\n')
    lines[2] = lines[2]:sub(2) -- b, now a root, keeps its relation to a
    lines[3] = lines[3]:sub(2) -- c stays below b
    table.insert(lines, '* (skg node (gnid p) writeProtected) p')
    table.insert(lines, '** (skg node (gnid q) writeProtected) q') -- no relation to p
    local buf = helpers.buffer_with(lines)
    with_input(nil, function () linkstack.save_linkstack_buffer(buf) end)
    assert.are.same({ { 'a', 'a' },
                      { 'b', 'b', { 'contains', 'in' }, { { 'c', 'c', { 'follows', 'in' } } } },
                      { 'p', 'p', nil, { { 'q', 'q' } } } },
                    state.linkstack)
    helpers.buffer_with('')
    linkstack.paste_id()
    assert.are.equal('a', buffer_text())
    table.remove(state.linkstack, 1)
    assert.is_truthy(refusal_of(linkstack.paste_id)
                       :find('not connected: its first note, "b"', 1, true))
    table.remove(state.linkstack, 1)
    assert.is_truthy(refusal_of(linkstack.paste_id)
                       :find('not connected: "q" records no relation to "p"', 1, true))
  end)
end)
