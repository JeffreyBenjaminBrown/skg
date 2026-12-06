-- The Lua mirror of tests/elisp/test-skg-follow-dedup.el: extmarks say
-- what a followed-and-followers-folder member restates of its note, its title, its body
-- or both ('nvim/lua/skg/follow_dedup.lua'); the text stays as it is.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local follow_dedup = require('skg.follow_dedup')
local heralds = require('skg.heralds')

local text_lines = {
  '* (skg node (gnid F) (skgRepos (nodeRepo main))) Same words',
  'A long body',
  'that its followers restate.',
  '** (skg followsFolder)',
  '*** (skg node (gnid G) (skgRepos (nodeRepo main)) contentInPart) Same words',
  'A long body',
  'that its followers restate.',
  '',
  '*** (skg node (gnid K) (skgRepos (nodeRepo theirs)) contentInPart) Same words',
  'Their own body.',
  '*** (skg node (gnid L) (skgRepos (nodeRepo main)) contentInPart) Other words',
  'A long body',
  'that its followers restate.',
  '*** (skg node (gnid M) (skgRepos (nodeRepo main)) contentInPart) More words',
  '** (skg node (gnid C) (skgRepos (nodeRepo main))) Same words',
  'A long body',
  'that its followers restate.' }
local text = table.concat(text_lines, '\n')

---Each cover, in buffer order: { row (0-based), shown text, or
---'rows FIRST-LAST' for a mark concealing those whole rows }.
local function covers (buf)
  local result = {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(
                          buf, follow_dedup.namespace, 0, -1, { details = true })) do
    local details = mark[4]
    table.insert(result, { mark[2], details.virt_text
                           and details.virt_text[1][1]
                           or ('rows ' .. mark[2] .. '-' .. details.end_row) })
  end
  return result
end

describe('skg.follow_dedup', function ()
  local buf
  before_each(function ()
    buf = helpers.buffer_with(text) or vim.api.nvim_get_current_buf()
    follow_dedup.refresh_buffer(buf)
  end)
  after_each(function ()
    pcall(vim.api.nvim_buf_delete, buf, { force = true })
  end)

  it('says what members restate: G both, K its title, L its body', function ()
    assert.are.same({
      { 4, '<b unchanged>' },
      { 5, 'rows 5-7' },
      { 8, "<b with a different body>" },
      { 11, "<b's body unchanged>" },
      { 12, 'rows 12-12' } }, covers(buf))
    assert.are.equal(text, helpers.buffer_text())
    -- Mirrors test-skg-follow-dedup-says-what-members-restate.
    local title_mark = vim.api.nvim_buf_get_extmarks(
      buf, follow_dedup.namespace, { 4, 0 }, { 4, -1 }, { details = true })[1]
    assert.are.equal('SkgHeraldMessage', title_mark[4].virt_text[1][2])
  end)

  it("counts a title's trailing spaces, and not a body's", function ()
    -- Mirrors test-skg-follow-dedup-trailing-spaces.
    local other = helpers.buffer_with({
      '* (skg node (gnid F)) Same words',
      'A long body',
      '** (skg followsFolder)',
      '*** (skg node (gnid G)) Same words   ',
      'A long body  ' })
    follow_dedup.refresh_buffer(other)
    assert.are.same({ { 4, "<b's body unchanged>" } }, covers(other))
    vim.api.nvim_buf_delete(other, { force = true })
  end)

  it('counts two empty bodies equal', function ()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, {
      '* (skg node (gnid F)) Same words',
      '** (skg followsFolder)',
      '*** (skg node (gnid G)) Same words' })
    follow_dedup.refresh_buffer(buf)
    assert.are.same({ { 2, '<b unchanged>' } }, covers(buf))
  end)

  it('counts a body the view omits equal to none', function ()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, {
      '* (skg node (gnid F)) Same words',
      '** (skg followsFolder)',
      '*** (skg node (gnid G) writeProtected (view omittedBody)) Same words' })
    follow_dedup.refresh_buffer(buf)
    assert.are.same({ { 2, '<b, body not shown>' } }, covers(buf))
  end)

  it('conceals no line past the body, nor the next headline', function ()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, {
      '* (skg node (gnid F)) F',
      'b1', 'b2',
      '** (skg followsFolder)',
      '*** (skg node (gnid G)) G',
      'b1', 'b2',
      '** (skg node (gnid H)) H' })
    follow_dedup.refresh_buffer(buf)
    assert.are.same({ { 5, "<b's body unchanged>" }, { 6, 'rows 6-6' } },
                    covers(buf))
  end)

  ---With heralds drawn and skg's folds set up in the window, close the
  ---fold of the headline on line LINE of BUF's LINES, and return its
  ---placeholder and the last line it hides (the next headline, past
  ---it, keeps a line of its own).
  local function folded_placeholder (lines, line)
    helpers.install_fixture_herald_rules()
    require('skg.folds').set_up_window()
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    heralds.enable(buf)
    vim.cmd('silent! normal! zx')
    require('skg.folds').close_fold_at(line)
    local result = { vim.fn.foldtextresult(line), vim.fn.foldclosedend(line) }
    heralds.disable(buf)
    return result
  end

  it('ends a folded member whose body is not shown with an ellipsis',
     function ()
    -- Mirrors test-skg-follow-dedup-a-folded-member-whose-body-is-not-shown-shows-an-ellipsis.
    local placeholder = folded_placeholder({
      '* (skg node (gnid F)) Same words',
      '** (skg followsFolder)',
      '*** (skg node (gnid G) writeProtected (view omittedBody)) Same words',
      "**** (skg node (gnid D)) G's child",
      '* (skg node (gnid Y)) Next' }, 3)
    assert.are.same({ '*** ☮B <b, body not shown>...', 4 }, placeholder)
  end)

  it('ends a folded member with children with an ellipsis', function ()
    -- Mirrors test-skg-follow-dedup-a-folded-member-with-children-shows-an-ellipsis.
    local placeholder = folded_placeholder({
      '* (skg node (gnid A)) Same words',
      'A body.',
      '** (skg followsFolder)',
      '*** (skg node (gnid B)) Same words',
      'A body.',
      "**** (skg node (gnid D)) B's child",
      '** (skg node (gnid X)) Next' }, 4)
    assert.are.same({ '*** (skg node (gnid B)) <b unchanged>...', 6 },
                    placeholder)
  end)

  it('toggles per buffer', function ()
    follow_dedup.toggle(buf)
    assert.are.same({}, covers(buf))
    follow_dedup.toggle(buf)
    assert.are.equal(5, #covers(buf))
  end)

  it('uncovers what an edit makes differ', function ()
    vim.api.nvim_buf_set_lines(buf, 4, 5, false,
      { '*** (skg node (gnid G) (skgRepos (nodeRepo main)) contentInPart) Same words!' })
    follow_dedup.refresh_rows(buf, { 4 })
    assert.are.same({
      { 5, "<b's body unchanged>" },
      { 6, 'rows 6-6' },
      { 8, "<b with a different body>" },
      { 11, "<b's body unchanged>" },
      { 12, 'rows 12-12' } }, covers(buf))
    vim.api.nvim_buf_set_lines(buf, 2, 3, false, { 'that its followers restate. More.' })
    follow_dedup.refresh_rows(buf, { 2 })
    assert.are.same({ { 8, "<b with a different body>" } }, covers(buf))
  end)

  it('covers a whole view written at once, the folder far from its ends',
     function ()
    helpers.install_fixture_herald_rules()
    local view = buf
    vim.api.nvim_buf_set_lines(view, 0, -1, false,
                               { '* (skg node (gnid R)) Root' })
    heralds.enable(view)
    local nested = { '* (skg node (gnid R)) Root' }
    for _, line in ipairs(text_lines) do
      table.insert(nested, (line:gsub('^%*', '**'))) end
    table.insert(nested, '* (skg node (gnid Z)) Last')
    vim.api.nvim_buf_set_lines(view, 0, -1, false, nested)
    vim.wait(500, function () return #covers(view) == 5 end, 10)
    assert.are.same({
      { 5, '<b unchanged>' },
      { 6, 'rows 6-8' },
      { 9, "<b with a different body>" },
      { 12, "<b's body unchanged>" },
      { 13, 'rows 13-13' } }, covers(view))
    heralds.disable(view)
  end)
end)
