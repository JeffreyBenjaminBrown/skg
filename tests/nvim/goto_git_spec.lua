-- skg.goto_git: the sections of git status that list a node's file,
-- and what the git jumps say of them, as Emacs's
-- elisp/skg-request-file-path.el says it of magit's sections. Each
-- case runs real git in a scratch gitrepo.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local goto_git = require('skg.goto_git')

---A scratch gitrepo whose one git-commit holds FILES (name -> lines).
---@param files table<string, string[]>
---@return string the gitrepo's folder
local function gitrepo_with (files)
  local dir = vim.fn.tempname()
  vim.fn.mkdir(dir, 'p')
  for name, lines in pairs(files) do vim.fn.writefile(lines, dir .. '/' .. name) end
  vim.fn.system({ 'git', '-C', dir, 'init', '-q' })
  vim.fn.system({ 'git', '-C', dir, 'add', '.' })
  vim.fn.system({ 'git', '-C', dir, '-c', 'user.email=t@t', '-c', 'user.name=t',
                  'commit', '-qm', 'init' })
  return dir
end

local function kinds (sections)
  return vim.tbl_map(function (section) return section.kind end, sections)
end

describe('skg.goto_git', function ()
  local shown, real_notify
  before_each(function ()
    shown = {}
    real_notify = vim.notify
    vim.notify = function (message) table.insert(shown, message) end
  end)
  after_each(function ()
    vim.notify = real_notify
    vim.cmd('silent! %bwipeout!')
  end)

  it('finds the unstaged, staged and untracked sections listing a file',
     function ()
    local dir = gitrepo_with({ ['a.skg'] = { 'one' }, ['b.skg'] = { 'two' } })
    assert.are.same({}, goto_git.git_sections(dir .. '/a.skg'))
    vim.fn.writefile({ 'one changed' }, dir .. '/a.skg')
    assert.are.same({ 'unstaged' }, kinds(goto_git.git_sections(dir .. '/a.skg')))
    vim.fn.system({ 'git', '-C', dir, 'add', 'a.skg' })
    assert.are.same({ 'staged' }, kinds(goto_git.git_sections(dir .. '/a.skg')))
    vim.fn.writefile({ 'one changed again' }, dir .. '/a.skg')
    local both = goto_git.git_sections(dir .. '/a.skg')
    assert.are.same({ 'unstaged', 'staged' }, kinds(both))
    assert.is_truthy(both[1].diff:find('+one changed again', 1, true))
    assert.is_truthy(both[2].diff:find('+one changed', 1, true))
    vim.fn.writefile({ 'new' }, dir .. '/c.skg')
    assert.are.same({ 'untracked' }, kinds(goto_git.git_sections(dir .. '/c.skg')))
    vim.fn.delete(dir, 'rf')
  end)

  -- The words of skg--magit-goto-handle-response.
  it("says what Emacs's magit jump says of the file's sections", function ()
    local function sections (...)
      return vim.tbl_map(function (kind) return { kind = kind } end, { ... }) end
    assert.are.equal('neogit: x.skg has not changed.',
      goto_git.goto_in_git_message('x.skg', sections(), 'neogit'))
    assert.are.equal('Point is on untracked changes.',
      goto_git.goto_in_git_message('x.skg', sections('untracked'), 'neogit'))
    assert.are.equal(
      'Warning: file appears in 2 sections (unstaged, staged); point is on'
      .. ' the first (unstaged).',
      goto_git.goto_in_git_message('x.skg', sections('unstaged', 'staged'),
                                   'neogit'))
  end)

  -- The words of skg--magit-goto-in-parent-handle-response.
  describe('the parent jump', function ()
    local id = '11111111-1111-4111-8111-111111111111'

    it('lands on the first hunk line holding the ID, and says so', function ()
      local dir = gitrepo_with({ ['p.skg'] = { 'title: p', 'contains:' } })
      vim.fn.writefile({ 'title: p', 'contains:', '- ' .. id }, dir .. '/p.skg')
      goto_git.show_parent_section_at_id(dir .. '/p.skg', id)
      assert.are.equal('skg://git-diff/p.skg', vim.api.nvim_buf_get_name(0))
      assert.are.equal('+- ' .. id, vim.api.nvim_get_current_line())
      assert.are.equal("Point is on first appearance of " .. id
                       .. " in parent's unstaged section.", shown[#shown])
      vim.fn.delete(dir, 'rf')
    end)

    it('warns of several appearances and sections', function ()
      local dir = gitrepo_with({ ['p.skg'] = { 'title: p' } })
      vim.fn.writefile({ 'title: p', '- ' .. id }, dir .. '/p.skg')
      vim.fn.system({ 'git', '-C', dir, 'add', 'p.skg' })
      vim.fn.writefile({ 'title: p', '- ' .. id, '- ' .. id .. ' again' },
                       dir .. '/p.skg')
      goto_git.show_parent_section_at_id(dir .. '/p.skg', id)
      assert.are.equal('Point on first appearance. Warning: ID appears 2'
                       .. ' times in the unstaged section; parent has 2'
                       .. ' sections (unstaged, staged).', shown[#shown])
      vim.fn.delete(dir, 'rf')
    end)

    it('says when the ID is not in the first section, an untracked one'
       .. ' having no hunks', function ()
      local dir = gitrepo_with({ ['q.skg'] = { 'q' } })
      vim.fn.writefile({ '- ' .. id }, dir .. '/p.skg')
      goto_git.show_parent_section_at_id(dir .. '/p.skg', id)
      assert.are.same({ 1, 0 }, vim.api.nvim_win_get_cursor(0))
      assert.are.equal(id .. " not found in parent's untracked section;"
                       .. ' point is on the parent file section.', shown[#shown])
      vim.fn.delete(dir, 'rf')
    end)

    it('says when the parent file has not changed', function ()
      local dir = gitrepo_with({ ['p.skg'] = { 'p' } })
      goto_git.show_parent_section_at_id(dir .. '/p.skg', id)
      assert.are.equal('Parent file p.skg has no unstaged, staged, or'
                       .. ' untracked changes.', shown[#shown])
      vim.fn.delete(dir, 'rf')
    end)

    it('says a folder parent has no node metadata', function ()
      helpers.buffer_with({ '* (skg folder) a folder',
                            '** (skg node (gnid c) (skgRepos (nodeRepo main))) c' }, 2)
      assert.is_nil(goto_git.parent_info_at_point())
      assert.are.equal('Parent headline has no node metadata.', shown[#shown])
    end)
  end)
end)
