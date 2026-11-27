-- Mirrors test-view-repo-list-includes-all-repos in
-- tests/elisp/test-skg-insert-heading-repo-prompt.el: the list of
-- configured skgrepos shows in another window, the current one staying
-- selected, as Emacs's 'display-buffer' shows it; with none it refuses.

local config = require('skg.config')
local picker = require('skg.picker')

describe('the skgrepo list', function ()
  local real_repo_paths = config.repo_paths
  after_each(function ()
    config.repo_paths = real_repo_paths
    vim.cmd('silent! only')
    vim.cmd('silent! %bwipeout!')
  end)

  it('lists every skgrepo in another window, the current one kept', function ()
    config.repo_paths = function ()
      return { { name = 'public', path = '/x/public' },
               { name = 'foreign', path = '/x/foreign' } } end
    local window = vim.api.nvim_get_current_win()
    local buf = vim.api.nvim_get_current_buf()
    picker.view_repo_list()
    assert.are.equal(window, vim.api.nvim_get_current_win())
    assert.are.equal(buf, vim.api.nvim_get_current_buf())
    local list = vim.fn.bufnr('skg://skg-repos')
    assert.are_not.equal(-1, vim.fn.bufwinid(list))
    assert.are.same({ '* public', '/x/public', '* foreign', '/x/foreign' },
                    vim.api.nvim_buf_get_lines(list, 0, -1, false))
    picker.view_repo_list()
    assert.are.equal(2, #vim.api.nvim_tabpage_list_wins(0))
  end)

  it("shows the list from the skgrepo-change prompt by its key, the"
     .. " prompt waiting, as Emacs's C-? there does", function ()
    config.repo_paths = function ()
      return { { name = 'public', path = '/x/public' } } end
    local real_owned, real_names = config.owned_repos, config.repo_names
    config.owned_repos = function () return { 'public' } end
    config.repo_names = function () return { 'public' } end
    local windows_at_answer
    vim.keymap.set('c', '<C-x>!', function ()
      windows_at_answer = #vim.api.nvim_tabpage_list_wins(0) end)
    vim.api.nvim_feedkeys(vim.keycode(picker.repo_list_key .. '<C-x>!<CR>'),
                          't', false)
    local answer = picker.prompt_for_repo_change('public')
    vim.keymap.del('c', '<C-x>!')
    config.owned_repos, config.repo_names = real_owned, real_names
    assert.are.equal('public', answer)
    assert.are.equal(2, windows_at_answer)
    assert.are.equal('', vim.fn.maparg(picker.repo_list_key, 'c'))
  end)

  it('refuses with no skgrepo configured', function ()
    config.repo_paths = function () return {} end
    local ok, err = pcall(picker.view_repo_list)
    assert.is_false(ok)
    assert.are.equal('No skg repos found', err)
  end)
end)
