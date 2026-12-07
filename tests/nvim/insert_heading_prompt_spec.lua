-- Mirrors tests/elisp/test-skg-insert-heading-repo-prompt.el: after
-- nvim-orgmode's 'org_insert_heading_respect_content', a new headline
-- in a content view that cannot inherit a skgrepo gets minimal
-- metadata with an owned skgrepo, prompted for unless only one is
-- owned, and no edit buffer opens. 'org_meta_return', as Emacs's
-- org-meta-return, asks nothing.

local config = require('skg.config')
local sexpr_edit = require('skg.sexpr_edit')
local picker = require('skg.picker')

local actions = { 'org_mappings.insert_heading_respect_content' }

do -- nvim-orgmode and its parser, baked in beside plenary. The child
   -- nvim the harness starts has plenary on its runtimepath but not
   -- the other packpath plugins, and other specs run without them.
  local busted = vim.api.nvim_get_runtime_file(
    'lua/plenary/busted.lua', false)[1]
  local start = vim.fn.fnamemodify(busted, ':h:h:h:h')
  for _, plugin in ipairs({ 'orgmode', 'nvim-org-treesitter-parser' }) do
    if vim.fn.isdirectory(start .. '/' .. plugin) == 1 then
      vim.opt.runtimepath:append(start .. '/' .. plugin) end
  end
  require('orgmode').setup({})
end

local views_made = 0

---A content view holding TEXT, the cursor on the line matching
---CURSOR_PATTERN (default: the first), named as a view is, which
---nvim-orgmode cannot read as a file.
local function content_view_with (text, cursor_pattern)
  local buf = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_set_current_buf(buf)
  views_made = views_made + 1
  vim.api.nvim_buf_set_name(buf, 'skg://view ' .. views_made)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, vim.split(text, '\n'))
  vim.bo[buf].buftype = 'acwrite'
  vim.bo[buf].filetype = 'org'
  vim.b[buf].skg_content_view = true
  local cursor = 1
  if cursor_pattern then
    for line, content in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
      if content:match(cursor_pattern) then cursor = line break end
    end
  end
  vim.api.nvim_win_set_cursor(0, { cursor, 0 })
  return buf
end

---Run ACTION in the current buffer with OWNED as the owned skgrepos,
---answering any skgrepo prompt with 'private'. Returns whether it
---prompted.
local function run_action (action, owned)
  local prompted = false
  local real_owned_repos = config.owned_repos
  local real_picker = picker.completing_read_with_cycle
  config.owned_repos = function () return owned end
  picker.completing_read_with_cycle = function ()
    prompted = true
    return 'private'
  end
  local ok, err = pcall(function ()
    sexpr_edit.wrap_org_insert_heading_actions()
    require('orgmode').action(action)
    vim.cmd('stopinsert')
  end)
  config.owned_repos = real_owned_repos
  picker.completing_read_with_cycle = real_picker
  if not ok then error(err, 0) end
  return prompted
end

---Does the current buffer hold a line equal to LINE?
local function has_line (line)
  return vim.tbl_contains(vim.api.nvim_buf_get_lines(0, 0, -1, false), line)
end

local function edit_buffer_open_p ()
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.b[buf].skg_edit_source_buf then return true end
  end
  return false
end

describe('the skgrepo prompt after inserting a headline', function ()
  after_each(function ()
    vim.api.nvim_buf_delete(0, { force = true })
  end)

  for _, action in ipairs(actions) do
    it(action .. ' on a root prompts and writes the skgrepo', function ()
      content_view_with('* (skg node (gnid x) (skgRepos (nodeRepo public))) x')
      assert.is_true(run_action(action, { 'public', 'private' }))
      assert.is_true(has_line('* (skg node (gnid x) (skgRepos (nodeRepo public))) x'))
      assert.is_true(has_line('* (skg node (skgRepos (nodeRepo private))) '))
      assert.is_false(edit_buffer_open_p())
    end)

    it(action .. ' uses the only owned skgrepo without a prompt',
       function ()
      content_view_with('* (skg node (gnid x) (skgRepos (nodeRepo only))) x')
      assert.is_false(run_action(action, { 'only' }))
      assert.is_true(has_line('* (skg node (skgRepos (nodeRepo only))) '))
    end)

    it(action .. ' prompts only when the headline cannot inherit',
       function ()
      for _, case in ipairs({
        { '** (skg followsFolder)', false },
        { '** (skg ghost (gnid d) (skgRepos (nodeRepo public))) d', false },
        { '** (skg unknown (gnid u))', false },
        { '** (skg restricted (gnid h))', false },
        { '** (skg bodyFolded node (gnid m) (skgRepos (nodeRepo public))) m', false },
        { '** (skg (gnid n) (skgRepos (nodeRepo public))) n', false },
        { '** (skg tombstone)', false },
        { '** (skg alias) an alias', true } }) do
        content_view_with(table.concat({
          '* (skg node (gnid x) (skgRepos (nodeRepo public))) x',
          case[1],
          '*** (skg node (gnid y) (skgRepos (nodeRepo public))) y' }, '\n'), '^%*%*%* ')
        assert.are.equal(case[2], run_action(action, { 'public', 'private' }),
                         case[1])
        assert.are.equal(case[2],
                         has_line('*** (skg node (skgRepos (nodeRepo private))) '),
                         case[1])
        vim.api.nvim_buf_delete(0, { force = true })
      end
      content_view_with('* placeholder')
    end)
  end

  it('inserts the new headline after the subtree, at its level', function ()
    -- nvim-orgmode alone, finding no file, put stars before the line.
    content_view_with(table.concat({
      '* (skg node (gnid x) (skgRepos (nodeRepo public))) x',
      '** (skg node (gnid y) (skgRepos (nodeRepo public))) y',
      'body of y',
      '*** (skg node (gnid z) (skgRepos (nodeRepo public))) z',
      '** (skg node (gnid w) (skgRepos (nodeRepo public))) w' }, '\n'), '^body')
    assert.is_false(run_action(actions[1], { 'public', 'private' }))
    assert.are.same({
      '* (skg node (gnid x) (skgRepos (nodeRepo public))) x',
      '** (skg node (gnid y) (skgRepos (nodeRepo public))) y',
      'body of y',
      '*** (skg node (gnid z) (skgRepos (nodeRepo public))) z',
      '** ',
      '** (skg node (gnid w) (skgRepos (nodeRepo public))) w' },
      vim.api.nvim_buf_get_lines(0, 0, -1, false))
    assert.are.equal(5, vim.api.nvim_win_get_cursor(0)[1])
  end)

  it('asks nothing after org_meta_return, as Emacs asks nothing after M-RET',
     function ()
    content_view_with('* (skg node (gnid x) (skgRepos (nodeRepo public))) x')
    assert.is_false(run_action('org_mappings.meta_return', { 'public', 'private' }))
    assert.is_true(has_line('* '))
  end)

  it('refuses to fill in minimal metadata without an owned skgrepo,'
     .. ' asking nothing', function ()
    -- Mirrors test-owned-repo-prompt-without-owned-repos-refuses.
    content_view_with('* x')
    local file = vim.fn.tempname() .. '.toml'
    vim.fn.writefile({ '[[repos]]', 'name = "foreign"', 'path = "theirs"',
                       'foreign = true' }, file)
    local real_path = config.config_file_path
    local real_input = vim.fn.input
    config.config_file_path = file
    vim.fn.input = function () error('asked for a skgrepo') end
    local ok, result = pcall(
      require('skg.request_repo').populate_minimal_node_metadata)
    config.config_file_path = real_path
    vim.fn.input = real_input
    os.remove(file)
    assert.is_false(ok)
    assert.are.equal('No owned skg repos found', result)
    assert.are.same({ '* x' }, vim.api.nvim_buf_get_lines(0, 0, -1, false))
  end)

  it('leaves a buffer that is no content view alone', function ()
    content_view_with('* (skg node (gnid x) (skgRepos (nodeRepo public))) x')
    vim.b.skg_content_view = nil
    assert.is_false(run_action(actions[1], { 'public', 'private' }))
    assert.is_true(has_line('* '))
  end)
end)
