-- Mirrors the navigation half of tests/elisp/test-skg-id-search.el
-- (the linkstack half is mirrored in linkstack_spec.lua) plus the
-- label-reduction cases of test-skg-search-make-link.el.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local id_search = require('skg.id_search')

local navigation_text = table.concat({
  '* no id',
  '* (skg node (gnid 1)) 1 has a [[id:2][link to 2]]',
  '* (skg node (gnid 2)) 2',
  '* no id',
  '' }, '\n')

local buffer_with = helpers.buffer_with

local function cursor ()
  return vim.api.nvim_win_get_cursor(0)
end

describe('skg.id_search navigation', function ()
  after_each(function ()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('id_next hops metadata, link, metadata, then stays', function ()
    buffer_with(navigation_text)
    id_search.id_next()
    assert.are.same({ 2, 2 }, cursor())  -- line 2's (skg
    id_search.id_next()
    assert.are.same({ 2, 30 }, cursor()) -- line 2's [[id:2...
    id_search.id_next()
    assert.are.same({ 3, 2 }, cursor())  -- line 3's (skg
    id_search.id_next()
    assert.are.same({ 3, 2 }, cursor())  -- nowhere further
  end)

  it('id_prev hops backward and then stays', function ()
    buffer_with(navigation_text)
    vim.api.nvim_win_set_cursor(0, { 5, 0 })
    id_search.id_prev()
    assert.are.same({ 3, 2 }, cursor())
    id_search.id_prev()
    assert.are.same({ 2, 30 }, cursor())
    id_search.id_prev()
    assert.are.same({ 2, 2 }, cursor())
    id_search.id_prev()
    assert.are.same({ 2, 2 }, cursor())
  end)

  it('finds the nearest id from anywhere on the line', function ()
    buffer_with(navigation_text)
    -- From title text before the link: the probe order (point, then
    -- next-on-line, then previous) finds the link first, exactly as
    -- the elisp skg-nearest-id would.
    vim.api.nvim_win_set_cursor(0, { 2, 25 })
    local hit = id_search.nearest_id()
    assert.are.equal('2', hit.id)
    -- The cursor is restored.
    assert.are.same({ 2, 25 }, cursor())
    -- From a spot with nothing after it on the line, the metadata id
    -- behind point wins.
    vim.api.nvim_win_set_cursor(0, { 3, 23 })
    assert.are.equal('2', id_search.nearest_id().id)
    vim.api.nvim_win_set_cursor(0, { 1, 3 })
    assert.is_nil(id_search.nearest_id())
  end)

  it('recognizes UUIDs, filenames, links and metadata at point',
     function ()
    buffer_with(table.concat({
      'raw 3861db2c-7f16-4814-b403-52b5e05d5e0a uuid',
      'file 557a869b-02ba-4c59-a5d3-5fb469a12353.skg here',
      '* (skg node (gnid meta-id)) title with [[id:link-id][lab]]' },
      '\n'))
    vim.api.nvim_win_set_cursor(0, { 1, 10 })
    assert.are.equal('3861db2c-7f16-4814-b403-52b5e05d5e0a',
                     id_search.id_at_point().id)
    vim.api.nvim_win_set_cursor(0, { 2, 10 })
    assert.are.equal('557a869b-02ba-4c59-a5d3-5fb469a12353',
                     id_search.id_at_point().id)
    vim.api.nvim_win_set_cursor(0, { 3, 5 }) -- inside metadata
    assert.are.equal('meta-id', id_search.id_at_point().id)
    vim.api.nvim_win_set_cursor(0, { 3, 42 }) -- inside the link
    assert.are.equal('link-id', id_search.id_at_point().id)
  end)

  it('reads the gnid and repo of a ghost', function ()
    local sexp = require('skg.sexpr.parse').read(
      '(skg ghost (gnid gone) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed)))')
    assert.are.equal('gone', id_search.extract_id_from_metadata_sexp(sexp))
    assert.are.equal('main', id_search.extract_repo_from_metadata_sexp(sexp))
  end)
end)

describe('skg.id_search.replace_links_with_labels', function ()
  -- Mirrors the four label-reduction cases of
  -- test-skg-search-make-link.el.
  it('passes through text with no link', function ()
    assert.are.equal('plain text',
      id_search.replace_links_with_labels('plain text'))
  end)

  it('reduces a single link', function ()
    assert.are.equal('before label after',
      id_search.replace_links_with_labels(
        'before [[id:x][label]] after'))
  end)

  it('reduces multiple links', function ()
    assert.are.equal('one two',
      id_search.replace_links_with_labels(
        '[[id:1][one]] [[id:2][two]]'))
  end)

  it('reduces mixed text and links', function ()
    assert.are.equal('a b c d',
      id_search.replace_links_with_labels(
        'a [[id:1][b]] c [[id:2][d]]'))
  end)
end)

describe('skg.id_search.goto_viewnode_id', function ()
  -- Mirrors the test-skg-goto-viewnode-id tests of
  -- test-skg-id-search.el.
  local text = table.concat({
    '* (skg (vnid 0a) node (gnid 1) (skgRepos (nodeRepo main))) 1',
    '** (skg (vnid 0bc) node (gnid 2) (skgRepos (nodeRepo main))) 2',
    '** (skg (vnid 0b) node (gnid 3) (skgRepos (nodeRepo main))) 3',
    'body text mentioning (vnid 0d)',
    '* (skg node (gnid 4) (skgRepos (nodeRepo main))) 4 typed',
    '' }, '\n')

  after_each(function ()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('moves to the headline carrying the ID, opening its fold', function ()
    buffer_with(text)
    vim.wo.foldmethod = 'manual'
    vim.cmd('2,4fold')
    assert.are_not.equal(-1, vim.fn.foldclosed(3))
    assert.are.equal(3, id_search.goto_viewnode_id('0b'))
    assert.are.same({ 3, 0 }, cursor())
    assert.are.equal(-1, vim.fn.foldclosed(3))
  end)

  it('stays put when no headline carries the ID', function ()
    buffer_with(text)
    vim.api.nvim_win_set_cursor(0, { 5, 2 })
    for _, absent in ipairs({ '0d', 'zz', '0' }) do
      assert.is_nil(id_search.goto_viewnode_id(absent))
      assert.are.same({ 5, 2 }, cursor())
    end
  end)

  it("is bound to '<localleader>gv', which messages name for C-c g v",
     function ()
    local keymaps = require('skg.keymaps')
    local by_lhs = {}
    for _, binding in ipairs(keymaps.content_view_bindings) do
      by_lhs[binding[1]] = binding[2]
    end
    assert.are.equal('GotoViewnodeId', by_lhs['gv'])
    assert.are.equal('goto_viewnode_id',
                     keymaps.commands.GotoViewnodeId.fn)
    assert.are.equal(
      '- viewnode ID: 0b. To find it: <localleader>gv 0b',
      require('skg.messages').with_neovim_bindings(
        '- viewnode ID: 0b. To find it: C-c g v 0b'))
  end)
end)

-- Mirrors the "And close this" tests of tests/elisp/test-skg-id-search.el.
describe('skg.id_search goto_then_close', function ()
  local content_view = require('skg.single_root_content_view')
  local goto_git = require('skg.goto_git')
  local real_request, real_notify, real_confirm, real_file_path
  local requested

  before_each(function ()
    real_request = content_view.request_single_root_content_view_from_id
    real_notify, real_confirm = vim.notify, vim.fn.confirm
    real_file_path = goto_git.request_file_path
    requested = {}
    content_view.request_single_root_content_view_from_id =
      function (gnid) table.insert(requested, gnid) end
    vim.notify = function () end
  end)

  after_each(function ()
    content_view.request_single_root_content_view_from_id = real_request
    vim.notify, vim.fn.confirm = real_notify, real_confirm
    goto_git.request_file_path = real_file_path
  end)

  ---A fresh view buffer holding LINES, the cursor on line LINE.
  local function view_with (lines, line)
    local buf = buffer_with(lines, line)
    vim.b[buf].skg_view_id = 'test-view'
    vim.bo[buf].modified = false
    return buf
  end

  it('keeps the buffer when the line has no ID', function ()
    local buf = view_with({ '* (skg node (gnid 0)) zero',
                            '** an alias, without metadata' }, 2)
    id_search.goto_and_close_this()
    assert.are.same({}, requested)
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('closes a clean buffer without asking once it has gone', function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.fn.confirm = function () error('asked about a clean buffer') end
    id_search.goto_and_close_this()
    assert.are.same({ '1' }, requested)
    assert.is_false(vim.api.nvim_buf_is_valid(buf))
  end)

  it('closes no window as it closes the buffer', function ()
    -- As Emacs's 'kill-buffer': each window showing it shows another.
    vim.cmd('silent! only!')
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.cmd('split')
    id_search.goto_and_close_this()
    assert.is_false(vim.api.nvim_buf_is_valid(buf))
    assert.are.equal(2, #vim.api.nvim_tabpage_list_wins(0))
    vim.cmd('silent! only!')
  end)

  it('asks about unsaved edits, and keeps the buffer on no', function ()
    for _, answer in ipairs({ 2, 1 }) do
      requested = {}
      local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
      vim.bo[buf].modified = true
      local asked = nil
      vim.fn.confirm = function (prompt) asked = prompt return answer end
      id_search.goto_and_close_this()
      assert.are.same({ '1' }, requested)
      assert.are.equal(
        'This view has unsaved edits. Close it anyway?', asked)
      assert.are.equal(answer ~= 1, vim.api.nvim_buf_is_valid(buf))
      if vim.api.nvim_buf_is_valid(buf) then
        vim.api.nvim_buf_delete(buf, { force = true }) end
    end
  end)

  it('asks before the request is sent', function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.bo[buf].modified = true
    local requested_when_asked = nil
    vim.fn.confirm = function ()
      requested_when_asked = vim.deepcopy(requested) return 2 end
    id_search.goto_and_close_this()
    assert.are.same({}, requested_when_asked)
    assert.are.same({ '1' }, requested)
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('closes the buffer after a goto by a typed ID', function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    id_search.goto_by_id_and_close_this('7')
    assert.are.same({ '7' }, requested)
    assert.is_false(vim.api.nvim_buf_is_valid(buf))
  end)

  it('sends nothing and closes nothing for a blank ID', function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    id_search.goto_by_id_and_close_this('')
    id_search.goto_by_id_and_close_this('  ')
    assert.are.same({}, requested)
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('keeps the buffer when the git goto finds no metadata', function ()
    local buf = view_with({ '* an alias, without metadata' }, 1)
    local path_requested = false
    goto_git.request_file_path = function () path_requested = true end
    goto_git.goto_in_git_and_close_this()
    goto_git.goto_in_git_parent_and_close_this()
    assert.is_false(path_requested)
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)
end)

-- Mirrors "skg-goto on a file or web link" in tests/elisp/test-skg-id-search.el.
describe('skg.id_search goto on a file or web link', function ()
  local content_view = require('skg.single_root_content_view')
  local real_request, real_notify, real_open
  local requested, opened, shown

  before_each(function ()
    real_request = content_view.request_single_root_content_view_from_id
    real_notify, real_open = vim.notify, vim.ui.open
    requested, opened, shown = {}, {}, {}
    content_view.request_single_root_content_view_from_id =
      function (gnid) table.insert(requested, gnid) end
    vim.notify = function (message) table.insert(shown, message) end
    vim.ui.open = function (url) table.insert(opened, url) end
  end)

  after_each(function ()
    content_view.request_single_root_content_view_from_id = real_request
    vim.notify, vim.ui.open = real_notify, real_open
  end)

  ---Put the cursor on the first byte of NEEDLE in the current line.
  local function cursor_on (needle)
    local col = vim.api.nvim_get_current_line():find(needle, 1, true)
    vim.api.nvim_win_set_cursor(0, { 1, col - 1 })
  end

  it('opens a file link, and visits the node from elsewhere on the line',
     function ()
    local file = vim.fn.tempname() .. '.txt'
    vim.fn.writefile({ 'linked' }, file)
    local view = buffer_with({ '* (skg node (gnid 1)) see [[file:'
                               .. file .. '][the file]] here' }, 1)
    vim.b[view].skg_view_id = 'test-view'
    vim.bo[view].modified = false
    cursor_on('see')
    assert.is_true(id_search.goto_id_near_point())
    assert.are.same({ '1' }, requested)
    cursor_on('the file')
    assert.is_true(id_search.goto_id_near_point())
    assert.are.same({ '1' }, requested)
    assert.are.equal(vim.fs.normalize(file),
                     vim.api.nvim_buf_get_name(0))
    vim.api.nvim_set_current_buf(view)
    cursor_on('[[file')
    id_search.goto_and_close_this()
    assert.is_false(vim.api.nvim_buf_is_valid(view))
    assert.are.equal(vim.fs.normalize(file),
                     vim.api.nvim_buf_get_name(0))
    vim.api.nvim_buf_delete(0, { force = true })
    os.remove(file)
  end)

  it('opens a web link, visits an id link, and refuses other types',
     function ()
    local buf = buffer_with({ '* (skg node (gnid 1)) [[https://example.com/x][web]]'
                              .. ' [[id:2][two]] [[shell:ls][run]] end' }, 1)
    cursor_on('web')
    assert.is_true(id_search.goto_id_near_point())
    assert.are.same({ 'https://example.com/x' }, opened)
    cursor_on('two')
    id_search.goto_id_near_point()
    assert.are.same({ '2' }, requested)
    cursor_on('run')
    assert.is_false(id_search.goto_id_near_point())
    assert.are.same({ 'skg follows id:, file: and web links only.' },
                    { shown[#shown] })
    cursor_on(' [[id') -- the space just after the web link
    id_search.goto_id_near_point()
    assert.are.same({ 'https://example.com/x' }, opened)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('refuses an untyped target that is no path, and keeps the view',
     function ()
    for _, link in ipairs({ '[[*a1]]', '[[some fuzzy text]]',
                            '[[file+sys:/tmp/x.pdf][pdf]]' }) do
      local view = buffer_with({ '* (skg node (gnid 1)) ' .. link .. ' here' }, 1)
      vim.b[view].skg_view_id = 'test-view'
      vim.bo[view].modified = false
      cursor_on('[[')
      assert.is_false(id_search.goto_id_near_point())
      assert.are.same({ 'skg follows id:, file: and web links only.' },
                      { shown[#shown] })
      id_search.goto_and_close_this()
      assert.is_true(vim.api.nvim_buf_is_valid(view))
      assert.are.equal(view, vim.api.nvim_get_current_buf())
      assert.are.same({}, requested)
      vim.api.nvim_buf_delete(view, { force = true })
    end
  end)

  it('opens an untyped target that looks like a path', function ()
    local file = vim.fn.tempname() .. '.txt'
    vim.fn.writefile({ 'linked' }, file)
    local view = buffer_with({ '* (skg node (gnid 1)) [[' .. file .. '][f]]' }, 1)
    cursor_on('[[')
    assert.is_true(id_search.goto_id_near_point())
    assert.are.equal(vim.fs.normalize(file), vim.api.nvim_buf_get_name(0))
    vim.api.nvim_buf_delete(0, { force = true })
    pcall(vim.api.nvim_buf_delete, view, { force = true })
    os.remove(file)
  end)
end)
