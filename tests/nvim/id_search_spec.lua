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

  -- Emacs's backward search, from before point, finds a link only if
  -- it ends there.
  it('id_prev from inside a link, or just after it, goes to the ID'
     .. ' before it', function ()
    buffer_with(navigation_text)
    vim.api.nvim_win_set_cursor(0, { 2, 35 }) -- inside [[id:2]...
    id_search.id_prev()
    assert.are.same({ 2, 2 }, cursor())
    buffer_with({ '[[id:a][A]] mid [[id:b][B]] end' })
    vim.api.nvim_win_set_cursor(0, { 1, 27 }) -- just after the B link
    id_search.id_prev()
    assert.are.same({ 1, 0 }, cursor())
    vim.api.nvim_win_set_cursor(0, { 1, 28 }) -- a space after it
    id_search.id_prev()
    assert.are.same({ 1, 16 }, cursor())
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

  -- Mirrors test-skg-goto-follows-a-link-whose-label-holds-a-bracket.
  it("reads a link whose label holds a ']', and stops at it", function ()
    local line = '* (skg node (gnid mentioner)) '
      .. '[[id:mentioned][[Claude] a title]] and [[id:other][o]]'
    buffer_with(line)
    local in_label = line:find('a title', 1, true) + 2
    vim.api.nvim_win_set_cursor(0, { 1, in_label - 1 })
    local at_point = id_search.id_at_point()
    assert.are.equal('mentioned', at_point.id)
    assert.are.equal('[Claude] a title', at_point.label)
    assert.are.equal('mentioned', id_search.nearest_id().id)
    vim.api.nvim_win_set_cursor(
      0, { 1, line:find('[[id:other][', 1, true) + 11 })
    assert.are.equal('other', id_search.id_at_point().id)
    vim.api.nvim_win_set_cursor(0, { 1, 2 })
    id_search.id_next()
    assert.are.same({ 1, line:find('[[id:mentioned]', 1, true) - 1 },
                    vim.api.nvim_win_get_cursor(0))
    vim.api.nvim_win_set_cursor(0, { 1, #line - 1 })
    id_search.id_prev()
    assert.are.same({ 1, line:find('[[id:mentioned]', 1, true) - 1 },
                    vim.api.nvim_win_get_cursor(0))
  end)

  -- Mirrors the test-nearest-id-in-skg-file tests of
  -- test-skg-id-search.el.
  describe('in a .skg file', function ()
    local uuid_a = '11111111-1111-4111-8111-111111111111'
    local uuid_b = '22222222-2222-4222-8222-222222222222'

    ---The nearest ID of LINE in a buffer named as a .skg file, the
    ---cursor at the start of AT (or of the line).
    local function nearest_in_file (line, at)
      local buf = buffer_with({ line })
      vim.api.nvim_buf_set_name(buf, vim.fn.tempname() .. '.skg')
      local col = at and (line:find(at, 1, true) - 1) or 0
      vim.api.nvim_win_set_cursor(0, { 1, col })
      return id_search.nearest_id()
    end

    it('finds the one ID on the line from anywhere on it', function ()
      assert.are.equal(uuid_a, nearest_in_file('pid: ' .. uuid_a, 'pid:').id)
      assert.are.equal(uuid_a, nearest_in_file('pid: ' .. uuid_a, ' ' .. uuid_a).id)
    end)

    it('picks the closest when every ID is on one side', function ()
      local line = 'x ' .. uuid_a .. ' ' .. uuid_b .. ' tail'
      assert.are.equal(uuid_b, nearest_in_file(line, 'tail').id)
      assert.are.equal(uuid_a, nearest_in_file(line).id)
    end)

    it('is ambiguous between two IDs, and goto says so', function ()
      assert.are.equal(id_search.ambiguous,
        nearest_in_file('x ' .. uuid_a .. ' gap ' .. uuid_b, 'gap'))
      local shown, real_notify = nil, vim.notify
      vim.notify = function (text) shown = text end
      local sent = id_search.goto_most_focused()
      vim.notify = real_notify
      assert.is_false(sent)
      assert.are.equal(
        'Point sits between IDs; move onto (or nearer to) one.', shown)
    end)

    it('takes the ID at the cursor first', function ()
      assert.are.equal(uuid_a, nearest_in_file(
        'x ' .. uuid_a .. ' ' .. uuid_b, '1111-4111').id)
    end)
  end)

  it("reads 'a.skg-x' and 'a.skg_x' as naming the file a.skg, as Org's"
     .. ' word boundary does', function ()
    for _, line in ipairs({ 'see a.skg-x', 'see a.skg_x' }) do
      buffer_with({ line })
      vim.api.nvim_win_set_cursor(0, { 1, 4 })
      assert.are.equal('a', id_search.id_at_point().id)
    end
    buffer_with({ 'see a.skgx' })
    vim.api.nvim_win_set_cursor(0, { 1, 4 })
    assert.is_nil(id_search.id_at_point())
  end)

  it('reads the gnid and repo of a ghost', function ()
    local sexp = require('skg.sexpr.parse').read(
      '(skg ghost (gnid gone) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed)))')
    -- Mirrors test-skg-id-and-repo-of-a-ghost.
    assert.is_true(id_search.metadata_sexp_contains_id_p(sexp))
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

  it("reads whole a label that holds a ']'", function ()
    assert.are.equal('[Claude] a title and two',
      id_search.replace_links_with_labels(
        '[[id:1][[Claude] a title]] and [[id:2][two]]'))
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

  it('says no headline carries an empty ID, and is silent on Esc',
     function ()
    buffer_with(text)
    local shown, real_notify, real_input = {}, vim.notify, vim.fn.input
    vim.notify = function (message) table.insert(shown, message) end
    vim.fn.input = function (opts) return opts.cancelreturn end
    local after_esc = id_search.goto_viewnode_id()
    vim.fn.input = function () return '' end
    local after_empty = id_search.goto_viewnode_id()
    vim.notify, vim.fn.input = real_notify, real_input
    assert.is_nil(after_esc)
    assert.is_nil(after_empty)
    assert.are.same({ 'No headline here carries viewnode ID ' }, shown)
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

-- Mirrors test-skg-gotos-ask-to-reuse-the-occurrence-they-name.
describe('skg.id_search gotos', function ()
  local content_view = require('skg.single_root_content_view')

  it('ask to reuse the occurrence they name', function ()
    local real_request = content_view.request_single_root_content_view_from_id
    local real_notify = vim.notify
    local asked = {}
    content_view.request_single_root_content_view_from_id =
      function (gnid, _, _, _, reuse_occurrence)
        table.insert(asked, { gnid, reuse_occurrence or 'root' }) end
    vim.notify = function () end
    buffer_with({ '* (skg node (gnid 1)) one' }, 1)
    assert.is_true(id_search.goto_most_focused())
    assert.is_true(id_search.goto_least_focused())
    assert.is_true(id_search.goto_as_root())
    assert.is_true(id_search.goto_by_id('2'))
    assert.is_true(id_search.goto_by_id('2', true))
    content_view.request_single_root_content_view_from_id = real_request
    vim.notify = real_notify
    assert.are.same({ { '1', 'most-focused' }, { '1', 'least-focused' },
                      { '1', 'root' }, { '2', 'most-focused' },
                      { '2', 'root' } }, asked)
  end)
end)

-- Mirrors the "And close this" tests of tests/elisp/test-skg-id-search.el.
describe('skg.id_search goto_then_close', function ()
  local content_view = require('skg.single_root_content_view')
  local goto_git = require('skg.goto_git')
  local real_request, real_notify, real_input, real_file_path
  local requested

  before_each(function ()
    real_request = content_view.request_single_root_content_view_from_id
    real_notify, real_input = vim.notify, vim.fn.input
    real_file_path = goto_git.request_file_path
    requested = {}
    content_view.request_single_root_content_view_from_id =
      function (gnid) table.insert(requested, gnid) end
    vim.notify = function () end
  end)

  after_each(function ()
    content_view.request_single_root_content_view_from_id = real_request
    vim.notify, vim.fn.input = real_notify, real_input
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
    id_search.goto_most_focused_and_close_this()
    assert.are.same({}, requested)
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('closes a clean buffer without asking once it has gone', function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.fn.input = function () error('asked about a clean buffer') end
    id_search.goto_most_focused_and_close_this()
    assert.are.same({ '1' }, requested)
    assert.is_false(vim.api.nvim_buf_is_valid(buf))
  end)

  it('closes no window as it closes the buffer', function ()
    -- As Emacs's 'kill-buffer': each window showing it shows another.
    vim.cmd('silent! only!')
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.cmd('split')
    id_search.goto_most_focused_and_close_this()
    assert.is_false(vim.api.nvim_buf_is_valid(buf))
    assert.are.equal(2, #vim.api.nvim_tabpage_list_wins(0))
    vim.cmd('silent! only!')
  end)

  it('asks about unsaved edits, yes or no, and keeps the buffer on no',
     function ()
    for _, answer in ipairs({ 'no', 'yes' }) do
      requested = {}
      local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
      vim.bo[buf].modified = true
      local asked = nil
      vim.fn.input = function (opts) asked = opts.prompt return answer end
      id_search.goto_most_focused_and_close_this()
      assert.are.same({ '1' }, requested)
      assert.are.equal(
        'This view has unsaved edits. Close it anyway? (yes or no) ', asked)
      assert.are.equal(answer ~= 'yes', vim.api.nvim_buf_is_valid(buf))
      if vim.api.nvim_buf_is_valid(buf) then
        vim.api.nvim_buf_delete(buf, { force = true }) end
    end
  end)

  it('does nothing after Esc at the question, as after C-g in Emacs',
     function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.bo[buf].modified = true
    vim.fn.input = function (opts) return opts.cancelreturn end
    id_search.goto_most_focused_and_close_this()
    assert.are.same({}, requested)
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('asks nothing about a buffer with nothing to save', function ()
    local buf = buffer_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.bo[buf].buftype = 'nofile'
    vim.bo[buf].modified = true
    vim.fn.input = function () error('asked about a buffer with nothing to save') end
    id_search.goto_most_focused_and_close_this()
    assert.are.same({ '1' }, requested)
    assert.is_false(vim.api.nvim_buf_is_valid(buf))
  end)

  it("names a kept file's buffer by the file's name alone", function ()
    local file = vim.fn.tempname() .. '-kept.org'
    vim.fn.writefile({ '* (skg node (gnid 1)) one' }, file)
    vim.cmd.edit(vim.fn.fnameescape(file))
    local buf = vim.api.nvim_get_current_buf()
    vim.api.nvim_buf_set_lines(buf, 1, 1, false, { 'edited' })
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    local shown = {}
    vim.notify = function (message) table.insert(shown, message) end
    vim.fn.input = function () return 'no' end
    id_search.goto_most_focused_and_close_this()
    assert.are.equal('Kept ' .. vim.fn.fnamemodify(file, ':t')
                     .. ': it has unsaved edits', shown[#shown])
    vim.api.nvim_buf_delete(buf, { force = true })
    os.remove(file)
  end)

  it('asks for the ID before asking about closing', function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.bo[buf].modified = true
    local prompts = {}
    vim.fn.input = function (opts)
      table.insert(prompts, opts.prompt)
      return #prompts == 1 and '7' or 'no' end
    id_search.goto_by_id_and_close_this()
    assert.are.same({ 'Node ID: ',
                      'This view has unsaved edits. Close it anyway? (yes or no) ' },
                    prompts)
    assert.are.same({ '7' }, requested)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('asks before the request is sent', function ()
    local buf = view_with({ '* (skg node (gnid 1)) one' }, 1)
    vim.bo[buf].modified = true
    local requested_when_asked = nil
    vim.fn.input = function ()
      requested_when_asked = vim.deepcopy(requested) return 'no' end
    id_search.goto_most_focused_and_close_this()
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

-- Mirrors "skg-goto-most-focused on a file or web link" in tests/elisp/test-skg-id-search.el.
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

  -- An Org buffer holding LINES, as the views are.
  local function buffer_with (lines, line)
    local buf = helpers.buffer_with(lines, line)
    vim.bo[buf].filetype = 'org'
    return buf
  end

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
    assert.is_true(id_search.goto_most_focused())
    assert.are.same({ '1' }, requested)
    cursor_on('the file')
    assert.is_true(id_search.goto_most_focused())
    assert.are.same({ '1' }, requested)
    assert.are.equal(vim.fs.normalize(file),
                     vim.api.nvim_buf_get_name(0))
    vim.api.nvim_set_current_buf(view)
    cursor_on('[[file')
    id_search.goto_most_focused_and_close_this()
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
    assert.is_true(id_search.goto_most_focused())
    assert.are.same({ 'https://example.com/x' }, opened)
    cursor_on('two')
    id_search.goto_most_focused()
    assert.are.same({ '2' }, requested)
    cursor_on('run')
    assert.is_false(id_search.goto_most_focused())
    assert.are.same({ 'skg follows id:, file: and web links only.' },
                    { shown[#shown] })
    cursor_on(' [[id') -- the space just after the web link
    id_search.goto_most_focused()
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
      assert.is_false(id_search.goto_most_focused())
      assert.are.same({ 'skg follows id:, file: and web links only.' },
                      { shown[#shown] })
      id_search.goto_most_focused_and_close_this()
      assert.is_true(vim.api.nvim_buf_is_valid(view))
      assert.are.equal(view, vim.api.nvim_get_current_buf())
      assert.are.same({}, requested)
      vim.api.nvim_buf_delete(view, { force = true })
    end
  end)

  it('refuses elisp: and mailto: links, asking nothing, and keeps the view',
     function ()
    -- Mirrors test-skg-goto-refuses-other-link-types.
    local real_input, real_confirm = vim.fn.input, vim.fn.confirm
    vim.fn.input = function () error('Asked a question') end
    vim.fn.confirm = function () error('Asked a question') end
    for _, link in ipairs({ '[[shell:echo hi][see the spec]]',
                            '[[elisp:(message "x")][label]]',
                            '[[mailto:a@b.c][mail]]' }) do
      local view = buffer_with({ '* (skg node (gnid 1)) ' .. link .. ' here',
                                 '** (skg node (gnid 2)) a1' }, 1)
      vim.b[view].skg_view_id = 'test-view'
      vim.bo[view].modified = false
      cursor_on('[[')
      assert.is_false(id_search.goto_most_focused())
      assert.are.same({ 'skg follows id:, file: and web links only.' },
                      { shown[#shown] })
      id_search.goto_most_focused_and_close_this()
      assert.is_true(vim.api.nvim_buf_is_valid(view))
      assert.are.equal(view, vim.api.nvim_get_current_buf())
      assert.is_false(vim.bo[view].modified)
      assert.are.same({}, requested)
      assert.are.same({}, opened)
      vim.api.nvim_buf_delete(view, { force = true })
    end
    vim.fn.input, vim.fn.confirm = real_input, real_confirm
  end)

  it('only visits the file of a file link, a .pdf or one with a search',
     function ()
    -- Mirrors test-skg-goto-on-a-file-link-only-visits-the-file.
    local dir = vim.fn.tempname()
    vim.fn.mkdir(dir, 'p')
    local pdf, txt = dir .. '/x.pdf', dir .. '/y.txt'
    vim.fn.writefile({ 'not really a pdf' }, pdf)
    vim.fn.writefile({ 'one', 'two' }, txt)
    local visited = {}
    for _, case in ipairs({ { '[[file:' .. pdf .. '][the pdf]]', pdf },
                            { '[[file:' .. txt .. '::two][search]]', txt } }) do
      local view = buffer_with({ '* (skg node (gnid 1)) ' .. case[1] }, 1)
      cursor_on('[[')
      assert.is_true(id_search.goto_most_focused())
      table.insert(visited, vim.api.nvim_buf_get_name(0))
      assert.are.equal(vim.fs.normalize(case[2]),
                       vim.api.nvim_buf_get_name(0))
      vim.api.nvim_buf_delete(0, { force = true })
      pcall(vim.api.nvim_buf_delete, view, { force = true })
    end
    assert.are.same({ vim.fs.normalize(pdf), vim.fs.normalize(txt) }, visited)
    assert.are.same({}, opened)
    assert.are.same({}, requested)
    vim.fn.delete(dir, 'rf')
  end)

  it('follows no link outside an Org buffer, as Emacs follows none',
     function ()
    local buf = helpers.buffer_with(
      { '* (skg node (gnid 1)) [[https://example.com/x][web]]' }, 1)
    cursor_on('web')
    assert.is_true(id_search.goto_most_focused())
    assert.are.same({}, opened)
    assert.are.same({ '1' }, requested)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it("reads a relative file link against the buffer's folder", function ()
    local folder = vim.fn.tempname()
    vim.fn.mkdir(folder, 'p')
    vim.fn.writefile({ 'linked' }, folder .. '/target.txt')
    vim.fn.writefile({ '* see [[file:target.txt][t]]' }, folder .. '/from.org')
    vim.cmd.edit(vim.fn.fnameescape(folder .. '/from.org'))
    vim.bo.filetype = 'org'
    cursor_on('[[')
    assert.is_true(id_search.goto_most_focused())
    assert.are.equal(vim.fs.normalize(folder .. '/target.txt'),
                     vim.api.nvim_buf_get_name(0))
    vim.cmd('silent! %bwipeout!')
    vim.fn.delete(folder, 'rf')
  end)

  it('opens an untyped target that looks like a path', function ()
    local file = vim.fn.tempname() .. '.txt'
    vim.fn.writefile({ 'linked' }, file)
    local view = buffer_with({ '* (skg node (gnid 1)) [[' .. file .. '][f]]' }, 1)
    cursor_on('[[')
    assert.is_true(id_search.goto_most_focused())
    assert.are.equal(vim.fs.normalize(file), vim.api.nvim_buf_get_name(0))
    vim.api.nvim_buf_delete(0, { force = true })
    pcall(vim.api.nvim_buf_delete, view, { force = true })
    os.remove(file)
  end)
end)
