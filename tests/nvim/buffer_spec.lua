-- Mirrors the applicable parts of tests/elisp/test-skg-close-all.el
-- and test-skg-view-id-persistence.el (whose permanent-local
-- concerns mostly dissolve here: vim.b survives filetype changes by
-- construction), plus the buffer-naming helpers of skg-buffer.el.

local buffer = require('skg.buffer')

describe('skg.buffer naming', function ()
  it('extracts the top headline title, metadata stripped', function ()
    assert.are.equal('hello world',
      buffer.extract_top_headline_title(
        '* (skg node (gnid abc) (skgRepos (nodeRepo main))) hello world\n** child'))
    assert.are.equal('plain title',
      buffer.extract_top_headline_title('* plain title'))
    assert.is_nil(buffer.extract_top_headline_title('no headline here'))
  end)

  it('shortens id links in buffer names', function ()
    assert.are.equal('[[label]] rest',
      buffer.normalize_id_links('[[id:abc][label]] rest'))
    assert.are.equal('[[[Claude] a title]] and [[two]]',
      buffer.normalize_id_links(
        '[[id:1][[Claude] a title]] and [[id:2][two]]'))
  end)

  it('sanitizes and truncates names', function ()
    assert.are.equal('a b',
      buffer.sanitize_buffer_name('  a\nb  '))
    local long = string.rep('x', 100)
    local sanitized = buffer.sanitize_buffer_name(long)
    assert.are.equal(80, #sanitized)
    assert.are.equal('...', sanitized:sub(-3))
  end)

  it('truncates names by characters, never splitting one', function ()
    -- Emacs's 'substring' counts characters.
    local sanitized = buffer.sanitize_buffer_name(string.rep('é', 100))
    assert.are.equal(string.rep('é', 77) .. '...', sanitized)
    assert.are.equal(string.rep('é', 80),
                     buffer.sanitize_buffer_name(string.rep('é', 80)))
  end)

  it('names content views from their title', function ()
    assert.are.equal('skg://my title',
      buffer.content_view_buffer_name(
        '* (skg node (gnid x)) my title\nbody'))
    assert.has_error(function ()
      buffer.content_view_buffer_name('not org at all') end)
  end)

  it('names search buffers from the terms', function ()
    assert.are.equal('skg://?dog cat',
                     buffer.search_buffer_name('dog cat'))
  end)
end)

describe('skg.buffer lifecycle and registry', function ()
  local function wipe_skg_buffers ()
    for _, buf in ipairs(buffer.all_skg_buffers()) do
      vim.bo[buf].modified = false
      pcall(vim.api.nvim_buf_delete, buf, { force = true })
    end
  end

  before_each(function ()
    require('skg.herald_rules').install_rules(
      require('skg.sexpr.parse').read('(skg node (gnid))'))
    wipe_skg_buffers()
  end)
  after_each(wipe_skg_buffers)

  it('opens a view buffer with view_id, filetype and clean state',
     function ()
    local buf = buffer.open_org_buffer_from_text(
      '* (skg node (gnid x)) t\n** child', 'skg://t', 'view_id-1')
    assert.are.equal('view_id-1', vim.b[buf].skg_view_id)
    assert.are.equal('org', vim.bo[buf].filetype)
    assert.are.equal('acwrite', vim.bo[buf].buftype)
    assert.is_false(vim.bo[buf].modified)
    assert.are.equal(buf, vim.api.nvim_get_current_buf())
  end)

  it('acts on the fold and focus atoms of the text it opens', function ()
    -- As a save's whole redraw does: 'folded' closes the parent's fold,
    -- 'bodyFolded' the body's, 'focused' places the cursor, and no atom
    -- stays in the buffer or its baseline.
    local buf = buffer.open_org_buffer_from_text(table.concat({
      '* (skg node (gnid a)) a',
      '** (skg focused folded node (gnid b)) b',
      '* (skg bodyFolded node (gnid c)) c',
      'c body',
      'c body 2' }, '\n'), 'skg://t', 'view_id-1')
    local stripped = table.concat({
      '* (skg node (gnid a)) a',
      '** (skg node (gnid b)) b',
      '* (skg node (gnid c)) c',
      'c body',
      'c body 2' }, '\n')
    assert.are.equal(stripped, buffer.text(buf))
    assert.are.equal(stripped, vim.b[buf].skg_clean_baseline)
    assert.is_false(vim.bo[buf].modified)
    assert.are.equal(1, vim.fn.foldclosed(2))
    assert.are.equal(-1, vim.fn.foldclosed(3))
    assert.are.equal(4, vim.fn.foldclosed(4))
    assert.are.equal(2, vim.api.nvim_win_get_cursor(0)[1])
  end)

  it('leaves no space after the metadata of an untitled headline whose'
     .. ' atom it strips', function ()
    -- As a whole redraw does (test-whole-redraw-strips-fold-atoms).
    local buf = buffer.open_org_buffer_from_text(table.concat({
      '* (skg node (gnid a)) a',
      '** (skg folded followsFolder)',
      '** (skg focused mirroredContentFolder)' }, '\n'),
      'skg://untitled', 'view_id-untitled')
    assert.are.same({ '* (skg node (gnid a)) a',
                      '** (skg followsFolder)',
                      '** (skg mirroredContentFolder)' },
                    vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    assert.are.equal(3, vim.api.nvim_win_get_cursor(0)[1])
  end)

  -- The next three mirror test-skg-view-id-persistence.el's.
  it('gives a same-name view a numeric suffix, overwriting nothing',
     function ()
    local first = buffer.open_org_buffer_from_text(
      '* first', 'skg://same-title', 'view_id-first')
    vim.api.nvim_buf_set_lines(first, 1, 1, false, { 'unsaved edit' })
    local second = buffer.open_org_buffer_from_text(
      '* second', 'skg://same-title', 'view_id-second')
    assert.are_not.equal(first, second)
    assert.are.equal('skg://same-title', vim.api.nvim_buf_get_name(first))
    assert.are.equal('skg://same-title<2>',
                     vim.api.nvim_buf_get_name(second))
    assert.are.equal('* first\nunsaved edit', buffer.text(first))
    assert.is_true(vim.bo[first].modified)
    assert.are.equal('view_id-first', vim.b[first].skg_view_id)
    assert.are.equal('* second', buffer.text(second))
    assert.are.equal('view_id-second', vim.b[second].skg_view_id)
  end)

  local function cooking_view (skgrepo, view_id)
    return buffer.open_org_buffer_from_text(
      string.format(
        '* (skg node (gnid %s) (skgRepos (nodeRepo %s))) cooking',
        view_id, skgrepo),
      'skg://cooking', view_id)
  end
  local function name (buf) return vim.api.nvim_buf_get_name(buf) end

  it('names same-title views of different skgrepos with their skgrepos'
     .. ' first', function ()
    local public = cooking_view('public', 'view-id-public')
    assert.are.equal('skg://cooking', name(public))
    local cheese = cooking_view('Cheese', 'view-id-cheese')
    assert.are.equal('skg://[public] cooking', name(public))
    assert.are.equal('skg://[Cheese] cooking', name(cheese))
    assert.are.equal('view-id-public', vim.b[public].skg_view_id)
    assert.are.equal('view-id-cheese', vim.b[cheese].skg_view_id)
    -- The old name is free again.
    assert.is_nil(buffer.buffer_named('skg://cooking'))
  end)

  it('takes the skgrepo off when the titles no longer meet', function ()
    local public = cooking_view('public', 'view-id-public')
    local cheese = cooking_view('Cheese', 'view-id-cheese')
    assert.are.equal('skg://[public] cooking', name(public))
    vim.api.nvim_buf_delete(cheese, { force = true })
    assert.are.equal('skg://cooking', name(public))
    -- And it comes back with the next clash.
    cheese = cooking_view('Cheese', 'view-id-cheese-2')
    assert.are.equal('skg://[public] cooking', name(public))
    assert.are.equal('skg://[Cheese] cooking', name(cheese))
  end)

  it('numbers two views of one skgrepo, under the prefix and without it',
     function ()
    local first = cooking_view('public', 'view-id-1')
    local second = cooking_view('public', 'view-id-2')
    assert.are.equal('skg://cooking', name(first))
    assert.are.equal('skg://cooking<2>', name(second))
    local other = cooking_view('Cheese', 'view-id-3')
    assert.are.equal('skg://[public] cooking', name(first))
    assert.are.equal('skg://[public] cooking<2>', name(second))
    assert.are.equal('skg://[Cheese] cooking', name(other))
    vim.api.nvim_buf_delete(other, { force = true })
    assert.are.equal('skg://cooking', name(first))
    assert.are.equal('skg://cooking<2>', name(second))
  end)

  it('leaves a view of another title, or of no known skgrepo, alone',
     function ()
    local baking = buffer.open_org_buffer_from_text(
      '* (skg node (gnid b) (skgRepos (nodeRepo public))) baking',
      'skg://baking', 'view-id-baking')
    local unknown = buffer.open_org_buffer_from_text(
      '* cooking', 'skg://cooking', 'view-id-u')
    local public = cooking_view('public', 'view-id-public')
    local cheese = cooking_view('Cheese', 'view-id-cheese')
    assert.are.equal('skg://baking', name(baking))
    assert.are.equal('skg://cooking', name(unknown))
    assert.are.equal('skg://[public] cooking', name(public))
    assert.are.equal('skg://[Cheese] cooking', name(cheese))
  end)

  it('does not erase an unrelated buffer of the same name', function ()
    local unrelated = vim.api.nvim_create_buf(true, true)
    vim.api.nvim_buf_set_name(unrelated, 'skg://occupied-title')
    vim.api.nvim_buf_set_lines(unrelated, 0, -1, false, { 'keep me' })
    local opened = buffer.open_org_buffer_from_text(
      '* (skg node (gnid x) (skgRepos (nodeRepo public))) occupied title',
      'skg://occupied-title', 'view-id-new')
    assert.are_not.equal(unrelated, opened)
    assert.are.equal('skg://occupied-title<2>',
                     vim.api.nvim_buf_get_name(opened))
    assert.are.equal('keep me', buffer.text(unrelated))
    assert.is_nil(vim.b[unrelated].skg_view_id)
    vim.api.nvim_buf_delete(unrelated, { force = true })
  end)

  it('refills the buffer of a search run again', function ()
    local first = buffer.open_org_buffer_from_text(
      '* t\nold', 'skg://?t', 'search:t')
    local second = buffer.open_org_buffer_from_text(
      '* t\nnew', 'skg://?t', 'search:t')
    assert.are.equal(first, second)
    assert.are.equal('* t\nnew', buffer.text(second))
  end)

  it('finds buffers by view_id', function ()
    local buf = buffer.open_org_buffer_from_text(
      '* t', 'skg://t', 'view_id-findme')
    assert.are.equal(buf, buffer.find_buffer_by_view_id('view_id-findme'))
    assert.is_nil(buffer.find_buffer_by_view_id('no-such-view_id'))
  end)

  it('generates fresh uuids when no view_id is supplied', function ()
    local buf = buffer.open_org_buffer_from_text(
      '* t2', 'skg://t2', nil)
    local view_id = vim.b[buf].skg_view_id
    assert.is_truthy(view_id:match(
      '^%x%x%x%x%x%x%x%x%-%x%x%x%x%-4%x%x%x%-%x%x%x%x%-%x+$'))
  end)

  it('the view_id survives a filetype change', function ()
    -- The analog of permanent-local persistence across mode changes.
    local buf = buffer.open_org_buffer_from_text(
      '* t3', 'skg://t3', 'view_id-3')
    vim.bo[buf].filetype = 'text'
    vim.bo[buf].filetype = 'org'
    assert.are.equal('view_id-3', vim.b[buf].skg_view_id)
  end)

  -- Mirrors test-view-id-survives-erase-and-insert.
  it('the view_id survives its text being replaced', function ()
    local buf = buffer.open_org_buffer_from_text(
      '* hello', 'skg://erase', 'view-id-erase')
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                               { '* completely new content' })
    assert.are.equal('view-id-erase', vim.b[buf].skg_view_id)
    require('skg.redraw_whole_view').replace_buffer_with_new_content(
      buf, '* (skg node (gnid y)) redrawn content')
    assert.are.equal('* (skg node (gnid y)) redrawn content',
                     buffer.text(buf))
    assert.are.equal('view-id-erase', vim.b[buf].skg_view_id)
  end)

  -- Mirrors test-view-id-gone-after-kill-and-recreate.
  it('a buffer made anew under a dead view\'s name has no view_id',
     function ()
    local buf = buffer.open_org_buffer_from_text(
      '* hello', 'skg://recreate', 'view-id-old')
    buffer.kill_buffer(buf)
    local new_buf = vim.api.nvim_create_buf(true, true)
    vim.api.nvim_buf_set_name(new_buf, 'skg://recreate')
    assert.is_nil(vim.b[new_buf].skg_view_id)
    assert.is_nil(vim.b[new_buf].skg_content_view)
    assert.is_false(buffer.buffer_p(new_buf))
    assert.is_nil(buffer.find_buffer_by_view_id('view-id-old'))
    vim.api.nvim_buf_delete(new_buf, { force = true })
  end)

  -- Mirrors test-view-id-survives-revert-buffer, through skg's own
  -- revert, 'revert_to_clean_baseline'.
  it('the view_id survives a revert to the clean baseline', function ()
    local buf = buffer.open_org_buffer_from_text(
      '* hello', 'skg://revert', 'view-id-revert')
    vim.api.nvim_buf_set_lines(buf, 1, 1, false, { 'edit' })
    buffer.revert_to_clean_baseline(buf)
    assert.are.equal('* hello', buffer.text(buf))
    assert.is_false(vim.bo[buf].modified)
    assert.are.equal('view-id-revert', vim.b[buf].skg_view_id)
  end)

  -- Mirrors test-view-id-survives-rename-buffer.
  it('the view_id survives the user renaming the buffer', function ()
    local buf = buffer.open_org_buffer_from_text(
      '* hello', 'skg://rename', 'view-id-rename')
    vim.api.nvim_buf_set_name(buf, 'skg://renamed')
    assert.are.equal('skg://renamed', vim.api.nvim_buf_get_name(buf))
    assert.are.equal('view-id-rename', vim.b[buf].skg_view_id)
    assert.are.equal(buf, buffer.find_buffer_by_view_id('view-id-rename'))
  end)

  it('close_all spares a real file the user merely opened', function ()
    -- Mirrors test-skg-close-all.el's core concern.
    local view = buffer.open_org_buffer_from_text(
      '* doomed', 'skg://doomed', 'view_id-doomed')
    local file_buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_name(file_buf, vim.fn.tempname() .. '.skg.org')
    vim.api.nvim_buf_set_lines(file_buf, 0, -1, false,
      { '* (skg node (gnid real)) looks skg-ish but is a file' })
    vim.bo[file_buf].filetype = 'org'
    buffer.close_all_skg_buffers()
    assert.is_false(vim.api.nvim_buf_is_valid(view))
    assert.is_true(vim.api.nvim_buf_is_valid(file_buf))
    vim.api.nvim_buf_delete(file_buf, { force = true })
  end)

  it('close_all keeps the window layout, as killing buffers does in'
     .. ' Emacs', function ()
    vim.cmd('silent! only!')
    local other = vim.api.nvim_create_buf(true, true)
    vim.api.nvim_set_current_buf(other)
    local a = buffer.open_org_buffer_from_text('* a', 'skg://a', 'view_id-a')
    vim.cmd('split')
    buffer.open_org_buffer_from_text('* b', 'skg://b', 'view_id-b')
    assert.are.equal(2, #vim.api.nvim_tabpage_list_wins(0))
    buffer.close_all_skg_buffers()
    assert.are.equal(2, #vim.api.nvim_tabpage_list_wins(0))
    assert.is_false(vim.api.nvim_buf_is_valid(a))
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      assert.is_false(buffer.buffer_p(vim.api.nvim_win_get_buf(window))) end
    vim.cmd('silent! only!')
    vim.api.nvim_buf_delete(other, { force = true })
  end)

  it('close_all closes the follow-confirmation buffer too', function ()
    -- Emacs's is in skg-content-view-mode, which skg-buffer-p counts.
    local source = buffer.open_org_buffer_from_text(
      '* (skg node (gnid s)) source', 'skg://source', 'view_id-source')
    local confirmation = require('skg.save.confirmations')
      .show_follow_confirmation('* (skg node (gnid s)) source', source)
    buffer.close_all_skg_buffers()
    assert.is_false(vim.api.nvim_buf_is_valid(confirmation))
  end)

  it('captures clean baselines and allows multiple dirty views', function ()
    local asked = 0
    local picker = require('skg.picker')
    local real_confirm = picker.yes_or_no
    picker.yes_or_no = function () asked = asked + 1 return true end
    local first = buffer.open_org_buffer_from_text(
      '* one', 'skg://one', 'view_id-one')
    assert.are.equal('* one', vim.b[first].skg_clean_baseline)
    vim.api.nvim_buf_set_lines(first, 1, 1, false, { 'edited' })
    vim.wait(100, function () return false end) -- let its check run alone
    assert.is_true(vim.bo[first].modified)
    local second = buffer.open_org_buffer_from_text(
      '* two', 'skg://two', 'view_id-two')
    vim.api.nvim_buf_set_lines(second, 1, 1, false, { 'edit two' })
    vim.wait(200, function () return asked > 0 end)
    picker.yes_or_no = real_confirm
    assert.are.equal(1, asked) -- the second dirty view asked, and was kept
    assert.is_true(vim.bo[second].modified)
    assert.is_true(vim.bo[first].modified)
  end)
end)

describe('skg.buffer confirmation before dirtying another view', function ()
  local real_confirm
  local asked
  before_each(function ()
    for _, buf in ipairs(buffer.all_skg_buffers()) do
      vim.bo[buf].modified = false
      vim.api.nvim_buf_delete(buf, { force = true })
    end
    real_confirm = require('skg.picker').yes_or_no
    asked = 0
  end)
  after_each(function () require('skg.picker').yes_or_no = real_confirm end)

  ---Make the question answer CHOICE (1 keeps the edit, 2 cancels it).
  local function answer (choice)
    require('skg.picker').yes_or_no = function ()
      asked = asked + 1 return choice == 1 end
  end
  local function open (name)
    return buffer.open_org_buffer_from_text(
      '* (skg node (gnid x)) ' .. name, 'skg://' .. name, 'view_id-' .. name)
  end
  local function edit (buf)
    vim.api.nvim_buf_set_lines(buf, 1, 1, false, { 'edit' })
  end
  ---Let deferred autocmds and scheduled callbacks run.
  local function settle () vim.wait(100, function () return false end) end

  it('does not ask when no other view is dirty', function ()
    answer(2)
    local a = open('a')
    open('b')
    edit(a) settle()
    assert.are.equal(0, asked)
    assert.is_true(vim.bo[a].modified)
  end)

  it('restores the clean baseline when declined', function ()
    answer(2)
    local a = open('a')
    local b = open('b')
    edit(a) settle()
    edit(b) settle()
    assert.are.equal(1, asked)
    assert.is_false(vim.bo[b].modified)
    assert.are.equal('* (skg node (gnid x)) b', buffer.text(b))
    assert.is_true(vim.bo[a].modified)
  end)

  it("asks Emacs's question, yes or no", function ()
    local question
    require('skg.picker').yes_or_no = function (text)
      asked = asked + 1
      question = text
      return true end
    local a = open('a')
    local b = open('b')
    edit(a) settle()
    edit(b) settle()
    assert.are.equal('WARNING: Another buffer has unsaved edits. If you'
      .. ' edit this one as well, your edits could clobber each other.'
      .. ' Edit anyway? ', question)
  end)

  it('asks again for each newly dirtied view', function ()
    answer(1)
    local a = open('a')
    local b = open('b')
    local c = open('c')
    edit(a) settle()
    edit(b) settle()
    edit(b) settle() -- already dirty: no new question
    edit(c) settle()
    assert.are.equal(2, asked)
    assert.is_true(vim.bo[c].modified)
  end)

  it('ignores buffers without a view ID', function ()
    answer(2)
    local a = open('a')
    local b = open('b')
    vim.b[b].skg_view_id = nil
    edit(a) settle()
    edit(b) settle()
    assert.are.equal(0, asked)
    assert.is_true(vim.bo[b].modified)
  end)

  -- Mirrors test-skg-dirty-view-confirmation-ignores-view-id-less-buffers.
  it('a dirty buffer without a view ID does not count as another dirty'
     .. ' view', function ()
    answer(2)
    local a = open('a')
    local b = open('b')
    vim.b[b].skg_view_id = nil
    edit(b) settle()
    assert.is_true(vim.bo[b].modified)
    edit(a) settle()
    assert.are.equal(0, asked)
    assert.is_true(vim.bo[a].modified)
  end)

  it('does not ask when skg rerenders a view', function ()
    answer(2)
    local a = open('a')
    local b = open('b')
    edit(a) settle()
    require('skg.redraw_whole_view').replace_buffer_with_new_content(
      b, '* (skg node (gnid y)) y')
    settle()
    assert.are.equal(0, asked)
    assert.is_false(vim.bo[b].modified)
  end)
end)
