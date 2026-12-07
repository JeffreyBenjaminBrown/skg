-- Mirrors tests/elisp/test-skg-biggest-branch.el, the
-- replace-content<->link cases of test-skg-metadata.el, the
-- view-request command shapes, and the metadata edit buffer's
-- apply/cycle round trips (test-skg-insert-heading.el's empty-node
-- view cases and test-skg-metadata-editing.el's spirit).

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local fields = require('skg.sexpr.metadata_fields')
local metadata = require('skg.metadata')
local sexpr_edit = require('skg.sexpr_edit')
local sexpr_cycling = require('skg.sexpr_edit.sexpr_cycling')
local modify_graph = require('skg.modify_graph')
local view_requests = require('skg.views')

local buffer_with = helpers.buffer_with
local buffer_text = helpers.buffer_text

---Stub the save module, and count its calls: no command here saves.
local saved_count
local function stub_save ()
  saved_count = 0
  package.loaded['skg.save'] =
    { request_save_buffer = function () saved_count = saved_count + 1 end }
end
local function unstub_save ()
  package.loaded['skg.save'] = nil
end

---Stub the config's owned skgrepos.
local config = require('skg.config')
local real_owned_skgrepos = config.owned_repos
local function stub_owned_repos (skgrepos)
  config.owned_repos = function () return skgrepos end
end

describe('skg.modify_graph.goto_biggest_branch', function ()
  after_each(function ()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('picks the largest sibling', function ()
    buffer_with(table.concat({
      '* root',
      '** small', '*** a',
      '** big', '*** b', '*** c', '**** d',
      '** medium', '*** e', '*** f' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 }) -- on 'small'
    modify_graph.goto_biggest_branch()
    assert.are.equal(4, vim.api.nvim_win_get_cursor(0)[1]) -- 'big'
  end)

  it('falls back to children when there are no siblings', function ()
    buffer_with(table.concat({
      '* only root',
      '** child one', '*** x',
      '** child two', '*** y', '*** z' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    modify_graph.goto_biggest_branch()
    assert.are.equal(4, vim.api.nvim_win_get_cursor(0)[1])
  end)

  it('errors when there is nothing to compare', function ()
    buffer_with('* alone')
    assert.has_error(function ()
      modify_graph.goto_biggest_branch() end)
  end)
end)

describe('skg.modify_graph replacements', function ()
  before_each(function ()
    stub_save()
    stub_owned_repos({ 'public' })
  end)
  after_each(function ()
    unstub_save()
    config.owned_repos = real_owned_skgrepos
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  local container_and_leaf = table.concat({
    '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
    '** (skg node (gnid child) (skgRepos (nodeRepo public))) the leaf title',
    'leaf body',
    '*** (skg aliasFolder) non-vognode viewnodes under it' }, '\n')

  it('replaces content with a link, from the body too', function ()
    buffer_with(container_and_leaf)
    vim.api.nvim_win_set_cursor(0, { 3, 2 }) -- in the body
    modify_graph.replace_content_with_link()
    assert.are.equal(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** [[id:child][the leaf title]]' }, '\n'), buffer_text())
    assert.are.equal(0, saved_count)
  end)

  it('takes the label typed, and does nothing when Esc leaves the prompt',
     function ()
    -- As C-g quits Emacs's command; an emptied label is empty, as
    -- 'read-string' gives it.
    local real_uis, real_input = vim.api.nvim_list_uis, vim.fn.input
    vim.api.nvim_list_uis = function () return { {} } end
    local function replaced_with (answer_of)
      buffer_with(container_and_leaf)
      vim.api.nvim_win_set_cursor(0, { 2, 0 })
      vim.fn.input = answer_of
      local ok, err = pcall(modify_graph.replace_content_with_link)
      assert(ok, err)
      return buffer_text()
    end
    local esc = replaced_with(function (opts) return opts.cancelreturn end)
    local emptied = replaced_with(function () return '' end)
    vim.api.nvim_list_uis, vim.fn.input = real_uis, real_input
    assert.are.equal(container_and_leaf, esc)
    assert.are.equal(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** [[id:child][]]' }, '\n'), emptied)
    assert.are.equal(0, saved_count)
  end)

  it('asks, with context, before linking a title that holds a link',
     function ()
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** (skg node (gnid child) (skgRepos (nodeRepo public)))'
      .. ' see [[id:x][X]]' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local asked
    local original_list_uis = vim.api.nvim_list_uis
    local picker = require('skg.picker')
    local original_confirm = picker.y_or_n
    vim.api.nvim_list_uis = function () return { {} } end
    picker.y_or_n = function (question) asked = question; return false end
    local ok, err = pcall(modify_graph.replace_content_with_link)
    vim.api.nvim_list_uis = original_list_uis
    picker.y_or_n = original_confirm
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('Canceled', 1, true))
    assert.are.equal(
      "Are you sure you want to make that title, which contains a link,"
      .. " into a link? (There's nothing wrong with that, and sometimes"
      .. " it's appropriate, but it can be confusing.)", asked)
    assert.are.equal(0, saved_count)
  end)

  -- Mirrors test-skg-replace-content-with-link-confirms-linked-headline.
  it('answering yes links a title that holds links, their labels'
     .. ' reduced', function ()
    buffer_with(table.concat({
      '* (skg node (gnid r) (skgRepos (nodeRepo public))) R',
      '** (skg node (gnid p) (skgRepos (nodeRepo public)))'
      .. ' P has [[https://x][X]] and [[id:y]]' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local asked
    local picker = require('skg.picker')
    local real_uis, real_input, real_confirm =
      vim.api.nvim_list_uis, vim.fn.input, picker.y_or_n
    vim.api.nvim_list_uis = function () return { {} } end
    vim.fn.input = function (opts) return opts.default end
    picker.y_or_n = function (question) asked = question; return true end
    local ok, err = pcall(modify_graph.replace_content_with_link)
    vim.api.nvim_list_uis, vim.fn.input, picker.y_or_n =
      real_uis, real_input, real_confirm
    assert(ok, err)
    assert.are.equal(modify_graph.link_title_into_link_question, asked)
    assert.are.equal(table.concat({
      '* (skg node (gnid r) (skgRepos (nodeRepo public))) R',
      '** [[id:p][P has X and id:y]]' }, '\n'), buffer_text())
    assert.are.equal(0, saved_count)
  end)

  -- Mirrors test-skg-replace-link-with-content-from-body.
  it('replaces a link with content from the body of a metadata-less'
     .. ' leaf', function ()
    buffer_with(table.concat({
      '* (skg node (gnid r) (skgRepos (nodeRepo public))) R',
      '** note',
      'see [[id:p][P]]',
      '** (skg node (gnid s) (skgRepos (nodeRepo public))) sibling' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 3, #'see [[id:p][P]]' - 1 })
    modify_graph.replace_link_with_content()
    assert.are.equal(table.concat({
      '* (skg node (gnid r) (skgRepos (nodeRepo public))) R',
      '** (skg node (gnid p) writeProtected (viewRequests editableView)) P',
      '** (skg node (gnid s) (skgRepos (nodeRepo public))) sibling' }, '\n'),
      buffer_text())
    assert.are.equal(0, saved_count)
  end)

  -- Mirrors
  -- test-skg-replace-link-with-content-rejects-write-protected-container.
  it('replacing a link with content refuses a write-protected container',
     function ()
    local text = table.concat({
      '* (skg node (gnid r) (skgRepos (nodeRepo public)) writeProtected) R',
      '** [[id:p][P]]' }, '\n')
    buffer_with(text)
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local ok, err = pcall(modify_graph.replace_link_with_content)
    assert.is_false(ok)
    -- Emacs's words exactly: its container check is shared with the
    -- link-making command.
    assert.are.equal(
      'Cannot replace this branch with a link: container is write-protected',
      require('skg.keymaps').refusal_line(err))
    assert.are.equal(text, buffer_text())
    assert.are.equal(0, saved_count)
  end)

  it('rejects a node with no id', function ()
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** (skg node (skgRepos (nodeRepo public))) no id here' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local ok, err = pcall(modify_graph.replace_content_with_link)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('no ID', 1, true))
  end)

  it('rejects a foreign container', function ()
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo foreign-src))) container',
      '** (skg node (gnid child) (skgRepos (nodeRepo public))) leaf' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local ok, err = pcall(modify_graph.replace_content_with_link)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('not owned', 1, true))
  end)

  it('rejects a write-protected container', function ()
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public)) writeProtected) container',
      '** (skg node (gnid child) (skgRepos (nodeRepo public))) leaf' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local ok, err = pcall(modify_graph.replace_content_with_link)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('write-protected', 1, true))
  end)

  it('replaces a link with content, warning about existing nodes',
     function ()
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** (skg node (gnid old-node) (skgRepos (nodeRepo public)))'
      .. ' see [[id:target][target label]]' }, '\n'))
    local notified = {}
    local original_notify = vim.notify
    vim.notify = function (msg) table.insert(notified, msg) end
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    modify_graph.replace_link_with_content()
    vim.notify = original_notify
    assert.are.equal(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** (skg node (gnid target) writeProtected (viewRequests'
      .. ' editableView)) target label' }, '\n'), buffer_text())
    local warned = false
    for _, msg in ipairs(notified) do
      if tostring(msg):find('orphan') then warned = true end
    end
    assert.is_true(warned)
    assert.are.equal(0, saved_count)
  end)

  it('counts a repeated link, checking the link before the container',
     function ()
    -- Mirrors test-skg-replace-link-with-content-counts-a-repeated-link.
    buffer_with(table.concat({
      '* (skg node (gnid r) (skgRepos (nodeRepo public)) writeProtected) R',
      '** [[id:a]] and [[id:a]]' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local ok, err = pcall(modify_graph.replace_link_with_content)
    assert.is_false(ok)
    assert.are.equal(
      'Cannot replace link with content: expected exactly one link, found 2',
      require('skg.keymaps').refusal_line(err))
    assert.are.equal(0, saved_count)
  end)

  it('rejects a leaf with several links, a non-id link, and'
     .. ' descendants', function ()
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** (skg node (skgRepos (nodeRepo public))) [[id:a][one]] and'
      .. ' [[id:b][two]]' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local ok, err = pcall(modify_graph.replace_link_with_content)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('exactly one link', 1, true))
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** (skg node (skgRepos (nodeRepo public))) [[https://x][web link]]' },
      '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    ok, err = pcall(modify_graph.replace_link_with_content)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('not an id link', 1, true))
    buffer_with(table.concat({
      '* (skg node (gnid parent) (skgRepos (nodeRepo public))) container',
      '** (skg node (skgRepos (nodeRepo public))) [[id:a][one]]',
      '*** a descendant' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    ok, err = pcall(modify_graph.replace_link_with_content)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('viewdescendants', 1, true))
  end)
end)

describe('skg.views', function ()
  before_each(stub_save)
  after_each(function ()
    unstub_save()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('a folder request stamps the request atom without saving', function ()
    buffer_with('* (skg node (gnid n1)) title')
    view_requests.show_folderOf_aliases()
    assert.is_truthy(buffer_text():find(
      '(viewRequests (folder aliases))', 1, true))
    assert.are.equal(0, saved_count)
  end)

  it('request_editable_view stamps without saving', function ()
    buffer_with('* (skg node (gnid n3) writeProtected) title')
    view_requests.request_editable_view()
    assert.is_truthy(buffer_text():find(
      '(viewRequests editableView)', 1, true))
    assert.are.equal(0, saved_count)
  end)

  it('the write-protect requests stamp without saving', function ()
    buffer_with('* (skg node (gnid n5)) title')
    view_requests.request_write_protected()
    assert.is_truthy(buffer_text():find(
      '(viewRequests writeProtectedView)', 1, true))
    assert.is_falsy(buffer_text():find('writeProtected)', 1, true))
    buffer_with('* (skg node (gnid n6)) title')
    view_requests.request_write_protected_recursive()
    assert.is_truthy(buffer_text():find(
      '(viewRequests writeProtectedSubtreeView)', 1, true))
    assert.are.equal(0, saved_count)
  end)

  it('follow stamps the request without saving, in a modified buffer too',
     function ()
    local buf = buffer_with('* (skg node (gnid n4)) title')
    vim.bo[buf].modified = true
    view_requests.follow_node()
    assert.is_truthy(buffer_text():find('(viewRequests follow)', 1, true))
    assert.are.equal(0, saved_count)
    vim.bo[buf].modified = false
  end)

  -- Mirrors test-skg-follow-refuses-a-folder.
  it('follow refuses a folder, writing nothing and not saving', function ()
    local buf = buffer_with(table.concat({
      '* (skg (vnid p) node (gnid p) (skgRepos (nodeRepo r))) parent',
      '** (skg (vnid f) aliasFolder) its aliases' }, '\n'))
    vim.bo[buf].modified = false
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local before = buffer_text()
    local ok, err = pcall(view_requests.follow_node)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find(
      "Only a node's occurrence can be followed; this headline's kind is folder",
      1, true))
    assert.are.equal(before, buffer_text())
    assert.are.equal(0, saved_count)
  end)
end)

describe('skg.sexpr_edit', function ()
  before_each(function () stub_owned_repos({ 'public' }) end)
  after_each(function ()
    config.owned_repos = real_owned_skgrepos
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      local name = vim.api.nvim_buf_get_name(buf)
      if name:find('skg://skg%-metadata%-edit') then
        pcall(vim.api.nvim_buf_delete, buf, { force = true })
      end
    end
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('opens the filled-in view and applies an edit back', function ()
    local source_buf = buffer_with(
      '* (skg node (gnid abc) (skgRepos (nodeRepo public))) my title')
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    assert.is_truthy(vim.api.nvim_buf_get_name(edit_buf)
                     :find('metadata%-edit'))
    -- Flip write-protected's value to true, then apply.
    for line = 1, vim.api.nvim_buf_line_count(edit_buf) do
      if metadata.line_text(line):match('^%*+ writeProtected$') then
        vim.api.nvim_buf_set_lines(edit_buf, line, line + 1, false,
                                   { '**** true' })
        break
      end
    end
    sexpr_edit.apply(edit_buf)
    assert.are.equal(source_buf, vim.api.nvim_get_current_buf())
    assert.are.equal(
      '* (skg node (gnid abc) (skgRepos (nodeRepo public)) writeProtected) my title',
      buffer_text())
  end)

  it('builds the empty-node view and applies just the repo',
     function ()
    -- Mirrors the empty-node skeleton cases of
    -- test-skg-insert-heading-repo-prompt.el.
    local source_buf = buffer_with('* just a plain headline')
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    local text = table.concat(
      vim.api.nvim_buf_get_lines(edit_buf, 0, -1, false), '\n')
    assert.is_truthy(text:find('%* title'))
    assert.is_truthy(text:find('just a plain headline', 1, true))
    assert.is_truthy(text:find('%*%*%*%* public'))
    sexpr_edit.apply(edit_buf)
    assert.are.equal(source_buf, vim.api.nvim_get_current_buf())
    assert.are.equal(
      '* (skg node (skgRepos (nodeRepo public))) just a plain headline',
      buffer_text())
  end)

  ---ORG_TEXT's headlines, each as { level, text }.
  local function headlines_of (org_text)
    local result = {}
    for _, headline in ipairs(
        require('skg.sexpr.org_bijection').extract_headlines(org_text)) do
      table.insert(result, { headline.level, headline.text }) end
    return result
  end

  ---The text of the metadata edit buffer EDIT_BUF.
  local function edit_text (edit_buf)
    return table.concat(
      vim.api.nvim_buf_get_lines(edit_buf, 0, -1, false), '\n')
  end

  -- Mirrors test-empty-node-org-text-with-title.
  it('the empty-node text pre-fills the repo and leaves the other fields'
     .. ' childless', function ()
    assert.are.same({
      { 1, 'title' }, { 2, 'my title' },
      { 1, 'skg' }, { 2, 'node' },
      { 2, 'skgRepos' }, { 3, 'nodeRepo' }, { 4, 'only' },
      { 2, 'noClaim' }, { 2, 'writeProtected' },
      { 2, 'editRequest' }, { 2, 'viewRequests' } },
      headlines_of(sexpr_edit.empty_node_org_text('only', 'my title')))
  end)

  -- Mirrors test-empty-node-org-text-blank-title.
  it('the empty-node text puts nothing under a blank title', function ()
    local headlines = headlines_of(sexpr_edit.empty_node_org_text('only', ''))
    assert.are.same({ 1, 'title' }, headlines[1])
    assert.are.same({ 1, 'skg' }, headlines[2])
  end)

  -- Mirrors test-edit-metadata-empty-opens-view.
  it('the empty-node view stamps minimal metadata and shows no value'
     .. ' lines', function ()
    stub_owned_repos({ 'only' })
    local source_buf = buffer_with('* a new node')
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    assert.are_not.equal(source_buf, edit_buf)
    assert.are.equal('* (skg node (skgRepos (nodeRepo only))) a new node',
      vim.api.nvim_buf_get_lines(source_buf, 0, 1, false)[1])
    local content = '\n' .. edit_text(edit_buf) .. '\n'
    assert.is_truthy(content:find(
      '\n** skgRepos\n*** nodeRepo\n**** only\n', 1, true))
    assert.is_truthy(content:find('\n** writeProtected\n', 1, true))
    assert.is_truthy(content:find('\n** viewRequests\n', 1, true))
    assert.is_falsy(content:find('\n*** false', 1, true))
    assert.is_falsy(content:find('\n*** none', 1, true))
    assert.is_truthy(content:find('\n* title\n', 1, true))
    assert.is_truthy(content:find('\n** a new node\n', 1, true))
  end)

  -- Mirrors test-edit-metadata-empty-apply-with-write-protected.
  it('a field populated in the empty-node view survives its apply',
     function ()
    stub_owned_repos({ 'only' })
    local source_buf = buffer_with('* a new node')
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    local added = false
    for line = 1, vim.api.nvim_buf_line_count(edit_buf) do
      if metadata.line_text(line) == '** writeProtected' then
        vim.api.nvim_buf_set_lines(edit_buf, line, line, false,
                                   { '*** true' })
        added = true
        break
      end
    end
    assert.is_true(added)
    sexpr_edit.apply(edit_buf)
    assert.are.equal(source_buf, vim.api.nvim_get_current_buf())
    assert.are.equal(
      '* (skg node (skgRepos (nodeRepo only)) writeProtected) a new node',
      buffer_text())
  end)

  -- Mirrors test-edit-existing-metadata-opens-edit-buffer.
  it('existing metadata opens the edit buffer, the title under its'
     .. ' group', function ()
    local source_buf = buffer_with(
      '* (skg node (gnid x) (skgRepos (nodeRepo public))) x')
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    assert.are_not.equal(source_buf, edit_buf)
    assert.are.equal(source_buf, vim.b[edit_buf].skg_edit_source_buf)
    local headlines = {}
    for _, line in ipairs(vim.api.nvim_buf_get_lines(edit_buf, 0, -1, false)) do
      if line:match('^%*+ ') then table.insert(headlines, line) end
    end
    assert.are.equal('* title', headlines[1])
    assert.are.equal('** x', headlines[2])
  end)

  it('cycles field values by their parent field', function ()
    buffer_with(table.concat({
      sexpr_edit.help_text, '',
      '* skg', '** node', '*** noClaim',
      '**** false (default)' }, '\n'))
    vim.b.skg_edit_kind_atom = 'node' -- as the editor sets it
    vim.api.nvim_win_set_cursor(0, { 6, 0 })
    sexpr_cycling.cycle(1)
    assert.are.equal('**** true', metadata.line_text(6))
    sexpr_cycling.cycle(-1)
    assert.are.equal('**** false (default)', metadata.line_text(6))
  end)
end)

describe('skg.view_ancestry and view_new_empty', function ()
  after_each(function ()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('shows only the ancestry of point', function ()
    -- The docstring example of skg-view-ancestry.
    local buf = buffer_with(table.concat({
      '* a', '** b', '** c', '*** d', '*** e', '*** f' }, '\n'))
    vim.bo[buf].filetype = 'org'
    vim.api.nvim_win_set_cursor(0, { 5, 0 }) -- on 'e'
    require('skg.view_ancestry').view_ancestry()
    assert.are.equal('* a\n** c\n*** e', buffer_text())
  end)

  it('is a view of write-protected nodes', function ()
    -- Mirrors test-skg-view-ancestry-is-a-view-of-write-protected-nodes.
    helpers.install_fixture_herald_rules() -- heralds need a rule table
    local heralds = require('skg.heralds')
    local buf = buffer_with(table.concat({
      '* (skg (vnid 01) node (gnid a) (skgRepos (nodeRepo main)) (view repoBoundary)) a',
      '** (skg followsFolder) Its mirrors are these.',
      '*** (skg (vnid 03) node (gnid c) writeProtected) c',
      '**** plain d' }, '\n'))
    vim.bo[buf].filetype = 'org'
    vim.api.nvim_win_set_cursor(0, { 4, 0 })
    require('skg.view_ancestry').view_ancestry()
    local ancestry_buf = vim.api.nvim_get_current_buf()
    assert.is_true(vim.b[ancestry_buf].skg_content_view)
    assert.is_string(vim.b[ancestry_buf].skg_view_id)
    assert.is_true(heralds.enabled_p(ancestry_buf))
    assert.is_false(vim.bo[ancestry_buf].modified)
    assert.are.equal(table.concat({
      '* (skg (vnid 01) node (gnid a) (skgRepos (nodeRepo main)) writeProtected (view repoBoundary)) a',
      '** (skg followsFolder) Its mirrors are these.',
      '*** (skg (vnid 03) node (gnid c) writeProtected) c',
      '**** plain d' }, '\n'), buffer_text())
    -- A view's keys, among them the one that toggles its faces' rainbow.
    local mapped = vim.fn.maparg('<LocalLeader>vr', 'n', false, true)
    assert.are.equal(1, mapped.buffer)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('names the buffer by the vnid, if any, and the title', function ()
    for _, case in ipairs({
      { '** (skg node (vnid 0c) (gnid abc) (source main)) the title',
        'skg://Ancestry (vnid 0c): the title' },
      { '** (skg node (gnid abc)) no vnid here',
        'skg://Ancestry: no vnid here' },
      { '** a plain org headline',
        'skg://Ancestry: a plain org headline' },
      { '** (skg node (gnid abc) unclosed',
        'skg://Ancestry: ** (skg node (gnid abc) unclosed' } }) do
      local buf = buffer_with(
        '* (skg node (vnid 01) (gnid p)) parent\n' .. case[1])
      vim.bo[buf].filetype = 'org'
      vim.api.nvim_win_set_cursor(0, { 2, 0 })
      require('skg.view_ancestry').view_ancestry()
      local ancestry_buf = vim.api.nvim_get_current_buf()
      local name = vim.api.nvim_buf_get_name(ancestry_buf)
      vim.api.nvim_buf_delete(ancestry_buf, { force = true })
      vim.api.nvim_buf_delete(buf, { force = true })
      assert.are.equal(case[2], name)
    end
  end)

  it('gives a second ancestry of one headline a buffer of its own',
     function ()
    local buf = buffer_with('* a')
    vim.bo[buf].filetype = 'org'
    require('skg.view_ancestry').view_ancestry()
    local first = vim.api.nvim_get_current_buf()
    vim.api.nvim_set_current_buf(buf)
    require('skg.view_ancestry').view_ancestry()
    local second = vim.api.nvim_get_current_buf()
    assert.are_not.equal(first, second)
    assert.are.equal('skg://Ancestry: a<2>',
                     vim.api.nvim_buf_get_name(second))
    vim.api.nvim_buf_delete(first, { force = true })
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('rebuilds each line as org-get-heading gives it', function ()
    -- What Emacs's ancestry shows of these lines: org reads a TODO
    -- keyword only right after the stars, and always reads the tags.
    -- Each node is write-protected; the unclosed metadata reads as none.
    local buf = buffer_with(table.concat({
      '* (skg node (vnid 01) (gnid p)) TODO parent :tag1:',
      '** TODO [#A] (skg node (gnid q)) mid  :t2:é:',
      '*** COMMENT (skg node (gnid r) unclosed child :x:' }, '\n'))
    vim.bo[buf].filetype = 'org'
    vim.api.nvim_win_set_cursor(0, { 3, 0 })
    require('skg.view_ancestry').view_ancestry()
    assert.are.equal(table.concat({
      '* (skg node (vnid 01) (gnid p) writeProtected) TODO parent',
      '** (skg node (gnid q) writeProtected) mid',
      '*** (skg node (gnid r) unclosed child' }, '\n'), buffer_text())
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('view_new_empty opens a blank skg content view', function ()
    local server = helpers.connect_to_fake_server(function () end)
    local before = vim.api.nvim_get_current_buf()
    -- Mirrors test-skg-view-new-empty-opens-blank-content-view's
    -- check that no skgrepo is asked for.
    local picker = require('skg.picker')
    local prompt_names = { 'prompt_for_owned_repo', 'prompt_for_repo_change',
                           'prompt_for_repo_set', 'completing_read_with_cycle',
                           'read_string' }
    local real_prompts, prompts_made = {}, 0
    for _, name in ipairs(prompt_names) do
      real_prompts[name] = picker[name]
      picker[name] = function () prompts_made = prompts_made + 1 end
    end
    local ok, err = pcall(require('skg.view_new_empty').view_new_empty)
    for _, name in ipairs(prompt_names) do picker[name] = real_prompts[name] end
    server.close()
    helpers.reset_client_state()
    assert(ok, err)
    assert.are.equal(0, prompts_made)
    local buf = vim.api.nvim_get_current_buf()
    assert.are_not.equal(before, buf)
    -- Emacs's '*skg-empty*'
    assert.are.equal('skg://skg-empty', vim.api.nvim_buf_get_name(buf))
    assert.are.equal('', buffer_text())
    assert.is_truthy(vim.b[buf].skg_view_id)
    assert.is_true(vim.b[buf].skg_content_view)
    -- Its baseline is the text it was created with, which its save
    -- carries.
    assert.are.equal('', vim.b[buf].skg_clean_baseline)
  end)
end)
