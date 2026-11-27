-- Mirrors the linkstack half of tests/elisp/test-skg-id-search.el.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local linkstack = require('skg.linkstack')
local state = require('skg.state')

local buffer_with = helpers.buffer_with
local buffer_text = helpers.buffer_text

---Place the cursor on the first occurrence of NEEDLE (plus OFFSET).
local function cursor_on (needle, offset)
  for line = 1, vim.api.nvim_buf_line_count(0) do
    local text = vim.api.nvim_buf_get_lines(0, line - 1, line,
                                            false)[1]
    local start = text:find(needle, 1, true)
    if start then
      vim.api.nvim_win_set_cursor(0,
        { line, start - 1 + (offset or 0) })
      return
    end
  end
  error('needle not found: ' .. needle)
end

describe('skg.linkstack push', function ()
  before_each(function () state.linkstack = {} end)
  after_each(function ()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('pushes the metadata id from anywhere on the line', function ()
    buffer_with(table.concat({
      '* (skg node (gnid 1)) [[id:2][link to 2]]',
      '* (skg node (gnid 3)) [[id:2][link to 4]] hello',
      '* (skg (fake metadata]] [[id:fake-link) (]]',
      '* (skg node (gnid 6)) just a title' }, '\n'))
    for _, gnid in ipairs({ '1', '3', '6' }) do
      cursor_on(string.format('(gnid %s)', gnid), 2)
      local before = #state.linkstack
      linkstack.push_id()
      assert.are.equal(before + 1, #state.linkstack)
      assert.are.equal(gnid, state.linkstack[1][1])
    end
    -- From the title area, still finds the metadata id.
    cursor_on('just a title', 3)
    linkstack.push_id()
    assert.are.same({ '6', 'just a title' }, state.linkstack[1])
    -- Fake metadata must not push.
    local before = #state.linkstack
    cursor_on('fake metadata', 2)
    linkstack.push_id()
    assert.are.equal(before, #state.linkstack)
  end)

  it('pushes the inline link when point is on one', function ()
    buffer_with('* (skg node (gnid outer-id)) outer with'
                .. ' [[id:inner-id][inner label]] inside')
    cursor_on('inner label', 3)
    linkstack.push_id()
    assert.are.equal(1, #state.linkstack)
    assert.are.same({ 'inner-id', 'inner label' }, state.linkstack[1])
  end)

  it('stacks pushes most-recent-first', function ()
    buffer_with(table.concat({
      '* (skg node (gnid a)) a',
      '** (skg node (gnid b)) b has a [[id:a][link to a]]',
      '* (skg node (gnid c)) c' }, '\n'))
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    linkstack.push_id()
    -- From the title area of line 2, off the inline link. (The elisp
    -- test stood at end-of-line, a past-the-last-character position
    -- normal mode does not have; on the link's final bracket the
    -- inline link would win here.)
    vim.api.nvim_win_set_cursor(0, { 2, 24 })
    linkstack.push_id()
    assert.are.equal(2, #state.linkstack)
    assert.are.same({ 'b', 'b has a [[id:a][link to a]]' },
                    state.linkstack[1])
    assert.are.same({ 'a', 'a' }, state.linkstack[2])
  end)
end)

describe('skg.linkstack paste and pop', function ()
  after_each(function ()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('paste_node inserts a write-protected node without popping',
     function ()
    state.linkstack = { { 'id-1', 'Title from stack' } }
    buffer_with('')
    linkstack.paste_node()
    assert.are.equal(
      '* (skg node (gnid id-1) writeProtected) Title from stack\n',
      buffer_text())
    assert.are.same({ { 'id-1', 'Title from stack' } },
                    state.linkstack)
  end)

  it('pop_node inserts and pops', function ()
    state.linkstack = { { 'id-2', 'Second' }, { 'id-1', 'First' } }
    buffer_with('')
    linkstack.pop_node()
    assert.are.equal('* (skg node (gnid id-2) writeProtected) Second\n',
                     buffer_text())
    assert.are.same({ { 'id-1', 'First' } }, state.linkstack)
  end)

  ---Paste id-1 at the end of a view containing EXISTING_LINE.
  ---@return string buffer text, string|nil last notification
  local function paste_node_in_view (existing_line)
    state.linkstack = { { 'id-1', 'Title from stack' } }
    buffer_with(existing_line .. '\n')
    vim.b.skg_view_id = 'test-view'
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local notified = nil
    local real_notify = vim.notify
    vim.notify = function (message) notified = message end
    linkstack.paste_node()
    vim.notify = real_notify
    return buffer_text(), notified
  end

  it('in a view, paste_node requests a editable view', function ()
    local text, notified = paste_node_in_view(
      '* (skg node (gnid id-1) writeProtected) Elsewhere')
    assert.are.equal(
      '* (skg node (gnid id-1) writeProtected) Elsewhere\n'
      .. '* (skg node (gnid id-1) writeProtected'
      .. ' (viewRequests editableView)) Title from stack\n',
      text)
    assert.is_nil(notified)
  end)

  it('beside a writable occurrence, paste_node stays write-protected',
     function ()
    local text, notified = paste_node_in_view(
      '* (skg node (gnid id-1) (skgRepos (nodeRepo main))) Writable')
    assert.are.equal(
      '* (skg node (gnid id-1) (skgRepos (nodeRepo main))) Writable\n'
      .. '* (skg node (gnid id-1) writeProtected) Title from stack\n',
      text)
    assert.are.equal('NOTE: Pasting node write-protected because a writable'
                     .. ' occurrence is already present in this same buffer.',
                     notified)
  end)

  it('a pending editable view request counts as writable', function ()
    local text, notified = paste_node_in_view(
      '* (skg node (gnid id-1) writeProtected'
      .. ' (viewRequests editableView)) First')
    assert.is_truthy(text:find(
      '\n* (skg node (gnid id-1) writeProtected) Title from stack\n',
      1, true))
    assert.are.equal('NOTE:', notified:sub(1, 5))
  end)

  it('paste_node after typed stars inserts only metadata and title',
     function ()
    state.linkstack = { { 'id-1', 'Title from stack' } }
    buffer_with('** ')
    vim.api.nvim_win_set_cursor(0, { 1, 3 })
    linkstack.paste_node()
    assert.are.equal(
      '** (skg node (gnid id-1) writeProtected) Title from stack',
      buffer_text())
  end)

  it('paste_id and pop_id insert the bare id', function ()
    state.linkstack = { { 'top-id', 'Top' }, { 'next-id', 'Next' } }
    buffer_with('')
    linkstack.paste_id()
    assert.are.equal('top-id', buffer_text())
    linkstack.pop_id()
    assert.are.same({ { 'next-id', 'Next' } }, state.linkstack)
  end)
end)

describe('skg.linkstack stack buffer', function ()
  after_each(function ()
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf) == 'skg://linkstack' then
        pcall(vim.api.nvim_buf_delete, buf, { force = true })
      end
    end
  end)

  it('formats the stack as org, head first', function ()
    state.linkstack = {}
    assert.are.equal('', linkstack.format_linkstack_as_org())
    state.linkstack = { { 'id-1', 'label one' } }
    assert.are.equal('* (skg node (gnid id-1) writeProtected) label one',
                     linkstack.format_linkstack_as_org())
    state.linkstack = { { 'id-2', 'second' }, { 'id-1', 'first' } }
    assert.are.equal('* (skg node (gnid id-2) writeProtected) second\n'
                     .. '* (skg node (gnid id-1) writeProtected) first',
                     linkstack.format_linkstack_as_org())
  end)

  it('validates good stack buffers', function ()
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
      { '* (skg node (gnid the-id) writeProtected) the label', '',
        '*   (skg node (gnid id-2))   label 2' })
    local ok, result = linkstack.validate_linkstack_buffer(buf)
    assert.is_true(ok)
    assert.are.same({ { 'the-id', 'the label' },
                      { 'id-2', 'label 2' } }, result)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('rejects the invalid stack-buffer shapes', function ()
    local cases = {
      { { 'Hello!', '* (skg node (gnid okay-id)) okay' },
        'content before first headline' },
      { { '* ' }, 'headline with empty title' },
      { { '* (skg node (gnid okay-id))' }, 'headline with empty title' },
      { { '* (skg node (gnid okay-id)) okay', '* label without ID' },
        "headline 'label without ID' names no note: its metadata must be"
        .. ' (skg node (gnid ID) ...)' },
      { { '* okay', '  okay-id' }, -- the ID in the body, as it once was
        "headline 'okay' names no note: its metadata must be"
        .. ' (skg node (gnid ID) ...)' },
      { { '* (skg node (gnid okay-id)) okay', '  okay-id' },
        "headline 'okay' has text below it; an element is its headline"
        .. ' alone' },
    }
    for _, case in ipairs(cases) do
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, case[1])
      local ok, message = linkstack.validate_linkstack_buffer(buf)
      assert.is_false(ok, vim.inspect(case[1]))
      assert.are.equal(case[2], message)
      vim.api.nvim_buf_delete(buf, { force = true })
    end
  end)

  it('accepts empty and whitespace-only buffers as an empty stack',
     function ()
    for _, lines in ipairs({ { '' }, { ' ', '' }, { '', '' } }) do
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
      local ok, result = linkstack.validate_linkstack_buffer(buf)
      assert.is_true(ok)
      assert.are.same({}, result)
      vim.api.nvim_buf_delete(buf, { force = true })
    end
  end)

  it('view_linkstack draws the metadata as heralds, as in a view',
     function ()
    helpers.install_fixture_herald_rules()
    state.linkstack = { { 'uuid-123', 'My Node' } }
    linkstack.view_linkstack()
    local buf = vim.api.nvim_get_current_buf()
    local heralds = require('skg.heralds')
    assert.is_true(heralds.enabled_p(buf))
    local marks = vim.api.nvim_buf_get_extmarks(
      buf, heralds.namespace, 0, -1, { details = true })
    assert.is_true(#marks > 0)
    local shown = ''
    for _, mark in ipairs(marks) do
      for _, chunk in ipairs(mark[4].virt_text or {}) do
        shown = shown .. chunk[1] end
    end
    assert.is_truthy(shown:find('☮', 1, true), shown)
  end)

  it('view_linkstack again asks before discarding unsaved edits',
     function ()
    state.linkstack = { { 'uuid-123', 'My Node' } }
    linkstack.view_linkstack()
    local buf = vim.api.nvim_get_current_buf()
    vim.api.nvim_buf_set_lines(buf, -1, -1, false,
                               { '* (skg node (gnid typed)) typed' })
    local real_confirm = vim.fn.confirm
    vim.fn.confirm = function () return 2 end
    linkstack.view_linkstack()
    assert.are.equal(2, vim.api.nvim_buf_line_count(buf))
    vim.fn.confirm = function () return 1 end
    linkstack.view_linkstack()
    vim.fn.confirm = real_confirm
    assert.are.same({ '* (skg node (gnid uuid-123) writeProtected) My Node' },
                    vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    assert.is_false(vim.bo[buf].modified)
  end)

  it('view_linkstack opens the editable stack; :w updates the stack',
     function ()
    state.linkstack = { { 'uuid-123', 'My Node' } }
    linkstack.view_linkstack()
    local buf = vim.api.nvim_get_current_buf()
    assert.are.equal('skg://linkstack',
                     vim.api.nvim_buf_get_name(buf))
    assert.are.equal('* (skg node (gnid uuid-123) writeProtected) My Node',
      table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false),
                   '\n'))
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
      { '* (skg node (gnid new-id)) new label',
        '* (skg node (gnid another-id)) another' })
    vim.cmd('write')
    assert.are.same({ { 'new-id', 'new label' },
                      { 'another-id', 'another' } }, state.linkstack)
    assert.is_false(vim.bo[buf].modified)
  end)
end)
