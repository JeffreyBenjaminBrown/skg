local annotations = require('skg.link_annotations')
local sexpr = require('skg.sexpr.parse')

local function marks (buf)
  return vim.api.nvim_buf_get_extmarks(
    buf, annotations.namespace, 0, -1, { details = true })
end

local function suffixes (buf)
  local result = {}
  for _, mark in ipairs(marks(buf)) do
    if mark[4].virt_text then
      local text = ''
      for _, chunk in ipairs(mark[4].virt_text) do text = text .. chunk[1] end
      table.insert(result, text) end end
  return result
end

---{name, lines, live} for each case in the file, which the Rust and
---Emacs tests read too.
local function shared_cases ()
  local path = debug.getinfo(1, 'S').source:sub(2):match('^(.*)/')
    .. '/../shared/literal-link-cases.txt'
  local cases, current = {}, nil
  for line in io.lines(path) do
    if line:sub(1, 5) == '==== ' then
      current = { name = line:sub(6), lines = {} }
    elseif line:sub(1, 10) == '---- live:' then
      current.live = vim.split(vim.trim(line:sub(11)), '%s+',
                               { trimempty = true })
      table.insert(cases, current)
      current = nil
    elseif current then
      table.insert(current.lines, line)
    end
  end
  return cases
end

describe('skg.link_annotations', function ()
  before_each(function ()
    annotations.cache = {}
    annotations.requests = {}
  end)

  it('styles only missing Skg links and adds optional repo suffixes',
     function ()
    local buf = vim.api.nvim_create_buf(true, false)
    local lines = {
      '* Unicode [[id:old-visible][café]] [[id:gone][gone]]',
      'Body [[id:private][private]] [[https://x][web]]' }
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.bo[buf].modified = false
    annotations.cache['old-visible'] = { 'resolved', 'visible', 'pub' }
    annotations.cache.gone = { 'missing' }
    annotations.cache.private = { 'restricted' }
    annotations.enable(buf)
    local broken = 0
    for _, mark in ipairs(marks(buf)) do
      if mark[4].hl_group == 'SkgBrokenLink' then
        broken = broken + 1
        assert.are.equal('gone',
          vim.api.nvim_buf_get_lines(buf, mark[2], mark[2] + 1, false)[1]
            :sub(mark[3] + 1, mark[4].end_col)) end
    end
    assert.are.equal(1, broken)
    local ugly = vim.api.nvim_get_hl(0,
      { name = 'SkgHeraldUgly', link = false })
    local broken_link = vim.api.nvim_get_hl(0,
      { name = 'SkgBrokenLink', link = false })
    assert.are.equal(ugly.fg, broken_link.fg)
    assert.is_true(broken_link.underline)
    assert.are.equal(0, #suffixes(buf))
    annotations.toggle_repo_overlay(buf)
    -- the broken link [[id:gone]] gets no suffix
    assert.same({ ' [⌂:pub]', ' [⌂:restricted]' }, suffixes(buf))
    assert.same(lines, vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    assert.is_false(vim.bo[buf].modified)
    annotations.refresh(buf)
    assert.are.equal(2, #suffixes(buf))
    -- As in test-skg-link-annotations-style-and-toggle-without-text-edits,
    -- the suffix toggle survives the annotations being enabled again.
    annotations.disable(buf)
    annotations.enable(buf)
    assert.is_true(vim.b[buf].skg_link_repo_suffix)
    assert.are.equal(2, #suffixes(buf))
    annotations.toggle_repo_overlay(buf)
    assert.are.equal(0, #suffixes(buf))
    assert.is_false(vim.b[buf].skg_link_repo_suffix)
    assert.same(lines, vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    annotations.disable(buf)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  -- As in test-skg-link-annotations-a-foreign-target-is-styled-apart:
  -- a target whose home skgrepo the user does not own reads in the style
  -- 'node_heralds' gives 'foreignSkgrepo'.
  it('styles a foreign target apart from an owned one', function ()
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
      { '* [[id:mine][mine]] and [[id:theirs][theirs]]' })
    annotations.enable(buf)
    annotations.epoch = 31
    annotations.requests.both = {
      buf = buf,
      buffer_generation = vim.b[buf].skg_link_annotations_buffer_generation,
      tick = vim.api.nvim_buf_get_changedtick(buf),
      epoch = 31, ids = { 'mine', 'theirs' } }
    annotations.handle_response(sexpr.read(
      '((request-id "both") (results (("mine" resolved "mine" "m")'
      .. ' ("theirs" resolved "theirs" "their" foreign))))'))
    assert.same({ 'resolved', 'mine', 'm' }, annotations.cache.mine)
    assert.same({ 'resolved', 'theirs', 'their', 'foreign' },
                annotations.cache.theirs)
    annotations.toggle_repo_overlay(buf)
    local groups = {}
    for _, mark in ipairs(marks(buf)) do
      if mark[4].virt_text then
        groups[mark[4].virt_text[2][1]] = mark[4].virt_text[2][2] end end
    assert.are.equal('SkgHeraldNormal', groups['[⌂:m]'])
    assert.are.equal('SkgHeraldLow', groups['[⌂:their]'])
    annotations.disable(buf)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('drops obsolete replies and associates live replies with their buffer',
     function ()
    local first = vim.api.nvim_create_buf(true, false)
    local second = vim.api.nvim_create_buf(true, false)
    for _, buf in ipairs({ first, second }) do
      vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                                 { '* [[id:node][label]]' })
      annotations.enable(buf)
    end
    annotations.cache = {}
    annotations.epoch = 20
    annotations.requests.old = {
      buf = first,
      buffer_generation = vim.b[first].skg_link_annotations_buffer_generation,
      tick = vim.api.nvim_buf_get_changedtick(first),
      epoch = 20, ids = { 'node' } }
    annotations.requests.right = {
      buf = second,
      buffer_generation = vim.b[second].skg_link_annotations_buffer_generation,
      tick = vim.api.nvim_buf_get_changedtick(second),
      epoch = 20, ids = { 'node' } }
    vim.api.nvim_buf_set_lines(first, 0, -1, false,
                               { '* edited [[id:node][label]]' })
    annotations.handle_response(sexpr.read(
      '((request-id "old") (results (("node" missing))))'))
    assert.is_nil(annotations.cache.node)
    annotations.handle_response(sexpr.read(
      '((request-id "right")'
      .. ' (results (("node" resolved "node" "main"))))'))
    assert.same({ 'resolved', 'node', 'main' }, annotations.cache.node)
    assert.is_nil(annotations.requests.old)
    assert.is_nil(annotations.requests.right)
    annotations.requests.old_repo_set = {
      buf = second,
      buffer_generation = vim.b[second].skg_link_annotations_buffer_generation,
      tick = vim.api.nvim_buf_get_changedtick(second),
      epoch = 20, ids = { 'node' } }
    annotations.epoch = 21
    annotations.handle_response(sexpr.read(
      '((request-id "old_repo_set") (results (("node" missing))))'))
    assert.same({ 'resolved', 'node', 'main' }, annotations.cache.node)
    annotations.requests.dead_buffer = {
      buf = first, buffer_generation = 1, tick = 1, epoch = 21,
      ids = { 'node' } }
    vim.api.nvim_buf_delete(first, { force = true })
    annotations.handle_response(sexpr.read(
      '((request-id "dead_buffer") (results (("node" missing))))'))
    assert.same({ 'resolved', 'node', 'main' }, annotations.cache.node)
    annotations.requests.old_connection = {
      buf = second, buffer_generation = 1, tick = 1, epoch = 21,
      ids = { 'node' } }
    annotations.connection_reset()
    assert.is_nil(annotations.requests.old_connection)
    annotations.disable(first)
    annotations.disable(second)
    vim.api.nvim_buf_delete(second, { force = true })
  end)
  it('paints, at a reply, only the links its answers leave missing',
     function ()
    -- Mirrors test-skg-link-annotations-a-reply-paints-the-links-its-request-found.
    -- Neovim scans the buffer again at the reply (M.collect), where
    -- Emacs paints the links its request's scan found.
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                               { '* [[id:gone][gone]] and [[id:here][here]]' })
    annotations.enable(buf)
    annotations.cache = {}
    annotations.epoch = 30
    annotations.requests.scanned = {
      buf = buf,
      buffer_generation = vim.b[buf].skg_link_annotations_buffer_generation,
      tick = vim.api.nvim_buf_get_changedtick(buf),
      epoch = 30, ids = { 'gone', 'here' } }
    annotations.handle_response(sexpr.read(
      '((request-id "scanned") (results (("gone" missing)'
      .. ' ("here" resolved "here" "main"))))'))
    local painted = {}
    for _, mark in ipairs(marks(buf)) do
      table.insert(painted, vim.api.nvim_buf_get_lines(
        buf, mark[2], mark[2] + 1, false)[1]:sub(mark[3] + 1, mark[4].end_col))
    end
    assert.are.same({ 'gone' }, painted)
    assert.is_nil(annotations.requests.scanned)
    annotations.disable(buf)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('annotates only real links, per the cases shared with Rust and Emacs',
     function ()
    local cases = shared_cases()
    assert.is_true(#cases > 5)
    for _, case in ipairs(cases) do
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, case.lines)
      local gnids = {}
      for _, position in ipairs(annotations.collect(buf)) do
        table.insert(gnids, position.id) end
      assert.are.same({ case.name, case.live }, { case.name, gnids })
      vim.api.nvim_buf_delete(buf, { force = true })
    end
  end)

  it('ends a block at a headline, as a body ends on the server', function ()
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, {
      '* h', '#+begin_example', '[[id:a][A]]', '* next [[id:b][B]]' })
    local gnids = {}
    for _, position in ipairs(annotations.collect(buf)) do
      table.insert(gnids, position.id) end
    assert.are.same({ 'b' }, gnids)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('wipes the marks at an edit, and paints them again once edits pause',
     function ()
    -- Mirrors skg-link-annotations--after-change: old marks never sit
    -- on text an edit moved.
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                               { '* [[id:gone][gone]]' })
    annotations.cache.gone = { 'missing' }
    annotations.enable(buf)
    assert.are.equal(1, #marks(buf))
    vim.api.nvim_buf_set_text(buf, 0, 2, 0, 2, { 'new ' })
    assert.are.equal(0, #marks(buf))
    vim.wait(1000, function () return #marks(buf) == 1 end, 10)
    assert.are.equal(1, #marks(buf))
    assert.are.equal(17, marks(buf)[1][3]) -- the label, moved
    annotations.disable(buf)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('wipes at an edit only the marks of the lines it touched', function ()
    -- Mirrors test-skg-link-annotations-an-edit-drops-only-its-lines-annotations:
    -- a gesture edits many headlines one by one, and the marks elsewhere
    -- moved with their text.
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
      { '* first [[id:gone][gone]]', '* second [[id:also-gone][also gone]]' })
    annotations.cache.gone = { 'missing' }
    annotations.cache['also-gone'] = { 'missing' }
    annotations.enable(buf)
    local function marked_rows ()
      local rows = {}
      for _, mark in ipairs(marks(buf)) do table.insert(rows, mark[2]) end
      table.sort(rows)
      return rows
    end
    assert.are.same({ 0, 1 }, marked_rows())
    vim.api.nvim_buf_set_text(buf, 0, 2, 0, 2, { 'new ' })
    assert.are.same({ 1 }, marked_rows())
    vim.wait(1000, function () return #marks(buf) == 2 end, 10)
    assert.are.same({ 0, 1 }, marked_rows())
    vim.api.nvim_buf_set_lines(buf, 1, 2, false, {})
    assert.are.same({ 0 }, marked_rows())
    annotations.disable(buf)
    vim.api.nvim_buf_delete(buf, { force = true })
  end)
end)
