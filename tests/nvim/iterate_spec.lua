-- Mirrors tests/elisp/test-skg-iterate.el: '<localleader>ic' and
-- '<localleader>is' (skg.iterate) read the next '<localleader>' key
-- and run its command at each child, or each sibling, of the
-- headline at point. Keys are fed as typeahead, so the iteration
-- reads the command's keys as a user types them. Commands of the
-- spec's own, added to skg.keymaps' tables for the test, change the
-- buffer under the iteration, fail, or play a save.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local iterate = require('skg.iterate')
local keymaps = require('skg.keymaps')
local lock = require('skg.lock')
local metadata = require('skg.metadata')

local view_lines = {
  '* (skg (vnid p) node (gnid p) (skgRepos (nodeRepo r))) parent',
  '** (skg (vnid a) node (gnid a) (skgRepos (nodeRepo r)) writeProtected) a',
  '** (skg (vnid f) forksFolder) forks',
  '*** (skg (vnid m) node (gnid m) (skgRepos (nodeRepo r)) writeProtected) member',
  '** (skg (vnid b) node (gnid b) (skgRepos (nodeRepo r)) writeProtected) b',
  'body of b',
  '*** (skg (vnid g) node (gnid g) (skgRepos (nodeRepo r)) writeProtected) grandchild',
  '** (skg (vnid c) node (gnid c) (skgRepos (nodeRepo r)) writeProtected) c',
  '* (skg (vnid q) node (gnid q) (skgRepos (nodeRepo r))) other root',
}

local leader = vim.api.nvim_replace_termcodes(
  vim.g.maplocalleader or '\\', true, false, true)

local function type_keys (keys)
  vim.api.nvim_feedkeys(leader .. keys, 'x', false)
end

local function line_of (vnid)
  return metadata.line_text(iterate.headline_line_of(0, vnid))
end

local function requests_editable (vnid)
  return line_of(vnid):find('(viewRequests editableView)', 1, true) ~= nil
end

local function vnid_at_cursor ()
  return metadata.metadata_vnid(metadata.metadata_sexp_at_line_or_nil(nil))
end

local function goto_vnid (vnid)
  vim.api.nvim_win_set_cursor(0, { iterate.headline_line_of(0, vnid), 0 })
end

describe('skg.iterate', function ()
  local real_notify
  local notified
  local visits
  local test_commands

  ---Add a command NAME of KIND running FN, bound to '~' .. KEY.
  local function with_test_command (name, key, kind, fn)
    package.loaded['skg.test_iterate_' .. name] = { run = fn }
    keymaps.commands[name] = { module = 'skg.test_iterate_' .. name,
                               fn = 'run', desc = 'a test command',
                               iterate = kind }
    table.insert(keymaps.content_view_bindings, { '~' .. key, name })
    table.insert(test_commands, name)
  end

  before_each(function ()
    notified, visits, test_commands = {}, {}, {}
    real_notify = vim.notify
    vim.notify = function (message) table.insert(notified, message) end
    local buf = helpers.buffer_with(view_lines)
    vim.b[buf].skg_view_id = 'test-iterate'
    keymaps.attach_content_view(buf)
  end)

  after_each(function ()
    vim.notify = real_notify
    lock.stream_in_progress = nil
    for _, name in ipairs(test_commands) do
      keymaps.commands[name] = nil
      package.loaded['skg.test_iterate_' .. name] = nil
      for index, binding in ipairs(keymaps.content_view_bindings) do
        if binding[2] == name then
          table.remove(keymaps.content_view_bindings, index)
          break end
      end
    end
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('binds ic and is in a view, beside in and ip', function ()
    local bound = {}
    for _, binding in ipairs(keymaps.content_view_bindings) do
      bound[binding[1]] = binding[2] end
    assert.are.equal('IterateOverChildren', bound.ic)
    assert.are.equal('IterateOverSiblings', bound['is'])
    assert.are.equal('IdNext', bound['in'])
  end)

  it('runs only commands whose kind is edit or save', function ()
    for name in pairs(keymaps.commands) do
      local kind = keymaps.commands[name].iterate
      assert.is_true(kind == nil or kind == 'edit' or kind == 'save', name)
    end
    assert.are.equal('edit', keymaps.commands.SetEditable.iterate)
  end)

  it('defines each command it runs', function ()
    -- Mirrors test-skg-iterate-every-listed-command-is-defined.
    for _, name in ipairs(iterate.iterable_command_names()) do
      local spec = keymaps.commands[name]
      assert.are.equal('function',
                       type(require(spec.module)[spec.fn]), name)
    end
  end)

  it('ic se writes the editable-view request on each node child, and'
     .. ' leaves the cursor on the parent', function ()
    type_keys('ic' .. leader .. 'se')
    for _, vnid in ipairs({ 'a', 'b', 'c' }) do
      assert.is_true(requests_editable(vnid), vnid) end
    for _, vnid in ipairs({ 'p', 'f', 'm', 'g', 'q' }) do
      assert.is_false(requests_editable(vnid), vnid) end
    assert.are.equal('Ran SetEditable on 3 children', notified[#notified])
    assert.are.equal('p', vnid_at_cursor())
  end)

  it('in zippy, i c s e runs se at each child, as in Emacs the'
     .. " iteration reads zippy's keys", function ()
    local zippy = require('skg.zippy')
    zippy.set(true)
    local succeeded, err = pcall(function ()
      vim.api.nvim_feedkeys('icse', 'mx', false)
      for _, vnid in ipairs({ 'a', 'b', 'c' }) do
        assert.is_true(requests_editable(vnid), vnid) end
      assert.are.equal('Ran SetEditable on 3 children', notified[#notified])
    end)
    zippy.set(false)
    assert(succeeded, err)
  end)

  it('is runs at every sibling, the headline at point among them',
     function ()
    with_test_command('TestVisit', 'v', 'edit', function ()
      table.insert(visits, vnid_at_cursor()) end)
    goto_vnid('b')
    vim.api.nvim_win_set_cursor(0, { iterate.headline_line_of(0, 'b') + 1, 0 })
    type_keys('is' .. leader .. '~v')
    assert.are.same({ 'a', 'b', 'c' }, visits)
    assert.are.equal('b', vnid_at_cursor())
  end)

  it('the siblings of a root are the roots', function ()
    type_keys('is' .. leader .. 'se')
    assert.is_true(requests_editable('p'))
    assert.is_true(requests_editable('q'))
    assert.is_false(requests_editable('a'))
    assert.are.equal('Ran SetEditable on 2 siblings', notified[#notified])
  end)

  it("a folder's children are its members", function ()
    goto_vnid('f')
    type_keys('ic' .. leader .. 'se')
    assert.is_true(requests_editable('m'))
    assert.are.equal('Ran SetEditable on 1 child', notified[#notified])
  end)

  it('ic se on the mirrored-content folder marks each member, passing'
     .. ' over the folder of those the note hides', function ()
    -- Mirrors test-skg-iterate-set-editable-on-the-mirrored-content-folder.
    vim.api.nvim_buf_delete(vim.api.nvim_get_current_buf(), { force = true })
    local buf = helpers.buffer_with({
      '* (skg (vnid x) node (gnid x) (skgRepos (nodeRepo r))) x',
      '** (skg (vnid f) forksFolder) forks',
      '*** (skg (vnid n) node (gnid n) (skgRepos (nodeRepo t)) writeProtected) N',
      '** (skg (vnid u) mirroredContentFolder) mirrored content',
      '*** (skg (vnid y) node (gnid y) (skgRepos (nodeRepo t)) writeProtected) y',
      '*** (skg (vnid z) node (gnid z) (skgRepos (nodeRepo t)) writeProtected) z',
      '*** (skg (vnid h) hiddenMirroredContentFolder) hidden',
      '**** (skg (vnid w) node (gnid w) (skgRepos (nodeRepo t)) writeProtected) w',
      '** (skg (vnid a) node (gnid a) (skgRepos (nodeRepo t))) a' })
    vim.b[buf].skg_view_id = 'test-iterate-mirrored-content'
    keymaps.attach_content_view(buf)
    goto_vnid('u')
    type_keys('ic' .. leader .. 'se')
    for _, vnid in ipairs({ 'y', 'z' }) do
      assert.is_true(requests_editable(vnid), vnid) end
    for _, vnid in ipairs({ 'x', 'n', 'u', 'h', 'w', 'a' }) do
      assert.is_false(requests_editable(vnid), vnid) end
    assert.are.equal('Ran SetEditable on 2 children', notified[#notified])
    assert.are.equal('u', vnid_at_cursor())
  end)

  it('runs a command named to the Ex command', function ()
    keymaps.define_ex_commands()
    vim.cmd('SkgIterateOverChildren StripAttribution')
    for _, vnid in ipairs({ 'a', 'b', 'c' }) do
      assert.is_truthy(line_of(vnid):find('(editRequest stripAttribution)',
                                          1, true)) end
    assert.are.equal('Ran StripAttribution on 3 children',
                     notified[#notified])
  end)

  it('ic dR deletes each child recursively, as C-u C-c i c C-c'
     .. ' <backspace> does', function ()
    -- Mirrors test-skg-iterate-passes-the-prefix-argument-on.
    type_keys('ic' .. leader .. 'dR')
    for _, vnid in ipairs({ 'a', 'b', 'g', 'c' }) do
      assert.is_truthy(line_of(vnid):find('(editRequest delete)', 1, true),
                       vnid) end
    assert.is_falsy(line_of('p'):find('editRequest', 1, true))
  end)

  it("reads a command's name after ':', as Emacs's M-x after C-c i c",
     function ()
    local picker = require('skg.picker')
    local real_read = picker.completing_read_with_cycle
    local offered
    picker.completing_read_with_cycle = function (_prompt, names)
      offered = names
      return 'StripAttribution' end
    vim.api.nvim_feedkeys(':', 't', false)
    local ok, err = pcall(iterate.iterate_over_children)
    picker.completing_read_with_cycle = real_read
    assert(ok, err)
    assert.is_true(vim.tbl_contains(offered, 'StripAttribution'))
    assert.are.equal('Ran StripAttribution on 3 children',
                     notified[#notified])
  end)

  it('runs nothing after Escape, saying nothing, as C-g quits in Emacs',
     function ()
    local before = helpers.buffer_text()
    vim.api.nvim_feedkeys('\27', 't', false)
    local ok, err = pcall(iterate.iterate_over_children)
    assert(ok, err)
    assert.are.equal(before, helpers.buffer_text())
    assert.are.same({}, notified)
  end)

  it('finds each target again after a run moved it', function ()
    with_test_command('TestInsert', 'i', 'edit', function ()
      table.insert(visits, vnid_at_cursor())
      vim.api.nvim_buf_set_lines(0, 0, 0, false,
        { '* a new root, two lines long', 'with a body' })
    end)
    type_keys('ic' .. leader .. '~i')
    assert.are.same({ 'a', 'b', 'c' }, visits)
    assert.are.equal('p', vnid_at_cursor())
  end)

  it('skips a target that vanished, and counts it', function ()
    with_test_command('TestKill', 'k', 'edit', function ()
      table.insert(visits, vnid_at_cursor())
      if vnid_at_cursor() == 'a' then
        local b = iterate.headline_line_of(0, 'b')
        vim.api.nvim_buf_set_lines(0, b - 1, b + 2, false, {}) end
    end)
    type_keys('ic' .. leader .. '~k')
    assert.are.same({ 'a', 'c' }, visits)
    assert.is_truthy(notified[#notified]:match(
      'on 2 of 3 children: 1 was gone when its turn came$'))
  end)

  it('stops at a run that raises an error', function ()
    with_test_command('TestFail', 'x', 'edit', function ()
      table.insert(visits, vnid_at_cursor())
      if vnid_at_cursor() == 'b' then error('Not here', 0) end
    end)
    type_keys('ic' .. leader .. '~x')
    assert.are.same({ 'a', 'b' }, visits)
    assert.are.equal(
      'TestFail failed at child 2 of 3, after it ran on 1: Not here',
      notified[#notified])
  end)

  it('refuses a command it does not run, itself, and an unbound key',
     function ()
    local before = helpers.buffer_text()
    local function refusal (run)
      local ok, err = pcall(run)
      assert.is_false(ok)
      return tostring(err)
    end
    assert.is_truthy(refusal(function ()
      iterate.iterate_over_children('Search') end)
      :match('does not run Search'))
    assert.is_truthy(refusal(function ()
      iterate.iterate_over_children('IterateOverSiblings') end)
      :match('cannot run IterateOverChildren or IterateOverSiblings'))
    vim.api.nvim_feedkeys(leader .. 'sz', 't', false)
    assert.is_truthy(refusal(function () iterate.iterate_over_children() end)
      :match('is undefined'))
    assert.are.equal(before, helpers.buffer_text())
  end)

  it('refuses a target with no viewnode ID', function ()
    vim.api.nvim_buf_set_lines(0, -1, -1, false,
      { '** (skg node (gnid z) writeProtected) pasted' })
    goto_vnid('q')
    local ok, err = pcall(iterate.iterate_over_children, 'SetEditable')
    assert.is_false(ok)
    assert.is_truthy(tostring(err):match(
      'Save first: 1 of the 1 children have no viewnode ID yet'))
  end)

  it('refuses a headline without children', function ()
    goto_vnid('c')
    assert.has_error(function ()
      iterate.iterate_over_children('SetEditable') end)
  end)

  ---Mark the headline at the cursor, then play a save: begin a stream
  ---that a timer ends, redrawing the buffer with a new root above (and
  ---marking it saved) when REDRAW, else leaving it unsaved.
  local function play_save (redraw)
    assert.is_nil(lock.stream_in_progress)
    table.insert(visits, vnid_at_cursor())
    local line = metadata.current_line_number()
    metadata.replace_line(line, metadata.line_text(line)
      :gsub('%) (%S+)$', ' (viewRequests (folder forks))) %1'))
    lock.stream_in_progress = 'save'
    local buf = vim.api.nvim_get_current_buf()
    vim.defer_fn(function ()
      if redraw then
        vim.api.nvim_buf_set_lines(buf, 0, 0, false,
          { '* (skg (vnid n) node (gnid n)) drawn by a save' })
        vim.bo[buf].modified = false
      end
      lock.stream_in_progress = nil
    end, 100)
  end

  it('waits for each save before the next run', function ()
    with_test_command('TestSave', 's', 'save', function ()
      play_save(true) end)
    iterate.iterate_over_children('TestSave')
    assert.are.same({ 'a', 'b', 'c' }, visits)
    local drawn = 0
    for _, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
      if line:find('drawn by a save', 1, true) then drawn = drawn + 1 end
    end
    assert.are.equal(3, drawn)
    for _, vnid in ipairs({ 'a', 'b', 'c' }) do
      assert.is_truthy(line_of(vnid):find('(viewRequests (folder forks))',
                                          1, true), vnid) end
    assert.are.equal('p', vnid_at_cursor())
    assert.are.equal('Ran TestSave on 3 children', notified[#notified])
  end)

  it('stops when a save leaves the view unsaved', function ()
    with_test_command('TestUnsaved', 'u', 'save', function ()
      play_save(false) end)
    vim.bo.modified = false
    iterate.iterate_over_children('TestUnsaved')
    assert.are.same({ 'a' }, visits)
    assert.is_truthy(notified[#notified]:match(
      'failed at child 1 of 3, after it ran on 0: Its save did not finish'))
  end)

  it('refuses in a saved view while another view is unsaved', function ()
    local view = vim.api.nvim_get_current_buf()
    vim.bo[view].modified = false
    local other = vim.api.nvim_create_buf(true, false)
    vim.b[other].skg_view_id = 'other'
    vim.api.nvim_buf_set_lines(other, 0, -1, false, { 'edited' })
    local ok, err = pcall(iterate.iterate_over_children, 'SetEditable')
    vim.api.nvim_buf_delete(other, { force = true })
    assert.is_false(ok)
    assert.is_truthy(tostring(err):match('Another skg view has unsaved edits'))
  end)

  it('refuses a saving command while this view and another are unsaved,'
     .. ' and runs an editing one', function ()
    local view = vim.api.nvim_get_current_buf()
    vim.bo[view].modified = true
    local other = vim.api.nvim_create_buf(true, false)
    vim.b[other].skg_view_id = 'other'
    vim.api.nvim_buf_set_lines(other, 0, -1, false, { 'edited' })
    with_test_command('TestSave', 's', 'save', function ()
      play_save(true) end)
    local ok, err = pcall(iterate.iterate_over_children, 'TestSave')
    assert.is_false(ok)
    assert.is_truthy(tostring(err):match('Another skg view has unsaved edits'))
    assert.are.same({}, visits)
    iterate.iterate_over_children('SetEditable')
    vim.api.nvim_buf_delete(other, { force = true })
    for _, vnid in ipairs({ 'a', 'b', 'c' }) do
      assert.is_true(requests_editable(vnid), vnid) end
  end)

  describe('on children that are not all nodes', function ()
    local mixed_lines = {
      '* (skg (vnid p) node (gnid p) (skgRepos (nodeRepo r))) parent',
      '** (skg (vnid a) node (gnid a) (skgRepos (nodeRepo r)) writeProtected) a',
      '** (skg (vnid u) unknown (gnid u)) unknown',
      '** (skg (vnid h) ghost (gnid h) (skgRepos (nodeRepo r))) ghost',
      '** (skg (vnid r) restricted (gnid r)) restricted',
      '** (skg (vnid a2) node (gnid a) (skgRepos (nodeRepo r)) writeProtected) a again',
    }

    before_each(function ()
      vim.api.nvim_buf_set_lines(0, 0, -1, false, mixed_lines)
      vim.api.nvim_win_set_cursor(0, { 1, 0 })
    end)

    it('ic se skips what se refuses by hand, and counts it', function ()
      local others = { line_of('u'), line_of('h'), line_of('r') }
      iterate.iterate_over_children('SetEditable')
      assert.is_true(requests_editable('a'))
      assert.is_false(requests_editable('a2'))
      assert.are.same(others, { line_of('u'), line_of('h'), line_of('r') })
      assert.are.equal('Ran SetEditable on 1 of 5 children; skipped 3 that'
                       .. ' cannot be made editable, 1 whose node already'
                       .. ' requests an editable view here',
                       notified[#notified])
    end)

    it('by hand, a node request on a non-occurrence refuses and writes'
       .. ' nothing', function ()
      local views = require('skg.views')
      local before = vim.api.nvim_buf_get_lines(0, 0, -1, false)
      for _, vnid in ipairs({ 'u', 'h', 'r' }) do
        for _, fn in ipairs({ views.request_editable_view,
                              views.request_write_protected,
                              views.request_write_protected_recursive,
                              views.show_folderOf_containers,
                              metadata.delete,
                              metadata.strip_attribution }) do
          goto_vnid(vnid)
          local ok, err = pcall(fn)
          assert.is_false(ok)
          assert.is_truthy(tostring(err):match("Only a node's occurrence can"))
        end
      end
      assert.are.same(before, vim.api.nvim_buf_get_lines(0, 0, -1, false))
      goto_vnid('a')
      views.request_editable_view()
      goto_vnid('a2')
      local ok, err = pcall(views.request_editable_view)
      assert.is_false(ok)
      assert.is_truthy(tostring(err):match('already requests an editable view'))
    end)
  end)

  it('a refusal at one headline is a skip, and a message by hand',
     function ()
    local function run ()
      if vnid_at_cursor() == 'b' then
        metadata.refuse_at_this_headline('with nothing to do',
                                         'Nothing to do here') end
      table.insert(visits, vnid_at_cursor())
    end
    with_test_command('TestRefuse', 'n', 'edit', run)
    iterate.iterate_over_children('TestRefuse')
    assert.are.same({ 'a', 'c' }, visits)
    assert.are.equal('Ran TestRefuse on 2 of 3 children; skipped 1 with'
                     .. ' nothing to do', notified[#notified])
    assert.is_false(metadata.headline_refusals_skip)
    goto_vnid('b')
    local ok, err = pcall(run)
    assert.is_false(ok)
    assert.are.equal('Nothing to do here', err)
  end)

  it('a processed mark with nothing to mark is a skip', function ()
    goto_vnid('a')
    local processed = require('skg.processed')
    local ok, err = pcall(processed.mark_node_processed)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):match('no change to mark here'))
    metadata.headline_refusals_skip = true
    ok, err = pcall(processed.mark_node_processed)
    metadata.headline_refusals_skip = false
    assert.is_false(ok)
    assert.are.same({ skg_skip = 'with no change to mark' }, err)
  end)

  it('an interrupt while a save is in flight counts the run, and says'
     .. ' the save is still running', function ()
    with_test_command('TestEndless', 'w', 'save', function ()
      table.insert(visits, vnid_at_cursor())
      lock.stream_in_progress = 'save' end)
    local real_wait = vim.wait
    vim.wait = function () return false, -2 end
    iterate.iterate_over_children('TestEndless')
    vim.wait = real_wait
    assert.are.same({ 'a' }, visits)
    assert.are.equal('Stopped at child 1 of 3, after TestEndless ran on 1;'
                     .. ' its save is still running', notified[#notified])
  end)

  it('outside a view runs only editing commands', function ()
    local view = vim.api.nvim_get_current_buf()
    vim.b[view].skg_view_id = nil
    vim.bo[view].modified = false
    local other = vim.api.nvim_create_buf(true, false)
    vim.b[other].skg_view_id = 'other'
    vim.api.nvim_buf_set_lines(other, 0, -1, false, { 'edited' })
    with_test_command('TestSave', 's', 'save', function ()
      play_save(true) end)
    local ok, err = pcall(iterate.iterate_over_children, 'TestSave')
    assert.is_false(ok)
    assert.is_truthy(tostring(err):match('runs a saving command only in a view'))
    assert.are.same({}, visits)
    iterate.iterate_over_children('SetEditable')
    vim.api.nvim_buf_delete(other, { force = true })
    for _, vnid in ipairs({ 'a', 'b', 'c' }) do
      assert.is_true(requests_editable(vnid), vnid) end
  end)

  it('refuses while a stream runs', function ()
    lock.stream_in_progress = 'save'
    assert.has_error(function ()
      iterate.iterate_over_children('SetEditable') end)
  end)
end)
