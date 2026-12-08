-- Mirrors tests/elisp/test-skg-metadata-editing.el: the metadata
-- editor's herald hints, and a round trip through the editor.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local herald_rules = require('skg.herald_rules')
local heralds = require('skg.heralds')
local sexpr_edit = require('skg.sexpr_edit')

describe('the metadata editor', function ()
  after_each(function ()
    herald_rules.install_rules(nil)
    vim.cmd('silent! %bwipeout!')
  end)

  it('appends herald hints as virtual text, never buffer text', function ()
    -- The metadata view appends, per field/value headline, the herald
    -- it produces -- as virtual text, colored tokens inside plain
    -- parens. Fields producing no herald get none.
    helpers.install_fixture_herald_rules()
    local buf = vim.api.nvim_create_buf(true, false)
    local lines = { '* skg', '** node', '** skgRepos', '*** nodeRepo',
                    '**** main', '** writeProtected', '** noClaim',
                    '*** true' }
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    sexpr_edit.decorate_with_heralds(buf)
    local function hint_on_line (needle)
      for row, line in ipairs(lines) do
        if line == needle then
          local marks = vim.api.nvim_buf_get_extmarks(
            buf, sexpr_edit.herald_hints_namespace,
            { row - 1, 0 }, { row - 1, -1 }, { details = true })
          if #marks == 0 then return nil end
          return heralds.chunks_text(marks[1][4].virt_text) end
      end
      error('no line ' .. needle)
    end
    assert.are.equal(' (\u{262e})', hint_on_line('** writeProtected'))
    assert.is_nil(hint_on_line('** noClaim'))
    assert.is_nil(hint_on_line('**** main'))
    assert.is_nil(hint_on_line('*** nodeRepo'))
    -- The buffer text is untouched: applying must not see hints.
    assert.are.same(lines, vim.api.nvim_buf_get_lines(buf, 0, -1, false))
  end)

  it('adds no hint without a rule table', function ()
    herald_rules.install_rules(nil)
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                               { '* skg', '** writeProtected' })
    sexpr_edit.decorate_with_heralds(buf)
    assert.are.same({}, vim.api.nvim_buf_get_extmarks(
      buf, sexpr_edit.herald_hints_namespace, 0, -1, {}))
  end)

  it('opened and applied untouched, sends back what the server wrote',
     function ()
    local headline = '** (skg (vnid 0b) focused folded node (gnid n)'
      .. ' (skgRepos (nodeRepo main) (relRepo pub)) noClaim writeProtected'
      .. ' (inPlaceOf o) (editRequest (relRepo pub) (processed node))'
      .. ' (viewRequests editableView) (view cycle)'
      .. ' (diff (rel added) (leaves 1 rel))) a title'
    local source = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(source, 0, -1, false,
                               { '* (skg node (gnid p)) p', headline })
    vim.api.nvim_set_current_buf(source)
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    assert.are_not.equal(source, edit_buf)
    -- ':w' applies nothing, as Emacs's C-x C-s there applies nothing.
    assert.is_false(pcall(vim.cmd, 'write'))
    assert.are.equal(edit_buf, vim.api.nvim_get_current_buf())
    sexpr_edit.apply(edit_buf)
    assert.are.equal(source, vim.api.nvim_get_current_buf())
    assert.are.same({ '* (skg node (gnid p)) p', headline },
                    vim.api.nvim_buf_get_lines(source, 0, -1, false))
    -- The cursor is left at the end of the metadata, on the space
    -- before the title, where Emacs leaves point.
    assert.are.same({ 2, #headline - #' a title' },
                    vim.api.nvim_win_get_cursor(0))
  end)

  it('cycles a write-protected headline to the editable-view request, never off',
     function ()
    -- Mirrors test-sexp-edit-a-write-protected-headline-cycles-to-the-
    -- editable-view-request: on a write-protected headline writeProtected
    -- cycles between true and the request <localleader>se writes, the
    -- mark kept; on an editable one, as before, true then the default.
    local function cycled (headline, times)
      local source = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(source, 0, -1, false,
        { '* (skg node (gnid p) (skgRepos (nodeRepo main))) p', headline })
      vim.api.nvim_set_current_buf(source)
      vim.api.nvim_win_set_cursor(0, { 2, 0 })
      sexpr_edit.view_metadata()
      local edit_buf = vim.api.nvim_get_current_buf()
      for row, line in ipairs(vim.api.nvim_buf_get_lines(edit_buf, 0, -1, false)) do
        if line == '** writeProtected' then
          vim.api.nvim_win_set_cursor(0, { row + 1, 0 }) end
      end
      for _ = 1, times do
        require('skg.sexpr_edit.sexpr_cycling').cycle_right() end
      sexpr_edit.apply(edit_buf)
      return vim.api.nvim_buf_get_lines(source, 1, 2, false)[1]
    end
    local protected = '** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))'
      .. ' writeProtected) n'
    local editable = '** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))) n'
    assert.are.equal('** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))'
                       .. ' writeProtected (viewRequests editableView)) n',
                     cycled(protected, 1))
    assert.are.equal(protected, cycled(protected, 2))
    assert.are.equal(protected, cycled(editable, 1))
    assert.are.equal(editable, cycled(editable, 2))
  end)

  it('refuses to apply after the source buffer is gone, keeping the edits',
     function ()
    -- Mirrors test-sexp-edit-apply-after-the-source-is-gone-keeps-the-edits.
    local source = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(source, 0, -1, false,
      { '* (skg node (gnid p) (skgRepos (nodeRepo main))) p' })
    vim.api.nvim_set_current_buf(source)
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    assert.are_not.equal(source, edit_buf)
    vim.api.nvim_buf_set_lines(edit_buf, -1, -1, false, { '* an edit' })
    vim.api.nvim_buf_delete(source, { force = true })
    local ok, err = pcall(sexpr_edit.apply, edit_buf)
    assert.is_false(ok)
    assert.are.equal('The buffer this metadata came from is no longer open',
                     require('skg.keymaps').refusal_line(err))
    assert.is_true(vim.api.nvim_buf_is_valid(edit_buf))
    assert.is_true(vim.tbl_contains(
      vim.api.nvim_buf_get_lines(edit_buf, 0, -1, false), '* an edit'))
  end)

  it('redraws the hints as the values change', function ()
    -- Cycling editRequest from delete to none removes the delete hint
    -- once the text-changed event fires; the cursor does not move.
    helpers.install_fixture_herald_rules()
    local source = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(source, 0, -1, false, {
      '* (skg node (gnid p) (skgRepos (nodeRepo main))) p',
      '** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))'
        .. ' (editRequest delete)) a title' })
    vim.api.nvim_set_current_buf(source)
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    sexpr_edit.view_metadata()
    local edit_buf = vim.api.nvim_get_current_buf()
    local function hints ()
      local texts = {}
      for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(
          edit_buf, sexpr_edit.herald_hints_namespace, 0, -1,
          { details = true })) do
        table.insert(texts, heralds.chunks_text(mark[4].virt_text)) end
      return texts
    end
    assert.is_true(vim.tbl_contains(hints(), ' (request:delete)'))
    local lines = vim.api.nvim_buf_get_lines(edit_buf, 0, -1, false)
    for row, line in ipairs(lines) do
      if line == '*** delete' then
        vim.api.nvim_win_set_cursor(0, { row, 4 }) end
    end
    require('skg.sexpr_edit.sexpr_cycling').cycle_left()
    assert.are.equal('*** none (default)', vim.api.nvim_get_current_line())
    local cursor = vim.api.nvim_win_get_cursor(0)
    vim.api.nvim_exec_autocmds('TextChanged', { buffer = edit_buf })
    assert.are.same(cursor, vim.api.nvim_win_get_cursor(0))
    assert.is_false(vim.tbl_contains(hints(), ' (request:delete)'))
    assert.is_true(vim.tbl_contains(hints(), ' (\u{262e})'))
  end)
end)
