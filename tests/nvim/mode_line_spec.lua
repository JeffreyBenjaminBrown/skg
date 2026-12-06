-- The marks of Emacs's mode line for skg (its mode names and the
-- ':lighter's of elisp/heralds-minor-mode.el, skg-readable-ids.el,
-- skg-linkstack.el and the others), as skg.mode_line gives them for a
-- statusline.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local mode_line = require('skg.mode_line')

describe('skg.mode_line', function ()
  after_each(function ()
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('names a view, its perspective and its heralds', function ()
    local buf = helpers.buffer_with({ '* a' })
    assert.are.equal('', mode_line.marks())
    vim.b[buf].skg_content_view = true
    vim.b[buf].skg_heralds = true
    assert.are.equal('SKG ⟪Y⟫', mode_line.marks())
    require('skg.buffer').set_perspective(
      buf, 'skgrepo tracy', 'the perspective of tracy')
    assert.are.equal('SKG:the perspective of tracy ⟪Y⟫', mode_line.marks(buf))
  end)

  it('names the follow confirmation and the commit message', function ()
    local buf = helpers.buffer_with({ '' })
    vim.b[buf].skg_content_view = true
    vim.b[buf].skg_follow_source = 1
    assert.are.equal('skg-follow-ask', mode_line.marks())
    local commit = helpers.buffer_with({ '' })
    vim.b[commit].skg_commit_processed_only = true
    assert.are.equal('skg-commit-message', mode_line.marks())
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('gives each skg mode on in a buffer its lighter', function ()
    local buf = helpers.buffer_with({ '' })
    require('skg.keymaps').attach_file_buffer(buf)
    vim.b[buf].skg_readable_ids = true
    assert.are.equal('skg-titles skg-file', mode_line.marks())
    local report = helpers.buffer_with({ '' })
    require('skg.keymaps').attach_report(report)
    assert.are.equal('skg-report', mode_line.marks())
    local linkstack = helpers.buffer_with({ '' })
    vim.b[linkstack].skg_linkstack_buffer = true
    vim.b[linkstack].skg_heralds = true
    assert.are.equal('⟪Y⟫ Linkstack', mode_line.marks())
    local editor = helpers.buffer_with({ '' })
    vim.b[editor].skg_edit_source_buf = buf
    assert.are.equal('SExp-Edit', mode_line.marks())
    local search = helpers.buffer_with({ '' })
    vim.b[search].skg_content_view = true
    vim.b[search].skg_link_target_buf = buf
    assert.are.equal('SKG skg-link', mode_line.marks())
    for _, other in ipairs({ buf, report, linkstack, editor }) do
      vim.api.nvim_buf_delete(other, { force = true }) end
  end)
end)
