-- Mirrors test-skg-org-todo-keeps-the-metadata and
-- test-skg-org-todo-from-a-body-line-keeps-the-metadata in
-- tests/elisp/test-skg-metadata.el: org's TODO commands cycle a
-- headline's keyword after its metadata, by every route into them
-- (metadata.wrap_org_todo_actions, the analog of the advice on
-- org-todo), in a view, which nvim-orgmode cannot read as a file, and
-- from a body line.

local metadata = require('skg.metadata')

do -- nvim-orgmode and its parser, as in insert_heading_prompt_spec.lua.
  local busted = vim.api.nvim_get_runtime_file(
    'lua/plenary/busted.lua', false)[1]
  local start = vim.fn.fnamemodify(busted, ':h:h:h:h')
  for _, plugin in ipairs({ 'orgmode', 'nvim-org-treesitter-parser' }) do
    if vim.fn.isdirectory(start .. '/' .. plugin) == 1 then
      vim.opt.runtimepath:append(start .. '/' .. plugin) end
  end
  require('orgmode').setup({})
end

local buffers_made = 0

---A buffer named NAME_PREFIX and a count, holding LINES, the cursor on
---line CURSOR_LINE (default 1).
local function org_buffer (name_prefix, lines, cursor_line)
  local buf = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_set_current_buf(buf)
  buffers_made = buffers_made + 1
  vim.api.nvim_buf_set_name(buf, name_prefix .. buffers_made)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  vim.bo[buf].filetype = 'org'
  vim.api.nvim_win_set_cursor(0, { cursor_line or 1, 0 })
  return buf
end

---Run nvim-orgmode's ACTION, the wrap in place.
local function org_action (action)
  metadata.wrap_org_todo_actions()
  require('orgmode').action(action)
end

local function first_line ()
  return vim.api.nvim_buf_get_lines(0, 0, 1, false)[1]
end

describe("org's TODO commands in skg buffers", function ()
  after_each(function ()
    vim.api.nvim_buf_delete(0, { force = true })
  end)

  it('cycle the keyword after the metadata in a view, keeping tags', function ()
    org_buffer('skg://view ', { '* (skg node (gnid a)) a title  :tag:' })
    org_action('org_mappings.todo_next_state')
    assert.are.equal('* (skg node (gnid a)) TODO a title  :tag:', first_line())
    org_action('org_mappings.todo_next_state')
    assert.are.equal('* (skg node (gnid a)) DONE a title  :tag:', first_line())
    org_action('org_mappings.todo_next_state')
    assert.are.equal('* (skg node (gnid a)) a title  :tag:', first_line())
    org_action('org_mappings.todo_prev_state')
    assert.are.equal('* (skg node (gnid a)) DONE a title  :tag:', first_line())
  end)

  it("cycle the headline above from a body line", function ()
    org_buffer('skg://view ', { '* (skg node (gnid a)) a', 'body' }, 2)
    org_action('org_mappings.todo_next_state')
    assert.are.same({ '* (skg node (gnid a)) TODO a', 'body' },
                    vim.api.nvim_buf_get_lines(0, 0, -1, false))
  end)

  it('cycle a headline with metadata in a file, through the same keys',
     function ()
    org_buffer(vim.fn.tempname() .. '-', { '* (skg node (gnid a)) a' })
    vim.cmd('file ' .. vim.fn.tempname() .. '.org')
    metadata.todo_cycle(1)
    assert.are.equal('* (skg node (gnid a)) TODO a', first_line())
  end)

  it('leave a plain org file to nvim-orgmode', function ()
    org_buffer(vim.fn.tempname() .. '-', { '* a' })
    vim.cmd('file ' .. vim.fn.tempname() .. '.org')
    assert.is_false(metadata.skg_todo_cycle_applies_p())
    org_action('org_mappings.todo_next_state')
    assert.are.equal('* TODO a', first_line())
  end)
end)
