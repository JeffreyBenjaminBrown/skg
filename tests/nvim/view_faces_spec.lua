-- Mirrors tests/elisp/test-skg-view-faces.el: a view's faces, and the
-- other window options a view, heralds and readable IDs need
-- (skg.heralds's 'set_up_window'). Where Emacs remaps faces in the
-- buffer, Neovim sets 'winhighlight' on each window showing it.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local herald_rules = require('skg.herald_rules')
local heralds = require('skg.heralds')

local headline = '* (skg node (gnid 1) (view (rels (contains (out 2)))))'
  .. ' a headline whose title is long enough to reach past the edge of'
  .. ' a window eighty columns wide, were its metadata shown'

---A buffer marked as a view, as skg.buffer's 'configure_view_buffer'
---marks one, showing HEADLINE, in the current window.
---@return integer
local function view_buffer ()
  local buf = helpers.buffer_with({ headline, 'its body' })
  vim.b[buf].skg_content_view = true
  return buf
end

describe('the view faces', function ()
  before_each(helpers.install_fixture_herald_rules)

  after_each(function ()
    vim.cmd('silent! only')
    helpers.wipe_skg_buffers()
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if buf ~= vim.api.nvim_get_current_buf() then
        pcall(vim.api.nvim_buf_delete, buf, { force = true }) end end
  end)

  it('remap the default and the Org groups in a view, and nowhere else',
     function ()
    -- Mirrors test-skg-view-faces-remap-default-and-org-faces.
    local buf = view_buffer()
    heralds.enable(buf)
    local winhighlight = vim.wo.winhighlight
    assert.is_truthy(winhighlight:find('Normal:SkgViewDefault', 1, true))
    assert.is_truthy(winhighlight:find(
      '@org.headline.level1:SkgViewHeadlineLevel1', 1, true))
    assert.is_truthy(winhighlight:find('@org.hyperlink:SkgViewLink', 1, true))
    local default = vim.api.nvim_get_hl(0, { name = 'SkgViewDefault' })
    assert.are.equal(0xffffff, default.fg)
    assert.are.equal(0x000000, default.bg)
    local level1 = vim.api.nvim_get_hl(0, { name = 'SkgViewHeadlineLevel1' })
    assert.are.equal(0xff8888, level1.fg)
    assert.are.equal(0x000000, level1.bg) -- the default's background
    local other = helpers.buffer_with({ 'plain text' })
    assert.are.equal('', vim.wo.winhighlight)
    vim.api.nvim_set_current_buf(buf)
    assert.are.equal(heralds.view_winhighlight, vim.wo.winhighlight)
    vim.api.nvim_buf_delete(other, { force = true })
  end)

  it('lose and regain the headline rainbow at the toggle', function ()
    -- Mirrors test-skg-view-faces-rainbow-headlines-toggle.
    local buf = view_buffer()
    heralds.enable(buf)
    local fg = function (group)
      return vim.api.nvim_get_hl(0, { name = group }).fg end
    assert.are.equal(0xff8888, fg('SkgViewHeadlineLevel1'))
    heralds.toggle_rainbow_headlines()
    assert.is_false(heralds.rainbow_headlines)
    assert.are.equal(0xffffff, fg('SkgViewHeadlineLevel1'))
    assert.are.equal(0xffffff, fg('SkgViewHeadlineLevel5'))
    assert.are.equal(0x00ffff, fg('SkgViewLink'))
    heralds.toggle_rainbow_headlines()
    assert.is_true(heralds.rainbow_headlines)
    assert.are.equal(0xff8888, fg('SkgViewHeadlineLevel1'))
  end)

  it('belong to a view whether its heralds are on or not', function ()
    local buf = view_buffer()
    herald_rules.install_rules(nil)
    local original = herald_rules.ensure_rules
    herald_rules.ensure_rules = function () return nil end
    local quiet = vim.notify
    vim.notify = function () end
    local enabled = heralds.enable(buf) -- no rule table: heralds stay off
    vim.notify = quiet
    herald_rules.ensure_rules = original
    helpers.install_fixture_herald_rules()
    assert.is_false(enabled)
    assert.are.equal(heralds.view_winhighlight, vim.wo.winhighlight)
    heralds.enable(buf)
    heralds.disable(buf)
    vim.cmd('vsplit')
    vim.cmd('enew')
    vim.api.nvim_set_current_buf(buf) -- a new window, heralds off
    assert.are.equal(heralds.view_winhighlight, vim.wo.winhighlight)
  end)

  it('stay out of the other buffers heralds or readable IDs are on in',
     function ()
    -- The linkstack and ancestry buffers draw heralds, and .skg files
    -- readable IDs, in the user's colours, as in Emacs.
    local linkstack = helpers.buffer_with({ headline })
    vim.b[linkstack].skg_linkstack_buffer = true
    heralds.enable(linkstack)
    assert.are.equal('', vim.wo.winhighlight)
    local skg_file = helpers.buffer_with({ '(id "11111111-1111-4111-8111-111111111111")' })
    vim.b[skg_file].skg_readable_ids = true
    heralds.set_up_windows_showing(skg_file)
    assert.are.equal('', vim.wo.winhighlight)
  end)

  it('truncate a view\'s long lines, as Org does', function ()
    vim.o.columns = 80
    local buf = view_buffer()
    heralds.enable(buf)
    assert.is_false(vim.wo.wrap)
    assert.are.equal(1, vim.api.nvim_win_text_height(
      0, { start_row = 0, end_row = 0 }).all)
  end)

  it('never reveal the metadata, in any mode', function ()
    local buf = view_buffer()
    heralds.enable(buf)
    assert.are.equal(2, vim.wo.conceallevel)
    for _, mode in ipairs({ 'n', 'v', 'i', 'c' }) do
      assert.is_truthy(vim.wo.concealcursor:find(mode, 1, true)) end
  end)

  it('colour the hidden stars black, as org-hide is', function ()
    local buf = view_buffer()
    heralds.enable(buf)
    assert.is_truthy(vim.wo.winhighlight:find(
      '@org.leading_stars:SkgViewHiddenStars', 1, true))
    assert.are.equal(0x000000, vim.api.nvim_get_hl(
      0, { name = 'SkgViewHiddenStars' }).fg)
  end)

  it('survive a colorscheme, as Emacs\'s faces survive load-theme',
     function ()
    require('skg.link_annotations')
    require('skg.readable_ids')
    vim.cmd('colorscheme default')
    for _, group in ipairs({ 'SkgHeraldCrucial', 'SkgViewDefault',
                             'SkgViewHeadlineLevel1', 'SkgBrokenLink',
                             'SkgTitle' }) do
      assert.is_not_nil(vim.api.nvim_get_hl(0, { name = group }).fg, group)
    end
  end)
end)
