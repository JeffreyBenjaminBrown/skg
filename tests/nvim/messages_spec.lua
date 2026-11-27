-- Coverage for where skg.messages shows a message buffer: where
-- Emacs's 'display-buffer' would (skg-big-nonfatal-message), keeping
-- the cursor in the window it was in, and with the window's cursor on
-- the start of what was appended (skg--append-to-server-warnings);
-- and how 'quit_window' gives such a window back, as Emacs's
-- 'quit-window' does.

local messages = require('skg.messages')

describe('skg.messages display', function ()
  local real_notify, real_columns, real_lines

  local function only_one_window ()
    vim.cmd('silent! only!')
    vim.cmd('enew!')
  end

  local function wipe (name)
    for _, existing in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(existing) == name then
        vim.api.nvim_buf_delete(existing, { force = true }) end end
  end

  before_each(function ()
    real_notify, real_columns, real_lines = vim.notify, vim.o.columns, vim.o.lines
    vim.notify = function () end
    only_one_window()
  end)

  after_each(function ()
    vim.notify = real_notify
    vim.o.columns, vim.o.lines = real_columns, real_lines
    only_one_window()
    wipe('skg://test messages')
  end)

  ---The window, other than the current one, that shows BUF, or nil.
  local function window_showing (buf)
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      if vim.api.nvim_win_get_buf(window) == buf then return window end end
    return nil
  end

  it('splits a narrow lone window below, keeping the cursor', function ()
    vim.o.columns, vim.o.lines = 100, 40
    local view = vim.api.nvim_get_current_win()
    local buf = messages.big_nonfatal_message(
      'skg://test messages', 'said', '* one\n* two')
    local shown = window_showing(buf)
    assert.are.equal(view, vim.api.nvim_get_current_win())
    assert.are_not.equal(view, shown)
    assert.are.equal(vim.o.columns, vim.api.nvim_win_get_width(shown))
  end)

  it('splits a wide window beside it', function ()
    vim.o.columns, vim.o.lines = 200, 40
    local view = vim.api.nvim_get_current_win()
    local buf = messages.big_nonfatal_message(
      'skg://test messages', 'said', '* one')
    local shown = window_showing(buf)
    assert.are.equal(view, vim.api.nvim_get_current_win())
    assert.are.equal(vim.api.nvim_win_get_height(view),
                     vim.api.nvim_win_get_height(shown))
    assert.is_true(vim.api.nvim_win_get_width(shown) < 200)
  end)

  it('borrows another window when none can be split', function ()
    vim.o.columns, vim.o.lines = 100, 40
    vim.cmd('split')
    local view = vim.api.nvim_get_current_win()
    local windows = #vim.api.nvim_tabpage_list_wins(0)
    local buf = messages.big_nonfatal_message(
      'skg://test messages', 'said', '* one')
    assert.are.equal(windows, #vim.api.nvim_tabpage_list_wins(0))
    assert.are.equal(view, vim.api.nvim_get_current_win())
    assert.are_not.equal(view, window_showing(buf))
  end)

  it('reuses the window already showing it, and puts its cursor on'
     .. ' what was appended', function ()
    vim.o.columns, vim.o.lines = 100, 40
    local buf = messages.big_nonfatal_message_appended(
      'skg://test messages', 'said', '* first\n** a\n** b')
    local shown = window_showing(buf)
    local windows = #vim.api.nvim_tabpage_list_wins(0)
    messages.big_nonfatal_message_appended(
      'skg://test messages', 'said', '* second\n** c')
    assert.are.equal(windows, #vim.api.nvim_tabpage_list_wins(0))
    assert.are.equal(shown, window_showing(buf))
    assert.are.same({ 4, 0 }, vim.api.nvim_win_get_cursor(shown))
  end)

  it('quit_window closes a window made for the buffer', function ()
    vim.o.columns, vim.o.lines = 100, 40
    local view = vim.api.nvim_get_current_win()
    local buf = messages.big_nonfatal_message(
      'skg://test messages', 'said', '* one')
    messages.quit_window(buf)
    assert.are.same({ view }, vim.api.nvim_tabpage_list_wins(0))
    assert.is_true(vim.api.nvim_buf_is_valid(buf))
  end)

  it('quit_window gives a borrowed window its earlier buffer', function ()
    vim.o.columns, vim.o.lines = 100, 40
    vim.cmd('split')
    local view = vim.api.nvim_get_current_win()
    local other = vim.tbl_filter(function (window) return window ~= view end,
                                 vim.api.nvim_tabpage_list_wins(0))[1]
    local earlier = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_win_set_buf(other, earlier)
    local buf = messages.big_nonfatal_message(
      'skg://test messages', 'said', '* one')
    assert.are.equal(buf, vim.api.nvim_win_get_buf(other))
    messages.quit_window(buf)
    assert.are.equal(2, #vim.api.nvim_tabpage_list_wins(0))
    assert.are.equal(earlier, vim.api.nvim_win_get_buf(other))
    vim.api.nvim_buf_delete(earlier, { force = true })
  end)
end)
