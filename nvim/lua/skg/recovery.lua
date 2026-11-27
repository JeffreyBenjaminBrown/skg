-- PURPOSE: Detached, lossless recovery documents for dirty skg views.
-- ':SkgShowUnsavedChanges' ('show_unsaved_changes') writes, to a file
-- the user names, an Org document holding the view's baseline and
-- current text exactly (as JSON strings) and a unified diff of them
-- ('document'), then opens it. It is not a view: nothing in it
-- reaches the server. The Lua port of elisp/skg-recovery.el.

local buffer = require('skg.buffer')

local M = {}

---The unified diff from BASELINE to CURRENT, headed as
---'diff -u --label "clean baseline" --label "current text"' heads it.
---@param baseline string
---@param current string
---@return string
function M.readable_diff (baseline, current)
  local diff = vim.diff(baseline, current, {
    result_type = 'unified',
    ctxlen = 3,
  })
  if diff == '' then return 'No textual changes.\n' end
  return '--- clean baseline\n+++ current text\n'
    .. (diff:sub(-1) == '\n' and diff or (diff .. '\n'))
end

---@param buf integer
---@return string
function M.document (buf)
  local baseline = vim.b[buf].skg_clean_baseline
  local baseline_available = type(baseline) == 'string'
  local current = buffer.text(buf)
  return table.concat({
    '#+TITLE: Skg unsaved changes recovery',
    '',
    '* Recovery instructions',
    'This is a detached local archive, not a live Skg view. Close archived'
      .. ' views, save the remaining live view, reopen fresh views, and manually'
      .. ' reapply the intended edits. Do not save this entire stale buffer snapshot'
      .. ' over newer graph data.',
    '',
    '* Context',
    '- Buffer name: ' .. vim.api.nvim_buf_get_name(buf),
    '- View ID: ' .. tostring(vim.b[buf].skg_view_id),
    '- Captured UTC: ' .. os.date('!%Y-%m-%dT%H:%M:%SZ'),
    '- Repo-set: unavailable to this client',
    baseline_available
      and '- Baseline: verified client clean baseline'
      or ('- Baseline: unavailable (the current text is still preserved,'
          .. ' but no verified edit diff can be produced)'),
    '',
    '* Exact buffer snapshots',
    'Each repo block is one JSON string. JSON decoding reproduces every'
      .. ' character, including tabs and trailing newlines.',
    '',
    '** Clean baseline',
    baseline_available
      and ('#+begin_src json\n' .. vim.json.encode(baseline)
           .. '\n#+end_src')
      or 'Unavailable.',
    '',
    '** Current text',
    '#+begin_src json',
    vim.json.encode(current),
    '#+end_src',
    '',
    '* Readable unified diff',
    baseline_available
      and ('#+begin_src diff\n' .. M.readable_diff(baseline, current)
           .. '#+end_src')
      or 'Unavailable because the clean baseline was not captured.',
    '',
  }, '\n')
end

---@param path string|nil
---@param overwrite boolean|nil
---@return string|nil
function M.show_unsaved_changes (path, overwrite)
  local source_buf = vim.api.nvim_get_current_buf()
  if not buffer.buffer_p(source_buf)
     or vim.b[source_buf].skg_view_id == nil then
    error('This buffer is not a live skg view') end
  path = path or vim.fn.input(
    'Write unsaved-changes recovery document: ',
    vim.fn.fnamemodify(vim.fn.getcwd(), ':~') .. '/', 'file')
  if not path or path == '' then return nil end
  local destination = vim.fn.fnamemodify(path, ':p')
  if vim.fn.filereadable(destination) == 1 and not overwrite then
    local replace = require('skg.picker').yes_or_no(
      'Overwrite recovery document ' .. destination .. '? ')
    if replace == nil then return nil end -- Esc, as C-g in Emacs
    if not replace then error('Recovery document was not written') end
  end
  local document = M.document(source_buf)
  local file, open_error = vim.uv.fs_open(destination, 'w', 420)
  if not file then error('Could not open recovery document: ' .. open_error) end
  local written, write_error = vim.uv.fs_write(file, document, -1)
  local close_ok, close_error = vim.uv.fs_close(file)
  if not written then
    error('Could not write recovery document: ' .. tostring(write_error)) end
  if not close_ok then
    error('Could not close recovery document: ' .. tostring(close_error)) end
  vim.cmd('edit ' .. vim.fn.fnameescape(destination))
  vim.notify('Created detached unsaved-changes recovery document: '
             .. (vim.uv.fs_realpath(destination) or destination))
  return destination
end

return M
