-- PURPOSE: The marks Emacs's mode line shows for skg, as one string a
-- statusline can show ('marks'): the mode name of a view ("SKG", with
-- the perspective it shows when that is not its root homes, as
-- skg.buffer's 'perspective_mode_line' gives it), of the follow
-- confirmation buffer ("skg-follow-ask") and of the commit-message
-- buffer ("skg-commit-message"), then the lighters of the skg modes on
-- in the buffer: heralds " ⟪Y⟫", readable IDs " skg-titles", the
-- linkstack buffer " Linkstack", a search that makes a link
-- " skg-link", the metadata editor " SExp-Edit", a '.skg' file
-- " skg-file", a report buffer " skg-report" and zippy " Zippy". The
-- client draws no statusline of its own, which would override the
-- user's; put
-- '%{v:lua.require'skg.mode_line'.marks()}' in yours. Each mark is read
-- from the buffer variable its module sets. Emacs's mode line is
-- drawn from 'mode-name' and each minor mode's ':lighter'.

local M = {}

---The mode name Emacs shows for BUF, or nil where skg names no mode.
---@param buf integer
---@return string|nil
function M.mode_name (buf)
  if vim.b[buf].skg_follow_source ~= nil then return 'skg-follow-ask' end
  if vim.b[buf].skg_commit_processed_only ~= nil then
    return 'skg-commit-message' end
  if vim.b[buf].skg_content_view then
    return 'SKG' .. require('skg.buffer').perspective_mode_line(buf) end
  return nil
end

-- Each skg mode's lighter, after the buffer variable that says it is
-- on, in the order Emacs's mode line shows them.
M.lighters = {
  { variable = 'skg_heralds', lighter = ' ⟪Y⟫', on = true },
  { variable = 'skg_readable_ids', lighter = ' skg-titles', on = true },
  { variable = 'skg_linkstack_buffer', lighter = ' Linkstack', on = true },
  { variable = 'skg_link_target_buf', lighter = ' skg-link' },
  { variable = 'skg_edit_source_buf', lighter = ' SExp-Edit' },
  { variable = 'skg_file_buffer', lighter = ' skg-file', on = true },
  { variable = 'skg_report_buffer', lighter = ' skg-report', on = true },
  { variable = 'skg_zippy', lighter = ' Zippy', on = true },
}

---The skg marks of BUF's mode line (default the current buffer): its
---mode name (M.mode_name), then its modes' lighters; "" where it has
---none.
---@param buf integer|nil
---@return string
function M.marks (buf)
  buf = (buf == nil or buf == 0) and vim.api.nvim_get_current_buf() or buf
  local marks = { M.mode_name(buf) or '' }
  for _, mode in ipairs(M.lighters) do
    local value = vim.b[buf][mode.variable]
    if (mode.on and value == true) or (not mode.on and value ~= nil) then
      table.insert(marks, mode.lighter) end
  end
  return vim.trim(table.concat(marks))
end

return M
