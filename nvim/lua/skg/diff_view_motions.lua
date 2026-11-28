-- PURPOSE: Move between the diff view's changes ('docs/diff-view.org'):
-- <localleader>rn and <localleader>rp, then 'c' (any), 'u'
-- (unprocessed) or 'p' (processed), move to the next or previous
-- headline with change facts; a capital last letter visits every one.
-- Entry point: 'diffView_goto_change', behind the twelve
-- ':SkgDiffViewGoto*'. Marking a change processed is skg.processed's,
-- which also says whether a headline's change is processed
-- ('processed_p'). The Lua port of elisp/skg-diff-view-motions.el.
--
-- A headline with change facts is one whose metadata carries a '(leaves ...)'
-- fact. It is processed when its '(processed ...)' names every object that
-- fact lists, and otherwise unprocessed. Outside the diff view no
-- headline carries one, so these commands report no change there.
--
-- The plain commands skip a write-protected occurrence (☮, but not a ghost)
-- standing directly in a folder whose changed label says "(other files)"
-- ('other_files' in 'shared/herald-styles.json'): the member records that
-- relationship in its own file, and its change is drawn, and visited, at
-- its node's editable occurrence; they visit it when the buffer holds no
-- such occurrence. The commands ending in '_anywhere' (a capital last
-- letter) visit every headline with change facts. So in any buffer of the
-- diff view the plain commands reach each change at least once.
-- A capital last letter ('rnC') also visits the ☮ members of
-- "(other files)" folders, which the plain motions skip.

local change_facts = require('skg.change_facts')
local metadata = require('skg.metadata')
-- Not named 'processed': the motions' parameter of that name would
-- shadow it.
local skg_processed = require('skg.processed')
local shared = require('skg.shared')

local M = {}

function M.diffView_goto_next_change ()
  M.diffView_goto_change('next', nil, false)
end

function M.diffView_goto_next_unprocessed_change ()
  M.diffView_goto_change('next', 'unprocessed', false)
end

function M.diffView_goto_next_processed_change ()
  M.diffView_goto_change('next', 'processed', false)
end

function M.diffView_goto_previous_change ()
  M.diffView_goto_change('previous', nil, false)
end

function M.diffView_goto_previous_unprocessed_change ()
  M.diffView_goto_change('previous', 'unprocessed', false)
end

function M.diffView_goto_previous_processed_change ()
  M.diffView_goto_change('previous', 'processed', false)
end

function M.diffView_goto_next_change_anywhere ()
  M.diffView_goto_change('next', nil, true)
end

function M.diffView_goto_next_unprocessed_change_anywhere ()
  M.diffView_goto_change('next', 'unprocessed', true)
end

function M.diffView_goto_next_processed_change_anywhere ()
  M.diffView_goto_change('next', 'processed', true)
end

function M.diffView_goto_previous_change_anywhere ()
  M.diffView_goto_change('previous', nil, true)
end

function M.diffView_goto_previous_unprocessed_change_anywhere ()
  M.diffView_goto_change('previous', 'unprocessed', true)
end

function M.diffView_goto_previous_processed_change_anywhere ()
  M.diffView_goto_change('previous', 'processed', true)
end

---Move point to the nearest headline with change facts after point (DIRECTION
---'next') or before it (DIRECTION 'previous'), in buffer order,
---without wrapping: one that is PROCESSED ('processed' or
---'unprocessed'), or any headline with change facts when PROCESSED is nil.
---Unless ANYWHERE, skip one M.diffView_change_of_other_files_p calls a
---change of other files. Point lands at the start of that headline's
---line, where it is easiest to see. When there is none, say so and
---leave point; if the command with ANYWHERE would find one, say which
---key that is.
---@param direction string
---@param processed string|nil
---@param anywhere boolean
function M.diffView_goto_change (direction, processed, anywhere)
  local target = M.diffView_change_position(direction, processed, anywhere)
  if target then
    vim.api.nvim_win_set_cursor(0, target)
  else
    vim.notify(M.diffView_no_change_message(
      direction, processed,
      not anywhere
        and M.diffView_change_position(direction, processed, true) ~= nil))
  end
end

---What a motion between changes in DIRECTION, of kind PROCESSED, says
---when it finds none. OTHERS_EXIST when it skipped some that its
---'_anywhere' command, whose key it names, would visit.
---@param direction string
---@param processed string|nil
---@param others_exist boolean
---@return string
function M.diffView_no_change_message (direction, processed, others_exist)
  local kind = (direction == 'next' and 'further' or 'earlier')
               .. (processed and (' ' .. processed) or '')
  if not others_exist then return 'No ' .. kind .. ' change' end
  local last_letter = processed == 'processed' and 'P'
                      or processed == 'unprocessed' and 'U' or 'C'
  return 'No ' .. kind
         .. ' change but ☮ ones in "(other files)" folders; <localleader>r'
         .. (direction == 'next' and 'n' or 'p') .. last_letter
         .. ' visits them'
end

---Where diffView_goto_change would move point, as {line, col}, or nil.
---@param direction string
---@param processed string|nil
---@param anywhere boolean
---@return table|nil
function M.diffView_change_position (direction, processed, anywhere)
  local cursor = vim.api.nvim_win_get_cursor(0)
  local col = M.diffView_change_start_on_line(cursor[1], processed, anywhere)
  if col and (direction == 'next' and col > cursor[2]
              or direction == 'previous' and col < cursor[2]) then
    return { cursor[1], col } end
  local step = direction == 'next' and metadata.next_headline_line
                                   or metadata.previous_headline_line
  local line_number = step(cursor[1])
  while line_number do
    col = M.diffView_change_start_on_line(line_number, processed, anywhere)
    if col then return { line_number, col } end
    line_number = step(line_number)
  end
  return nil
end

---On a headline with change facts at LINE_NUMBER that is PROCESSED
---(any when nil), and, unless ANYWHERE, is no change of other files
---(M.diffView_change_of_other_files_p), column 0, the start of its line;
---otherwise nil.
---@param line_number integer
---@param processed string|nil
---@param anywhere boolean
---@return integer|nil
function M.diffView_change_start_on_line (line_number, processed, anywhere)
  local stars = metadata.line_text(line_number):match('^(%*+ )%(skg')
  if not stars then return nil end
  local metadata_sexp = metadata.metadata_sexp_at_line_or_nil(line_number)
  if not (metadata_sexp and change_facts.processed_leaves(metadata_sexp)) then
    return nil end
  if processed == 'processed' and not skg_processed.processed_p(metadata_sexp)
     or processed == 'unprocessed' and skg_processed.processed_p(metadata_sexp) then
    return nil end
  if not anywhere
     and M.diffView_change_of_other_files_p(line_number, metadata_sexp) then
    return nil end
  return 0
end

---Is the headline at LINE_NUMBER, with METADATA_SEXP, a write-protected
---occurrence (☮, not a ghost), its parent a folder
---'shared/herald-styles.json' lists in 'folder_heralds.other_files', or
---a forksFolder where it is born only of forking the folder's
---viewparent (M.born_only_forking_its_folders_viewparent_p),
---which it records in its own file; and does its node stand editable
---elsewhere in the buffer (M.diffView_node_stands_editable_in_buffer_p)?
---Its changes are drawn at that editable occurrence, so the plain
---motions skip it there. Where the buffer holds none, they visit it:
---its changes are drawn nowhere else, and none that a commit of the
---processed waits for may be out of their reach. A ghost is visited: a
---deleted forker's fork, say, is drawn nowhere else. So is a forkee or
---a mutual in a forksFolder: the viewparent records that fork. Mirrors
---skg--diffView-change-of-other-files-p.
---@param line_number integer
---@param metadata_sexp any
---@return boolean
function M.diffView_change_of_other_files_p (line_number, metadata_sexp)
  if not (metadata.occurrence_sexp_p(metadata_sexp)
          and metadata.node_write_protected_p(metadata_sexp)) then
    return false end
  local parent = metadata.parent_line(line_number)
  local folder = parent and metadata.folder_atom(
    metadata.metadata_sexp_at_line_or_nil(parent))
  return folder ~= nil
         and (vim.tbl_contains(
                shared.herald_styles.folder_heralds.other_files, folder)
              or (folder == 'forksFolder'
                  and M.born_only_forking_its_folders_viewparent_p(
                        metadata_sexp)))
         and M.diffView_node_stands_editable_in_buffer_p(
               metadata.metadata_gnid(metadata_sexp))
end

---Is some headline of the buffer an occurrence of GNID that is not
---write-protected, where the refresh draws every change the node
---records? A buffer not extended to every change can lack one, as
---after an empty fork (<localleader>me) redraws it with its roots kept:
---the new fork then stands only in its original's forks folder.
---Mirrors skg--diffView-node-stands-editable-in-buffer-p.
---@param gnid string|nil
---@return boolean
function M.diffView_node_stands_editable_in_buffer_p (gnid)
  if not gnid then return false end
  local needle = '(gnid ' .. gnid .. ')'
  for line_number, text in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
    if text:find(needle, 1, true) and text:match('^%*+ %(skg') then
      local occurrence = metadata.metadata_sexp_at_line_or_nil(line_number)
      if metadata.occurrence_sexp_p(occurrence)
         and metadata.metadata_gnid(occurrence) == gnid
         and not metadata.node_write_protected_p(occurrence) then
        return true end
    end
  end
  return false
end

---@param metadata_sexp any
---@return boolean do METADATA_SEXP's birth facts name '(forks out 2)'
---and no '(forks in 2)': is it a member of a forks folder that forks
---the folder's viewparent, which does not fork it? Mirrors
---skg--born-only-forking-its-folders-viewparent-p.
function M.born_only_forking_its_folders_viewparent_p (metadata_sexp)
  local birth = metadata.form_at_path(metadata_sexp, { 'view', 'birth' })
  local function born_of (side)
    if not birth then return false end
    for i = 2, #birth do
      local fact = birth[i]
      if metadata.head_name(fact) == 'forks'
         and vim.deep_equal(metadata.arguments(fact), { side, '2' }) then
        return true end
    end
    return false
  end
  return born_of('out') and not born_of('in')
end

return M
