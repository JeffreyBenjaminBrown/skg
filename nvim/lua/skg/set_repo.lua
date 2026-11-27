-- PURPOSE: Move a node to another skgrepo, its home: 'set_repo'
-- (':SkgSetRepo', <localleader>ss) prompts for the new skgrepo of the
-- node at point, and 'set_repo_recursive' (':SkgSetRepoRecursive', sS)
-- also moves each member descendant that shared its old one. Neither
-- saves; each marks the moved headline a home skgrepo boundary, so its
-- herald shows the pending move. On a headline without metadata,
-- 'set_repo' writes a node's minimal metadata instead
-- ('populate_minimal_node_metadata', which skg.sexpr_edit also uses).
-- 'change_repo_at_line' is the one edit every move makes (the save's
-- fork confirmation uses it too). The prompts are skg.picker's;
-- reading and editing the metadata is skg.metadata's; the relRepo
-- gestures are skg.relRepo_info's. The Lua port of
-- elisp/skg-set-repo.el.

local metadata = require('skg.metadata')
local picker = require('skg.picker')
local sexpr = require('skg.sexpr.parse')

local M = {}

---Write minimal occurrence metadata onto the metadata-less headline
---at point, prompting for an owned skgrepo (no prompt when only one).
---@return string|nil the chosen skgrepo
function M.populate_minimal_node_metadata ()
  local skgrepo = picker.prompt_for_owned_repo()
  if not skgrepo then return nil end
  metadata.edit_metadata_at_point(
    sexpr.read(string.format('(skg node (skgRepos (nodeRepo %s)))',
                             skgrepo)))
  return skgrepo
end

---Prompt for and change the skgrepo of the node at point (S-arrows
---cycle owned skgrepos; typed names accepted). With RECURSIVE, also
---changes every true content descendant whose skgrepo matches. On
---a metadata-less headline, populates it minimally instead.
---Write-protected occurrences are not changed -- the save would
---refuse their skgrepo edits -- and produce a loud warning, with the
---full ID list in :messages. Does not save.
---@param recursive boolean|nil
function M.set_repo (recursive)
  if metadata.headline_metadata_empty_p() then
    M.populate_minimal_node_metadata()
    return end
  metadata.require_occurrence_at_line(nil, 'move to another skgrepo')
  local metadata_sexp = metadata.current_headline_metadata_sexp()
  local current_skgrepo = metadata.node_repo(metadata_sexp)
  if not current_skgrepo then error('Node has no repo') end
  local new_skgrepo =
    picker.prompt_for_repo_change(current_skgrepo)
  if not new_skgrepo then return end
  new_skgrepo = vim.trim(new_skgrepo)
  if new_skgrepo == '' then return end
  if new_skgrepo:match('%s') then
    error('Repo names cannot contain whitespace') end
  if new_skgrepo == current_skgrepo then
    vim.notify('Repo unchanged: ' .. current_skgrepo)
    return end
  M.change_repo_and_report(current_skgrepo, new_skgrepo, recursive)
end

---M.set_repo with RECURSIVE: ':SkgSetRepoRecursive'.
function M.set_repo_recursive ()
  M.set_repo(true)
end

---The body of set_repo once a real move is requested: retarget the
---skgrepos (skipping write-protected occurrences) and report --
---loudly, when write-protected occurrences were skipped: one
---message per skipped ID, then the summary.
---@param old_skgrepo string
---@param new_skgrepo string
---@param recursive boolean|nil
function M.change_repo_and_report (old_skgrepo, new_skgrepo, recursive)
  local changed_count, writeProtected_gnids
  if recursive then
    changed_count, writeProtected_gnids =
      M.change_repo_recursive(old_skgrepo, new_skgrepo)
  else
    changed_count, writeProtected_gnids =
      M.change_repo_at_line_unless_write_protected(
        metadata.current_line_number(), new_skgrepo) end
  for _, gnid in ipairs(writeProtected_gnids) do
    vim.notify(
      'SkgSetRepo: write-protected occurrence not changed '
        .. '(the save would refuse its edit): ' .. gnid) end
  local summary = string.format(
    'Repo changed from %s to %s on %d node%s. Save to apply.',
    old_skgrepo, new_skgrepo, changed_count,
    changed_count == 1 and '' or 's')
  if #writeProtected_gnids == 0 then
    vim.notify(summary)
  else
    vim.notify(summary .. string.format(
      '  WARNING: %d write-protected node%s not changed -- the save '
        .. 'would refuse their edits. See :messages for the ID list.',
      #writeProtected_gnids,
      #writeProtected_gnids == 1 and '' or 's')) end
end

---Set the skgrepo at LINE_NUMBER to NEW_SKGREPO, unless the occurrence
---is write-protected -- the save would refuse that edit.
---@param line_number integer
---@param new_skgrepo string
---@return integer changed node count
---@return string[] the skipped write-protected IDs
function M.change_repo_at_line_unless_write_protected (line_number,
                                                       new_skgrepo)
  local metadata_sexp = metadata.metadata_sexp_at_line_or_nil(line_number)
  if metadata.node_write_protected_p(metadata_sexp) then
    return 0, { metadata.node_id(metadata_sexp) or '(no id)' } end
  return M.change_repo_at_line(line_number, new_skgrepo), {}
end

---Change OLD_SKGREPO to NEW_SKGREPO in this content subtree (root
---inclusive; only member descendants (no noClaim atom) are
---traversed).
---A write-protected occurrence is not edited -- the save would
---refuse its skgrepo edit -- and its ID is returned instead, for the
---caller to warn about, unless the walk also changed that ID's
---editable occurrence: that one carries the move, and the rerender
---after the save shows it everywhere. Its viewdescendants are still
---traversed: they are self-writers, so their skgrepo edits take
---effect even under a write-protected parent.
---@param old_skgrepo string
---@param new_skgrepo string
---@return integer changed node count
---@return string[] the skipped write-protected IDs
function M.change_repo_recursive (old_skgrepo, new_skgrepo)
  local changed_count = 0
  local changed_gnids = {}
  local writeProtected_gnids = {}
  local function change_or_skip (line)
    local metadata_sexp = metadata.metadata_sexp_at_line_or_nil(line)
    if metadata.node_write_protected_p(metadata_sexp) then
      table.insert(writeProtected_gnids,
                   metadata.node_id(metadata_sexp) or '(no id)')
    else
      local gnid = metadata.node_id(metadata_sexp)
      if gnid then changed_gnids[gnid] = true end
      changed_count = changed_count
        + M.change_repo_at_line(line, new_skgrepo) end
  end
  local start_line = metadata.current_line_number()
  local start_level = metadata.outline_level(start_line)
  change_or_skip(start_line)
  local line = metadata.next_headline_line(start_line)
  while line and (metadata.outline_level(line) or 0) > start_level do
    local metadata_sexp = metadata.metadata_sexp_at_line_or_nil(line)
    if not (metadata.occurrence_sexp_p(metadata_sexp)
            and metadata.claims_membership_p(metadata_sexp)) then
      line = metadata.next_headline_after_subtree(line)
    else
      if metadata.node_repo(metadata_sexp) == old_skgrepo then
        change_or_skip(line) end
      line = metadata.next_headline_line(line) end
  end
  return changed_count,
         vim.tbl_filter(function (gnid)
                          return not changed_gnids[gnid] end,
                        writeProtected_gnids)
end

---Set the skgrepo at LINE_NUMBER to NEW_SKGREPO, and mark the headline a
---home skgrepo boundary ('(view repoBoundary)'), so that until the save
---its herald shows the pending move as "⌂:NEW". Each bare part, such as
---'(skgRepos)', first gives a headline lacking that part an empty one,
---for the ENSURE after it to act on. The server skips
---'(view ...)' when it reads a buffer, and the save redraws the
---headline with the boundary it computes.
---@param line_number integer
---@param new_skgrepo string
---@return integer 1
function M.change_repo_at_line (line_number, new_skgrepo)
  metadata.edit_metadata_at_line(line_number, sexpr.read(string.format(
    '(skg (skgRepos) (skgRepos (ENSURE (nodeRepo %s))) (view) (view (ENSURE repoBoundary)))',
    new_skgrepo)))
  return 1
end

return M
