-- PURPOSE: Take a headline out of its parent's list, or put it back,
-- at the next save: 'detach' (':SkgDetach', <localleader>st) writes
-- 'noClaim' on the headline at point, 'attach' (':SkgAttach', sa)
-- removes it ('set_claim' does both). Neither saves. Until the save, a
-- detached child is a pending detachment ('pending_detachment_p',
-- 'pending_detachment_in_lines'), which the heralds and the herald
-- descriptions ask about; 'reads_claims_p' says whether a parent reads
-- its children's claims at all. Reading and writing the metadata
-- itself is skg.metadata's ('claims_membership_p' says whether a
-- headline claims). The Lua port of elisp/skg-detach-attach.el.

local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')
local shared = require('skg.shared')

local M = {}

local SKG = sexpr.symbol('skg')

-- ── detach and attach ──────────────────────────────────────────────
-- Under a parent that reads claims, to detach a child is to write
-- 'noClaim' on it, so that the next save takes it out of the parent's
-- list; to attach it is to remove the atom, so that the next save puts
-- it in ('docs/glossary.org', "claims membership").

---Write 'noClaim' on the headline at point, so that the next save
---takes it out of its parent's list. Refuses a headline whose parent
---reads no claims (M.reads_claims_p), and one
---that claims nothing already. Does not save. Mirrors skg-detach.
function M.detach ()
  vim.notify(M.set_claim(false))
end

---Remove 'noClaim' from the headline at point, so that the next save
---puts it in its parent's list. Refuses a headline whose parent reads
---no claims, and one that claims membership already. Does not save.
---Mirrors skg-attach.
function M.attach ()
  vim.notify(M.set_claim(true))
end

---Make the headline at point claim membership of its parent's list
---when CLAIMS, else claim nothing, by removing or writing 'noClaim'.
---Errors off a headline, on a headline whose kind cannot carry
---'noClaim', and under a parent that reads no claims.
---@param claims boolean
---@return string what the next save will do, or that nothing changed
function M.set_claim (claims)
  if not metadata.at_headline_p() then error('Not on a headline', 0) end
  local fields = require('skg.sexpr.metadata_fields')
  local verb = claims and 'attach' or 'detach'
  local metadata_sexp = metadata.metadata_sexp_at_line_or_nil(nil)
  local kind = fields.kind_of_sexp(metadata_sexp or { SKG })
  if not vim.tbl_contains(fields.field_names(kind), 'noClaim') then
    error(string.format(
      'Cannot %s: a headline of this kind (%s) claims no membership',
      verb, kind.kind), 0) end
  local ancestors = metadata.ancestor_metadata_sexps_in_lines(
    vim.api.nvim_buf_get_lines(0, 0, -1, false),
    metadata.current_line_number(), 2)
  if not M.reads_claims_p(ancestors[1], ancestors[2]) then
    error(string.format(
      'Cannot %s: the parent reads no claims (it is write-protected,'
      .. ' or no editable node), so no child claims membership of it',
      verb), 0) end
  if claims == metadata.claims_membership_p(metadata_sexp) then
    if claims then
      return 'This headline claims membership already; nothing to attach.'
    end
    return 'This headline claims nothing already; nothing to detach.'
  end
  if claims then
    local pending = M.pending_detachment_p(
      metadata_sexp, ancestors[1], ancestors[2])
    metadata.edit_metadata_at_point(sexpr.read('(skg (DELETE noClaim))'))
    if pending then
      return 'Attached: the detachment is cancelled; the next save keeps'
        .. " this headline in its parent's list."
    end
    return "Attached: the next save puts this headline in its parent's list."
  end
  metadata.edit_metadata_at_point(sexpr.read(
    metadata_sexp and '(skg noClaim)' or '(skg node noClaim)'))
  return "Detached: the next save takes this headline out of its parent's list."
end

-- ── a pending detachment ───────────────────────────────────────────
-- A child the user marked 'noClaim' under an editable parent stays in
-- the buffer but leaves the parent's list at the next save. Until then
-- it is warranted and claims nothing, which no part of its own
-- metadata says, so the heralds ask here and render it as a request.

---@param metadata_sexp any
---@param parent_sexp any|nil
---@param grandparent_sexp any|nil
---@return boolean is METADATA_SEXP, under a parent with PARENT_SEXP
---whose own parent has GRANDPARENT_SEXP, a pending detachment: does it
---carry 'noClaim', does the graph warrant it, and is its parent
---editable? In a followed-and-followers folder, where a follower the viewparent does not
---follow claims nothing too, it must also be a note the viewparent still
---follows (M.followed_by_its_folders_viewparent_p): a detached followee or
---mutual.
function M.pending_detachment_p (metadata_sexp, parent_sexp,
                                 grandparent_sexp)
  return sexpr.is_list(metadata_sexp)
         and not metadata.claims_membership_p(metadata_sexp)
         and M.warranted_by_the_graph_p(metadata_sexp)
         and M.reads_claims_p(parent_sexp, grandparent_sexp)
         and (metadata.folder_atom(parent_sexp) ~= 'followsFolder'
              or M.followed_by_its_folders_viewparent_p(metadata_sexp))
end

---@param metadata_sexp any
---@return boolean does METADATA_SEXP, a member of a folder, name its
---folder's viewparent (ancestor generation 2) among the notes following
---it: '(view (rels (follows (in N (ancestors ... 2 ...)))))'? Mirrors
---skg--followed-by-its-folders-viewparent-p.
function M.followed_by_its_folders_viewparent_p (metadata_sexp)
  return vim.tbl_contains(
    metadata.arguments(metadata.form_at_path(metadata_sexp,
                      { 'view', 'rels', 'follows', 'in', 'ancestors' })),
    '2')
end

---@param metadata_sexp any
---@return boolean is it warranted by the graph: does its '(view ...)'
---carry neither 'noWarrant' nor 'ghostWarrant', and its '(diff ...)'
---no '(rel removed)'? What HEAD alone warrants is no detachment.
function M.warranted_by_the_graph_p (metadata_sexp)
  local view_atoms =
    metadata.arguments(metadata.child_with_head(metadata_sexp, 'view'))
  return not (vim.tbl_contains(view_atoms, 'noWarrant')
              or vim.tbl_contains(view_atoms, 'ghostWarrant')
              or metadata.relationship_removed_p(metadata_sexp))
end

---@param parent_sexp any|nil
---@param grandparent_sexp any|nil
---@return boolean does a parent with PARENT_SEXP, whose own parent has
---GRANDPARENT_SEXP, read its children's claims: a node that is not
---write-protected, or a folder 'shared/herald-styles.json' does not
---list as write-protected whose viewparent is such a node?
function M.reads_claims_p (parent_sexp, grandparent_sexp)
  local folder = metadata.folder_atom(parent_sexp)
  if folder then
    return not vim.tbl_contains(
             shared.herald_styles.folder_heralds.write_protected, folder)
           and metadata.editable_occurrence_sexp_p(grandparent_sexp) end
  return metadata.editable_occurrence_sexp_p(parent_sexp)
end

---M.pending_detachment_p of the headline LINES[INDEX], LINES being a
---buffer's lines, 1-based. Reads headline levels by their stars, and
---looks for the parents only of a headline carrying 'noClaim'.
---@param lines string[]
---@param index integer
---@return boolean
function M.pending_detachment_in_lines (lines, index)
  local metadata_sexp = metadata.metadata_on_line(lines[index])
  if not (metadata_sexp and not metadata.claims_membership_p(metadata_sexp)) then
    return false end
  local ancestors = metadata.ancestor_metadata_sexps_in_lines(lines, index, 2)
  return M.pending_detachment_p(metadata_sexp, ancestors[1], ancestors[2])
end

return M
