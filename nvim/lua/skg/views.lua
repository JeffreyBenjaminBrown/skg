-- PURPOSE: Commands that ask the server to show more of the headline
-- at point, or to show it differently, by adding a (viewRequests ...)
-- atom to its metadata, which the next save fulfills. The folder
-- commands auto-save ('request_view_and_save'): the 'show_folderOf_*'
-- functions, ':SkgShowFolderOf*' ('<localleader>la', 'lh', 'lf',
-- 'lp', 'lc', 'lm', 'lu'), each draw the folders of a relation, or the
-- aliases or flags folder, or the forks folder afresh with the
-- mirrored-content folder after it ('docs/COMMANDS.org', "C-c l"). The
-- editable-view and write-protect requests do not auto-save:
-- 'request_editable_view' (':SkgSetEditable', '<localleader>se'),
-- 'request_write_protected' ('<localleader>sw') and
-- 'request_write_protected_recursive' ('<localleader>sW'). The
-- explicit fork, 'fork_node' (':SkgFork', '<localleader>mf'),
-- auto-saves. Sending the save is skg.save's. The Lua port of
-- elisp/skg-request-views.el.

local compare = require('skg.sexpr.compare')
local focus = require('skg.focus')
local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')

local M = {}

---Request VIEW_REQUEST_TEXT (e.g. '(folder aliases)', 'flags', 'fork') for the headline owning point, then save.
---VERB_PHRASE completes the refusal on a headline that is no node's
---occurrence, "Only a node's occurrence can ..."; 'show a folder' if nil.
---@param view_request_text string
---@param verb_phrase string|nil
function M.request_view_and_save (view_request_text, verb_phrase)
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline') end
  metadata.require_occurrence_at_line(line, verb_phrase or 'show a folder')
  metadata.edit_metadata_at_line(line, sexpr.read(string.format(
    '(skg node (viewRequests %s))', view_request_text)))
  require('skg.save').request_save_buffer()
end

---The folder commands, generated like the elisp macro does.
local command_rows = {
  { 'show_folderOf_aliases', '(folder aliases)' },
  { 'show_folderOf_hides', '(folder hides)' },
  { 'show_folderOf_forks', '(folder forks)' },
  { 'show_folderOf_flags', 'flags' },
  { 'show_folderOf_containers', '(folder containers)' },
  { 'show_folderOf_mentioners', '(folder mentioners)' },
  { 'show_folderOf_mirroredContent', '(folder mirroredContent)' },
}
for _, row in ipairs(command_rows) do
  local name, form = row[1], row[2]
  M[name] = function () M.request_view_and_save(form) end
end

---Request an editable view for the headline at point. On a
---write-protected headline, the save makes it the node's editable
---occurrence and write-protects the one that was, which keeps what it
---shows. On an editable headline, the save extends its content
---editable, up to the server's initial_node_limit extensions. A buffer
---may carry one such request per node. Does not auto-save.
function M.request_editable_view ()
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline') end
  metadata.require_occurrence_at_line(line, 'be made editable')
  if M.another_headline_requests_editable_view(
       line, metadata.node_id(metadata.metadata_sexp_at_line_or_nil(line))) then
    metadata.refuse_at_this_headline(
      'whose node already requests an editable view here',
      'Another occurrence of this node already requests an editable view'
      .. ' here; the save takes one per node') end
  metadata.edit_metadata_at_line(line,
    sexpr.read('(skg node (viewRequests editableView))'))
end

---Whether a headline of the current buffer other than the one at LINE
---is an occurrence of GNID that requests an editable view. The save
---refuses two such requests for one node.
---@param line integer
---@param gnid string|nil
---@return boolean
function M.another_headline_requests_editable_view (line, gnid)
  if not gnid then return false end
  local request = sexpr.read('(skg (viewRequests editableView))')
  for index = 1, vim.api.nvim_buf_line_count(0) do
    if index ~= line then
      local sexp = metadata.metadata_sexp_at_line_or_nil(index)
      if sexp and metadata.node_id(sexp) == gnid
         and compare.subtree_p(sexp, request) then
        return true end
    end
  end
  return false
end

---Request write-protection for the headline at point. At the next
---save, the occurrence's own edits are saved first; then the server
---makes it write-protected, resyncing its title from the graph, and
---makes each of its direct children not affect it, keeping their own
---editability and subtrees. A no-op on a write-protected headline.
---Requesting an editable view (request_editable_view) of another occurrence of
---the node in the same save moves editability there. Does not
---auto-save.
function M.request_write_protected ()
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline') end
  metadata.require_occurrence_at_line(line, 'be write-protected')
  metadata.edit_metadata_at_line(line,
    sexpr.read('(skg node (viewRequests writeProtectedView))'))
end

---Request write-protection for the headline at point and its whole
---content subtree. At the next save, after the subtree's own edits
---are saved, the server makes the occurrence and every node of its
---content subtree write-protected, each child under them not
---affecting its parent. Does not auto-save.
function M.request_write_protected_recursive ()
  local line = focus.owning_headline_line()
  if not line then error('Not on a headline') end
  metadata.require_occurrence_at_line(line, 'be write-protected')
  metadata.edit_metadata_at_line(line,
    sexpr.read('(skg node (viewRequests writeProtectedSubtreeView))'))
end

---Fork the (owned) node at point: create a private clone that
---forks it. Refuses on a modified buffer, so the clone's saved
---state matches what is on screen; otherwise stamps (viewRequests
---fork) and auto-saves. The server answers with the usual
---fork-confirmation buffer.
function M.fork_node ()
  if vim.bo.modified then
    vim.notify('Save the buffer before forking.')
    return end
  M.request_view_and_save('fork', 'be forked')
end

return M
