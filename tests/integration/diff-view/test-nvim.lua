-- Integration test: the diff view, end to end, nvim client. The
-- Lua mirror of test-emacs.el in this directory; see run-test.sh for
-- the data.
--
-- Phase 1: Open the diff view; its buffers open, and <localleader>ncu,
--          walked from the top of the "all changes" buffer, reaches
--          every unprocessed change.
-- Phase 1b: His example: alpha's new ym follows gamma's yt, which
--          gamma's xt contains, which follows alpha's xm. ym is drawn
--          under the root xm, through xm's flock folder, xt and yt's
--          flock folder, editable there and nowhere else, and
--          '<localleader>mbP' on xm marks it.
-- Phase 2: Mark and unmark with each letter and each walk, and see
--          what the server says is processed: 5 of 10 changed nodes
--          (m, n, n2, n3 and ym).
-- Phase 3: Commit the processed (:SkgStageAndCommit): those 5 go in, in
--          alpha and beta; the other 5 are left, and r keeps its mark
--          on its new child n.
-- Phase 4: Mark every change processed, through '<localleader>mbP'
--          on each root of the "all changes" buffer, and see "Commit
--          ready"; then unmark t, so that not everything is.
-- Phase 5: Commit everything (:SkgStageAndCommitEverything), typing "yes" when
--          asked; alpha is committed, the foreign skgrepo is not, and
--          the buffers keep their roots, which show no change any more.
-- Phase 6: With d referenced again by hand, rebuild, which
--          rerenders every view; open a view of r beside the
--          buffers of the diff view, one of which r is a root of,
--          and investigate the unknown node d.
-- Phase 7: Follow t empty (<localleader>mf) into beta from the "all
--          changes" buffer. The follower's redraw, which would otherwise
--          show it only in t's flock folder, appends it as a root,
--          last and editable; <localleader>ncu, walked from the top,
--          visits it there and skips its mention under t.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(180)

local data_dir = vim.fn.fnamemodify(
  debug.getinfo(1, 'S').source:sub(2), ':p:h') .. '/data/'

local notified = {} -- every notification, oldest first
vim.notify = function (msg) table.insert(notified, tostring(msg)) end

---@param pattern string a Lua pattern
---@return string|nil the newest notification matching PATTERN
local function newest_notification (pattern)
  for i = #notified, 1, -1 do
    if notified[i]:find(pattern) then return notified[i] end
  end
  return nil
end

---@return integer[] the buffers of the diff view
local function diffView_buffers ()
  local found = {}
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(buf)
       and vim.api.nvim_buf_get_name(buf):find('diff-view: ', 1, true) then
      table.insert(found, buf) end
  end
  return found
end

---@return integer|nil the "all changes" buffer
local function all_changes_buffer ()
  for _, buf in ipairs(diffView_buffers()) do
    if vim.api.nvim_buf_get_name(buf):find('diff-view: all changes', 1, true) then
      return buf end
  end
  return nil
end

---@param skgrepo string data-root-relative
---@return string the summary line of SKGREPO's HEAD commit
local function git_head_summary (skgrepo)
  return vim.trim(vim.fn.system(
    { 'git', '-C', data_dir .. skgrepo, 'log', '-1', '--format=%s' }))
end

print('=== SKG Diff View Integration Test ===')

-- PHASE 1: open the diff view.
print('=== PHASE 1: Open the diff view ===')
require('skg.diff_view').diffView_open()
local all_changes = T.wait_for(function ()
  local buf = all_changes_buffer()
  if buf and T.buffer_text(buf):find('(gnid r)', 1, true) then return buf end
  return nil
end)
if not all_changes then T.fail('Timeout waiting for the "all changes" buffer') end
T.wait_for(function () return #diffView_buffers() >= 3 end, 10)
T.check(#diffView_buffers() >= 3,
        'the all-changes, merges and skgrepo-changes buffers opened')
do
  local text = T.buffer_text(all_changes)
  for _, expected in ipairs({
      '(oldText title)',                    -- t's text edit
      '(homeSkgrepoMove (old alpha) (new beta))',  -- m's move
      'ghost (gnid d)',                    -- d's deletion
      'acquiredFolder',                     -- x's nodeMerge
      '(gnid n3)' }) do                     -- new content, three deep
    T.check(text:find(expected, 1, true) ~= nil,
            'the "all changes" buffer shows ' .. expected)
  end
end

local metadata = require('skg.metadata')
local change_facts = require('skg.change_facts')
local diff_view_motions = require('skg.diff_view_motions')

---@return integer[] the lines of the current buffer that are headlines
---with change facts not processed
local function unprocessed_change_lines ()
  local found = {}
  for lnum, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
    local sexp = line:match('^%*+ %(skg') and metadata.metadata_sexp_at_line_or_nil(lnum)
    if sexp and change_facts.processed_leaves(sexp)
       and not require('skg.processed').processed_p(sexp) then
      table.insert(found, lnum) end
  end
  return found
end

---@return integer[] the lines <localleader>ncu visits, run from the top
---of the current buffer until it stops moving; the first line counts
---when it is an unprocessed change the walk would not skip
local function lines_the_walk_visits ()
  local visited = {}
  if diff_view_motions.diffView_change_start_on_line(1, 'unprocessed', false) then
    table.insert(visited, 1) end
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  while true do
    local before = vim.api.nvim_win_get_cursor(0)[1]
    diff_view_motions.diffView_goto_next_unprocessed_change()
    local after = vim.api.nvim_win_get_cursor(0)[1]
    if after == before then break end
    table.insert(visited, after)
  end
  return visited
end

---@param gnid string
---@return boolean does the current buffer hold an occurrence of GNID
---that is not write-protected?
local function stands_editable (gnid)
  for lnum, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
    if line:match('^%*+ %(skg') and line:find('(gnid ' .. gnid .. ')', 1, true) then
      local sexp = metadata.metadata_sexp_at_line_or_nil(lnum)
      if metadata.occurrence_sexp_p(sexp) and not metadata.node_write_protected_p(sexp) then
        return true end
    end
  end
  return false
end

---Check that <localleader>ncu, walked from the top of the current
---buffer, visits every unprocessed change but a ☮ member of a folder of
---other files whose node stands editable elsewhere in the buffer. WHAT
---names the buffer's state. Returns the lines visited.
local function check_the_walk_reaches_every_unprocessed_change (what)
  local visited = lines_the_walk_visits()
  local is_visited = {}
  for _, v in ipairs(visited) do is_visited[v] = true end
  for _, lnum in ipairs(unprocessed_change_lines()) do
    if not is_visited[lnum] then
      local sexp = metadata.metadata_sexp_at_line_or_nil(lnum)
      T.check(metadata.node_write_protected_p(sexp)
              and stands_editable(metadata.metadata_gnid(sexp)),
              'in ' .. what .. ', <localleader>ncu skips line ' .. lnum
              .. ' only where its node stands editable:\n'
              .. T.buffer_text(vim.api.nvim_get_current_buf()))
    end
  end
  T.check(true, 'in ' .. what .. ', <localleader>ncu visits every unprocessed change ('
          .. #visited .. ')')
  return visited
end

vim.api.nvim_set_current_buf(all_changes)
check_the_walk_reaches_every_unprocessed_change('the "all changes" buffer as it opened')

local processed = require('skg.processed')

-- PHASE 1b: his example.
print('=== PHASE 1b: A follower reached through someone else\'s notes ===')
vim.api.nvim_set_current_buf(all_changes)
do
  local lines = vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)
  local root = nil
  for lnum, line in ipairs(lines) do
    if line:find('^%* %(skg .*%(gnid xm%)') then root = lnum; break end
  end
  if not root then T.fail('xm is no root of the "all changes" buffer:\n' .. T.buffer_text(all_changes)) end
  local outline = {}
  for lnum = root, #lines do
    local line = lines[lnum]
    if lnum > root and line:find('^%* ') then break end
    local stars = line:match('^(%*+) %(skg')
    if stars then
      local what = (line:find('flockFolder', 1, true) and not line:find('(gnid ', 1, true))
          and 'flockFolder'
        or line:match('%(gnid [a-z0-9]+%)')
      if what then table.insert(outline, #stars .. ' ' .. what) end
    end
  end
  T.check(vim.deep_equal(outline, { '1 (gnid xm)', '2 flockFolder', '3 (gnid xt)', '4 (gnid yt)',
                                    '5 flockFolder', '6 (gnid ym)' }),
          "xm's tree is his example: " .. vim.inspect(outline))
  local editable_ym = 0
  for lnum, line in ipairs(lines) do
    if line:match('^%*+ %(skg') and line:find('(gnid ym)', 1, true) then
      local sexp = metadata.metadata_sexp_at_line_or_nil(lnum)
      if metadata.occurrence_sexp_p(sexp) and not metadata.node_write_protected_p(sexp) then
        editable_ym = editable_ym + 1 end
      T.check(not line:find('^%* '), 'ym is no root of its own')
    end
  end
  T.check(editable_ym == 1, 'ym is editable exactly once: ' .. editable_ym)
end

---@param needle string plain text
---@return integer the first line of the "all changes" buffer holding NEEDLE
local function line_holding (needle)
  for lnum, line in ipairs(vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)) do
    if line:find(needle, 1, true) then return lnum end
  end
  T.fail('No line holds ' .. needle .. ':\n' .. T.buffer_text(all_changes))
end

---Run COMMAND on the first headline holding NEEDLE, answering yes if it
---asks, and wait for the processed summary of its save.
local function mark_at (needle, command, what)
  vim.api.nvim_win_set_cursor(0, { line_holding(needle), 0 })
  local before = #notified
  local original_input = vim.fn.input
  vim.fn.input = function () return 'yes' end
  command()
  vim.fn.input = original_input
  require('skg.save').request_save_buffer()
  T.check(T.wait_for(function ()
    for j = before + 1, #notified do
      if notified[j]:find('changed nodes are processed', 1, true) then return true end
    end
    return nil
  end, 20), 'a processed summary after ' .. what)
end

---Check that the headline holding NEEDLE holds PROCESSED (plain text),
---or, when that is nil, no '(processed ...)'.
local function expect_processed (needle, processed_text, what)
  local line = vim.api.nvim_buf_get_lines(
    all_changes, line_holding(needle) - 1, line_holding(needle), false)[1]
  if processed_text then
    T.check(line:find(processed_text, 1, true) ~= nil, what .. ': ' .. line)
  else
    T.check(not line:find('(processed', 1, true), what .. ': ' .. line) end
end

mark_at('(gnid xm)', processed.mark_both_processed_recursive, 'mbP on xm')
expect_processed('(gnid ym)', '(processed node rel))',
                 'mbP on xm marks ym, reached through xt and yt')

-- PHASE 2: mark with each letter and each walk.
print('=== PHASE 2: Mark and unmark ===')
vim.api.nvim_set_current_buf(all_changes)
-- Each letter, without a walk, on the deleted node d.
mark_at('ghost (gnid d)', processed.mark_node_processed, 'mnp on d')
expect_processed('ghost (gnid d)', '(processed node))', 'mnp on d')
mark_at('ghost (gnid d)', processed.mark_rel_processed, 'mrp on d')
expect_processed('ghost (gnid d)', '(processed node rel))', 'mrp on d')
mark_at('ghost (gnid d)', processed.mark_both_unprocessed, 'mbu on d')
expect_processed('ghost (gnid d)', nil, 'mbu on d')
-- The recursive gestures, on the new node n where the buffer shows its
-- content (its first occurrence, write-protected, shows none): each
-- marks every headline under n, n3, three deep, among them.
local n_with_content = '(gnid n) (skgRepos (nodeRepo alpha)) (view'
mark_at(n_with_content, processed.mark_rel_processed_recursive, 'Mrp on n')
expect_processed(n_with_content, '(processed rel))', 'Mrp on n')
expect_processed('(gnid n3)', '(processed rel))', 'Mrp on n, at n3')
mark_at(n_with_content, processed.mark_node_processed_recursive, 'mnP on n')
expect_processed(n_with_content, '(processed node rel))', 'mnP on n')
expect_processed('(gnid n3)', '(processed node rel))', 'mnP on n, at n3')
-- t, edited, not new, is shown under n, so the gesture marked it too;
-- unmark it, for the commit to leave it.
expect_processed('(gnid t)', '(processed node))', 'mnP on n, at t')
mark_at('(gnid t)', processed.mark_node_unprocessed, 'mnu on t')
expect_processed('(gnid t)', nil, 'mnu on t')
-- m's home skgrepo move.
mark_at('(gnid m)', processed.mark_homeSkgrepo_move_processed, 'mhp on m')
expect_processed('(homeSkgrepoMove (old alpha) (new beta))', '(processed)', 'mhp on m')

---The first line of the "all changes" buffer matching PATTERN (a Lua
---pattern), or a failure.
local function line_matching (pattern)
  for lnum, line in ipairs(vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)) do
    if line:find(pattern) then return lnum, line end
  end
  T.fail('No line matches ' .. pattern .. ':\n' .. T.buffer_text(all_changes))
end

---Check that the newest processed summary is EXPECTED.
local function expect_summary (expected, what)
  local summary = newest_notification('changed nodes are processed')
  T.check(summary == expected, what .. ': ' .. tostring(summary))
end

-- r's membership of n, one of r's two changes (it also lost d).
local r_n = '^%*%* .*%(gnid n%)'
do
  vim.api.nvim_win_set_cursor(0, { line_matching(r_n), 0 })
  local before = #notified
  processed.mark_rel_processed()
  require('skg.save').request_save_buffer()
  T.check(T.wait_for(function ()
    for j = before + 1, #notified do
      if notified[j]:find('changed nodes are processed', 1, true) then return true end
    end
    return nil
  end, 20), "a processed summary after mrp on r's n")
  local _, line = line_matching(r_n)
  T.check(line:find('(processed node rel))', 1, true) ~= nil, "mrp on r's n: " .. line)
end
expect_summary('5 of 10 changed nodes are processed, 1 node changed in foreign skgrepos',
               'm, n, n2, n3 and ym are the processed nodes; r is not')

---Open the commit-message buffer by OPENER, write COMMIT_MESSAGE in it,
---and send it, answering "yes" if asked; return the line reporting
---the commit and the prompts shown.
local function commit_from_the_message_buffer (opener, commit_message)
  local stage_and_commit = require('skg.stage_and_commit')
  local before, prompts = #notified, {}
  local original_input = vim.fn.input
  vim.fn.input = function (prompt) table.insert(prompts, prompt) return 'yes' end
  opener()
  local message_buf = stage_and_commit.commit_message_buffer()
  vim.api.nvim_buf_set_lines(message_buf, 0, -1, false, { commit_message, '' })
  vim.api.nvim_buf_call(message_buf, stage_and_commit.commit_message_send)
  local line = T.wait_for(function ()
    for j = before + 1, #notified do
      if notified[j]:find('^Committed ') then return notified[j] end
    end
    return nil
  end, 20)
  vim.fn.input = original_input
  if line == nil then T.fail('no commit was reported: ' .. vim.inspect(notified)) end
  T.wait_for_response(20)
  return line, prompts
end

---Whether FILE of SKGREPO differs from its HEAD, by content: not by
---'git status', which the server's write of the git index can fool
---(see test-emacs.el).
local function git_modified (skgrepo, file)
  local dir = data_dir .. skgrepo
  local at_head = vim.trim(vim.fn.system(
    { 'git', '-C', dir, 'rev-parse', '-q', '--verify', 'HEAD:' .. file }))
  local here = vim.fn.filereadable(dir .. '/' .. file) == 1
    and vim.trim(vim.fn.system({ 'git', '-C', dir, 'hash-object', file }))
    or ''
  return at_head ~= here
end

-- PHASE 3: commit the processed.
print('=== PHASE 3: Commit the processed ===')
do
  local line, prompts = commit_from_the_message_buffer(
    require('skg.stage_and_commit').stage_and_commit,
    'integration commit of the processed')
  T.check(line:find('^Committed 5 nodes, in alpha %([0-9a-f]+%), beta %([0-9a-f]+%)%. 5 changed nodes are left%.$') ~= nil,
          'the commit of the processed: ' .. line)
  T.check(#prompts == 0, 'the commit of the processed asked nothing: ' .. vim.inspect(prompts))
end
T.check(git_head_summary('owned/alpha') == 'integration commit of the processed',
        'alpha was committed')
T.check(git_head_summary('owned/beta') == 'integration commit of the processed',
        'beta was committed')
for _, left in ipairs({ 't.skg', 'r.skg', 'x.skg' }) do
  T.check(git_modified('owned/alpha', left), left .. ', not processed, was left') end
for _, committed in ipairs({ 'n3.skg', 'ym.skg' }) do
  T.check(not git_modified('owned/alpha', committed), committed .. ', processed, was committed') end
T.check(T.wait_for(function ()
  return not T.buffer_text(all_changes):find('homeSkgrepoMove', 1, true) end, 10),
  'the buffer was rerendered after the commit')
do
  local _, line = line_matching(r_n)
  T.check(line:find('(processed rel))', 1, true) ~= nil,
          'r keeps its mark on its new child n after the commit: ' .. line)
end

-- PHASE 4: mark everything, then unmark t.
print('=== PHASE 4: Mark everything but t ===')
-- Every root, contentward. Each gesture saves, which rerenders the
-- buffer, so the roots are found afresh.
local function root_lines ()
  local found = {}
  for lnum, line in ipairs(vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)) do
    if line:find('^%* ') then table.insert(found, lnum) end
  end
  return found
end
---@return boolean does the root at line ROOT hold a change: xm's tree,
---whose change phase 3 committed, holds none
local function root_holds_a_change (root)
  local lines = vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)
  for lnum = root, #lines do
    if lnum > root and lines[lnum]:find('^%* ') then return false end
    if lines[lnum]:find('(leaves ', 1, true) then return true end
  end
  return false
end
for i = 1, #root_lines() do
  if root_holds_a_change(root_lines()[i]) then
    local before = #notified
    vim.api.nvim_win_set_cursor(0, { root_lines()[i], 0 })
    processed.mark_both_processed_recursive()
    require('skg.save').request_save_buffer()
    T.check(T.wait_for(function ()
      for j = before + 1, #notified do
        if notified[j]:find('changed nodes are processed', 1, true) then return true end
      end
      return nil
    end, 20), 'a processed summary after the gesture on root ' .. i)
  end
end
do
  local summary = newest_notification('changed nodes are processed')
  T.check(summary and summary:find('^Commit ready%.'),
          'processed after marking every root: ' .. tostring(summary)
          .. '\n' .. T.buffer_text(all_changes))
end

mark_at('(gnid t)', processed.mark_both_unprocessed, 'mbu on t')
expect_summary('4 of 5 changed nodes are processed, 1 node changed in foreign skgrepos',
               'mbu on t')

-- PHASE 5: commit everything.
print('=== PHASE 5: Commit everything ===')
do
  local line, prompts = commit_from_the_message_buffer(
    require('skg.stage_and_commit').stage_and_commit_everything,
    'integration commit of the rest')
  T.check(line:find('^Committed 5 nodes, in alpha %([0-9a-f]+%)%.$') ~= nil,
          'the commit of everything: ' .. line)
  T.check(vim.deep_equal(prompts, {
    '4 of 5 changed nodes are processed, 1 node changed in foreign skgrepos.'
    .. ' Type yes to commit anyway: ' }),
    'the commit of everything asked first: ' .. vim.inspect(prompts))
end
T.check(git_head_summary('owned/alpha') == 'integration commit of the rest',
        'alpha was committed')
T.check(git_head_summary('owned/beta') == 'integration commit of the processed',
        'beta, with nothing left, was not committed again')
T.check(git_head_summary('foreign/gamma') == 'Initial commit',
        'the foreign skgrepo was not committed')
T.check(T.wait_for(function ()
  for _, buf in ipairs(diffView_buffers()) do
    local text = T.buffer_text(buf)
    if not text:find('^%* ') then return nil end
    for _, change in ipairs({ '(diff ', 'changesetMarker',
                              'oldText', 'homeSkgrepoMove', 'acquiredFolder' }) do
      if text:find(change, 1, true) then return nil end
    end
  end
  return true
end, 10), 'the buffers of the diff view keep their roots, unchanged')

-- PHASE 6: reference d again, by hand; have the server reread the
-- files, which rerenders every view; open a view of r; investigate d
-- there.
print('=== PHASE 6: Investigate the deleted node ===')
T.write_file(data_dir .. 'owned/alpha/r.skg',
  'pid: r\ntitle: the root\ncontains:\n- t\n- m\n- x\n- d\n')
do
  local rerender = require('skg.rerender_all_views')
  local request_rerender_all_views = rerender.request_rerender_all_views
  local rerender_sent = false
  rerender.request_rerender_all_views = function ()
    rerender_sent = true
    return request_rerender_all_views() end
  require('skg.misc_requests').rebuild_session_lifetime_stores()
  T.check(T.wait_for(function () return newest_notification('rebuilt successfully') end, 30),
          'the server reread the files')
  T.check(T.wait_for(function ()
    return rerender_sent and not require('skg.lock').stream_in_progress end, 30),
    'every view was rerendered after the rebuild')
  rerender.request_rerender_all_views = request_rerender_all_views
end
-- The buffers of the diff view survive the rebuild, and r is a root of
-- one. A view request for r does not switch to it: a content view of r
-- opens beside them.
require('skg.single_root_content_view').request_single_root_content_view_from_id('r')
local view = T.wait_for(function ()
  return T.first_buffer_where(function (buf)
    return vim.b[buf].skg_content_view
           and not vim.api.nvim_buf_get_name(buf):find('diff-view: ', 1, true)
           and T.buffer_text(buf):find('unknown (gnid d)', 1, true)
  end)
end)
if not view then T.fail('Timeout waiting for a view of r showing d as unknown') end
T.check(#diffView_buffers() > 0,
        'a content view of r opened beside the buffers of the diff view')
vim.api.nvim_set_current_buf(view)
for lnum, line in ipairs(vim.api.nvim_buf_get_lines(view, 0, -1, false)) do
  if line:find('unknown (gnid d)', 1, true) then
    vim.api.nvim_win_set_cursor(0, { lnum, 0 }) break end
end
require('skg.investigate_unknown_node').investigate_unknown_node()
local answer = T.wait_for_buffer('skg://skg unknown node', 20)
if not answer then T.fail('No investigation buffer') end
T.wait_for(function ()
  return T.buffer_text(answer):find('vanished at commit', 1, true) end)
do
  local text = T.buffer_text(answer)
  print(text)
  for _, expected in ipairs({
      '* d', 'title when last present: doomed', 'vanished at commit',
      'integration commit', 'r (via contains)' }) do
    T.check(text:find(expected, 1, true) ~= nil,
            'the investigation shows ' .. expected)
  end
end

-- PHASE 7: follow t empty into beta from the "all changes" buffer: the
-- redraw appends no root; the new follower stands in t's flock folder,
-- editable, its only occurrence, and <localleader>ncu, walked from
-- the top, visits it there.
print('=== PHASE 7: An empty follower of a note of his stands in its flock folder ===')
vim.api.nvim_set_current_buf(all_changes)
vim.api.nvim_win_set_cursor(0, { line_holding('(gnid t)'), 0 })
---@return integer|nil the line of the "all changes" buffer that names
---a new node
local function new_node_line ()
  for lnum, line in ipairs(vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)) do
    if line:find('^%*+ ') and line:find('(node added)', 1, true) then return lnum end
  end
  return nil
end
---@return integer how many roots the "all changes" buffer has
local function root_count ()
  local count = 0
  for _, line in ipairs(vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)) do
    if line:find('^%* ') then count = count + 1 end
  end
  return count
end
local roots_before = root_count()
do
  local picker = require('skg.picker')
  local completing_read_with_cycle = picker.completing_read_with_cycle
  picker.completing_read_with_cycle = function () return 'beta' end
  require('skg.follow_empty').follow_empty()
  T.check(T.wait_for(new_node_line, 20),
    'the new follower appeared in the "all changes" buffer:\n' .. T.buffer_text(all_changes))
  T.wait_for(function () return not require('skg.lock').stream_in_progress end, 20)
  picker.completing_read_with_cycle = completing_read_with_cycle
end
vim.api.nvim_set_current_buf(all_changes)
do
  local lines = vim.api.nvim_buf_get_lines(all_changes, 0, -1, false)
  local follow_line = new_node_line()
  local follow_text = lines[follow_line]
  local follow_gnid = follow_text:match('%(gnid ([^)]+)%)')
  T.check(follow_text:find('^%*%*+ ') ~= nil,
          "the new follower is no root, but a member of t's flock folder: " .. follow_text)
  T.check(not follow_text:find('writeProtected', 1, true),
          'the new follower is editable there: ' .. follow_text)
  local occurrences = 0
  for _, line in ipairs(lines) do
    if line:find('(gnid ' .. follow_gnid .. ')', 1, true) then occurrences = occurrences + 1 end
  end
  T.check(occurrences == 1, 'the new follower is drawn once')
  T.check(root_count() == roots_before, 'the empty follower appended no root')
  local visited = check_the_walk_reaches_every_unprocessed_change(
    'the "all changes" buffer after an empty follower of t')
  T.check(vim.tbl_contains(visited, follow_line),
          '<localleader>ncu visits the new follower in the flock folder:\n' .. T.buffer_text(all_changes))
end

print('')
print('All diff-view tests passed!')
T.pass()
