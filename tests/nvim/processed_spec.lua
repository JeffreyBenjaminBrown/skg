-- Coverage for skg.processed (the processed gestures), the processed
-- summary a save of a diff-view buffer shows, and the motions between
-- changes (skg.diff_view_motions).
-- Mirrors tests/elisp/test-skg-processed.el.

local change_facts = require('skg.change_facts')
local diff_view_motions = require('skg.diff_view_motions')
local metadata = require('skg.metadata')
local picker = require('skg.picker')
local processed = require('skg.processed')
local save = require('skg.save')
local sexpr = require('skg.sexpr.parse')

---Fill a buffer with LINES, run COMMAND with the cursor on line
---LINE_NUMBER, and return the buffer's lines. The save is stubbed;
---it must be called once, or never when ANSWER is 'no'. ANSWER
---answers the question before a wide unmark; without it, that must
---not be asked. No gesture prompts for anything else. A rewritten
---headline without a title ends in a space, as format_headline
---writes it.
local function run (lines, line_number, command, answer)
  local buf = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  vim.api.nvim_set_current_buf(buf)
  vim.api.nvim_win_set_cursor(0, { line_number, 0 })
  local saves = 0
  local original_save = save.request_save_buffer
  local original_read = picker.completing_read_with_cycle
  local original_input = vim.fn.input
  save.request_save_buffer = function () saves = saves + 1 end
  picker.completing_read_with_cycle = function ()
    error('a gesture asked which object')
  end
  -- ANSWER may be a list of answers, asked in turn; the last decides.
  local answers = type(answer) == 'table' and vim.deepcopy(answer) or { answer }
  if type(answer) == 'table' then answer = answer[#answer] end
  vim.fn.input = function (opts)
    assert.is_not_nil(answer, 'the wide-unmark question must not be asked')
    assert.is_truthy(opts.prompt:find(
      processed.WIDE_UNMARK_QUESTION .. '(yes or no) ', 1, true))
    return table.remove(answers, 1)
  end
  local ok, err = pcall(command)
  save.request_save_buffer = original_save
  picker.completing_read_with_cycle = original_read
  vim.fn.input = original_input
  assert(ok, err)
  assert.are.equal(0, saves)
  local result = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  vim.api.nvim_buf_delete(buf, { force = true })
  return result
end

---Run COMMAND with the cursor on line LINE_NUMBER of LINES; it must
---refuse, writing nothing and saving nothing.
local function refused (lines, line_number, command)
  local buf = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  vim.api.nvim_set_current_buf(buf)
  vim.api.nvim_win_set_cursor(0, { line_number, 0 })
  local original_save = save.request_save_buffer
  save.request_save_buffer = function () error('a refused gesture saved') end
  local ok, err = pcall(command)
  save.request_save_buffer = original_save
  local after = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  vim.api.nvim_buf_delete(buf, { force = true })
  assert.is_false(ok)
  assert.is_falsy(tostring(err):find('a refused gesture saved', 1, true))
  assert.are.same(lines, after)
end

describe('skg.processed', function ()
  it('marks a single leaf by a letter of its kind', function ()
    -- A relRepo move is a relationship's leaf, any other the node's own.
    assert.are.same(
      { '** (skg alias noClaim (editRequest (processed)) (view ghostWarrant) (diff (rel removed) (leaves 1))) a1' },
      run({ '** (skg alias noClaim (view ghostWarrant) (diff (rel removed) (leaves 1))) a1' }, 1,
          processed.mark_node_processed))
    assert.are.same(
      { '** (skg (oldText title) (editRequest (unprocessed)) (diff (leaves 1) (processed))) txt' },
      run({ '** (skg (oldText title) (diff (leaves 1) (processed))) txt' }, 1,
          processed.mark_both_unprocessed))
    assert.are.same(
      { '** (skg (relRepoMove (old pub) (new priv)) (editRequest (processed)) (diff (leaves 1))) ' },
      run({ '** (skg (relRepoMove (old pub) (new priv)) (diff (leaves 1)))' }, 1,
          processed.mark_rel_processed))
    refused({ '** (skg (relRepoMove (old pub) (new priv)) (diff (leaves 1)))' }, 1,
            processed.mark_node_processed)
    -- A node's other changes, a reorder among them, are the node's own.
    assert.are.same(
      { '** (skg (otherChanges contentOrder) (editRequest (processed)) (diff (leaves 1))) ',
        'The order of its content (- at HEAD, + now):', '+b', ' a', '-b' },
      run({ '** (skg (otherChanges contentOrder) (diff (leaves 1)))',
            'The order of its content (- at HEAD, + now):', '+b', ' a', '-b' }, 1,
          processed.mark_node_processed))
    refused({ '** (skg (otherChanges attributionChange) (diff (leaves 1)))' }, 1,
            processed.mark_rel_processed)
    -- An unknown viewnode shows no node, only its relationship.
    assert.are.same(
      { '** (skg unknown (gnid k) (editRequest (processed)) (diff (rel added) (leaves 1))) k' },
      run({ '** (skg unknown (gnid k) (diff (rel added) (leaves 1))) k' }, 1,
          processed.mark_rel_processed))
    refused({ '** (skg unknown (gnid k) (diff (rel added) (leaves 1))) k' }, 1,
            processed.mark_node_processed)
    refused({ '** (skg alias (diff (rel added) (leaves 1))) a' }, 1,
            processed.mark_rel_processed)
    -- Without the server's '(diff (leaves ...))' fact, nothing is named.
    refused({ '** (skg (oldText title)) txt' }, 1, processed.mark_both_processed)
  end)

  it('writes the request as the last part of the diff form', function ()
    -- Two levels under 'skg' on a node; a headline without the form
    -- gets one.
    local function write (line, mark_processed, objects)
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, { line })
      vim.api.nvim_set_current_buf(buf)
      processed.write_processed_request(1, mark_processed, objects)
      local result = vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1]
      vim.api.nvim_buf_delete(buf, { force = true })
      return result
    end
    assert.are.equal(
      '* (skg node (gnid k) (skgRepos (nodeRepo r)) (editRequest (unprocessed rel)) (diff (rel added) (leaves 1 rel))) k',
      write('* (skg node (gnid k) (skgRepos (nodeRepo r)) (editRequest (processed rel)) (diff (rel added) (leaves 1 rel))) k',
            false, { 'rel' }))
    assert.are.equal(
      '** (skg alias (editRequest (processed)) (diff (rel added) (leaves 1))) a',
      write('** (skg alias (diff (rel added) (leaves 1))) a', true, {}))
    assert.are.equal(
      '** (skg (homeSkgrepoMove (old x) (new b)) (editRequest (processed))) ',
      write('** (skg (homeSkgrepoMove (old x) (new b))) ', true, {}))
  end)

  it('refuses to write a request on a headline without metadata, as'
     .. ' skg--write-processed-request does', function ()
    for _, line in ipairs({ '* plain', '* (skgrepos are cool) title' }) do
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, { line })
      vim.api.nvim_set_current_buf(buf)
      local ok, refusal = pcall(processed.write_processed_request,
                                1, true, { 'rel' })
      local after = vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1]
      vim.api.nvim_buf_delete(buf, { force = true })
      assert.is_false(ok)
      assert.are.equal('Headline has no skg metadata', refusal)
      assert.are.equal(line, after)
    end
    -- A one-level gesture there says so too; a recursive one finds
    -- nothing to mark, as skg--processed-requests-for-subtree does.
    for command, text in pairs({
        mark_node_processed = 'Headline has no skg metadata',
        mark_both_unprocessed = 'Headline has no skg metadata',
        mark_node_processed_contentward = 'Its node has no change to mark here' }) do
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, { '* plain' })
      vim.api.nvim_set_current_buf(buf)
      local ok, refusal = pcall(processed[command])
      vim.api.nvim_buf_delete(buf, { force = true })
      assert.is_false(ok, command)
      assert.are.equal(text, refusal, command)
    end
  end)

  it('names the letters among the listed objects', function ()
    -- A new member lists two objects, one of them processed: each letter
    -- names its own, without asking.
    local line = '* (skg node (gnid k) (skgRepos (nodeRepo r)) (diff (node added) (rel added) (leaves 2 node rel) (processed rel))) k'
    for command, request in pairs({
        mark_node_processed = '(processed node)',
        mark_rel_processed = '(processed rel)',
        mark_both_processed = '(processed node rel)',
        mark_rel_unprocessed = '(unprocessed rel)',
        mark_node_unprocessed = '(unprocessed node)' }) do
      assert.are.same(
        { '* (skg node (gnid k) (skgRepos (nodeRepo r)) (editRequest ' .. request
          .. ') (diff (node added) (rel added) (leaves 2 node rel) (processed rel))) k' },
        run({ line }, 1, processed[command]), command)
    end
    -- 'b' on a headline that lists one object names that one.
    assert.are.same(
      { '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest (processed node)) (diff (node removed) (leaves 1 node))) d' },
      run({ '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (diff (node removed) (leaves 1 node))) d' }, 1,
          processed.mark_both_processed))
    -- A letter naming nothing listed refuses.
    refused({ '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (diff (node removed) (leaves 1 node))) d' }, 1,
            processed.mark_rel_processed)
    refused({ '* (skg node (gnid c) (skgRepos (nodeRepo r)) (diff (rel added) (leaves 1 rel))) c' }, 1,
            processed.mark_node_unprocessed)
  end)

  it('writes one level down on a changed folder, filtered by the letter', function ()
    local aliases = {
      '* (skg node (gnid ali) (skgRepos (nodeRepo r)) (diff (leaves 2 node))) ali',
      '** (skg aliasFolder)',
      '*** (skg alias noClaim (view ghostWarrant) (diff (rel removed) (leaves 1) (processed))) a1',
      '*** (skg alias) a2',
      '*** (skg alias (diff (rel added) (leaves 1))) a3' }
    assert.are.same({
      aliases[1], aliases[2],
      '*** (skg alias noClaim (editRequest (processed)) (view ghostWarrant) (diff (rel removed) (leaves 1) (processed))) a1',
      aliases[4],
      '*** (skg alias (editRequest (processed)) (diff (rel added) (leaves 1))) a3' },
      run(aliases, 2, processed.mark_node_processed))
    refused(aliases, 2, processed.mark_rel_processed)
    -- A partner folder: 'r' names each member's relationship, 'n' only
    -- the members whose node changed.
    local hiders = {
      '** (skg hiderFolder)',
      '*** (skg node (gnid s1) (skgRepos (nodeRepo r)) (diff (rel added) (leaves 1 rel))) s1',
      '*** (skg node (gnid s2) (skgRepos (nodeRepo r)) (diff (node added) (rel added) (leaves 2 node rel))) s2' }
    assert.are.same({
      hiders[1],
      '*** (skg node (gnid s1) (skgRepos (nodeRepo r)) (editRequest (processed rel)) (diff (rel added) (leaves 1 rel))) s1',
      '*** (skg node (gnid s2) (skgRepos (nodeRepo r)) (editRequest (processed rel)) (diff (node added) (rel added) (leaves 2 node rel))) s2' },
      run(hiders, 1, processed.mark_rel_processed))
    assert.are.same({
      hiders[1], hiders[2],
      '*** (skg node (gnid s2) (skgRepos (nodeRepo r)) (editRequest (processed node)) (diff (node added) (rel added) (leaves 2 node rel))) s2' },
      run(hiders, 1, processed.mark_node_processed))
  end)

  it('takes the letters as they are on a changeset marker at point', function ()
    -- Its 'node' names its members' own leaves, which its '(leaves ...)'
    -- does not list nor count, so unmarking them asks first.
    local lines = { '** (skg (changesetMarker content) (diff (leaves 1 rel) (processed rel)))' }
    local function with (request)
      return { '** (skg (changesetMarker content) (editRequest ' .. request
               .. ') (diff (leaves 1 rel) (processed rel))) ' }
    end
    assert.are.same(with('(processed node)'), run(lines, 1, processed.mark_node_processed))
    assert.are.same(with('(processed node rel)'), run(lines, 1, processed.mark_both_processed))
    assert.are.same(with('(unprocessed rel)'), run(lines, 1, processed.mark_rel_unprocessed))
    assert.are.same(lines, run(lines, 1, processed.mark_node_unprocessed, 'no'))
  end)

  it('honours the letter recursively', function ()
    -- Below the headline at point a changeset marker names only what it
    -- lists, its members naming their own leaves.
    local lines = {
      '* (skg node (gnid r) (skgRepos (nodeRepo r)) (diff (properties changed) (leaves 1 node))) r',
      '** (skg (changesetMarker content) (diff (leaves 2 rel)))',
      '** (skg ghost (gnid d) (skgRepos (nodeRepo r)) (diff (node removed) (rel removed) (leaves 2 node rel))) d',
      '*** (skg node (gnid k) (skgRepos (nodeRepo r)) writeProtected) k',
      '** (skg node (gnid c) (skgRepos (nodeRepo r)) writeProtected (diff (rel added) (leaves 1 rel))) c',
      '** (skg node (gnid m) (skgRepos (nodeRepo r)) writeProtected (diff (rel added) (properties changed) (leaves 3 node rel))) m',
      '*** (skg (oldText title) (diff (leaves 1))) m',
      '* (skg node (gnid other) (skgRepos (nodeRepo r)) (diff (leaves 1 node))) other' }
    assert.are.same({
      lines[1],
      '** (skg (changesetMarker content) (editRequest (processed rel)) (diff (leaves 2 rel))) ',
      '** (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest (processed rel)) (diff (node removed) (rel removed) (leaves 2 node rel))) d',
      lines[4],
      '** (skg node (gnid c) (skgRepos (nodeRepo r)) writeProtected (editRequest (processed rel)) (diff (rel added) (leaves 1 rel))) c',
      '** (skg node (gnid m) (skgRepos (nodeRepo r)) writeProtected (editRequest (processed rel)) (diff (rel added) (properties changed) (leaves 3 node rel))) m',
      lines[7], lines[8] },
      run(lines, 1, processed.mark_rel_processed_contentward))
    assert.are.same({
      '* (skg node (gnid r) (skgRepos (nodeRepo r)) (editRequest (processed node)) (diff (properties changed) (leaves 1 node))) r',
      lines[2],
      '** (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest (processed node)) (diff (node removed) (rel removed) (leaves 2 node rel))) d',
      lines[4], lines[5],
      '** (skg node (gnid m) (skgRepos (nodeRepo r)) writeProtected (editRequest (processed node)) (diff (rel added) (properties changed) (leaves 3 node rel))) m',
      '*** (skg (oldText title) (editRequest (processed)) (diff (leaves 1))) m',
      lines[8] },
      run(lines, 1, processed.mark_node_processed_contentward))
    assert.are.same({
      '* (skg node (gnid r) (skgRepos (nodeRepo r)) (editRequest (processed node)) (diff (properties changed) (leaves 1 node))) r',
      '** (skg (changesetMarker content) (editRequest (processed rel)) (diff (leaves 2 rel))) ',
      '** (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest (processed node rel)) (diff (node removed) (rel removed) (leaves 2 node rel))) d',
      lines[4],
      '** (skg node (gnid c) (skgRepos (nodeRepo r)) writeProtected (editRequest (processed rel)) (diff (rel added) (leaves 1 rel))) c',
      '** (skg node (gnid m) (skgRepos (nodeRepo r)) writeProtected (editRequest (processed node rel)) (diff (rel added) (properties changed) (leaves 3 node rel))) m',
      '*** (skg (oldText title) (editRequest (processed)) (diff (leaves 1))) m',
      lines[8] },
      run(lines, 1, processed.mark_both_processed_contentward))
    -- At point, a changeset marker takes the letters as they are.
    assert.are.same(
      { '** (skg (changesetMarker content) (editRequest (processed node rel)) (diff (leaves 2 rel))) ' },
      run({ lines[2] }, 1, processed.mark_both_processed_contentward))
  end)

  it('hands new nodes in content position to the server, skipping their subtrees', function ()
    -- The request names the letters and 'newContent' (contentward) or
    -- 'newOutward' (outward), which the server expands from the graph;
    -- the walk goes on past it. A new node in a folder is no content.
    local lines = {
      '* (skg node (gnid r) (skgRepos (nodeRepo r)) (diff (properties changed) (leaves 1 node))) r',
      '** (skg node (gnid n) (skgRepos (nodeRepo r)) (diff (node added) (rel added) (leaves 2 node rel))) n',
      '*** (skg node (gnid n2) (skgRepos (nodeRepo r)) (diff (node added) (rel added) (leaves 2 node rel))) n2',
      '*** (skg node (gnid m) (skgRepos (nodeRepo r)) writeProtected (diff (rel added) (properties changed) (leaves 3 node rel))) m',
      '** (skg hiderFolder)',
      '*** (skg node (gnid s) (skgRepos (nodeRepo r)) writeProtected (diff (node added) (rel added) (leaves 2 node rel))) s',
      '** (skg node (gnid c) (skgRepos (nodeRepo r)) (diff (rel added) (leaves 1 rel))) c' }
    for command, walk in pairs({ mark_both_processed_contentward = 'newContent',
                                 mark_both_processed_outward = 'newOutward' }) do
      assert.are.same({
        '* (skg node (gnid r) (skgRepos (nodeRepo r)) (editRequest (processed node)) (diff (properties changed) (leaves 1 node))) r',
        '** (skg node (gnid n) (skgRepos (nodeRepo r)) (editRequest (processed node rel ' .. walk
          .. ')) (diff (node added) (rel added) (leaves 2 node rel))) n',
        lines[3], lines[4], lines[5],
        '*** (skg node (gnid s) (skgRepos (nodeRepo r)) writeProtected (editRequest (processed node rel)) (diff (node added) (rel added) (leaves 2 node rel))) s',
        '** (skg node (gnid c) (skgRepos (nodeRepo r)) (editRequest (processed rel)) (diff (rel added) (leaves 1 rel))) c' },
        run(lines, 1, processed[command]), command)
    end
    -- The letter filters the walk, and the headlines walked in the buffer.
    assert.are.same({
      lines[1],
      '** (skg node (gnid n) (skgRepos (nodeRepo r)) (editRequest (processed rel newContent)) (diff (node added) (rel added) (leaves 2 node rel))) n',
      lines[3], lines[4], lines[5],
      '*** (skg node (gnid s) (skgRepos (nodeRepo r)) writeProtected (editRequest (processed rel)) (diff (node added) (rel added) (leaves 2 node rel))) s',
      '** (skg node (gnid c) (skgRepos (nodeRepo r)) (editRequest (processed rel)) (diff (rel added) (leaves 1 rel))) c' },
      run(lines, 1, processed.mark_rel_processed_contentward))
    -- At a new start, the letter names the headline's own objects too.
    local from_n = { unpack(lines, 2) }
    local expected = vim.deepcopy(from_n)
    expected[1] = '** (skg node (gnid n) (skgRepos (nodeRepo r)) (editRequest (processed node newContent)) (diff (node added) (rel added) (leaves 2 node rel))) n'
    assert.are.same(expected, run(from_n, 1, processed.mark_node_processed_contentward))
    -- The letter goes whole beside the walk, even where the headline
    -- does not list it: without it the walk would name every kind.
    assert.are.same(
      { '* (skg node (gnid n) (skgRepos (nodeRepo r)) (editRequest (processed rel newContent)) (diff (node added) (leaves 1 node))) n' },
      run({ '* (skg node (gnid n) (skgRepos (nodeRepo r)) (diff (node added) (leaves 1 node))) n' }, 1,
          processed.mark_rel_processed_contentward))
    -- Unmarking at a new start asks first: the client cannot count what
    -- the server will reach.
    assert.are.same(
      { '* (skg node (gnid n) (skgRepos (nodeRepo r)) (editRequest (unprocessed node newContent)) (diff (node added) (rel added) (leaves 2 node rel) (processed node))) n' },
      run({ '* (skg node (gnid n) (skgRepos (nodeRepo r)) (diff (node added) (rel added) (leaves 2 node rel) (processed node))) n' }, 1,
          processed.mark_node_unprocessed_contentward, 'yes'))
  end)

  it('marks home skgrepo moves, recursively only those like the first', function ()
    local lines = {
      '* (skg node (gnid a) (skgRepos (nodeRepo b)) (diff (leaves 1 node))) a',
      '** (skg (homeSkgrepoMove (old x) (new b)) (diff (leaves 1)))',
      '** (skg node (gnid c) (skgRepos (nodeRepo b)) writeProtected (diff (leaves 1 node))) c',
      '*** (skg (homeSkgrepoMove (old x) (new b)) (diff (leaves 1)))',
      '** (skg node (gnid e) (skgRepos (nodeRepo b)) (diff (leaves 1 node))) e',
      '*** (skg (homeSkgrepoMove (old y) (new b)) (diff (leaves 1)))' }
    local marked = '** (skg (homeSkgrepoMove (old x) (new b)) (editRequest (processed)) (diff (leaves 1))) '
    assert.are.same({ lines[1], marked, lines[3], lines[4], lines[5], lines[6] },
                    run(lines, 1, processed.mark_homeSkgrepo_move_processed))
    assert.are.same({ lines[1], marked, lines[3], '*' .. marked, lines[5], lines[6] },
                    run(lines, 1, processed.mark_homeSkgrepo_move_processed_recursive))
    refused({ lines[1] }, 1, processed.mark_homeSkgrepo_move_processed)
    -- A move at the top level has no node above it: the walk covers
    -- the move's own subtree.
    local top = { '* (skg (homeSkgrepoMove (old x) (new b)) (diff (leaves 1)))',
                  lines[3], lines[4] }
    assert.are.same({ '* (skg (homeSkgrepoMove (old x) (new b)) (editRequest (processed)) (diff (leaves 1))) ',
                      lines[3], '*' .. marked },
                    run(top, 1, processed.mark_homeSkgrepo_move_processed_recursive))
  end)

  it('asks nothing before a single-leaf unmark', function ()
    assert.are.same({
      '** (skg aliasFolder)',
      '*** (skg alias noClaim (editRequest (unprocessed)) (view ghostWarrant) (diff (rel removed) (leaves 1) (processed))) a1',
      '*** (skg alias) a2' },
      run({ '** (skg aliasFolder)',
            '*** (skg alias noClaim (view ghostWarrant) (diff (rel removed) (leaves 1) (processed))) a1',
            '*** (skg alias) a2' }, 1, processed.mark_node_unprocessed))
    -- A modified node whose only leaf is processed: one leaf, as the
    -- server counts.
    assert.are.same({
      '* (skg node (gnid txt) (skgRepos (nodeRepo r)) (editRequest (unprocessed node)) (diff (properties changed) (leaves 1 node) (processed node))) txt',
      '** (skg (oldText title) (diff (leaves 1) (processed))) txt' },
      run({ '* (skg node (gnid txt) (skgRepos (nodeRepo r)) (diff (properties changed) (leaves 1 node) (processed node))) txt',
            '** (skg (oldText title) (diff (leaves 1) (processed))) txt' }, 1,
          processed.mark_node_unprocessed))
    -- Of two leaves, 'n' or 'r' alone unmarks one.
    for command, request in pairs({ mark_node_unprocessed = '(unprocessed node)',
                                    mark_rel_unprocessed = '(unprocessed rel)' }) do
      assert.are.same(
        { '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest ' .. request
          .. ') (diff (node removed) (rel removed) (leaves 2 node rel) (processed node rel))) d' },
        run({ '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (diff (node removed) (rel removed) (leaves 2 node rel) (processed node rel))) d' },
            1, processed[command]), command)
    end
  end)

  it('asks before a wide unmark, and writes nothing on refusal', function ()
    local lines = {
      '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (diff (node removed) (rel removed) (leaves 2 node rel) (processed node rel))) d',
      '** (skg (oldText title) (diff (leaves 1) (processed))) d' }
    assert.are.same(lines, run(lines, 1, processed.mark_both_unprocessed, 'no'))
    assert.are.same({
      '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest (unprocessed node rel)) (diff (node removed) (rel removed) (leaves 2 node rel) (processed node rel))) d',
      '** (skg (oldText title) (editRequest (unprocessed)) (diff (leaves 1) (processed))) d' },
      run(lines, 1, processed.mark_both_unprocessed_contentward, 'yes'))
    -- Unmarking a modified node unmarks every leaf it names: two here.
    local modified = {
      '* (skg node (gnid txt) (skgRepos (nodeRepo r)) (diff (properties changed) (leaves 2 node) (processed node))) txt',
      '** (skg (oldText title) (diff (leaves 1) (processed))) txt',
      '** (skg (homeSkgrepoMove (old x) (new r)) (diff (leaves 1) (processed)))' }
    assert.are.same(modified, run(modified, 1, processed.mark_node_unprocessed, 'no'))
    -- As 'yes-or-no-p', "y" is no answer: it asks again.
    assert.are.same(modified, run(modified, 1, processed.mark_node_unprocessed,
                                  { 'y', 'no' }))
  end)

  it('asks the wide unmark again until yes or no, in any case, and Esc writes nothing',
     function ()
    local lines = {
      '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (diff (node removed) (rel removed) (leaves 2 node rel) (processed node rel))) d' }
    local original_input = vim.fn.input
    local original_save = save.request_save_buffer
    local function ask (answers)
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
      vim.api.nvim_set_current_buf(buf)
      local prompts, saves = 0, 0
      vim.fn.input = function (opts)
        prompts = prompts + 1
        local answer = table.remove(answers, 1)
        if answer == 'Esc' then return opts.cancelreturn end
        return answer end
      save.request_save_buffer = function () saves = saves + 1 end
      local ok, err = pcall(processed.mark_both_unprocessed)
      vim.fn.input = original_input
      save.request_save_buffer = original_save
      local after = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
      vim.api.nvim_buf_delete(buf, { force = true })
      assert(ok, err)
      return { prompts = prompts, saves = saves, after = after }
    end
    local said = ask({ 'y', 'yess', 'YES' })
    assert.are.equal(3, said.prompts)
    assert.are.equal(0, said.saves)
    assert.is_truthy(said.after[1]:find('(editRequest (unprocessed node rel))', 1, true))
    said = ask({ 'Esc' })
    assert.are.equal(0, said.saves)
    assert.are.same(lines, said.after)
  end)

  it('counts the leaves a request touches as the server does', function ()
    -- An object the headline does not list counts two, so that
    -- unmarking it asks. Mirrors test-skg-processed-leaves-touched.
    local cases = {
      { { count = 3, objects = { 'node', 'rel' } }, { 'node', 'rel' }, 3 },
      { { count = 3, objects = { 'node', 'rel' } }, { 'node' }, 2 },
      { { count = 3, objects = { 'node', 'rel' } }, { 'rel' }, 1 },
      { { count = 2, objects = { 'node' } }, { 'node' }, 2 },
      { { count = 1, objects = { 'rel' } }, { 'node', 'rel' }, 3 },
      { { count = 1, objects = { 'rel' } }, { 'node' }, 2 },
      { { count = 2, objects = { 'node', 'rel' } }, { 'node', 'rel', 'newContent' }, 4 },
      { { count = 1, objects = { 'node' } }, { 'rel', 'newOutward' }, 4 },
      { { count = 1, objects = {} }, {}, 1 },
      { nil, {}, 1 } }
    for i, case in ipairs(cases) do
      assert.are.equal(case[3], processed.leaves_touched(case[1], case[2]), i)
    end
  end)

  it('computes a changed folder from its members', function ()
    -- The cases the server pinned when it wrote '(FOLDER changed)'.
    local processed_member =
      '** (skg node (gnid r) (diff (rel added) (leaves 2 node rel) (processed rel))) r'
    local unprocessed_member =
      '** (skg node (gnid u) (diff (rel added) (leaves 2 node rel) (processed node))) u'
    local processed_unknown =
      '** (skg unknown (gnid k) (diff (rel added) (leaves 1) (processed))) k'
    local unprocessed_alias =
      '** (skg alias noClaim (view ghostWarrant) (diff (rel removed))) a'
    local unchanged =
      '** (skg node (gnid n) (diff (node added) (processed node))) n'
    local function folder_change (members)
      local lines = { '* (skg containerFolder) its containers' }
      for _, member in ipairs(members) do table.insert(lines, member) end
      table.insert(lines, '* (skg node (gnid after) (diff (rel added))) after')
      local change = change_facts.folder_change_processed_in_lines(lines, 1)
      return change and { processed = change.processed } or nil
    end
    -- A member without metadata counts by its relRepo moves, as Emacs
    -- reads it (skg--membership-change-processed).
    assert.are.same({ processed = false }, folder_change({
      '** a member without metadata',
      '*** (skg (relRepoMove (old x) (new y)) (diff (leaves 1)))' }))
    assert.are.same({ processed = true }, folder_change({ processed_member }))
    assert.are.same({ processed = false }, folder_change({ unprocessed_member }))
    assert.are.same({ processed = true }, folder_change({ processed_unknown }))
    assert.are.same({ processed = false }, folder_change({ unprocessed_alias }))
    assert.is_nil(folder_change({ unchanged }))
    assert.are.same({ processed = true }, folder_change(
      { processed_member, processed_unknown, unchanged }))
    assert.are.same({ processed = false }, folder_change(
      { processed_member, unprocessed_member, processed_unknown, unprocessed_alias }))
    -- A member's '(relRepoMove ...)' child is a change of its
    -- relationship too, processed when that child carries a '(processed ...)'.
    local move = '*** (skg (relRepoMove (old a) (new b)) (diff (leaves 1)))'
    assert.are.same({ processed = false }, folder_change(
      { '** (skg node (gnid m)) m', move }))
    assert.are.same({ processed = true }, folder_change(
      { '** (skg node (gnid m)) m',
        '*** (skg (relRepoMove (old a) (new b)) (diff (leaves 1) (processed)))' }))
    assert.are.same({ processed = false }, folder_change(
      { processed_member, move }))
    -- Only a folder's members count, and only for a folder.
    assert.is_nil(folder_change({ '** (skg node (gnid m)) m',
                                  '*** ' .. unprocessed_alias:sub(4) }))
    assert.is_nil(change_facts.folder_change_processed_in_lines(
      { '* (skg node (gnid p)) p', unprocessed_member }, 1))
  end)

  it('writes one level down on a folder changed by a relRepo move', function ()
    -- The folder is changed by the member's relRepoMove child, but the
    -- gesture names only the leaves one level down.
    assert.are.same({
      '* (skg containerFolder) its containers',
      '** (skg node (gnid m) (skgRepos (nodeRepo r)) (editRequest (processed rel)) (diff (leaves 1 rel))) m',
      '*** (skg (relRepoMove (old a) (new b)) (diff (leaves 1)))',
      '** (skg alias (editRequest (processed)) (diff (rel added) (leaves 1))) a' },
      run({ '* (skg containerFolder) its containers',
            '** (skg node (gnid m) (skgRepos (nodeRepo r)) (diff (leaves 1 rel))) m',
            '*** (skg (relRepoMove (old a) (new b)) (diff (leaves 1)))',
            '** (skg alias (diff (rel added) (leaves 1))) a' },
          1, processed.mark_both_processed))
    -- On a folder whose members carry no change of their relationship,
    -- there is nothing to mark.
    refused({ '* (skg aliasFolder)', '** (skg alias) a' },
            1, processed.mark_both_processed)
  end)

  it('keeps the other edit request beside a processed request', function ()
    assert.are.same(
      { '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest restoreNode (unprocessed node)) (diff (node removed) (leaves 1 node) (processed node))) d' },
      run({ '* (skg ghost (gnid d) (skgRepos (nodeRepo r)) (editRequest restoreNode (processed node)) (diff (node removed) (leaves 1 node) (processed node))) d' },
          1, processed.mark_node_unprocessed))
    -- A processed request goes before '(viewRequests ...)' and the
    -- derived forms, where the server writes it.
    assert.are.same(
      { '* (skg node (gnid d) (skgRepos (nodeRepo r)) (editRequest (processed node)) (viewRequests editableView) (diff (node added) (leaves 1 node))) d' },
      run({ '* (skg node (gnid d) (skgRepos (nodeRepo r)) (viewRequests editableView) (diff (node added) (leaves 1 node))) d' },
          1, processed.mark_node_processed))
  end)

  it('replaces the edit request and keeps the processed request',
     function ()
    -- metadata_with_edit_request, the counterpart of
    -- metadata_with_processed_request,
    -- which the merge and restore commands write with. A nil request
    -- removes the edit request (the relRepo removal of
    -- test-apply-relRepo-keeps-the-processed-request), and the form
    -- with it when nothing is left.
    local function with_edit_request (metadata_text, request_text)
      return sexpr.to_string(metadata.metadata_with_edit_request(
        sexpr.read(metadata_text),
        request_text and sexpr.read(request_text)))
    end
    assert.are.same(
      { '(skg node (gnid x) (editRequest (relRepo private) (processed rel)) (diff (rel added)))',
        '(skg node (gnid x) (editRequest (processed rel)) (diff (rel added)))',
        '(skg node (gnid x) (diff (rel added)))',
        '(skg node (gnid x) (editRequest restoreRel) (view noWarrant))' },
      { with_edit_request(
          '(skg node (gnid x) (editRequest (relRepo trusted) (processed rel)) (diff (rel added)))',
          '(relRepo private)'),
        with_edit_request(
          '(skg node (gnid x) (editRequest (relRepo trusted) (processed rel)) (diff (rel added)))',
          nil),
        with_edit_request(
          '(skg node (gnid x) (editRequest delete) (diff (rel added)))', nil),
        with_edit_request('(skg node (gnid x) (view noWarrant))',
                          'restoreRel') })
  end)

  it('walks exactly the headlines one level below the line', function ()
    -- Mirrors test-skg-processed-do-children-visits-exactly-one-level-below-point.
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, {
      '* (skg node (gnid before)) before',
      '* (skg node (gnid parent)) parent',
      'body of parent',
      '** (skg node (gnid child1)) child1',
      '*** (skg node (gnid grandchild)) grandchild',
      '** (skg node (gnid child2)) child2',
      '* (skg node (gnid after)) after',
      '** (skg node (gnid nephew)) nephew' })
    vim.api.nvim_set_current_buf(buf)
    local lines = require('skg.modify_graph').immediate_viewchildren(2)
    vim.api.nvim_buf_delete(buf, { force = true })
    assert.are.same({ 4, 6 }, lines)
  end)

  -- Mirrors test-skg-write-processed-request-places-it-in-the-editRequest.
  it('places the request last in the editRequest, after the other'
     .. ' request, and a new editRequest before the view requests and'
     .. ' derived facts', function ()
    local function write (line, mark_processed, objects)
      local buf = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, { line })
      vim.api.nvim_set_current_buf(buf)
      processed.write_processed_request(1, mark_processed, objects)
      local result = vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1]
      vim.api.nvim_buf_delete(buf, { force = true })
      return result
    end
    assert.are.equal(
      '* (skg node (gnid k) (skgRepos (nodeRepo r)) (editRequest delete (unprocessed node)) (viewRequests editableView) (diff (node added) (leaves 1 node))) k',
      write('* (skg node (gnid k) (skgRepos (nodeRepo r)) (editRequest (processed node) delete) (viewRequests editableView) (diff (node added) (leaves 1 node))) k',
            false, { 'node' }))
    assert.are.equal(
      '* (skg node (gnid k) (skgRepos (nodeRepo r)) (editRequest (processed node)) (viewRequests editableView) (view cycle) (diff (node added) (leaves 1 node))) k',
      write('* (skg node (gnid k) (skgRepos (nodeRepo r)) (viewRequests editableView) (view cycle) (diff (node added) (leaves 1 node))) k',
            true, { 'node' }))
  end)

  -- Mirrors test-skg-membership-change-processed-checks-every-relRepo-move.
  it("counts a folder member's change processed only when every relRepo"
     .. ' move is', function ()
    local member = sexpr.read('(skg node (gnid m))')
    local processed_move = sexpr.read(
      '(skg (relRepoMove (old pub) (new priv)) (diff (processed)))')
    local unprocessed_move = sexpr.read(
      '(skg (relRepoMove (old priv) (new pub)) (diff))')
    assert.is_false(change_facts.membership_change_processed(
      member, { processed_move, unprocessed_move }))
    assert.is_true(change_facts.membership_change_processed(
      member, { processed_move, processed_move }))
    assert.is_true(change_facts.membership_change_processed(
      sexpr.read('(skg node (gnid m) (diff (rel added) (leaves 1 rel) (processed rel)))'),
      { processed_move }))
    assert.is_nil(change_facts.membership_change_processed(member, {}))
  end)
end)

describe('skg.save processed summary', function ()
  it('is shown after a save of a diff-view buffer', function ()
    local shown = {}
    local original_notify = vim.notify
    vim.notify = function (message) table.insert(shown, message) end
    local buf = vim.api.nvim_create_buf(true, false)
    local ok, err = pcall(function ()
      save.handle_save_sexp(buf, sexpr.read(
        '((content "* (skg node (gnid a)) a\n") (errors ()) (warnings ())'
        .. ' (processed-summary (processed 12) (changed 14) (foreign 2)'
        .. ' (order-only 1) (waiting 1) (notEditable 3)))'))
      save.handle_save_sexp(buf, sexpr.read(
        '((content "* (skg node (gnid a)) a\n") (errors ()) (warnings ())'
        .. ' (processed-summary (processed 14) (changed 14) (foreign 1)'
        .. ' (order-only 0) (waiting 0) (notEditable 0)))'))
      save.handle_save_sexp(buf, sexpr.read(
        '((content "* (skg node (gnid a)) a\n") (errors ()) (warnings ())'
        .. ' (processed-summary (processed 5) (changed 6) (foreign 0)'
        .. ' (order-only 0) (waiting 2) (notEditable 0)))'))
      save.handle_save_sexp(buf, sexpr.read(
        '((content "* (skg node (gnid a)) a\n") (errors ()) (warnings ()))'))
    end)
    vim.notify = original_notify
    vim.api.nvim_buf_delete(buf, { force = true })
    assert(ok, err)
    assert.are.same({
      '12 of 14 changed nodes are processed (1 of them waits), 3 changes are not editable in this view; <localleader>ru extends the diff view to them, 2 nodes changed in foreign skgrepos',
      'Commit ready. All 14 of 14 changed nodes are processed, 1 node changed in foreign skgrepos.',
      '5 of 6 changed nodes are processed (2 of them wait)' },
      vim.tbl_filter(function (message)
        return message:find('changed nodes', 1, true) ~= nil
      end, shown))
  end)
end)

describe('skg.processed moving between headlines with change facts', function ()
  -- Mirrors the 'goto-change' tests of
  -- tests/elisp/test-skg-processed.el.

  ---Three headlines with change facts (lines 2, 4 and 6), the middle one processed,
  ---among headlines that carry no leaves fact, one of them a processed
  ---folder; line 7 is empty, the buffer's end.
  local headlines_with_change_facts = {
    '* (skg node (gnid r) (skgRepos (nodeRepo main))) r',
    '** (skg node (gnid a) (skgRepos (nodeRepo main)) (diff (node added) (leaves 1 node))) a',
    '*** (skg node (gnid b) (skgRepos (nodeRepo main))) b',
    '** (skg node (gnid c) (skgRepos (nodeRepo main)) (diff (properties changed) (leaves 2 node) (processed node))) c',
    '** (skg containerFolder) its containers',
    '*** (skg alias noClaim (view ghostWarrant) (diff (rel removed) (leaves 1))) a1',
    '' }

  ---Fill a buffer with LINES, put the cursor at the start of line
  ---FROM, and run COMMAND TIMES times. Return the line each run left
  ---the cursor on, or the message of a run that did not move it. A
  ---run that moves leaves the cursor in column 0.
  local function goto_changes (lines, from, command, times)
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.api.nvim_set_current_buf(buf)
    vim.api.nvim_win_set_cursor(0, { from, 0 })
    local results = {}
    local original_notify = vim.notify
    local ok, err = pcall(function ()
      for _ = 1, times do
        local shown = nil
        vim.notify = function (message) shown = message end
        local before = vim.api.nvim_win_get_cursor(0)
        command()
        local after = vim.api.nvim_win_get_cursor(0)
        if before[1] == after[1] and before[2] == after[2] then
          table.insert(results, shown)
        else
          assert.are.equal(0, after[2])
          table.insert(results, after[1])
        end
      end
    end)
    vim.notify = original_notify
    vim.api.nvim_buf_delete(buf, { force = true })
    assert(ok, err)
    return results
  end

  it('visits the headlines with change facts of each kind and reports the ends',
     function ()
    assert.are.same({ 2, 4, 6, 'No further change' },
      goto_changes(headlines_with_change_facts, 1,
                   diff_view_motions.diffView_goto_next_change, 4))
    assert.are.same({ 2, 6, 'No further unprocessed change' },
      goto_changes(headlines_with_change_facts, 1,
                   diff_view_motions.diffView_goto_next_unprocessed_change, 3))
    assert.are.same({ 4, 'No further processed change' },
      goto_changes(headlines_with_change_facts, 1,
                   diff_view_motions.diffView_goto_next_processed_change, 2))
    assert.are.same({ 6, 4, 2, 'No earlier change' },
      goto_changes(headlines_with_change_facts, 7,
                   diff_view_motions.diffView_goto_previous_change, 4))
    assert.are.same({ 6, 2, 'No earlier unprocessed change' },
      goto_changes(headlines_with_change_facts, 7,
                   diff_view_motions.diffView_goto_previous_unprocessed_change, 3))
    assert.are.same({ 4, 'No earlier processed change' },
      goto_changes(headlines_with_change_facts, 7,
                   diff_view_motions.diffView_goto_previous_processed_change, 2))
    -- From the middle, each direction starts at the cursor.
    assert.are.same({ 2 },
      goto_changes(headlines_with_change_facts, 3,
                   diff_view_motions.diffView_goto_previous_change, 1))
    assert.are.same({ 6 },
      goto_changes(headlines_with_change_facts, 3,
                   diff_view_motions.diffView_goto_next_unprocessed_change, 1))
  end)

  it('finds no change where no headline carries a leaves fact',
     function ()
    assert.are.same({ 'No further change' },
      goto_changes({ '* (skg node (gnid r) (skgRepos (nodeRepo main))) r',
                     '** (skg node (gnid a) (skgRepos (nodeRepo main))) a' }, 1,
                   diff_view_motions.diffView_goto_next_change, 1))
  end)

  it('binds the six commands under <localleader>rn and rp', function ()
    local keymaps = require('skg.keymaps')
    local by_lhs = {}
    for _, binding in ipairs(keymaps.content_view_bindings) do
      by_lhs[binding[1]] = binding[2] end
    local expected = {
      rnc = { 'DiffViewGotoNextChange', 'diffView_goto_next_change' },
      rnu = { 'DiffViewGotoNextUnprocessedChange',
              'diffView_goto_next_unprocessed_change' },
      rnp = { 'DiffViewGotoNextProcessedChange', 'diffView_goto_next_processed_change' },
      rpc = { 'DiffViewGotoPreviousChange', 'diffView_goto_previous_change' },
      rpu = { 'DiffViewGotoPreviousUnprocessedChange',
              'diffView_goto_previous_unprocessed_change' },
      rpp = { 'DiffViewGotoPreviousProcessedChange',
              'diffView_goto_previous_processed_change' } }
    for lhs, names in pairs(expected) do
      assert.are.equal(names[1], by_lhs[lhs], lhs)
      local spec = keymaps.commands[names[1]]
      assert.are.equal('skg.diff_view_motions', spec.module, lhs)
      assert.are.equal(names[2], spec.fn, lhs)
      assert.is_function(diff_view_motions[spec.fn], lhs)
    end
  end)

  -- The plain motions skip a ☮ member of a folder of other files.
  -- Mirrors tests/elisp/test-skg-processed.el, whose two buffers
  -- below the server drew; see the docstrings there.

  local complete_diff_view = {
    '* (skg (vnid 0a) ghost (gnid m) (skgRepos (nodeRepo main)) (diff (node removed) (leaves 1 node))) m',
    '** (skg (vnid 0b) node (gnid a) (skgRepos (nodeRepo main)) (view (rels (contains (in 2)) (linksTo (in 1 (substantive 1))) (follows (in 1))) ghostWarrant) (diff (rel removed) (leaves 1 rel))) a',
    '*** (skg (vnid 0c) containerFolder)',
    '**** (skg (vnid 0d) node (gnid r2) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 1 (ancestors 2)))) (birth (contains out 2))) (diff (rel added) (leaves 1 rel))) r2',
    '**** (skg (vnid 0e) node (gnid x) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 1 (ancestors 2)))) (birth (contains out 2)))) x',
    '*** (skg (vnid 0f) mentionerFolder)',
    '**** (skg (vnid 0g) node (gnid y) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (linksTo (out 1 (ancestors 2)))) (birth (linksTo out 2))) (diff (rel added) (properties changed) (leaves 1 node))) y2',
    '*** (skg (vnid 0h) followsFolder)',
    '**** (skg (vnid 0i) node (gnid s) (skgRepos (nodeRepo main)) writeProtected (view (rels (follows (out 1 (ancestors 2)))) (birth (follows out 2))) (diff (rel added) (leaves 1 rel))) s',
    '* (skg (vnid 0j) node (gnid r2) (skgRepos (nodeRepo main)) (view (rels (contains (out 1))))) r2',
    '** (skg (vnid 0k) (changesetMarker content) (diff (leaves 1 rel)))',
    '** (skg (vnid 0l) node (gnid a) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 2 (ancestors 1))) (linksTo (in 1 (substantive 1))) (follows (in 1))) (birth (contains in 1))) (diff (rel added) (leaves 1 rel))) a',
    '* (skg (vnid 0m) node (gnid s) (skgRepos (nodeRepo main)) (view (rels (follows (out 1))))) s',
    '** (skg (vnid 0n) followsFolder)',
    '*** (skg (vnid 0o) node (gnid a) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 2) (out 0 (unintegrated 0))) (linksTo (in 1 (substantive 1))) (follows (in 1 (ancestors 2)))) (birth (follows in 2))) (diff (rel added) (leaves 1 rel))) a',
    '**** (skg (vnid 0p) ghost (gnid m) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed))) m',
    '***** (skg (vnid 0q) node (gnid a) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (in 2)) (linksTo (in 1 (substantive 1))) (follows (in 1))) ghostWarrant cycle) (diff (rel removed) (leaves 1 rel))) a',
    '**** (skg (vnid 0r) node (gnid r2) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 1 (ancestors 1)))))) r2',
    '**** (skg (vnid 0s) node (gnid x) (skgRepos (nodeRepo main)) writeProtected (view (rels (contains (out 1 (ancestors 1)))))) x',
    '* (skg (vnid 0t) node (gnid y) (skgRepos (nodeRepo main)) (view (rels (linksTo (out 1)))) (diff (properties changed) (leaves 1 node))) y2',
    'see [[id:a][a]]',
    '** (skg (vnid 0u) (oldText titleAndBody) (diff (leaves 1))) y',
    '*** (skg (vnid 0v) bodyDiff)',
    '+see [[id:a][a]]',
    '' }

  local diff_view_with_an_editable_member = {
    complete_diff_view[1], complete_diff_view[2], complete_diff_view[3],
    complete_diff_view[4], complete_diff_view[5], complete_diff_view[6],
    '**** (skg (vnid 0g) node (gnid y) (skgRepos (nodeRepo main)) (view (rels (linksTo (out 1 (ancestors 2)))) (birth (linksTo out 2))) (diff (rel added) (properties changed) (leaves 1 node))) y2',
    'see [[id:a][a]]',
    '***** (skg (vnid 0w) (oldText titleAndBody) (diff (leaves 1))) y',
    '****** (skg (vnid 0x) bodyDiff)',
    '+see [[id:a][a]]',
    complete_diff_view[8], complete_diff_view[9], complete_diff_view[10],
    complete_diff_view[11], complete_diff_view[12], complete_diff_view[13],
    complete_diff_view[14], complete_diff_view[15], complete_diff_view[16],
    complete_diff_view[17], complete_diff_view[18], complete_diff_view[19],
    '* (skg (vnid 0t) node (gnid y) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (rels (linksTo (out 1)))) (diff (properties changed) (leaves 1 node))) y2',
    '' }

  ---The lines of LINES a motion between changes visits: every one, when
  ---ANYWHERE, a capital's, and otherwise a plain one's.
  local function visited_lines (lines, anywhere)
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.api.nvim_set_current_buf(buf)
    local visited = {}
    for line_number = 1, #lines do
      if diff_view_motions.diffView_change_start_on_line(line_number, nil, anywhere) then
        table.insert(visited, line_number) end
    end
    vim.api.nvim_buf_delete(buf, { force = true })
    return visited
  end

  ---Check, on the diff view LINES, the property the plain motions promise
  ---in a view extended to every change: each headline with change facts
  ---that <localleader>rnc skips is a ☮ member of a folder of other files'
  ---relationships, and its node stands editable elsewhere in the buffer,
  ---where the plain motion visits what it names: when it names 'node', a
  ---headline there or under it; when it names 'rel', a headline under it
  ---standing for the folder's viewparent. Returns the skipped lines.
  local function skipped_changes_are_drawn_editable (lines)
    local visited = visited_lines(lines, false)
    local is_visited = {}
    for _, v in ipairs(visited) do is_visited[v] = true end
    local skipped = {}
    for _, line_number in ipairs(visited_lines(lines, true)) do
      if not is_visited[line_number] then table.insert(skipped, line_number) end
    end
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.api.nvim_set_current_buf(buf)
    local ok, err = pcall(function ()
      for _, line_number in ipairs(skipped) do
        local sexp = metadata.metadata_sexp_at_line_or_nil(line_number)
        assert.is_true(diff_view_motions.diffView_change_of_other_files_p(line_number, sexp))
        local gnid = lines[line_number]:match('%(gnid ([^)]+)%)')
        local objects = change_facts.processed_leaves(sexp).objects
        local folder_line = metadata.parent_line(line_number)
        local partner = lines[metadata.parent_line(folder_line)]:match('%(gnid ([^)]+)%)')
        local found = false
        for start = 1, #lines do
          local occurrence = lines[start]:match('^%*+ %(skg') and
                             lines[start]:match('%(gnid ([^)]+)%)') == gnid and
                             metadata.metadata_sexp_at_line_or_nil(start)
          if occurrence and metadata.occurrence_sexp_p(occurrence)
             and not metadata.node_write_protected_p(occurrence) then
            local level = #lines[start]:match('^(%*+)')
            local stop = start + 1
            while stop <= #lines do
              local stars = lines[stop]:match('^(%*+) ')
              if stars and #stars <= level then break end
              stop = stop + 1
            end
            local node_drawn = not vim.tbl_contains(objects, 'node')
            local rel_drawn = not vim.tbl_contains(objects, 'rel')
            for _, v in ipairs(visited) do
              if v >= start and v < stop then node_drawn = true end
              if v > start and v < stop
                 and lines[v]:match('%(gnid ([^)]+)%)') == partner then
                rel_drawn = true end
            end
            if node_drawn and rel_drawn then found = true end
          end
        end
        assert.is_true(found, 'line ' .. line_number)
      end
    end)
    vim.api.nvim_buf_delete(buf, { force = true })
    assert(ok, err)
    return skipped
  end

  it('skips the ☮ members of folders of other files; the capitals visit them',
     function ()
    local lines = complete_diff_view
    assert.are.same({ 2, 11, 12, 15, 17, 20, 22, 'No further change' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_change, 8))
    assert.are.same({ 2, 4, 7, 9, 11, 12, 15, 17, 20, 22, 'No further change' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_change_anywhere, 11))
    assert.are.same({ 22, 20, 17, 15, 12, 11, 2, 1 },
      goto_changes(lines, 25, diff_view_motions.diffView_goto_previous_change, 8))
    assert.are.same({ 22, 20, 17, 15 },
      goto_changes(lines, 25, diff_view_motions.diffView_goto_previous_change_anywhere, 4))
  end)

  it('reaches every change of a view extended to every change (Jeff)',
     function ()
    assert.are.same({ 4, 7, 9 }, skipped_changes_are_drawn_editable(complete_diff_view))
    assert.are.same({ 4, 13 },
      skipped_changes_are_drawn_editable(diff_view_with_an_editable_member))
    assert.are.same({ 1, 2, 7, 9, 15, 16, 19, 21, 24 },
      visited_lines(diff_view_with_an_editable_member, false))
  end)

  it('skips only a write-protected occurrence: a ghost, a restricted member and an own-file folder are visited',
     function ()
    local lines = {
      '* (skg node (gnid x) (skgRepos (nodeRepo main))) x',
      '** (skg hiderFolder)',
      '*** (skg ghost (gnid g) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed) (leaves 2 node rel))) g',
      '** (skg containerFolder)',
      '*** (skg restricted (gnid h) (diff (rel added) (leaves 1 rel)))',
      '*** (skg node (gnid c) (skgRepos (nodeRepo main)) writeProtected (diff (rel added) (leaves 1 rel))) c',
      '** (skg followsFolder)',
      '*** (skg node (gnid e) (skgRepos (nodeRepo main)) writeProtected (diff (rel added) (leaves 1 rel))) e',
      '* (skg node (gnid c) (skgRepos (nodeRepo main))) c' }
    assert.are.same({ 3, 5, 8, 'No further change' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_change, 4))
    assert.are.same({ 3, 5, 6, 8 },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_change_anywhere, 4))
  end)

  it('names the capital key when only skipped changes are left', function ()
    -- The complete view's roots r2, s and y come first here, so that
    -- from a's containers folder (line 17) only its skipped members
    -- are left.
    local lines = { unpack(complete_diff_view, 10, 23) }
    vim.list_extend(lines, { unpack(complete_diff_view, 1, 9) })
    table.insert(lines, '')
    assert.are.same({ 'No further change but ☮ ones in "(other files)" folders; <localleader>rnC visits them' },
      goto_changes(lines, 17, diff_view_motions.diffView_goto_next_change, 1))
    assert.are.same({ 'No further unprocessed change but ☮ ones in "(other files)" folders; <localleader>rnU visits them' },
      goto_changes(lines, 17, diff_view_motions.diffView_goto_next_unprocessed_change, 1))
    assert.are.same({ 'No further processed change' },
      goto_changes(lines, 17, diff_view_motions.diffView_goto_next_processed_change, 1))
    assert.are.same({ 'No earlier change but ☮ ones in "(other files)" folders; <localleader>rpC visits them' },
      goto_changes({ complete_diff_view[10], complete_diff_view[3],
                     complete_diff_view[4], '' }, 4,
                   diff_view_motions.diffView_goto_previous_change, 1))
  end)

  -- A new follower stands as a root, and its mention in its original's
  -- followed-and-followers folder is skipped. Mirrors tests/elisp/test-skg-processed.el;
  -- see the docstrings of its two buffers below.

  local a_new_follow_and_its_mention = {
    '* (skg (vnid 0a) node (gnid above) (skgRepos (nodeRepo claude-public))) above',
    '** (skg (vnid 0b) node (gnid container) (skgRepos (nodeRepo claude-public))) its container',
    '*** (skg (vnid 0w) node (gnid 74e19c28-e328-48b1-9041-faaf2e0a37a7) (skgRepos (nodeRepo claude-public)) (view (rels (contains (in 1 (ancestors 1) (foreign 1 (ancestors 1)))) (follows (in 1))) (birth (contains in 1)))) two faults found, and mended',
    'A review of the save as built found two faults that wrote what',
    'nobody asked for.',
    'Both were mended in 410b865d3, with tests. A final review with real',
    'clients was running when this was written.',
    '**** (skg (vnid 0x) followsFolder)',
    '***** (skg (vnid 0y) node (gnid c6078cd2-b0d7-4e83-9cbd-a0b01946d5c7) (skgRepos (nodeRepo decid)) noClaim writeProtected (view omittedBody (rels (contains (out 1 (unintegrated 1))) (follows (out 1 (ancestors 2)))) (birth (follows out 2)) (attribution claude-public) repoBoundary) (diff (node added) (rel added) (leaves 3 node rel))) two faults found, and mended',
    '* (skg (vnid 0z) node (gnid c6078cd2-b0d7-4e83-9cbd-a0b01946d5c7) (skgRepos (nodeRepo decid)) (view (rels (contains (out 1)) (follows (out 1))) (attribution claude-public) repoBoundary) (diff (node added) (leaves 1 node))) two faults found, and mended',
    '** (skg (vnid 10) followsFolder)',
    '*** (skg (vnid 11) node (gnid 74e19c28-e328-48b1-9041-faaf2e0a37a7) (skgRepos (nodeRepo claude-public)) writeProtected (view omittedBody (rels (contains (in 1) (out 1)) (follows (in 1 (ancestors 2)))) (birth (follows in 2))) (diff (rel added) (leaves 1 rel))) two faults found, and mended',
    '** (skg (vnid 12) node (gnid kid) (skgRepos (nodeRepo claude-public)) writeProtected (view (rels (contains (in 2 (ancestors 1)))) (birth (contains in 1))) (diff (rel added) (leaves 1 rel))) its one child' }

  local every_kind_of_change_in_every_place = {
    '* (skg (vnid 01) node (gnid top) (skgRepos (nodeRepo main))) top, unchanged',
    '** (skg (vnid 02) node (gnid n) (skgRepos (nodeRepo main)) (diff (node added) (rel added) (leaves 2 node rel))) n, new, with a body',
    'Its body.',
    '** (skg (vnid 03) node (gnid b) (skgRepos (nodeRepo main)) (view omittedBody) (diff (rel added) (leaves 1 rel) (processed rel))) b, its body omitted, processed',
    '** (skg (vnid 04) node (gnid t) (skgRepos (nodeRepo main)) (diff (properties changed) (leaves 1 node))) t, retitled',
    "*** (skg (vnid 05) (oldText title) (diff (leaves 1))) t's old title",
    '** (skg (vnid 06) node (gnid half) (skgRepos (nodeRepo main)) (diff (node added) (rel added) (leaves 2 node rel) (processed node))) half, its node processed, its rel not',
    '** (skg (vnid 07) node (gnid h) (skgRepos (nodeRepo priv)) (diff (leaves 1 node))) h, its home skgrepo moved',
    '*** (skg (vnid 08) (homeSkgrepoMove (old main) (new priv)) (diff (leaves 1)))',
    '** (skg (vnid 09) node (gnid o) (skgRepos (nodeRepo main)) (diff (leaves 1 node))) o, a list of it reordered',
    '*** (skg (vnid 0a) (otherChanges contentOrder) (diff (leaves 1)))',
    '** (skg (vnid 0b) (changesetMarker content) (diff (leaves 1 rel)))',
    '** (skg (vnid 0c) ghost (gnid d) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed) (leaves 2 node rel))) d, deleted',
    '** (skg (vnid 0d) restricted (gnid q) (diff (rel added) (leaves 1 rel)))',
    '** (skg (vnid 0e) node (gnid w) (skgRepos (nodeRepo main) (relRepo priv)) noClaim writeProtected (diff (leaves 1 rel))) w, write-protected, claiming nothing',
    '*** (skg (vnid 0f) (relRepoMove (old main) (new priv)) (diff (leaves 1)))',
    '** (skg (vnid 0g) aliasFolder)',
    '*** (skg (vnid 0h) alias (diff (rel added) (leaves 1))) another name',
    '** (skg (vnid 0i) containerFolder)',
    '*** (skg (vnid 0j) node (gnid c1) (skgRepos (nodeRepo main)) writeProtected (view (birth (contains out 2))) (diff (rel added) (leaves 1 rel))) c1, editable on line 33',
    '*** (skg (vnid 0k) node (gnid c2) (skgRepos (nodeRepo main)) noClaim writeProtected (view (birth (contains out 2))) (diff (node added) (rel added) (leaves 2 node rel))) c2, editable on line 39',
    '** (skg (vnid 0l) mentionerFolder)',
    '*** (skg (vnid 0m) node (gnid y) (skgRepos (nodeRepo main)) writeProtected (view omittedBody (birth (linksTo out 2))) (diff (rel added) (properties changed) (leaves 1 node))) y, editable on line 41',
    '** (skg (vnid 0n) hiderFolder)',
    '*** (skg (vnid 0o) ghost (gnid g) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed) (leaves 2 node rel))) g, a deleted hider',
    '** (skg (vnid 0p) hiddenFolder)',
    '*** (skg (vnid 0q) node (gnid hid) (skgRepos (nodeRepo main)) writeProtected (diff (rel added) (leaves 1 rel))) hid, newly hidden',
    '** (skg (vnid 0r) mirroredContentFolder)',
    '*** (skg (vnid 0s) node (gnid mir) (skgRepos (nodeRepo main)) writeProtected (diff (rel added) (leaves 1 rel))) mir, new content of a mirror',
    '** (skg (vnid 0t) followsFolder)',
    '*** (skg (vnid 0u) node (gnid f1) (skgRepos (nodeRepo dec)) noClaim writeProtected (view (birth (follows out 2))) (diff (rel added) (leaves 1 rel))) f1, a follower editable on line 35',
    '*** (skg (vnid 0v) node (gnid kee) (skgRepos (nodeRepo main)) writeProtected (view (birth (follows in 2))) (diff (rel added) (leaves 1 rel))) kee, a followee',
    '* (skg (vnid 0w) node (gnid c1) (skgRepos (nodeRepo main)) (view (rels (contains (out 1))))) c1',
    '** (skg (vnid 0x) node (gnid top) (skgRepos (nodeRepo main)) writeProtected (diff (rel added) (leaves 1 rel))) top',
    '* (skg (vnid 0y) node (gnid f1) (skgRepos (nodeRepo dec)) (view (rels (follows (out 1))))) f1',
    '** (skg (vnid 0z) followsFolder)',
    '*** (skg (vnid 10) node (gnid top) (skgRepos (nodeRepo main)) writeProtected (view (birth (follows in 2))) (diff (rel added) (leaves 1 rel))) top',
    '* (skg (vnid 11) node (gnid x) (skgRepos (nodeRepo main)) (diff (properties changed) (leaves 1 node))) x, at level 1',
    '* (skg (vnid 20) node (gnid c2) (skgRepos (nodeRepo main)) (view (rels (contains (out 1)))) (diff (node added) (leaves 1 node))) c2',
    '** (skg (vnid 21) node (gnid top) (skgRepos (nodeRepo main)) writeProtected (diff (rel added) (leaves 1 rel))) top',
    '* (skg (vnid 22) node (gnid y) (skgRepos (nodeRepo main)) (diff (properties changed) (leaves 1 node))) y' }
  vim.list_extend(every_kind_of_change_in_every_place,
                  { unpack(a_new_follow_and_its_mention, 2) })

  ---The lines COMMAND visits, run from FROM (the top when nil) of LINES
  ---until it stops moving.
  local function walk (lines, command, from)
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.api.nvim_set_current_buf(buf)
    vim.api.nvim_win_set_cursor(0, { from or 1, 0 })
    local visited = {}
    local original_notify = vim.notify
    local ok, err = pcall(function ()
      vim.notify = function () end
      while true do
        local before = vim.api.nvim_win_get_cursor(0)[1]
        command()
        local after = vim.api.nvim_win_get_cursor(0)[1]
        if after == before then break end
        table.insert(visited, after)
      end
    end)
    vim.notify = original_notify
    vim.api.nvim_buf_delete(buf, { force = true })
    assert(ok, err)
    return visited
  end

  ---The lines of LINES that are headlines with change facts not processed.
  local function unprocessed_change_lines (lines)
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.api.nvim_set_current_buf(buf)
    local found = {}
    for line_number = 1, #lines do
      local sexp = lines[line_number]:match('^%*+ %(skg')
                   and metadata.metadata_sexp_at_line_or_nil(line_number)
      if sexp and change_facts.processed_leaves(sexp)
         and not processed.processed_p(sexp) then
        table.insert(found, line_number) end
    end
    vim.api.nvim_buf_delete(buf, { force = true })
    return found
  end

  it("skips a new follower's mention in its original's followed-and-followers folder and visits its root (Jeff's report)",
     function ()
    local lines = a_new_follow_and_its_mention
    assert.are.same({ 10, 12, 13, 'No further unprocessed change' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_unprocessed_change, 4))
    assert.are.same({ 10, 12, 13, 'No further change' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_change, 4))
    local with_an_empty_last_line = vim.list_extend({ unpack(lines) }, { '' })
    assert.are.same({ 13, 12, 10, 'No earlier unprocessed change but ☮ ones in "(other files)" folders; <localleader>rpU visits them' },
      goto_changes(with_an_empty_last_line, 14,
                   diff_view_motions.diffView_goto_previous_unprocessed_change, 4))
    assert.are.same({ 9, 10, 12, 13 },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_unprocessed_change_anywhere, 4))
    assert.are.same({ 9, 10, 12, 13 },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_change_anywhere, 4))
    assert.are.same({ 9 }, skipped_changes_are_drawn_editable(with_an_empty_last_line))
    assert.are.same({ 'No further processed change' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_processed_change, 1))
  end)

  it('under a skgrepo restriction, reaches a changed note standing only as a mention by the capitals',
     function ()
    -- A redraw under a restriction does not extend: the first nine
    -- lines of Jeff's buffer, the new follower's root missing. Mirrors
    -- test-skg-diffView-under-a-restriction-a-mention-alone-is-reached-by-the-capitals.
    local lines = { unpack(a_new_follow_and_its_mention, 1, 9) }
    assert.are.same({ 'No further unprocessed change but ☮ ones in "(other files)" folders; <localleader>rnU visits them' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_unprocessed_change, 1))
    assert.are.same({ 9, 'No further unprocessed change' },
      goto_changes(lines, 1, diff_view_motions.diffView_goto_next_unprocessed_change_anywhere, 2))
    local with_an_empty_last_line = vim.list_extend({ unpack(lines) }, { '' })
    assert.are.same({ 9 },
      goto_changes(with_an_empty_last_line, 10,
                   diff_view_motions.diffView_goto_previous_unprocessed_change_anywhere, 1))
  end)

  it('reaches, walked from the top, every unprocessed change but a ☮ mention drawn editable elsewhere',
     function ()
    local lines = every_kind_of_change_in_every_place
    assert.are.equal(53, #lines)
    local unprocessed = unprocessed_change_lines(lines)
    local visited = walk(lines, diff_view_motions.diffView_goto_next_unprocessed_change)
    local is_visited = {}
    for _, v in ipairs(visited) do is_visited[v] = true end
    local skipped = {}
    for _, line_number in ipairs(unprocessed) do
      if not is_visited[line_number] then table.insert(skipped, line_number) end
    end
    assert.are.same({ 20, 21, 23, 31, 49 }, skipped)
    assert.are.same(#unprocessed - 5, #visited)
    assert.are.equal(53, visited[#visited])
    assert.are.same({ 20, 21, 23, 31, 49 }, skipped_changes_are_drawn_editable(lines))
    local backward = walk(lines,
      diff_view_motions.diffView_goto_previous_unprocessed_change, 53)
    local expected_backward = {}
    for i = #visited - 1, 1, -1 do table.insert(expected_backward, visited[i]) end
    assert.are.same(expected_backward, backward)
    assert.are.same({ 4 }, walk(lines, diff_view_motions.diffView_goto_next_processed_change))
  end)

  it('says what a motion that finds nothing says, in every variant', function ()
    -- Mirrors test-skg-diffView-no-change-message-in-every-variant.
    local others = ' change but ☮ ones in "(other files)" folders; <localleader>r'
    for _, case in ipairs({
        { 'next', nil, false, 'No further change' },
        { 'next', 'unprocessed', false, 'No further unprocessed change' },
        { 'next', 'processed', false, 'No further processed change' },
        { 'previous', nil, false, 'No earlier change' },
        { 'previous', 'unprocessed', false, 'No earlier unprocessed change' },
        { 'previous', 'processed', false, 'No earlier processed change' },
        { 'next', nil, true, 'No further' .. others .. 'nC visits them' },
        { 'next', 'unprocessed', true, 'No further unprocessed' .. others .. 'nU visits them' },
        { 'next', 'processed', true, 'No further processed' .. others .. 'nP visits them' },
        { 'previous', nil, true, 'No earlier' .. others .. 'pC visits them' },
        { 'previous', 'unprocessed', true, 'No earlier unprocessed' .. others .. 'pU visits them' },
        { 'previous', 'processed', true, 'No earlier processed' .. others .. 'pP visits them' } }) do
      assert.are.equal(case[4], diff_view_motions.diffView_no_change_message(
        case[1], case[2], case[3]))
    end
  end)

  it("lists as other files' folders exactly those labelled so", function ()
    local shared = require('skg.shared')
    local folder_heralds = shared.herald_styles.folder_heralds
    local labelled = {}
    for atom, label in pairs(folder_heralds.changed_labels) do
      if label:sub(-#'(other files)') == '(other files)' then
        table.insert(labelled, atom) end
    end
    local listed = vim.deepcopy(folder_heralds.other_files)
    table.sort(labelled)
    table.sort(listed)
    assert.are.same(labelled, listed)
  end)

  it('binds the six capitals under <localleader>rn and rp', function ()
    local keymaps = require('skg.keymaps')
    local by_lhs = {}
    for _, binding in ipairs(keymaps.content_view_bindings) do
      by_lhs[binding[1]] = binding[2] end
    local expected = {
      rnC = 'diffView_goto_next_change_anywhere',
      rnU = 'diffView_goto_next_unprocessed_change_anywhere',
      rnP = 'diffView_goto_next_processed_change_anywhere',
      rpC = 'diffView_goto_previous_change_anywhere',
      rpU = 'diffView_goto_previous_unprocessed_change_anywhere',
      rpP = 'diffView_goto_previous_processed_change_anywhere' }
    for lhs, fn in pairs(expected) do
      local spec = keymaps.commands[by_lhs[lhs]]
      assert.is_not_nil(spec, lhs)
      assert.are.equal('skg.diff_view_motions', spec.module, lhs)
      assert.are.equal(fn, spec.fn, lhs)
      assert.is_function(diff_view_motions[spec.fn], lhs)
    end
  end)

  it("binds each mark as m, what, which way; capitals for the walks; no toggles", function ()
    -- '<localleader>m{n,r,b,h}{p,u}'; a capital last letter for
    -- contentward (Emacs's C-u), a capital 'M' for outward (C-u C-u).
    local keymaps = require('skg.keymaps')
    local by_lhs = {}
    for _, binding in ipairs(keymaps.content_view_bindings) do
      by_lhs[binding[1]] = binding[2] end
    local function check (lhs, name, fn)
      assert.are.equal(name, by_lhs[lhs], lhs)
      local spec = keymaps.commands[name]
      assert.are.equal('skg.processed', spec.module, lhs)
      assert.are.equal(fn, spec.fn, lhs)
      assert.is_function(processed[spec.fn], lhs)
    end
    for letter, word in pairs({ n = 'node', r = 'rel', b = 'both' }) do
      for way, adjective in pairs({ p = 'processed', u = 'unprocessed' }) do
        local name = 'Mark' .. word:sub(1, 1):upper() .. word:sub(2)
                     .. adjective:sub(1, 1):upper() .. adjective:sub(2)
        local fn = 'mark_' .. word .. '_' .. adjective
        check('m' .. letter .. way, name, fn)
        check('m' .. letter .. way:upper(), name .. 'Contentward', fn .. '_contentward')
        check('M' .. letter .. way, name .. 'Outward', fn .. '_outward')
      end
    end
    check('mhp', 'MarkHomeSkgrepoMoveProcessed', 'mark_homeSkgrepo_move_processed')
    check('mhU', 'MarkHomeSkgrepoMoveUnprocessedRecursive',
          'mark_homeSkgrepo_move_unprocessed_recursive')
    -- Emacs's C-u C-u is recursive there too, as C-u is.
    check('Mhp', 'MarkHomeSkgrepoMoveProcessedRecursive',
          'mark_homeSkgrepo_move_processed_recursive')
    check('Mhu', 'MarkHomeSkgrepoMoveUnprocessedRecursive',
          'mark_homeSkgrepo_move_unprocessed_recursive')
    for _, gone in ipairs({ 'rr', 'rR', 'rO', 'rh', 'rH', 'rnr', 'rpr' }) do
      assert.is_nil(by_lhs[gone], gone) end
    assert.is_nil(processed.cycle_processed)
    assert.is_nil(processed.toggle_homeSkgrepo_move_processed)
  end)
end)

describe('a followed-and-followers-folder member born only of following its viewparent', function ()
  it('names (follows out 2) and no (followers in 2) among its birth facts',
     function ()
    local function born_only (text)
      return diff_view_motions.born_only_following_its_folders_viewparent_p(
        sexpr.read(text))
    end
    assert.is_true(born_only(
      '(skg node (gnid f) (view (birth (follows out 2))))'))
    assert.is_false(born_only(
      '(skg node (gnid f) (view (birth (follows out 2) (follows in 2))))'))
    assert.is_false(born_only(
      '(skg node (gnid f) (view (birth (follows in 2))))'))
    assert.is_false(born_only('(skg node (gnid f))'))
  end)
end)

-- As skg--processed-leaves reads it, the cdr of the form.
describe('skg.change_facts leaves', function ()
  it('reads a count and objects, and a bare (leaves) as no leaf',
     function ()
    local leaves = function (text)
      return change_facts.processed_leaves(sexpr.read(text)) end
    assert.are.same({ count = 2, objects = { 'node', 'rel' } },
                    leaves('(skg node (gnid a) (diff (leaves 2 node rel)))'))
    assert.is_nil(leaves('(skg node (gnid a) (diff (leaves)))'))
    assert.is_nil(leaves('(skg node (gnid a) (diff (rel added)))'))
  end)
end)
