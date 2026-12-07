-- What the recursive gestures reach through followed-and-followers folders: the
-- recursive delete, the recursive skgrepo move and the recursive
-- processed marks reach the notes below the headline at point
-- content-ward, and follower-ward and followee-ward through the followed-and-followers
-- folders, whoever owns what stands between
-- (metadata.recursive_reach_enters_mirror_p).
-- Mirrors tests/elisp/test-skg-recursive-reach.el.

local config = require('skg.config')
local metadata = require('skg.metadata')
local picker = require('skg.picker')
local processed = require('skg.processed')
local save = require('skg.save')
local request_repo = require('skg.request_repo')
local sexpr = require('skg.sexpr.parse')

-- Jeff's example: his x; its followed-and-followers folder; your x', which follows x and
-- contains your y; y's followed-and-followers folder; his y', which follows y. Your x'
-- copied x's child a, which x shows editable, so under x' it is a
-- write-protected repeat.
local example = {
  '* (skg node (gnid x) (skgRepos (nodeRepo mine))) x',
  '** (skg node (gnid a) (skgRepos (nodeRepo mine))) a',
  '** (skg followsFolder)',
  "*** (skg node (gnid x2) (skgRepos (nodeRepo yours)) noClaim) x'",
  '**** (skg node (gnid a) (skgRepos (nodeRepo mine)) writeProtected) a',
  '**** (skg node (gnid y) (skgRepos (nodeRepo yours))) y',
  '***** (skg followsFolder)',
  "****** (skg node (gnid y2) (skgRepos (nodeRepo mine)) noClaim) y'",
  '* (skg node (gnid other) (skgRepos (nodeRepo mine))) other' }

---Fill a buffer with LINES, run COMMAND on its first line with the
---foreign repo "yours" configured, and return LINES-AFTER, QUESTION
---and MESSAGES: QUESTION is what COMMAND asked yes or no, answered
---ANSWER ('yes' or 'no'), or nil when it asked nothing (and ANSWER
---must then be nil).
local function run (lines, command, answer)
  local buf = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  vim.api.nvim_set_current_buf(buf)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  local question = nil
  local messages = {}
  local real = { foreign = config.foreign_repos, yes_or_no = picker.yes_or_no,
                 prompt = picker.prompt_for_repo_change,
                 save = save.request_save_buffer, notify = vim.notify }
  config.foreign_repos = function () return { 'yours' } end
  picker.prompt_for_repo_change = function () return 'private' end
  save.request_save_buffer = function () end
  vim.notify = function (message) table.insert(messages, message) end
  picker.yes_or_no = function (prompt)
    assert.is_not_nil(answer, 'nothing must be asked')
    question = prompt
    return answer == 'yes'
  end
  local ok, err = pcall(command)
  config.foreign_repos = real.foreign
  picker.yes_or_no = real.yes_or_no
  picker.prompt_for_repo_change = real.prompt
  save.request_save_buffer = real.save
  vim.notify = real.notify
  assert(ok, err)
  if answer then assert.is_not_nil(question) end
  local after = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  vim.api.nvim_buf_delete(buf, { force = true })
  return after, question, messages
end

---The IDs of the headlines among LINES whose line matches PATTERN.
local function ids_where (lines, pattern)
  local ids = {}
  for _, line in ipairs(lines) do
    if line:find(pattern, 1, true) then
      table.insert(ids, line:match('%(gnid ([^)]+)%)')) end
  end
  return ids
end

local function marked_for_deletion (lines)
  return ids_where(lines, '(editRequest delete)')
end

local function moved (lines)
  return ids_where(lines, '(nodeRepo private)')
end

describe('the recursive reach through followed-and-followers folders', function ()

  it('enters followed-and-followers folders and editable mirrors', function ()
    local folder = sexpr.read('(skg followsFolder)')
    local function enters (text, parent)
      return metadata.recursive_reach_enters_mirror_p(sexpr.read(text), parent)
    end
    assert.is_true(metadata.recursive_reach_enters_mirror_p(folder, nil))
    assert.is_true(enters('(skg node (gnid m) noClaim)', folder))
    assert.is_false(enters('(skg node (gnid m) writeProtected)', folder))
    assert.is_false(enters('(skg node (gnid m) noClaim (diff (rel removed)))', folder))
    assert.is_false(enters('(skg node (gnid m))', sexpr.read('(skg containerFolder)')))
    assert.is_false(enters('(skg node (gnid m))', sexpr.read('(skg node (gnid p))')))
  end)

  it('delete reaches his mirror through yours', function ()
    local after, question, messages = run(example, metadata.delete_recursive, 'yes')
    assert.are.same({ 'x', 'a', 'y2' }, marked_for_deletion(after))
    assert.are.equal(
      'Mark 3 notes for deletion? Of them, 1 reached through a followed-and-followers folder (a mirror, or what stands under one). ',
      question)
    assert.is_true(vim.tbl_contains(messages,
      'Marked 3 notes for deletion; 2 foreign notes passed through untouched. This change will only be applied when you save the buffer.'))
    local declined, _, declined_messages = run(example, metadata.delete_recursive, 'no')
    assert.are.same(example, declined)
    assert.is_true(vim.tbl_contains(declined_messages, 'Nothing marked for deletion.'))
  end)

  it('delete names each unexpected case, and reaches no containers folder',
     function ()
    local lines = {
      '* (skg node (gnid x) (skgRepos (nodeRepo mine))) x',
      '** (skg node (gnid b) (skgRepos (nodeRepo mine))) b',
      '*** (skg containerFolder)',
      '**** (skg node (gnid c) (skgRepos (nodeRepo mine)) writeProtected noClaim) c',
      '** (skg followsFolder)',
      '*** (skg node (gnid x3) (skgRepos (nodeRepo mine)) noClaim) x3',
      '* (skg node (gnid b) (skgRepos (nodeRepo mine)) writeProtected) b elsewhere' }
    local after, question, messages = run(lines, metadata.delete_recursive, 'yes')
    assert.are.same({ 'x', 'b', 'x3' }, marked_for_deletion(after))
    assert.are.equal(
      'Mark 3 notes for deletion? Of them, 1 reached through a followed-and-followers folder (a mirror, or what stands under one); 1 also shown in this buffer outside this subtree. ',
      question)
    assert.is_true(vim.tbl_contains(messages,
      'Marked 3 notes for deletion. This change will only be applied when you save the buffer.'))
  end)

  -- Mirrors test-skg-delete-recursive-goes-only-to-what-a-note-contains-or-hides.
  it('delete goes only to what a note contains or hides', function ()
    local after, question, messages = run({
      '* (skg node (gnid x) (skgRepos (nodeRepo mine))) x',
      '** (skg containerFolder)',
      '*** (skg node (gnid up) (skgRepos (nodeRepo mine)) writeProtected noClaim) contains x',
      '**** (skg node (gnid upup) (skgRepos (nodeRepo mine)) writeProtected noClaim) contains that',
      '** (skg mentionerFolder)',
      '*** (skg node (gnid ln) (skgRepos (nodeRepo mine)) writeProtected noClaim) links to x',
      '** (skg hiderFolder)',
      '*** (skg node (gnid hr) (skgRepos (nodeRepo mine)) writeProtected noClaim) hides x',
      '** (skg hiddenFolder)',
      '*** (skg node (gnid hd) (skgRepos (nodeRepo mine)) writeProtected noClaim) x hides this',
      '**** (skg node (gnid hdup) (skgRepos (nodeRepo mine)) writeProtected noClaim) contains what x hides',
      '** (skg node (gnid c) (skgRepos (nodeRepo mine))) content',
      '*** (skg node (gnid cc) (skgRepos (nodeRepo mine))) its content' },
      metadata.delete_recursive)
    assert.is_nil(question)
    assert.are.same({ 'x', 'hd', 'c', 'cc' }, marked_for_deletion(after))
    assert.is_true(vim.tbl_contains(messages,
      'Marked 4 notes for deletion; 1 of them write-protected here, which the save refuses. This change will only be applied when you save the buffer.'))
  end)

  it('delete asks nothing of plain content', function ()
    local after, question, messages = run({
      '* (skg node (gnid r) (skgRepos (nodeRepo mine))) r',
      '** (skg node (gnid f) (skgRepos (nodeRepo yours))) f',
      '*** (skg node (gnid g) (skgRepos (nodeRepo mine))) g',
      '** (skg aliasFolder) aliases',
      '*** some alias' }, metadata.delete_recursive)
    assert.is_nil(question)
    assert.are.same({ 'r', 'g' }, marked_for_deletion(after))
    assert.is_true(vim.tbl_contains(messages,
      'Marked 2 notes for deletion; 1 foreign note passed through untouched. This change will only be applied when you save the buffer.'))
  end)

  it('request_repo reaches his mirror through yours', function ()
    local after, question, messages =
      run(example, function () request_repo.request_repo(true) end, 'yes')
    assert.are.same({ 'x', 'a', 'y2' }, moved(after))
    assert.are.equal(
      'Move 3 notes from mine to private? Of them, 1 reached through a followed-and-followers folder (a mirror, or what stands under one). ',
      question)
    assert.is_true(vim.tbl_contains(messages,
      'Repo changed from mine to private on 3 nodes. Save to apply.'))
    local declined, _, declined_messages =
      run(example, function () request_repo.request_repo(true) end, 'no')
    assert.are.same(example, declined)
    assert.is_true(vim.tbl_contains(declined_messages, 'Nothing moved.'))
  end)

  it('request_repo passes no write-protected mirror', function ()
    local after, question, messages = run({
      '* (skg node (gnid x) (skgRepos (nodeRepo mine))) x',
      '** (skg followsFolder)',
      '*** (skg node (gnid z) (skgRepos (nodeRepo mine)) writeProtected) z',
      '**** (skg node (gnid c) (skgRepos (nodeRepo mine)) writeProtected) c' },
      function () request_repo.request_repo(true) end)
    assert.is_nil(question)
    assert.are.same({ 'x' }, moved(after))
    local warned_z, warned_c = false, false
    for _, message in ipairs(messages) do
      if message:find('not changed.*: z$') then warned_z = true end
      if message:find(': c$') then warned_c = true end
    end
    assert.is_true(warned_z)
    assert.is_false(warned_c)
  end)

  local function mark (lines)
    return (run(lines, function ()
      processed.mark({ 'node', 'rel' }, true, 'newContent') end))
  end

  it('a recursive mark reaches his mirror through yours', function ()
    local after = mark({
      '* (skg node (gnid x) (skgRepos (nodeRepo mine)) (diff (properties changed) (leaves 1 node))) x',
      '** (skg followsFolder)',
      "*** (skg node (gnid x2) (skgRepos (nodeRepo yours)) noClaim) x'",
      '**** (skg node (gnid y) (skgRepos (nodeRepo yours))) y',
      '***** (skg followsFolder)',
      "****** (skg node (gnid y2) (skgRepos (nodeRepo mine)) noClaim (diff (properties changed) (leaves 1 node))) y'" })
    assert.is_truthy(after[1]:find('(editRequest (processed node))', 1, true))
    assert.is_truthy(after[6]:find('(editRequest (processed node))', 1, true))
  end)

  it('a recursive mark walks the followed-and-followers folders the server does not', function ()
    local after = mark({
      '* (skg node (gnid x) (skgRepos (nodeRepo mine)) (diff (properties changed) (leaves 1 node))) x',
      '** (skg node (gnid n) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) n',
      '*** (skg node (gnid n2) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) n2',
      '*** (skg followsFolder)',
      '**** (skg node (gnid m) (skgRepos (nodeRepo mine)) noClaim (diff (node added) (rel added) (leaves 2 node rel))) m',
      '***** (skg node (gnid m2) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) m2',
      '****** (skg node (gnid m3) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) m3' })
    assert.is_truthy(after[2]:find('(processed node rel newContent)', 1, true))
    assert.is_falsy(after[3]:find('editRequest', 1, true))
    assert.is_truthy(after[5]:find('(editRequest (processed node rel))', 1, true))
    assert.is_truthy(after[6]:find('(processed node rel newContent)', 1, true))
    assert.is_falsy(after[7]:find('editRequest', 1, true))
  end)

end)
