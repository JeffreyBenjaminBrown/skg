-- Mirrors tests/elisp/test-heralds-minor-mode.el, with extmarks in
-- place of display-property overlays; the rendering cases both read
-- are in tests/shared/herald-rendering-cases.txt. The pinned fixture
-- tests/shared/herald-rules.sexp is installed directly (the analog of
-- skg-test-install-herald-rules), so no server is needed.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local herald_rules = require('skg.herald_rules')
local heralds = require('skg.heralds')

local install_fixture_rules = helpers.install_fixture_herald_rules

local function herald_text (metadata_text)
  return heralds.chunks_text(heralds.chunks_from_metadata(metadata_text))
end

local function herald_extmarks (buf)
  return vim.api.nvim_buf_get_extmarks(
    buf, heralds.namespace, 0, -1, { details = true })
end

---{name, metadata, text, styles, context} for each case in the file,
---which the Emacs tests read too. STYLES has one style name (or '-')
---per character; CONTEXT is the text of its '---- context: ' line, or
---nil.
local function shared_cases ()
  local path = _G.skg_test_repo_root()
    .. '/tests/shared/herald-rendering-cases.txt'
  local cases, current = {}, nil
  for line in io.lines(path) do
    if line:sub(1, 5) == '==== ' then
      current = { name = line:sub(6) }
    elseif line:sub(1, 14) == '---- context: ' then
      current.context = line:sub(15)
    elseif line:sub(1, 11) == '---- text: ' then
      current.text = line:sub(12)
    elseif line:sub(1, 13) == '---- styles: ' then
      current.styles = {}
      for _, run in ipairs(vim.split(line:sub(14), ' ', { trimempty = true })) do
        local style, count = run:match('^(.*)%*(%d+)$')
        for _ = 1, tonumber(count) do table.insert(current.styles, style) end
      end
      table.insert(cases, current)
      current = nil
    elseif current and current.metadata == nil then
      current.metadata = line
    end
  end
  return cases
end

---The style of each character of CHUNKS: the style whose highlight
---group a chunk has, or '-'.
local function character_styles (chunks)
  local styles = {}
  for _, chunk in ipairs(chunks) do
    local style = chunk[2] and chunk[2]:match('^SkgHerald(.*)$')
    style = style and style:lower() or '-'
    for _ = 1, vim.fn.strchars(chunk[1]) do table.insert(styles, style) end
  end
  return styles
end

describe('skg.heralds', function ()
  before_each(install_fixture_rules)

  it('renders the cases shared with Emacs', function ()
    local cases = shared_cases()
    assert.is_true(#cases > 40)
    local folder_changes = { ['folderChange processed'] = { processed = true },
                             ['folderChange unprocessed'] = { processed = false } }
    for _, case in ipairs(cases) do
      local chunks = heralds.chunks_from_metadata(
        case.metadata, folder_changes[case.context],
        case.context == 'pendingDetachment')
      assert.are.same({ case.name, case.text, case.styles },
                      { case.name, heralds.chunks_text(chunks),
                        character_styles(chunks) })
    end
  end)

  it('toggling adds and removes extmarks', function ()
    local buf = helpers.buffer_with({
      'Test line with (skg node (gnid 123) (view (rels (contains (out 2)))'
      .. ' cycle)) herald',
      'Another line (skg node (gnid 456) (editRequest delete)'
      .. ' (view (rels (linksTo (in 3 (substantive 3)))))) more text',
      'Plain line without heralds' })
    assert.is_true(heralds.enable(buf))
    local marks = herald_extmarks(buf)
    assert.is_true(#marks > 0)
    local has_virt_text = false
    for _, mark in ipairs(marks) do
      if mark[4].virt_text then has_virt_text = true end
    end
    assert.is_true(has_virt_text)
    heralds.disable(buf)
    assert.are.equal(0, #herald_extmarks(buf))
  end)

  it('conceals the metadata extent and renders semantic rel facts',
     function ()
    -- rels payload (contains (in 2 (ancestors 1))), birth contains
    -- renders as the C token 2aC: the in-side numeral "2" (medium), the
    -- ancestor "a" at its floor (low), and the birth letter "C" (low).
    local buf = helpers.buffer_with({
      'Line with (skg node (gnid 123) noClaim (editRequest delete)'
      .. ' (view (rels (contains (in 2 (ancestors 1))))'
      .. ' (birth (contains in 1)) noWarrant cycle)) text' })
    heralds.enable(buf)
    local marks = herald_extmarks(buf)
    assert.are.equal(1, #marks)
    local details = marks[1][4]
    assert.are.equal('', details.conceal)
    local text = ''
    local hl_of = {}
    for _, chunk in ipairs(details.virt_text) do
      text = text .. chunk[1]
      hl_of[chunk[1]] = chunk[2] end
    -- the sentinel placeholder must never leak into the display
    assert.is_falsy(text:find('__RELS_SPANS__', 1, true))
    -- ⊥ (noWarrant), the 2aC relationship token, ⟳ (cycle), delete
    assert.is_truthy(text:find('⊥', 1, true))
    assert.is_truthy(text:find('2aC', 1, true))
    assert.is_truthy(text:find('⟳', 1, true))
    assert.is_truthy(text:find('delete', 1, true))
    -- per-span highlight groups on the 2aC token
    assert.are.equal('SkgHeraldMedium', hl_of['2'])
    assert.are.equal('SkgHeraldLow', hl_of['a'])
    assert.are.equal('SkgHeraldLow', hl_of['C'])
    heralds.disable(buf)
    assert.are.equal(0, #herald_extmarks(buf))
  end)

  it('self-heals a missing rule table via the fetcher', function ()
    -- Mirrors test-heralds-self-heals-missing-rule-table: the stubbed
    -- fetcher stands in for the server answering the re-request.
    herald_rules.install_rules(nil)
    local original = herald_rules.request_herald_rules
    herald_rules.request_herald_rules = install_fixture_rules
    local buf = helpers.buffer_with({
      '(skg node (gnid 1) (skgRepos (nodeRepo s)) (view (rels (contains (out 2)))))' })
    local enabled = heralds.enable(buf)
    herald_rules.request_herald_rules = original
    assert.is_true(enabled)
    assert.is_truthy(herald_rules.get_rules())
    assert.is_true(#herald_extmarks(buf) > 0)
  end)

  it('gives up after bounded fetch attempts', function ()
    -- Mirrors test-heralds-gives-up-after-bounded-fetch-attempts.
    herald_rules.install_rules(nil)
    require('skg.state').tcp = nil
    local calls = 0
    local original = herald_rules.request_herald_rules
    local original_timeout = herald_rules.attempt_timeout_ms
    herald_rules.request_herald_rules = function () calls = calls + 1 end
    herald_rules.attempt_timeout_ms = 20
    local buf = helpers.buffer_with({ '(skg node (gnid 1))' })
    local enabled = heralds.enable(buf)
    herald_rules.request_herald_rules = original
    herald_rules.attempt_timeout_ms = original_timeout
    assert.is_false(enabled)
    assert.is_nil(herald_rules.get_rules())
    assert.are.equal(herald_rules.max_attempts, calls)
    assert.are.equal(0, #herald_extmarks(buf))
    install_fixture_rules()
  end)

  it('refreshes heralds on edited lines', function ()
    local buf = helpers.buffer_with({ 'plain line', 'another' })
    heralds.enable(buf)
    assert.are.equal(0, #herald_extmarks(buf))
    vim.api.nvim_buf_set_lines(buf, 0, 1, false, {
      '* (skg node (gnid 9) (view (rels (contains (out 2))))) now a headline' })
    vim.wait(200, function () return #herald_extmarks(buf) > 0 end, 10)
    assert.are.equal(1, #herald_extmarks(buf))
  end)

  it('re-heralds many edits in a row with one read of the buffer',
     function ()
    -- A gesture edits many headlines one by one; the refreshes the
    -- edits schedule run after them all and share one read of the lines.
    local buf = helpers.buffer_with({ 'a', 'b', 'c' })
    heralds.enable(buf)
    local reads, get_lines = 0, vim.api.nvim_buf_get_lines
    vim.api.nvim_buf_get_lines = function (b, start, finish, strict)
      if b == buf and start == 0 and finish == -1 then reads = reads + 1 end
      return get_lines(b, start, finish, strict)
    end
    for row = 0, 2 do
      vim.api.nvim_buf_set_lines(buf, row, row + 1, false, {
        '* (skg node (gnid ' .. row .. ') (view (rels (contains (out 2))))) h' })
    end
    vim.wait(200, function () return #herald_extmarks(buf) == 3 end, 10)
    vim.api.nvim_buf_get_lines = get_lines
    assert.are.equal(3, #herald_extmarks(buf))
    assert.are.equal(1, reads)
  end)

  it('reapply_to_line replaces the one line\'s herald', function ()
    -- Mirrors heralds-reapply-to-line: an edit the watcher leaves
    -- alone is drawn by it, the old herald gone.
    local buf = helpers.buffer_with({
      '* (skg node (gnid 9) (view (rels (contains (out 2))))) one',
      '* (skg node (gnid 8) (view (rels (contains (out 1))))) two' })
    heralds.enable(buf)
    assert.are.equal(2, #herald_extmarks(buf))
    heralds.call_without_watching(buf, function ()
      vim.api.nvim_buf_set_lines(buf, 0, 1, false, {
        '* (skg node (gnid 9) (view (rels (contains (out 3))))) one' }) end)
    heralds.reapply_to_line(buf, 0)
    local marks = vim.api.nvim_buf_get_extmarks(
      buf, heralds.namespace, { 0, 0 }, { 0, -1 }, { details = true })
    assert.are.equal(1, #marks)
    assert.is_truthy(heralds.chunks_text(marks[1][4].virt_text)
                       :find('C3', 1, true))
    assert.are.equal(2, #herald_extmarks(buf))
    heralds.disable(buf)
  end)

  it('renders a folder changed by its members, and keeps it current',
     function ()
    local buf = helpers.buffer_with({
      '* (skg node (gnid p)) p',
      '** (skg containerFolder) its containers',
      '*** (skg node (gnid r) (diff (rel added) (leaves 2 node rel) (processed rel))) r',
      '**** (skg node (gnid below)) below',
      '* (skg node (gnid after)) after' })
    heralds.enable(buf)
    local function folder_herald ()
      local marks = vim.api.nvim_buf_get_extmarks(
        buf, heralds.namespace, { 1, 0 }, { 1, -1 }, { details = true })
      return marks[1] and heralds.chunks_text(marks[1][4].virt_text)
    end
    assert.are.equal('☮ its other containers changed (other files)✓',
                     folder_herald())
    -- Editing a member, or a line below it, rerenders the folder.
    vim.api.nvim_buf_set_lines(buf, 2, 3, false, {
      '*** (skg node (gnid r) (diff (rel added) (leaves 2 node rel) (processed node))) r' })
    vim.wait(200, function ()
      return folder_herald() == '☮ its other containers changed (other files)' end, 10)
    assert.are.equal('☮ its other containers changed (other files)',
                     folder_herald())
    vim.api.nvim_buf_set_lines(buf, 2, 3, false, {
      '*** (skg node (gnid r) (diff (node added) (processed node))) r' })
    vim.wait(200, function ()
      return folder_herald() == '☮ These also contain it.' end, 10)
    assert.are.equal('☮ These also contain it.', folder_herald())
    vim.api.nvim_buf_set_lines(buf, 3, 4, false, {
      '**** (skg (relRepoMove (old a) (new b)) (diff (leaves 1) (processed)))' })
    vim.wait(200, function ()
      return folder_herald() == '☮ its other containers changed (other files)✓' end, 10)
    assert.are.equal('☮ its other containers changed (other files)✓',
                     folder_herald())
    heralds.disable(buf)
    -- A changed folder's label stands in for its own, with ✓ when processed.
    assert.are.equal('its aliases changed (this file)✓',
      heralds.chunks_text(heralds.chunks_from_metadata(
        '(skg aliasFolder)', { processed = true })))
    assert.are.equal('aliases',
      heralds.chunks_text(heralds.chunks_from_metadata('(skg aliasFolder)')))
  end)

  it('renders relations and property counts once', function ()
    local text = herald_text(
      '(skg node (gnid x) (view (rels (contains (out 2))) (props (aliases 3))))')
    local _, relations = text:gsub('C2', '')
    local _, aliases = text:gsub('A3', '')
    assert.are.same({ 1, 1 }, { relations, aliases })
    assert.is_falsy(text:find('__RELS_SPANS__', 1, true))
  end)

  -- Mirrors test-heralds-props-render-with-or-without-rels.
  it('renders property counts after the relation tokens, as one herald,'
     .. ' with or without rels', function ()
    assert.are.equal('C3 A2 F1', herald_text(
      '(skg node (gnid x) (view (rels (contains (out 3)))'
      .. ' (props (aliases 2) (flags 1))))'))
    assert.are.equal('I1', herald_text(
      '(skg node (gnid x) (view (props (extraIds 1))))'))
  end)

  -- Mirrors test-heralds-a-folder-is-changed-by-its-members.
  it('renders a folder changed only by its own members, with ✓ only when'
     .. ' every change is processed', function ()
    local ordinary = herald_text('(skg containerFolder)')
    local changed = '☮ its other containers changed (other files)'
    local processed_member = '*** (skg node (gnid c) (skgRepos (nodeRepo r))'
      .. ' noClaim writeProtected (diff (rel added) (leaves 1 rel)'
      .. ' (processed rel))) c'
    local unprocessed_member = '*** (skg node (gnid d) (skgRepos (nodeRepo r))'
      .. ' noClaim writeProtected (diff (rel removed) (leaves 1 rel))) d'
    local member = '*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim'
      .. ' writeProtected) c'
    ---The herald of the folder headline among LINES, with heralds on.
    local function folder_display (lines)
      local buf = helpers.buffer_with(lines)
      heralds.enable(buf)
      local row
      for index, line in ipairs(lines) do
        if line:find('%(skg %a*Folder%)') then row = index - 1 end
      end
      local marks = vim.api.nvim_buf_get_extmarks(
        buf, heralds.namespace, { row, 0 }, { row, -1 }, { details = true })
      heralds.disable(buf)
      return marks[1] and heralds.chunks_text(marks[1][4].virt_text)
    end
    local root = '* (skg node (gnid r) (skgRepos (nodeRepo r))) r'
    assert.are.equal(changed .. '✓', folder_display({
      root, '** (skg containerFolder)', processed_member }))
    assert.are.equal(changed, folder_display({
      root, '** (skg containerFolder)', processed_member,
      unprocessed_member }))
    -- A member whose relRepo moved: changed, processed once the move is.
    assert.are.equal(changed, folder_display({
      '** (skg containerFolder)', member,
      '**** (skg (relRepoMove (old a) (new b)) (diff (leaves 1)))' }))
    assert.are.equal(changed .. '✓', folder_display({
      '** (skg containerFolder)', member,
      '**** (skg (relRepoMove (old a) (new b)) (diff (leaves 1)'
      .. ' (processed)))' }))
    -- No member's relationship changed: the ordinary label. A
    -- grandchild's '(rel ...)' is no member's.
    assert.are.equal(ordinary, folder_display({
      '** (skg containerFolder)',
      '*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim writeProtected'
      .. ' (diff (node added) (leaves 1 node))) c',
      '**** (skg node (gnid g) (skgRepos (nodeRepo r)) (diff (rel added)'
      .. ' (leaves 1 rel))) g',
      '** (skg node (gnid s) (skgRepos (nodeRepo r)) (diff (rel added)'
      .. ' (leaves 1 rel))) sibling' }))
  end)

  it('strips structural colons the way the elisp display does',
     function ()
    -- '☮:x' -> '☮x' ('☮' is outside the keep-class), while
    -- alphanumeric neighbors keep their colon ('req:folder'), and so
    -- does a colon after '⌂' ('⌂:public').
    local function stripped (text)
      local cells = heralds.strip_structural_colons(
        heralds.token_character_cells(
          { chunks = { { text = text, style = nil } }, abut = false }))
      local result = ''
      for _, cell in ipairs(cells) do result = result .. cell.character end
      return result
    end
    assert.are.same({ '☮x', 'req:folder', '⌂:public', '⌂:(' },
                    { stripped('☮:x'), stripped('req:folder'),
                      stripped('⌂:public'), stripped('⌂:(') })
    -- A letter or digit of any script keeps its colon, as Emacs's
    -- '[[:alnum:]]' reads one; a symbol or an emoji does not.
    assert.are.same({ 'merge:élan', 'Ж:x', 'x:中', 'x:١', 'x✓', 'x😀' },
                    { stripped('merge:élan'), stripped('Ж:x'),
                      stripped('x:中'), stripped('x:١'), stripped('x:✓'),
                      stripped('x:😀') })
  end)

  it('re-heralds after an edit the folders among the two nearest'
     .. ' ancestors, read from their metadata', function ()
    -- Mirrors heralds--refresh-folders-above: a folder three levels up,
    -- or a node whose title says "Folder", is left as it was.
    local buf = helpers.buffer_with({
      '* (skg node (gnid g)) Folder of everything',
      '** (skg containerFolder) its containers',
      '*** (skg node (gnid p)) Folder in a title',
      '**** (skg node (gnid c)) child',
      '***** (skg node (gnid d)) grandchild' })
    heralds.enable(buf)
    local redrawn = {}
    local original = heralds.reapply_to_line
    heralds.reapply_to_line = function (b, row, lines)
      redrawn[row + 1] = true
      original(b, row, lines) end
    heralds.reapply_to_folder_ancestors(
      buf, 4, vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    assert.are.same({}, redrawn) -- its folder is three levels up
    heralds.reapply_to_folder_ancestors(
      buf, 3, vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    assert.are.same({ [2] = true }, redrawn)
    heralds.reapply_to_line = original
    heralds.disable(buf)
  end)

  it('says why it cannot fetch the rule table without a Lua file path',
     function ()
    herald_rules.install_rules(nil)
    local original = herald_rules.ensure_rules
    herald_rules.ensure_rules = function () error('no route to the server') end
    local said = {}
    local original_notify = vim.notify
    vim.notify = function (message) table.insert(said, message) end
    local enabled = heralds.enable(helpers.buffer_with({ 'x' }))
    vim.notify = original_notify
    herald_rules.ensure_rules = original
    install_fixture_rules()
    assert.is_false(enabled)
    assert.are.same({ 'Heralds disabled: could not fetch the herald rule'
                      .. ' table: no route to the server' }, said)
  end)

  ---The display text of the herald on the last of LINES, with heralds
  ---on, or nil when it has none.
  local function last_line_display (lines)
    local buf = helpers.buffer_with(lines)
    heralds.enable(buf)
    local marks = vim.api.nvim_buf_get_extmarks(
      buf, heralds.namespace, { #lines - 1, 0 }, { #lines - 1, -1 },
      { details = true })
    heralds.disable(buf)
    return marks[1] and heralds.chunks_text(marks[1][4].virt_text)
  end

  it('renders a pending detachment as a request', function ()
    -- Mirrors test-heralds-a-pending-detachment-renders-as-a-request: a
    -- child that is 'noClaim' and warranted under an editable parent (a
    -- node that is not write-protected, or an editable folder whose
    -- viewparent is one) shows "detach". Under a write-protected parent or
    -- folder, or unwarranted, it shows no request.
    local child = '** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) c'
    local editable = '* (skg node (gnid r) (skgRepos (nodeRepo r))) r'
    local protected =
      '* (skg node (gnid r) (skgRepos (nodeRepo r)) writeProtected) r'
    assert.are.equal('detach', last_line_display({ editable, child }))
    assert.is_nil(last_line_display({ protected, child }))
    assert.are.equal('⊥', last_line_display({ editable,
      '** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim'
      .. ' (view noWarrant)) c' }))
    assert.is_nil(last_line_display({
      '** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) a root' }))
    assert.are.equal('alias detach', last_line_display({
      editable, '** (skg aliasFolder) aliases',
      '*** (skg alias noClaim) an alias' }))
    assert.are.equal('alias', last_line_display({
      protected, '** (skg aliasFolder) aliases',
      '*** (skg alias noClaim) an alias' }))
    assert.are.equal('☮', last_line_display({
      editable, '** (skg containerFolder) containers',
      '*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim'
      .. ' writeProtected) c' }))
  end)
  -- Every request a gesture stages for the next save shows in the
  -- herald of its headline before the save. Mirrors the
  -- test-heralds-a-pending-*-shows tests of
  -- tests/elisp/test-heralds-minor-mode.el: each runs the gesture on the
  -- last headline of a buffer whose heralds are on.
  local editable_root =
    '* (skg node (gnid r) (skgRepos (nodeRepo main)) (view repoBoundary)) r'
  local child_at_home = '** (skg node (gnid c) (skgRepos (nodeRepo main))) c'

  ---The herald of the last of LINES, with heralds on, before and after
  ---GESTURE runs with the cursor on that line. The gestures that save
  ---are kept from saving.
  local function last_line_display_after (lines, gesture)
    local buf = helpers.buffer_with(lines, #lines)
    heralds.enable(buf)
    local function read ()
      local marks = vim.api.nvim_buf_get_extmarks(
        buf, heralds.namespace, { #lines - 1, 0 }, { #lines - 1, -1 },
        { details = true })
      return marks[1] and heralds.chunks_text(marks[1][4].virt_text)
    end
    local before = read()
    local save = require('skg.save')
    local original_save = save.request_save_buffer
    local original_notify = vim.notify
    save.request_save_buffer = function () end
    vim.notify = function () end
    local ok, err = pcall(gesture)
    save.request_save_buffer = original_save
    vim.notify = original_notify
    assert(ok, err)
    vim.wait(200, function () return read() ~= before end, 10)
    local after = read()
    heralds.disable(buf)
    return before, after
  end

  ---Assert that GESTURE on the last of LINES makes its herald show
  ---EXPECTED, which it did not show before.
  local function shows_after (lines, gesture, expected)
    local before, after = last_line_display_after(lines, gesture)
    assert.is_falsy(before and before:find(expected, 1, true))
    assert.is_truthy(after and after:find(expected, 1, true),
                     tostring(after) .. ' lacks ' .. expected)
  end

  it('shows a pending home skgrepo move', function ()
    local set_repo = require('skg.set_repo')
    local picker = require('skg.picker')
    local original = picker.prompt_for_repo_change
    picker.prompt_for_repo_change = function () return 'pub' end
    local child_before, child_after = last_line_display_after(
      { editable_root, child_at_home }, function () set_repo.set_repo() end)
    local root_before, root_after = last_line_display_after(
      { editable_root }, function () set_repo.set_repo() end)
    picker.prompt_for_repo_change = original
    assert.is_nil(child_before)
    assert.are.equal('⌂:public', child_after)
    assert.are.equal('⌂:m', root_before)
    assert.are.equal('⌂:public', root_after)
  end)

  -- Mirrors test-heralds-a-pending-recursive-home-skgrepo-move-shows.
  it('shows a pending recursive home skgrepo move on every headline it'
     .. ' moves', function ()
    local set_repo = require('skg.set_repo')
    local picker = require('skg.picker')
    local buf = helpers.buffer_with({ editable_root, child_at_home }, 1)
    heralds.enable(buf)
    local original = picker.prompt_for_repo_change
    local original_notify = vim.notify
    picker.prompt_for_repo_change = function () return 'pub' end
    vim.notify = function () end
    local ok, err = pcall(set_repo.set_repo_recursive)
    picker.prompt_for_repo_change = original
    vim.notify = original_notify
    assert(ok, err)
    local function display (row)
      local marks = vim.api.nvim_buf_get_extmarks(
        buf, heralds.namespace, { row, 0 }, { row, -1 }, { details = true })
      return marks[1] and heralds.chunks_text(marks[1][4].virt_text)
    end
    vim.wait(200, function ()
      return display(0) == '⌂:public' and display(1) == '⌂:public' end, 10)
    assert.are.same({ '⌂:public', '⌂:public' }, { display(0), display(1) })
    heralds.disable(buf)
  end)

  -- Mirrors test-heralds-a-pending-flag-request-shows.
  it('shows a pending flag request', function ()
    local flag_state = require('skg.flag_state')
    local config = require('skg.config')
    local original_owned = config.owned_repos
    config.owned_repos = function () return { 'main' } end
    local home = { editable_root, child_at_home }
    shows_after(home, function () flag_state._apply(2, true, false) end,
                'request:no search matching')
    shows_after(home, function () flag_state._apply(2, false, false) end,
                'request:search matching')
    config.owned_repos = original_owned
  end)

  it('shows each pending edit request', function ()
    local metadata = require('skg.metadata')
    local restore_requests = require('skg.restore_requests')
    local sexpr = require('skg.sexpr.parse')
    local home = { editable_root, child_at_home }
    shows_after(home, metadata.delete, 'delete')
    shows_after(home, metadata.strip_attribution, 'request:strip attribution')
    shows_after(home, function () metadata.set_merge_request('acquiree') end,
                'merge:acquiree')
    shows_after(home, require('skg.detach_attach').detach, 'detach')
    shows_after(home, function ()
      metadata.write_edit_request(sexpr.read('(flag noSearchMatching true)'),
                                  'node') end,
      'request:no search matching')
    local relRepo = function ()
      metadata.write_edit_request(sexpr.read('(relRepo pub)')) end
    shows_after(home, relRepo, 'request:~pub')
    shows_after({ editable_root, '** (skg aliasFolder) aliases',
                  '*** (skg alias) an alias' }, relRepo, 'request:~pub')
    shows_after({ editable_root, '** (skg unknown (gnid u)) u' },
                relRepo, 'request:~pub')
    shows_after({ editable_root,
                  '** (skg ghost (gnid g) (skgRepos (nodeRepo main))'
                  .. ' (diff (node removed) (rel removed) (leaves 2 node rel))) g' },
                restore_requests.restore_deleted_node, 'restore node')
    shows_after({ editable_root,
                  '** (skg node (gnid c) (skgRepos (nodeRepo main)) noClaim'
                  .. ' (diff (rel removed) (leaves 1 rel))) c' },
                restore_requests.restore_removed_membership, 'restore membership')
    shows_after({ editable_root,
                  '** (skg node (gnid c) (skgRepos (nodeRepo main))'
                  .. ' (diff (node added) (leaves 1 node))) c' },
                function ()
                  metadata.edit_metadata_at_line(metadata.current_line_number(), sexpr.read(
                    '(skg (editRequest (processed node)))')) end,
                'request:processed:node')
  end)

  it('shows each pending view request', function ()
    local views = require('skg.views')
    local home = { editable_root, child_at_home }
    shows_after(home, views.request_editable_view, 'req:editable')
    shows_after(home, views.request_write_protected, 'req:write-protected')
    shows_after(home, views.request_write_protected_recursive,
                'req:write-protected-subtree')
    shows_after(home, views.show_folderOf_containers, 'req:folder:containers')
    shows_after(home, views.show_folderOf_flags, 'req:flags')
    -- fork_node saves at once; the request stays in the buffer while
    -- the fork confirmation is open.
    shows_after(home, function () views.request_view_and_save('fork') end,
                'req:fork')
  end)
end)
