-- Mirrors tests/elisp/test-skg-save-response-folded-root.el (point
-- and fold restoration, warning channels) and the client-side halves
-- of test-skg-follow-confirmation.el (request fields, the confirmation
-- buffer's skgrepo walk, approve/decline behavior), driven end-to-end
-- through the loopback fake server. The live-server counterparts live
-- in tests/integration/.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')

local buffer = require('skg.buffer')
local folds = require('skg.folds')
local lock = require('skg.lock')
local messages = require('skg.messages')
local redraw_whole_view = require('skg.redraw_whole_view')
local save = require('skg.save')
local save_confirmations = require('skg.save.confirmations')
local request_repo = require('skg.request_repo')
local sexpr = require('skg.sexpr.parse')
local state = require('skg.state')

local function open_view (text, name, view_id)
  local buf = buffer.open_org_buffer_from_text(text, name, view_id)
  require('skg.folds').set_up_window()
  return buf
end

describe('skg.save request strings', function ()
  it('carries the view_id and the three point fields', function ()
    local line = save.save_request_sexp('view_id-1', {
      lines_below_focused_headline = 2,
      column = 5,
      screen_lines_below_window_start = 3 }, nil, nil)
    assert.are.equal(
      '((request . "save buffer") (view-id . "view_id-1")'
      .. ' (point-lines-below-focused-headline . "2")'
      .. ' (point-column . "5")'
      .. ' (point-screen-lines-below-window-start . "3"))\n',
      line)
  end)

  it('adds approved-follows and follow-repos when given', function ()
    -- Mirrors test-skg-follow-confirmation's request-field cases.
    local line = save.save_request_sexp('view_id-1', {
      lines_below_focused_headline = 0,
      column = 0,
      screen_lines_below_window_start = 0 },
      true, { { 'id-a', 'src-1' }, { 'id-b', 'src-2' } })
    assert.is_truthy(line:find('(approved-follows . "true")', 1, true))
    assert.is_truthy(line:find(
      '(follow-repos (("id-a" . "src-1") ("id-b" . "src-2")))',
      1, true))
  end)

  -- Mirrors test-save-request-sexp-omits-follow-repos-by-default.
  it('sends no follow-repos for approved follows with no skgrepos chosen',
     function ()
    local line = save.save_request_sexp('view_id-1', {
      lines_below_focused_headline = 0,
      column = 0,
      screen_lines_below_window_start = 0 }, true)
    assert.is_truthy(line:find('(approved-follows . "true")', 1, true))
    assert.is_falsy(line:find('follow-repos', 1, true))
  end)

  it('adds exact approved-hoist pids when given', function ()
    local line = save.save_request_sexp('view_id-1', {
      lines_below_focused_headline = 0,
      column = 0,
      screen_lines_below_window_start = 0 },
      nil, nil, { 'pid-a', 'pid-b' })
    assert.is_truthy(line:find(
      '(approved-hoist-pids "pid-a" "pid-b")', 1, true))
    assert.is_falsy(line:find('hoist-approved . "true"', 1, true))
  end)

  it('carries no text-release pids, even with every other approval',
     function ()
    local line = save.save_request_sexp('view_id-1', {
      lines_below_focused_headline = 0,
      column = 0,
      screen_lines_below_window_start = 0 },
      true, { { 'id-a', 'src-1' } }, { 'pid-a' }, {}, 'visible')
    assert.is_falsy(line:find('approved-overPrivateText-pids', 1, true))
  end)
end)

describe('skg.save strandeds review requests', function ()
  local position = { lines_below_focused_headline = 0, column = 0,
                     screen_lines_below_window_start = 0 }

  it('carries a strandeds review and the relationships it resets to default',
     function ()
    local line = save.save_request_sexp('view_id-1', position,
      nil, nil, nil, { { 'contains', 'q', 'n' } })
    assert.is_truthy(line:find('(strandeds-reviewed . "true")', 1, true))
    assert.is_truthy(line:find(
      '(reset-strandeds ("contains" "q" "n"))', 1, true))
  end)

  it('a review that resets nothing still says it was reviewed',
     function ()
    local line = save.save_request_sexp('view_id-1', position,
      nil, nil, nil, {})
    assert.is_truthy(line:find('(strandeds-reviewed . "true")', 1, true))
    assert.is_falsy(line:find('reset-strandeds', 1, true))
    assert.is_falsy(save.save_request_sexp('view_id-1', position)
                      :find('strandeds-reviewed', 1, true))
  end)

  it('turns each choice into a review', function ()
    local strandeds = {
      { relation = 'contains', recorder = 'q', member = 'n' },
      { relation = 'contains', recorder = 'r', member = 'n' } }
    assert.are.same({ { 'contains', 'q', 'n' }, { 'contains', 'r', 'n' } },
                    save_confirmations.strandeds_review_from_choice(strandeds, 'all'))
    assert.are.same({}, save_confirmations.strandeds_review_from_choice(strandeds, 'none'))
    assert.are.same({ { 'contains', 'r', 'n' } },
      save_confirmations.strandeds_review_from_choice(strandeds, 'choose', function (question)
        return question:find('^Reset r ') ~= nil end))
    assert.is_nil(save_confirmations.strandeds_review_from_choice(strandeds, nil))
  end)

  -- Mirrors test-strandeds-from-response.
  it('reads each stranded relationship of a strandeds confirmation',
     function ()
    local strandeds = save_confirmations.strandeds_from_response(sexpr.read(
      '((response-type strandeds-confirmation)'
      .. ' (strandeds (((relation "contains") (recorder "q") (member "n")'
      .. ' (relRepo "private") (default "public"))'
      .. ' ((relation "contains") (recorder "r") (member "n")'
      .. ' (relRepo "private") (default "public"))))'
      .. ' (prompt "Reset them to default? "))'))
    assert.are.same({
      { relation = 'contains', recorder = 'q', member = 'n',
        relRepo = 'private', default = 'public' },
      { relation = 'contains', recorder = 'r', member = 'n',
        relRepo = 'private', default = 'public' } }, strandeds)
  end)
end)

describe('skg.save strandeds confirmation', function ()
  local server
  local real_list_uis = vim.api.nvim_list_uis
  local real_confirm = vim.fn.confirm

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  after_each(function ()
    vim.api.nvim_list_uis = real_list_uis
    vim.fn.confirm = real_confirm
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('re-saves with the relationships the user chose to reset to default',
     function ()
    local requests = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        table.insert(requests, line)
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        if #requests == 1 then
          respond(helpers.framed(
            '((response-type strandeds-confirmation)'
            .. ' (strandeds (((relation "contains") (recorder "q")'
            .. ' (member "n") (relRepo "private") (default "public"))))'
            .. ' (prompt "Reset them to default?"))'))
        else
          respond(helpers.framed(
            '((response-type save-result)'
            .. ' (content "* (skg node (gnid n) (skgRepos (nodeRepo public))) n")'
            .. ' (errors ()) (warnings ()))'))
        end
      end
    end)
    vim.api.nvim_list_uis = function () return { {} } end
    local asked = {}
    local elsewhere = vim.api.nvim_create_buf(true, true)
    vim.fn.confirm = function (question)
      table.insert(asked, question)
      -- The user went to another buffer before answering.
      vim.api.nvim_set_current_buf(elsewhere)
      return 1 end -- All
    vim.cmd('silent! only')
    open_view('* (skg node (gnid n) (skgRepos (nodeRepo public))) n',
              'skg://strandeds', 'view_id-strandeds')
    save.request_save_buffer()
    vim.wait(3000, function () return #requests >= 2 end, 10)
    assert.are.equal(2, #requests)
    -- The question is the prompt alone; the relationships are listed in
    -- a buffer of their own, shown beside, which stays.
    assert.are.same({ 'Reset them to default?' }, asked)
    local listing = vim.fn.bufnr(save_confirmations.strandeds_buffer_name)
    assert.are.same({
      'These relationships would stay in their old, more private skgrepos:',
      '- q contains n: stays at private; its default is now public' },
      vim.api.nvim_buf_get_lines(listing, 0, -1, false))
    assert.are.equal(1, #vim.fn.win_findbuf(listing))
    -- The retry changed no window.
    assert.are.equal(elsewhere, vim.api.nvim_get_current_buf())
    assert.is_falsy(requests[1]:find('strandeds-reviewed', 1, true))
    assert.is_truthy(requests[2]:find(
      '(strandeds-reviewed . "true")', 1, true))
    assert.is_truthy(requests[2]:find(
      '(reset-strandeds ("contains" "q" "n"))', 1, true))
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    assert.are.equal(0, state.lp_pending_count)
  end)

  local strandeds_response = sexpr.read(
    '((response-type strandeds-confirmation)'
    .. ' (strandeds (((relation "contains") (recorder "q") (member "n")'
    .. ' (relRepo "private") (default "public"))'
    .. ' ((relation "contains") (recorder "r") (member "n")'
    .. ' (relRepo "private") (default "public"))))'
    .. ' (prompt "Reset them to default? "))')

  ---Run the strandeds handler on STRANDEDS_RESPONSE for a fresh view,
  ---answering BUTTON, with APPROVED_FOLLOWS, FOLLOW_SKGREPOS,
  ---APPROVED_HOIST_PIDS and DELETE_FROM as the attempt's answers;
  ---return the arguments it re-saved with, or nil.
  local function strandeds_resave_args (button, approved_follows, follow_skgrepos,
                                        approved_hoist_pids, delete_from)
    local save_buf = open_view(
      '* (skg node (gnid n) (skgRepos (nodeRepo public))) n',
      'skg://strandeds-handler', 'view_id-strandeds-handler')
    local real_request_save_buffer = save.request_save_buffer
    local resave_args = nil
    save.request_save_buffer = function (...) resave_args = { ... } end
    vim.api.nvim_list_uis = function () return { {} } end
    vim.fn.confirm = function () return button end
    local ok, err = pcall(save_confirmations.strandeds_confirmation_handler,
      save_buf, strandeds_response, approved_follows, follow_skgrepos,
      approved_hoist_pids, delete_from)
    save.request_save_buffer = real_request_save_buffer
    assert(ok, err)
    return resave_args
  end

  -- Mirrors test-strandeds-confirmation-carries-the-delete-from-choice
  -- (tests/elisp/test-skg-delete-from-confirmation.el).
  it('re-saves with the delete-from choice the attempt carried', function ()
    assert.are.same({ nil, nil, nil, {}, 'visible' },
                    strandeds_resave_args(2, nil, nil, nil, 'visible'))
  end)

  -- Mirrors test-strandeds-confirmation-resaves-with-the-review-and-approvals.
  it('ends the attempt, and re-saves with the review and the attempt\'s'
     .. ' approvals', function ()
    state.register_response_handler('save-result', function () end, true)
    state.register_response_handler('collateral-view', function () end, false)
    state.register_response_handler('telescope-hoist-confirmation',
                                    function () end, false)
    local args = strandeds_resave_args(1, true, { { 'n', 'public' } }, { 'h' })
    assert.is_nil(state.response_handler_map['save-result'])
    assert.is_nil(state.response_handler_map['telescope-hoist-confirmation'])
    assert.are.equal(0, state.lp_pending_count)
    assert.are.same({ true, { { 'n', 'public' } }, { 'h' },
                      { { 'contains', 'q', 'n' }, { 'contains', 'r', 'n' } } },
                    args)
    assert.is_nil(args[5])
  end)
end)

describe('skg.save withheld rerender', function ()
  local server
  local real_list_uis = vim.api.nvim_list_uis
  local real_confirm = require('skg.picker').yes_or_no

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  after_each(function ()
    vim.api.nvim_list_uis = real_list_uis
    require('skg.picker').yes_or_no = real_confirm
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('releases it by rerendering the views it names, not by saving again',
     function ()
    -- Mirrors test-save-text-release-balances-and-rerenders-the-withheld-views.
    local saves, rerenders = {}, {}
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        table.insert(saves, line)
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type overPrivateText-telescope-confirmation)'
          .. ' (operation save-rerender) (pids (tele))'
          .. ' (prompt "Include that text?") (view-ids (view_id-withheld)))'))
      elseif line:find('rerender views', 1, true) then
        table.insert(rerenders, line)
        respond(helpers.framed(
          '((response-type rerender-lock) (lock-views (view_id-withheld)))'))
        respond(helpers.framed(
          '((response-type rerender-view) (view-id view_id-withheld)'
          .. ' (content "* (skg node (gnid tele) (skgRepos (nodeRepo main)))'
          .. ' A title kept private\n** (skg node (gnid new) (skgRepos'
          .. ' (nodeRepo main))) a new node\n"))'))
        respond(helpers.framed(
          '((response-type rerender-done) (errors ()) (warnings ()))'))
      end
    end)
    vim.api.nvim_list_uis = function () return { {} } end
    require('skg.picker').yes_or_no = function () return true end -- Include
    local buf = open_view(
      '* (skg node (gnid tele) (skgRepos (nodeRepo main))) A title kept private\n'
      .. '** a new node',
      'skg://withheld', 'view_id-withheld')
    save.request_save_buffer()
    vim.wait(3000, function ()
      return #rerenders >= 1 and lock.stream_in_progress == nil end, 10)
    assert.are.equal(1, #saves)
    -- The fake server reads lines, and the saved buffer's envelope
    -- ends without one, so the request follows its last line.
    assert.is_truthy(rerenders[1]:find(
      '((request . "rerender views") (view-ids "view_id-withheld")'
      .. ' (approved-overPrivateText-pids "tele"))', 1, true))
    assert.is_truthy(table.concat(
      vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
      :find('(gnid new)', 1, true))
    assert.is_truthy(vim.b[buf].skg_clean_baseline:find('(gnid new)', 1, true))
    assert.are.equal(0, state.lp_pending_count)
  end)
end)

describe('skg.save delete-from confirmation', function ()
  local server
  local real_list_uis = vim.api.nvim_list_uis
  local real_confirm = vim.fn.confirm
  local position = { lines_below_focused_headline = 0, column = 0,
                     screen_lines_below_window_start = 0 }

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  after_each(function ()
    vim.api.nvim_list_uis = real_list_uis
    vim.fn.confirm = real_confirm
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('carries the choice only when one was made', function ()
    assert.is_truthy(save.save_request_sexp('view_id-1', position,
      nil, nil, nil, nil, 'visible')
      :find('(delete-from . "visible")', 1, true))
    assert.is_falsy(save.save_request_sexp('view_id-1', position)
                      :find('delete-from', 1, true))
  end)

  it('turns each button into a choice', function ()
    assert.is_nil(save_confirmations.delete_from_of_choice(1))
    assert.are.equal('visible', save_confirmations.delete_from_of_choice(2))
    assert.are.equal('all', save_confirmations.delete_from_of_choice(3))
    assert.is_nil(save_confirmations.delete_from_of_choice(0))
  end)

  ---Save a view the fake server answers with a delete-from
  ---confirmation, answering it with BUTTON, after calling BEFORE_ANSWER
  ---when given; returns the save requests and the questions asked.
  local function resaves_after_choosing (button, before_answer)
    local requests = {}
    local asked = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        table.insert(requests, line)
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        if #requests == 1 then
          respond(helpers.framed(
            '((response-type delete-from-confirmation) (count 2)'
            .. ' (prompt "2 records in skgrepos the skgrepo restriction'
            .. ' keeps out name a graphnode this save deletes.'
            .. ' Nothing was saved."))'))
        else
          respond(helpers.framed(
            '((response-type save-result)'
            .. ' (content "* (skg node (gnid n) (skgRepos (nodeRepo public))) n")'
            .. ' (errors ()) (warnings ()))'))
        end
      end
    end)
    vim.api.nvim_list_uis = function () return { {} } end
    vim.fn.confirm = function (message, choices)
      table.insert(asked, { message, choices })
      if before_answer then before_answer() end
      return button end
    open_view('* (skg node (gnid n) (skgRepos (nodeRepo public))) n',
              'skg://delete-from', 'view_id-delete-from')
    save.request_save_buffer()
    vim.wait(3000, function ()
      return #requests >= 2 or (#asked > 0 and button == 1) end, 10)
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    assert.are.equal(0, state.lp_pending_count)
    return requests, asked
  end

  it('asks where to delete from, and re-saves with the choice', function ()
    local requests, asked = resaves_after_choosing(2)
    assert.are.equal(2, #requests)
    assert.is_falsy(requests[1]:find('(delete-from .', 1, true))
    assert.is_truthy(requests[2]:find('(delete-from . "visible")', 1, true))
    assert.is_truthy(asked[1][1]:find('Delete from:', 1, true))
    assert.are.equal('&cancel\n&visible records only\n&all owned records',
                     asked[1][2])
  end)

  it('re-saves with all owned records', function ()
    local requests = resaves_after_choosing(3)
    assert.is_truthy(requests[2]:find('(delete-from . "all")', 1, true))
  end)

  it('retries in the saved buffer, changing no window', function ()
    local elsewhere = vim.api.nvim_create_buf(true, true)
    local real_set_current_buf = vim.api.nvim_set_current_buf
    local requests = resaves_after_choosing(2, function ()
      real_set_current_buf(elsewhere) end)
    assert.are.equal(2, #requests)
    assert.are.equal(elsewhere, vim.api.nvim_get_current_buf())
    vim.api.nvim_buf_delete(elsewhere, { force = true })
  end)

  it('saves nothing on cancel', function ()
    local requests = resaves_after_choosing(1)
    assert.are.equal(1, #requests)
  end)

  ---Run the delete-from handler for a fresh view, answering BUTTON, with
  ---the attempt's approvals approved follows, follow skgrepo n -> public,
  ---hoist pid h and a strandeds review that resets nothing; return the
  ---arguments it re-saved with, or nil, and the questions asked.
  local function delete_from_resave_args (button)
    local save_buf = open_view(
      '* (skg node (gnid n) (skgRepos (nodeRepo public))) n',
      'skg://delete-from-handler', 'view_id-delete-from-handler')
    state.register_response_handler('save-result', function () end, true)
    state.register_response_handler('collateral-view', function () end, false)
    state.register_response_handler('strandeds-confirmation',
                                    function () end, false)
    local real_request_save_buffer = save.request_save_buffer
    local resave_args, asked = nil, {}
    save.request_save_buffer = function (...) resave_args = { ... } end
    vim.api.nvim_list_uis = function () return { {} } end
    vim.fn.confirm = function (message, choices)
      table.insert(asked, { message, choices })
      return button end
    local ok, err = pcall(save_confirmations.delete_from_confirmation_handler,
      save_buf, sexpr.read(
        '((response-type delete-from-confirmation) (count 2)'
        .. ' (prompt "2 records in skgrepos the skgrepo restriction keeps'
        .. ' out name a graphnode this save deletes. Nothing was saved."))'),
      true, { { 'n', 'public' } }, { 'h' }, {})
    save.request_save_buffer = real_request_save_buffer
    assert(ok, err)
    assert.is_nil(state.response_handler_map['save-result'])
    assert.is_nil(state.response_handler_map['strandeds-confirmation'])
    assert.are.equal(0, state.lp_pending_count)
    return resave_args, asked
  end

  -- Mirrors test-delete-from-confirmation-resaves-with-the-choice-and-approvals.
  it('ends the attempt, and re-saves with the choice and the attempt\'s'
     .. ' approvals', function ()
    local args, asked = delete_from_resave_args(2)
    assert.is_truthy(asked[1][1]:find('Delete from:', 1, true))
    assert.are.equal('&cancel\n&visible records only\n&all owned records',
                     asked[1][2])
    assert.are.same({ true, { { 'n', 'public' } }, { 'h' }, {}, 'visible' },
                    args)
    assert.are.equal('all', (delete_from_resave_args(3))[5])
  end)
end)

describe('skg.save pipeline', function ()
  local server

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  after_each(function ()
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('round-trips a save: atoms out, rerender in, point restored',
     function ()
    local seen_request = nil
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        seen_request = line
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type save-result)'
          .. ' (content "* (skg node (gnid root) focused) root'
          .. '\\nroot body'
          .. '\\n** (skg node (gnid child) folded) child")'
          .. ' (errors ()) (warnings ())'
          .. ' (point-lines-below-focused-headline 1)'
          .. ' (point-column 3)'
          .. ' (point-screen-lines-below-window-start 1))'))
      end
    end)
    local buf = open_view(
      '* (skg node (gnid root)) root\nroot body\nedited line',
      'skg://save-me', 'view_id-save')
    vim.api.nvim_win_set_cursor(0, { 2, 4 })
    save.request_save_buffer()
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil and seen_request ~= nil
             and vim.bo[buf].modifiable
    end, 10)
    -- The request went out with the atoms embedded.
    assert.is_truthy(seen_request:find('view_id-save', 1, true))
    -- The buffer holds the rerendered text, atoms stripped.
    local text = table.concat(
      vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
    assert.is_falsy(text:find('focused', 1, true))
    assert.is_falsy(text:find('folded', 1, true))
    assert.is_truthy(text:find('child', 1, true))
    -- The folded atom was acted on: the child is hidden.
    assert.is_true(folds.line_invisible_p(3))
    -- Point: one line below the focused headline, byte column 3.
    local cursor = vim.api.nvim_win_get_cursor(0)
    assert.are.same({ 2, 3 }, cursor)
    -- Unlocked, unmodified.
    assert.is_true(vim.bo[buf].modifiable)
    assert.is_false(vim.bo[buf].modified)
  end)

  -- Mirrors test-save-response-with-folded-children-preserves-root.
  it('keeps the root of a folded single-root view on a whole redraw',
     function ()
    local buf = open_view('* (skg node (gnid root)) root',
                          'skg://folded-root', 'view_id-folded-root')
    redraw_whole_view.replace_buffer_with_new_content(buf,
      '* (skg focused node (gnid root)) root\n'
      .. 'root body\n'
      .. '** (skg folded node (gnid c1)) c1\n'
      .. 'c1 body\n'
      .. '** (skg folded node (gnid c2)) c2\n'
      .. 'c2 body\n', nil)
    local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
    local text = table.concat(lines, '\n')
    assert.is_truthy(lines[1]:find('^%* .*%(gnid root%)'))
    assert.is_truthy(text:find('(gnid c1)', 1, true))
    assert.is_truthy(text:find('(gnid c2)', 1, true))
  end)

  -- Mirrors test-save-response-no-focused-preserves-root.
  it('keeps the root of a folded single-root view with no focus atom',
     function ()
    local buf = open_view('* (skg node (gnid root)) root',
                          'skg://folded-root-nofocus',
                          'view_id-folded-root-nofocus')
    redraw_whole_view.replace_buffer_with_new_content(buf,
      '* (skg node (gnid root)) root\n'
      .. 'root body\n'
      .. '** (skg folded node (gnid c1)) c1\n'
      .. 'c1 body\n'
      .. '** (skg folded node (gnid c2)) c2\n'
      .. 'c2 body\n', nil)
    local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
    local text = table.concat(lines, '\n')
    assert.is_truthy(lines[1]:find('^%* .*%(gnid root%)'))
    assert.is_truthy(text:find('(gnid c1)', 1, true))
    assert.is_truthy(text:find('(gnid c2)', 1, true))
  end)

  -- Mirrors test-save-response-leaves-point-on-focused-headline-when-body-line-vanishes.
  it('leaves the cursor on the focused headline when the saved body line'
     .. ' is gone', function ()
    local buf = open_view('* (skg node (gnid root)) root',
                          'skg://vanished-body', 'view_id-vanished-body')
    redraw_whole_view.replace_buffer_with_new_content(buf,
      '* (skg focused node (gnid root)) root\n'
      .. '** (skg node (gnid child)) child\n',
      { lines_below_focused_headline = 2, column = 0,
        screen_lines_below_window_start = 0 })
    assert.is_truthy(vim.api.nvim_get_current_line():find('^%* .*root$'))
    assert.are.equal(1, vim.api.nvim_win_get_cursor(0)[1])
  end)

  -- Mirrors test-save-response-clamps-column-to-end-of-shortened-line.
  it('clamps the column to the end of a line that got shorter', function ()
    local buf = open_view('* (skg node (gnid root)) root',
                          'skg://clamp-column', 'view_id-clamp-column')
    redraw_whole_view.replace_buffer_with_new_content(buf,
      '* (skg focused node (gnid root)) root\n'
      .. 'ab\n'
      .. '** (skg node (gnid child)) child\n',
      { lines_below_focused_headline = 1, column = 10,
        screen_lines_below_window_start = 0 })
    assert.are.equal('ab', vim.api.nvim_get_current_line())
    -- Normal mode cannot sit past the last character, so the line's
    -- end is its last character.
    assert.are.same({ 2, 1 }, vim.api.nvim_win_get_cursor(0))
  end)

  -- Mirrors test-save-response-clamps-line-to-last-line-of-entry.
  it('clamps the line to the last line of the focused entry', function ()
    local buf = open_view('* (skg node (gnid root)) root',
                          'skg://clamp-line', 'view_id-clamp-line')
    redraw_whole_view.replace_buffer_with_new_content(buf,
      '* (skg focused node (gnid root)) root\n'
      .. 'only body line\n'
      .. '** (skg node (gnid child)) child\n',
      { lines_below_focused_headline = 5, column = 0,
        screen_lines_below_window_start = 0 })
    assert.are.equal('only body line', vim.api.nvim_get_current_line())
  end)

  -- Mirrors test-save-response-failure-with-errors-and-warnings-shows_both.
  it('shows errors and warnings together, leaving the buffer, when a save'
     .. ' draws nothing', function ()
    local buf = open_view('* (skg node (gnid a)) a\nunsaved body',
                          'skg://errors-warnings', 'view_id-errors-warnings')
    save.handle_save_sexp(buf, sexpr.read(
      '((content nil) (errors ("fatal save error"))'
      .. ' (warnings ("audit warning")))'))
    assert.are.same({ '* (skg node (gnid a)) a', 'unsaved body' },
                    vim.api.nvim_buf_get_lines(buf, 0, -1, false))
    local found = vim.fn.bufnr('skg://SKG Save Errors and Warnings')
    assert.are_not.equal(-1, found)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(found, 0, -1, false), '\n')
    assert.is_truthy(text:find('* errors\n** fatal save error', 1, true))
    assert.is_truthy(text:find('* warnings\n** audit warning', 1, true))
    vim.api.nvim_buf_delete(found, { force = true })
  end)

  it('save atoms leave a clean buffer clean, so nothing asks to confirm',
     function ()
    local asked = 0
    local real_confirm = require('skg.picker').yes_or_no
    require('skg.picker').yes_or_no = function () asked = asked + 1 return false end
    local dirty = open_view('* (skg node (gnid a)) a', 'skg://a', 'view_id-a')
    vim.api.nvim_buf_set_lines(dirty, 1, 1, false, { 'edit' })
    local clean = open_view(
      '* (skg node (gnid b)) b\n** (skg node (gnid c)) c',
      'skg://b', 'view_id-b')
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    save.buffer_snapshot_with_save_metadata(clean)
    vim.wait(100, function () return false end)
    require('skg.picker').yes_or_no = real_confirm
    assert.are.equal(0, asked)
    assert.is_false(vim.bo[clean].modified)
  end)

  -- Mirrors test-save-snapshot-leaves-the-buffer-untouched
  -- (tests/elisp/test-skg-org-fold.el). The body of 12 has two lines,
  -- since vim cannot close a one-line fold.
  it('writes the save atoms into a copy, leaving the buffer, its undo'
     .. ' history, its folds and the cursor untouched', function ()
    local text = '* (skg node (gnid 1)) 1\n1 body\n** 11\n*** 111\n'
                 .. '** 12\n12 body\n12 more\n*** 121\n'
    local buf = open_view(text, 'skg://snapshot', 'view_id-snapshot')
    folds.close_fold_at(3)
    folds.hide_entry(5)
    vim.api.nvim_win_set_cursor(0, { 5, 2 })
    local changedtick = vim.b[buf].changedtick
    local undo_seq = vim.fn.undotree(buf).seq_last
    assert.are.equal(
      '* (skg node (gnid 1)) 1\n1 body\n** 11\n*** (skg folded) 111\n'
      .. '** (skg focused bodyFolded) 12\n12 body\n12 more\n*** 121\n',
      save.buffer_snapshot_with_save_metadata(buf))
    assert.are.equal(changedtick, vim.b[buf].changedtick)
    assert.are.equal(undo_seq, vim.fn.undotree(buf).seq_last)
    assert.are.equal(text, buffer.text(buf))
    assert.is_false(vim.bo[buf].modified)
    assert.are.same({ 5, 2 }, vim.api.nvim_win_get_cursor(0))
    assert.is_true(folds.line_invisible_p(4))
    assert.is_true(folds.headline_body_hidden_p(5))
  end)

  it('retains broad locks until save-relax-lock narrows them',
     function ()
    local respond_fn = nil
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        respond_fn = respond
        respond(helpers.framed(
          '((response-type save-lock)'
          .. ' (lock-views (view_id-collateral)))'))
      end
    end)
    local saved = open_view('* (skg node (gnid a)) a',
                            'skg://a', 'view_id-saved')
    local collateral = open_view('* (skg node (gnid b)) b',
                                 'skg://b', 'view_id-collateral')
    local bystander = open_view('* (skg node (gnid c)) c',
                                'skg://c', 'view_id-bystander')
    vim.api.nvim_set_current_buf(saved)
    save.request_save_buffer()
    -- Immediately after sending, everything is locked.
    assert.is_false(vim.bo[saved].modifiable)
    assert.is_false(vim.bo[collateral].modifiable)
    assert.is_false(vim.bo[bystander].modifiable)
    vim.wait(3000, function () return respond_fn ~= nil end, 10)
    vim.wait(50)
    -- save-lock only acknowledges the broad client lock.  In particular,
    -- views unknown to the server cannot be released from that message.
    assert.is_false(vim.bo[bystander].modifiable)
    assert.is_false(vim.bo[saved].modifiable)
    assert.is_false(vim.bo[collateral].modifiable)
    respond_fn(helpers.framed(
      '((response-type save-relax-lock)'
      .. ' (lock-views (view_id-collateral)))'))
    vim.wait(3000, function () return vim.bo[bystander].modifiable end, 10)
    assert.is_true(vim.bo[bystander].modifiable)
    -- Stream the collateral update, then the terminal result.
    respond_fn(helpers.framed(
      '((response-type collateral-view) (view-id view_id-collateral)'
      .. ' (content "* (skg node (gnid b)) b updated"))'))
    vim.wait(3000, function ()
      return vim.bo[collateral].modifiable end, 10)
    assert.is_true(vim.bo[collateral].modifiable)
    assert.are.equal('* (skg node (gnid b)) b updated',
      vim.api.nvim_buf_get_lines(collateral, 0, 1, false)[1])
    assert.is_false(vim.bo[saved].modifiable) -- still awaiting result
    respond_fn(helpers.framed(
      '((response-type save-result)'
      .. ' (content "* (skg node (gnid a)) a") (errors ())'
      .. ' (warnings ()))'))
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    assert.is_true(vim.bo[saved].modifiable)
  end)

  it('leaves a buffer with unsaved edits alone on a collateral-view',
     function ()
    local modified = open_view('* (skg node (gnid a)) a',
                               'skg://a', 'view_id-modified')
    local clean = open_view('* (skg node (gnid b)) b',
                            'skg://b', 'view_id-clean')
    vim.api.nvim_buf_set_lines(modified, 1, 1, false, { 'unsaved edit' })
    assert.is_true(vim.bo[modified].modified)
    save.collateral_view_handler(nil, sexpr.read(
      '((response-type collateral-view) (view-id view_id-modified)'
      .. ' (content "* (skg node (gnid a)) a updated"))'))
    save.collateral_view_handler(nil, sexpr.read(
      '((response-type collateral-view) (view-id view_id-clean)'
      .. ' (content "* (skg node (gnid b)) b updated"))'))
    assert.are.same({ '* (skg node (gnid a)) a', 'unsaved edit' },
      vim.api.nvim_buf_get_lines(modified, 0, -1, false))
    assert.are.equal('* (skg node (gnid a)) a',
                     vim.b[modified].skg_clean_baseline)
    assert.is_true(vim.bo[modified].modified)
    assert.are.equal('* (skg node (gnid b)) b updated',
      vim.api.nvim_buf_get_lines(clean, 0, 1, false)[1])
  end)

  it('keeps dirty conflict-check inputs locked through relaxation',
     function ()
    local respond_fn = nil
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        respond_fn = respond
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
      end
    end)
    local saved = open_view('* (skg node (gnid a)) a',
                            'skg://a', 'view_id-saved')
    local dirty = open_view('* (skg node (gnid b)) b\nlocal edit',
                            'skg://b', 'view_id-dirty')
    vim.bo[dirty].modified = true
    local clean = open_view('* (skg node (gnid c)) c',
                            'skg://c', 'view_id-clean')
    vim.api.nvim_set_current_buf(saved)
    save.request_save_buffer()
    vim.wait(3000, function () return respond_fn ~= nil end, 10)
    respond_fn(helpers.framed(
      '((response-type save-relax-lock) (lock-views (view_id-dirty)))'))
    vim.wait(3000, function () return vim.bo[clean].modifiable end, 10)
    assert.is_false(vim.bo[saved].modifiable)
    assert.is_false(vim.bo[dirty].modifiable)
    assert.is_true(vim.bo[clean].modifiable)
    respond_fn(helpers.framed(
      '((response-type save-result)'
      .. ' (content "* (skg node (gnid a)) a")'
      .. ' (errors ()) (warnings ()))'))
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    assert.is_true(vim.bo[dirty].modifiable)
  end)

  it('retains every lock after a malformed relaxation', function ()
    local saved = open_view('* (skg node (gnid a)) a',
                            'skg://a', 'view_id-saved')
    local other = open_view('* (skg node (gnid b)) b',
                            'skg://b', 'view_id-other')
    lock.lock_all_skg_buffers()
    save.save_relax_lock_handler(
      'view_id-saved', sexpr.read('((lock-views not-a-list))'))
    assert.is_false(vim.bo[saved].modifiable)
    assert.is_false(vim.bo[other].modifiable)
  end)

  it('shows the orphan warning, naming its headline, on save-result',
     function ()
    local orphan = 'Created an orphan graphnode, a node that no list'
      .. ' contains, from a headline whose parent reads no claims:\n'
      .. '*** typed under two\n- graphnode ID: n1\n'
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type save-result)'
          .. ' (content "* (skg node (gnid a)) a")'
          .. ' (errors ()) (warnings ("' .. orphan .. '")))'))
      end
    end)
    open_view('* (skg node (gnid a)) a', 'skg://orphan', 'view_id-orphan')
    save.request_save_buffer()
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    local found = nil
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf)
         == 'skg://SKG Save Warnings' then found = buf end
    end
    assert.is_truthy(found)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(found, 0, -1, false), '\n')
    assert.is_truthy(text:find(
      '** Created an orphan graphnode, a node that no list contains,'
      .. ' from a headline whose parent reads no claims:', 1, true))
    assert.is_truthy(text:find(
      '\n*** typed under two\n- graphnode ID: n1', 1, true))
    vim.api.nvim_buf_delete(found, { force = true })
  end)

  it('shows the warning channel on save-result', function ()
    -- Mirrors test-skg-save-response-folded-root's warning cases.
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type save-result)'
          .. ' (content "* (skg node (gnid a)) a")'
          .. ' (errors ()) (warnings ("careful there")))'))
      end
    end)
    open_view('* (skg node (gnid a)) a', 'skg://warn', 'view_id-warn')
    save.request_save_buffer()
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    local found = nil
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf)
         == 'skg://SKG Save Warnings' then found = buf end
    end
    assert.is_truthy(found)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(found, 0, -1, false), '\n')
    assert.is_truthy(text:find('careful there', 1, true))
    vim.api.nvim_buf_delete(found, { force = true })
  end)

  it('names the Neovim bindings where a save error names C-c s e and C-c s w',
     function ()
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type save-result) (content nil)'
          .. ' (errors ("request another instance editable (C-c s e)'
          .. ' and this one write-protected (C-c s w)"))'
          .. ' (warnings ()))'))
      end
    end)
    open_view('* (skg node (gnid a)) a', 'skg://binding', 'view_id-binding')
    save.request_save_buffer()
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
    local found = nil
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf)
         == 'skg://SKG Save Errors - Inconsistencies Found' then found = buf end
    end
    assert.is_truthy(found)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(found, 0, -1, false), '\n')
    assert.is_truthy(text:find(
      'request another instance editable (<localleader>se)'
      .. ' and this one write-protected (<localleader>sw)', 1, true))
    vim.api.nvim_buf_delete(found, { force = true })
  end)

  it('names the Neovim bindings of C-c s s, C-c g r and C-c s r',
     function ()
    local messages = require('skg.messages')
    assert.are.equal(
      'set the clone\'s repo (<localleader>ss); visit an editable view'
      .. ' (<localleader>gr); move it with :SkgRequestRelRepo'
      .. ' (<localleader>sr)',
      messages.with_neovim_bindings(
        'set the clone\'s repo (C-c s s); visit an editable view'
        .. ' (C-c g r); move it with skg-request-relRepo (C-c s r)'))
  end)

  it('names the Neovim binding of C-c l f, which the refusals of a'
     .. ' deletion in the mirrored-content folder name', function ()
    local messages = require('skg.messages')
    assert.are.equal(
      "To hide 'y', open the view of 'x' with its mirrored-content folder"
      .. " (<localleader>gr on it, then <localleader>lf; in skg-for-ai,"
      .. " 'forest mirroredContent') and delete 'y' there.",
      messages.with_neovim_bindings(
        "To hide 'y', open the view of 'x' with its mirrored-content folder"
        .. " (C-c g r on it, then C-c l f; in skg-for-ai,"
        .. " 'forest mirroredContent') and delete 'y' there."))
  end)

  it('names the Neovim binding of C-c v p, which a follower the view will'
     .. ' not show names', function ()
    local messages = require('skg.messages')
    assert.are.equal(
      'To see your follower, switch the view to your own perspective'
      .. ' (<localleader>vp).',
      messages.with_neovim_bindings(
        'To see your follower, switch the view to your own perspective'
        .. ' (C-c v p).'))
  end)

  it('names the follow buffer\'s keys and the Neovim twins of the Emacs'
     .. ' commands server messages name', function ()
    local messages = require('skg.messages')
    assert.are.equal(
      'APPROVE with <localleader>cc ... DECLINE with <localleader>ck',
      messages.with_neovim_bindings(
        'APPROVE with C-c C-c ... DECLINE with C-c C-k'))
    assert.are.equal(
      'restore it first (:SkgRestoreDeletedNode); a removed member'
      .. ' (:SkgRestoreRemovedMembership); run'
      .. ' :SkgInvestigateUnknownNode on it; use'
      .. ' :SkgRequestFlagSearchMatching',
      messages.with_neovim_bindings(
        'restore it first (skg-restore-deleted-node); a removed member'
        .. ' (skg-restore-removed-membership); run'
        .. ' skg-investigate-unknown-node on it; use'
        .. ' skg-request-flag-search-matching'))
  end)

  it('refuses a second save while one streams', function ()
    server = helpers.connect_to_fake_server(function () end)
    open_view('* (skg node (gnid a)) a', 'skg://guard', 'view_id-guard')
    save.request_save_buffer()
    -- ':w' needs no modifiable buffer, so the stream-in-progress guard
    -- refuses it, in Emacs's words.
    local real_notify = vim.notify
    local refused = {}
    vim.notify = function (text, level)
      table.insert(refused, { text, level }) end
    vim.cmd('write')
    vim.notify = real_notify
    assert.are.same({ { 'skg: save blocked -- save already in progress',
                        vim.log.levels.ERROR } }, refused)
  end)

  it('refuses to save a buffer with no view ID', function ()
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_set_current_buf(buf)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, { '* headline' })
    local ok, err = pcall(save.request_save_buffer)
    assert.is_false(ok)
    assert.are.equal(
      "Cannot save: skg_view_id is nil in buffer '"
        .. vim.api.nvim_buf_get_name(buf)
        .. "' (skg_content_view=off). Re-open the view.", err)
  end)
end)

describe('skg.save hides', function ()
  -- Mirrors tests/elisp/test-skg-save-hides.el.
  it('shows what a save hid, one line each, and nothing when it hid nothing', function ()
    local shown = {}
    local original_notify = vim.notify
    vim.notify = function (message) table.insert(shown, message) end
    local buf = vim.api.nvim_create_buf(true, false)
    local ok, err = pcall(function ()
      save.handle_save_sexp(buf, sexpr.read(
        '((content "* (skg node (gnid g)) g\n") (errors ()) (warnings ())'
        .. ' (hides ("Hides \'m\' from \'g\', as content of \'j\'."'
        .. ' "Hides nothing: \'y\' left \'g\', but it is no content of \'j\', nor a mirror of any.")))'))
      save.handle_save_sexp(buf, sexpr.read(
        '((content "* (skg node (gnid g)) g\n") (errors ()) (warnings ()))'))
    end)
    vim.notify = original_notify
    vim.api.nvim_buf_delete(buf, { force = true })
    assert(ok, err)
    assert.are.same({
      'Buffer updated with processed content from Rust',
      'Buffer updated with processed content from Rust\n'
        .. "Hides 'm' from 'g', as content of 'j'.\n"
        .. "Hides nothing: 'y' left 'g', but it is no content of 'j', nor a mirror of any.",
      'Buffer updated with processed content from Rust' },
      shown)
  end)

  it('shows the hides alone when nothing was shown before them', function ()
    -- Mirrors test-skg-save-hides-message-without-an-earlier-message.
    assert.are.equal("Hides 'm' from 'g'.",
                     save.save_hides_message({ "Hides 'm' from 'g'." }, nil))
    assert.are.equal("Hides 'm' from 'g'.",
                     save.save_hides_message({ "Hides 'm' from 'g'." }, ''))
  end)

  it('says a save that drew nothing reported warnings, as Emacs does',
     function ()
    local real_big = messages.big_nonfatal_message
    local said = nil
    messages.big_nonfatal_message = function (_name, text) said = text end
    local returned = save.show_save_errors_and_warnings({}, { 'w' }, false)
    messages.big_nonfatal_message = real_big
    assert.are.equal('Save reported warnings', said)
    assert.are.equal(said, returned)
  end)
end)

describe('skg.save baseline', function ()
  local server

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  after_each(function ()
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('keeps the text of each response that draws a view as its baseline',
     function ()
    local requests = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        table.insert(requests, line)
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        if #requests == 1 then
          respond(helpers.framed(
            '((response-type collateral-view) (view-id "view_id-other")'
            .. ' (content "* (skg node (gnid b)) b2"))'))
          respond(helpers.framed(
            '((response-type save-result)'
            .. ' (content "* (skg node (gnid a)) a2")'
            .. ' (errors ()) (warnings ()))'))
        else
          respond(helpers.framed(
            '((response-type save-result) (content nil)'
            .. ' (errors ("NOTHING WAS SAVED\\n\\n** Error 1\\nA node this'
            .. ' save would write changed after the buffer was rendered:"))'
            .. ' (warnings ()))'))
        end
      end
    end)
    local other = buffer.open_org_buffer_from_text(
      '* (skg node (gnid b)) b', 'skg://other', 'view_id-other')
    local buf = buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://baseline', 'view_id-baseline')
    assert.are.equal('* (skg node (gnid a)) a', vim.b[buf].skg_clean_baseline)
    folds.set_up_window()
    save.request_save_buffer()
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil and #requests == 1 end, 10)
    assert.are.equal('* (skg node (gnid a)) a2', vim.b[buf].skg_clean_baseline)
    assert.are.equal('* (skg node (gnid b)) b2', vim.b[other].skg_clean_baseline)
    do -- A refused save keeps the edit, the baseline, and shows why.
      vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                                 { '* (skg node (gnid a)) a edited' })
      save.request_save_buffer()
      vim.wait(3000, function ()
        return lock.stream_in_progress == nil and #requests == 2 end, 10)
      assert.are.equal('* (skg node (gnid a)) a edited',
        table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n'))
      assert.are.equal('* (skg node (gnid a)) a2', vim.b[buf].skg_clean_baseline)
      local found = nil
      for _, candidate in ipairs(vim.api.nvim_list_bufs()) do
        if vim.api.nvim_buf_get_name(candidate)
           == 'skg://SKG Save Errors - Inconsistencies Found' then
          found = candidate end
      end
      assert.is_truthy(found)
      assert.is_truthy(table.concat(
        vim.api.nvim_buf_get_lines(found, 0, -1, false), '\n')
        :find('changed after the buffer was rendered', 1, true))
      vim.api.nvim_buf_delete(found, { force = true }) end
  end)

  it('names a buffer of the diff view on its save, and no other view',
     function ()
    local requests = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        table.insert(requests, line)
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        respond(helpers.framed(
          '((response-type save-result) (content "* (skg node (gnid a)) a")'
          .. ' (errors ()) (warnings ()))'))
      end
    end)
    local real_notify = vim.notify
    vim.notify = function () end
    require('skg.diff_view').handle_diffView_response(
      sexpr.read('((response-type diff-view) (content "* (skg node (gnid a)) a")'
                 .. ' (errors ()) (warnings ()))'),
      'all changes', 'view_id-diff')
    vim.notify = real_notify
    folds.set_up_window()
    save.request_save_buffer()
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil and #requests == 1 end, 10)
    buffer.open_org_buffer_from_text(
      '* (skg node (gnid a)) a', 'skg://content-view', 'view_id-content')
    folds.set_up_window()
    save.request_save_buffer()
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil and #requests == 2 end, 10)
    assert.is_truthy(requests[1]:find('(view-id . "view_id-diff")', 1, true))
    assert.is_truthy(requests[1]:find('(diff-view-buffer . "all changes")', 1, true))
    assert.is_truthy(requests[2]:find('(view-id . "view_id-content")', 1, true))
    assert.is_falsy(requests[2]:find('diff-view-buffer', 1, true))
  end)
end)

describe('skg.save follow confirmation', function ()
  -- Mirrors tests/elisp/test-skg-follow-confirmation.el.
  local server
  local real_list_uis = vim.api.nvim_list_uis
  local real_confirm = require('skg.picker').yes_or_no
  local real_notify = vim.notify
  local picker = require('skg.picker')
  local real_completing_read = picker.completing_read_with_cycle
  local notified

  before_each(function ()
    helpers.install_fixture_herald_rules()
    helpers.wipe_skg_buffers()
    lock.end_stream()
    vim.cmd('silent! only')
    notified = {}
    vim.notify = function (text) table.insert(notified, text) end
  end)

  after_each(function ()
    vim.api.nvim_list_uis = real_list_uis
    require('skg.picker').yes_or_no = real_confirm
    vim.notify = real_notify
    picker.completing_read_with_cycle = real_completing_read
    if server then server.close() server = nil end
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
    vim.cmd('silent! only')
  end)

  local follow_confirmation_payload =
    '((response-type follow-confirmation)'
    .. ' (content "# Suggested repo for the clone below: my-repo'
    .. '\\n* (skg node (skgRepos (nodeRepo PICK-A-REPO))) clone-to-be'
    .. '\\n** (skg node (gnid foreign-1)) the original")'
    .. ' (to-minibuffer "Approve or decline the follower."))'

  ---The follow-confirmation buffer, or nil.
  local function confirmation_buffer ()
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_get_name(buf) == 'skg://SKG Follow Confirmation' then
        return buf end end
    return nil
  end

  ---Save a view whose first save the fake server answers with a follow
  ---confirmation, and each later one with SAVE_RESULT (default a
  ---clean result). Returns the source buffer, the save requests and
  ---the confirmation buffer, once a window shows it.
  local function save_and_get_confirmation (save_result)
    local requests = {}
    server = helpers.connect_to_fake_server(function (line, respond)
      if line:find('save buffer', 1, true) then
        table.insert(requests, line)
        -- The real server emits the early save-lock before it detects
        -- follows; the follow handler relies on that when it balances the
        -- pending count.
        respond(helpers.framed(
          '((response-type save-lock) (lock-views ()))'))
        if #requests == 1 then
          respond(helpers.framed(follow_confirmation_payload))
        else
          respond(helpers.framed(save_result or (
            '((response-type save-result)'
            .. ' (content "* (skg node (gnid foreign-1)) saved")'
            .. ' (errors ()) (warnings ()))')))
        end
      end
    end)
    local source = open_view(
      '* (skg node (gnid foreign-1)'
      .. ' (viewRequests follow)) the original edited',
      'skg://source', 'view_id-origin')
    save.request_save_buffer()
    vim.wait(3000, function ()
      local confirm = confirmation_buffer()
      return confirm ~= nil and #vim.fn.win_findbuf(confirm) > 0
             and lock.stream_in_progress == nil
    end, 10)
    return source, requests, confirmation_buffer()
  end

  ---Make the window showing BUF current, as the user going there does.
  local function go_to (buf)
    vim.api.nvim_set_current_win(vim.fn.win_findbuf(buf)[1])
  end

  it('walks the confirmation buffer for {id, repo} pairs',
     function ()
    -- Mirrors the two-level skgrepo walk (+ no leak across parents).
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, {
      '* (skg node (skgRepos (nodeRepo src-one))) clone one',
      '** (skg node (gnid orig-1)) original one',
      '* metadata-less parent',
      '** (skg node (gnid orphan)) must not inherit src-one',
      '* (skg node (skgRepos (nodeRepo src-two))) clone two',
      '** (skg node (gnid orig-2)) original two' })
    assert.are.same(
      { { 'orig-1', 'src-one' }, { 'orig-2', 'src-two' } },
      save_confirmations.follow_repos_from_confirmation_buffer(buf))
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('shows the confirmation beside the view, which stays current,'
     .. ' unlocked and navigable', function ()
    local source, _, confirm = save_and_get_confirmation()
    assert.are.equal(source, vim.api.nvim_get_current_buf())
    assert.are.equal(2, #vim.api.nvim_list_wins())
    assert.are.equal(1, #vim.fn.win_findbuf(confirm))
    assert.is_true(vim.bo[confirm].modifiable)
    assert.is_true(vim.bo[source].modifiable) -- everything unlocked
    assert.is_nil(vim.b[confirm].skg_view_id)
    assert.are.equal(0, state.lp_pending_count) -- balanced
  end)

  it("refuses ':w' there, naming the keys that approve and decline",
     function ()
    local _, requests, confirm = save_and_get_confirmation()
    go_to(confirm)
    local refused = {}
    vim.notify = function (text, level)
      table.insert(refused, { text, level }) end
    vim.cmd('write')
    assert.are.same({ { 'This is the follow-confirmation buffer; use'
                        .. ' <localleader>cc to approve or <localleader>ck'
                        .. ' to decline',
                        vim.log.levels.ERROR } }, refused)
    assert.are.equal(1, #requests)
  end)

  it('refuses approval while the placeholder repo remains',
     function ()
    local _, _, confirm = save_and_get_confirmation()
    go_to(confirm)
    local ok, err = pcall(save_confirmations.approve_follow)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('Pick a repo'))
    assert.is_true(vim.api.nvim_buf_is_valid(confirm))
  end)

  it('refuses approval when the source buffer is gone', function ()
    local source, _, confirm = save_and_get_confirmation()
    request_repo.change_repo_at_line(2, 'my-repo')
    vim.api.nvim_buf_delete(source, { force = true })
    local ok, err = pcall(save_confirmations.approve_follow, confirm)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):find('no longer open', 1, true))
  end)

  it('approves after a repo is chosen: closes the window made for the'
     .. ' confirmation, re-saves with the pairs, and says how the follower'
     .. ' went', function ()
    local source, requests, confirm = save_and_get_confirmation()
    go_to(confirm)
    request_repo.change_repo_at_line(2, 'my-repo')
    save_confirmations.approve_follow()
    assert.is_false(vim.api.nvim_buf_is_valid(confirm))
    assert.are.equal(1, #vim.api.nvim_list_wins())
    assert.are.equal(source, vim.api.nvim_get_current_buf())
    assert.are.equal('Follow approved; saving 1 node into skgrepo my-repo...',
                     notified[#notified])
    vim.wait(3000, function ()
      return #requests >= 2 and lock.stream_in_progress == nil end, 10)
    assert.are.equal(2, #requests)
    assert.is_truthy(requests[2]:find(
      '(approved-follows . "true")', 1, true))
    assert.is_truthy(requests[2]:find(
      '(follow-repos (("foreign-1" . "my-repo")))', 1, true))
    assert.are.equal('Followed 1 node into skgrepo my-repo.',
                     notified[#notified])
    assert.is_nil(vim.b[source].skg_pending_follow_result)
    assert.are.equal(1, #vim.api.nvim_list_wins())
  end)

  it("approves with '<localleader>cc', which the folder keys left free",
     function ()
    local _, requests, confirm = save_and_get_confirmation()
    go_to(confirm)
    request_repo.change_repo_at_line(2, 'my-repo')
    vim.api.nvim_feedkeys((vim.g.maplocalleader or '\\') .. 'cc', 'x', false)
    vim.wait(3000, function () return #requests >= 2 end, 10)
    assert.are.equal(2, #requests)
    assert.is_truthy(requests[2]:find(
      '(approved-follows . "true")', 1, true))
    vim.wait(3000, function ()
      return lock.stream_in_progress == nil end, 10)
  end)

  it('reports a failed follow save and one with warnings and hides,'
     .. ' naming every skgrepo once', function ()
    local source = vim.api.nvim_create_buf(true, true)
    local follows = { { 'A', 'owned' }, { 'B', 'owned2' }, { 'C', 'owned' } }
    vim.b[source].skg_pending_follow_result = follows
    save_confirmations.finish_pending_follow_result(source, sexpr.read(
      '((content nil) (errors ("bad")) (warnings ()))'))
    assert.are.equal('Following 3 nodes into skgrepos owned, owned2 failed;'
                     .. ' the errors are shown in their own buffer.',
                     notified[#notified])
    assert.is_nil(vim.b[source].skg_pending_follow_result)
    vim.b[source].skg_pending_follow_result = follows
    save_confirmations.finish_pending_follow_result(source, sexpr.read(
      '((content "saved") (errors ()) (warnings ("w")) (hides ("Hid X.")))'))
    assert.are.equal('Followed 3 nodes into skgrepos owned, owned2, with'
                     .. ' warnings (shown in their own buffer).\nHid X.',
                     notified[#notified])
    -- With nothing pending, a save result reports nothing.
    notified = {}
    save_confirmations.finish_pending_follow_result(source, sexpr.read(
      '((content "saved") (errors ()) (warnings ()))'))
    assert.are.same({}, notified)
    vim.api.nvim_buf_delete(source, { force = true })
  end)

  it('asks for each placeholder skgrepo, offering the suggested one, and'
     .. ' then whether to follow', function ()
    local offered, asked = {}, {}
    vim.api.nvim_list_uis = function () return { {} } end
    picker.completing_read_with_cycle = function (_prompt, _owned, opts)
      -- As in Emacs, the default is taken for an empty answer, the
      -- input starting empty.
      assert.is_nil(opts.initial_input)
      table.insert(offered, opts.default)
      return '' end -- the user accepts the default
    require('skg.picker').yes_or_no = function (question)
      table.insert(asked, question)
      return true end -- Yes
    local _, requests = save_and_get_confirmation()
    vim.wait(3000, function ()
      return #requests >= 2 and lock.stream_in_progress == nil end, 10)
    assert.are.same({ 'my-repo' }, offered)
    assert.are.same({ 'Follow the listed node(s)? ' }, asked)
    assert.is_truthy(requests[2]:find(
      '(follow-repos (("foreign-1" . "my-repo")))', 1, true))
  end)

  it('leaves the confirmation open when the skgrepo prompt is cancelled,'
     .. ' asking nothing more', function ()
    local asked = 0
    vim.api.nvim_list_uis = function () return { {} } end
    picker.completing_read_with_cycle = function () return nil end -- Esc
    require('skg.picker').yes_or_no = function () asked = asked + 1 return true end
    local source, requests, confirm = save_and_get_confirmation()
    vim.wait(100, function () return false end)
    assert.are.equal(0, asked)
    assert.are.equal(1, #requests)
    assert.is_true(vim.api.nvim_buf_is_valid(confirm))
    assert.is_truthy(vim.api.nvim_buf_get_lines(source, 0, 1, false)[1]
                       :find('(viewRequests follow)', 1, true))
  end)

  it('leaves the confirmation open, declining nothing, when the follower'
     .. ' question is cancelled', function ()
    vim.api.nvim_list_uis = function () return { {} } end
    picker.completing_read_with_cycle = function () return 'my-repo' end
    require('skg.picker').yes_or_no = function () return nil end -- Esc
    local source, requests, confirm = save_and_get_confirmation()
    vim.wait(100, function () return false end)
    assert.are.equal(1, #requests)
    assert.is_true(vim.api.nvim_buf_is_valid(confirm))
    assert.is_truthy(vim.api.nvim_buf_get_lines(source, 0, 1, false)[1]
                       :find('(viewRequests follow)', 1, true))
    assert.is_falsy(vim.tbl_contains(notified, 'Follow declined; nothing was'
      .. ' saved. This buffer is left open for reference.'))
  end)

  it('asks again, on approval, for a skgrepo still at the placeholder',
     function ()
    local _, requests, confirm = save_and_get_confirmation()
    vim.api.nvim_list_uis = function () return { {} } end
    picker.completing_read_with_cycle = function () return 'my-repo' end
    save_confirmations.approve_follow(confirm)
    vim.wait(3000, function ()
      return #requests >= 2 and lock.stream_in_progress == nil end, 10)
    assert.is_truthy(requests[2]:find(
      '(follow-repos (("foreign-1" . "my-repo")))', 1, true))
  end)

  it('declining strips the follow atom from the source buffer', function ()
    local source, _, confirm = save_and_get_confirmation()
    save_confirmations.decline_follow(confirm)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(source, 0, -1, false), '\n')
    assert.is_falsy(text:find('follow', 1, true))
    -- The confirmation buffer stays open for reference, beside the view.
    assert.are.equal(1, #vim.fn.win_findbuf(confirm))
    assert.are.equal(source, vim.api.nvim_get_current_buf())
  end)

  -- Mirrors test-hoist-confirmation-balances-save-and-retries-exact-pids.
  it('approving a hoist ends the attempt, and re-saves with its exact pids'
     .. ' and the follower approval', function ()
    local source = open_view('* (skg node (gnid N)) N',
                             'skg://hoist-origin', 'view_id-hoist-origin')
    state.register_response_handler('save-result', function () end, true)
    state.register_response_handler('collateral-view', function () end, false)
    state.register_response_handler('save-relax-lock', function () end, false)
    state.register_response_handler('follow-confirmation', function () end, false)
    state.register_response_handler('telescope-hoist-confirmation',
                                    function () end, false)
    vim.api.nvim_list_uis = function () return { {} } end
    require('skg.picker').yes_or_no = function () return true end -- Yes
    local real_request_save_buffer = save.request_save_buffer
    local called = nil
    save.request_save_buffer = function (...) called = { ... } end
    local ok, err = pcall(
      save_confirmations.telescope_hoist_confirmation_handler,
      source, sexpr.read(
        '((response-type telescope-hoist-confirmation)'
        .. ' (telescopes (((pid "A") (home "public"))'
        .. ' ((pid "B") (home "private"))))'
        .. ' (prompt "Hoist?"))'),
      true, { { 'N', 'owned' } }, nil, nil)
    save.request_save_buffer = real_request_save_buffer
    assert(ok, err)
    assert.are.same({ true, { { 'N', 'owned' } }, { 'A', 'B' } }, called)
    assert.is_nil(called[4])
    assert.is_nil(called[5])
    assert.are.equal(0, state.lp_pending_count)
    assert.is_nil(state.response_handler_map['save-result'])
  end)

  -- Mirrors test-show-follow-confirmation-builds-editable-navigable-buffer.
  it('records the source on the confirmation, whose \'<localleader>ck\''
     .. ' declines', function ()
    local source = open_view(
      '* (skg node (gnid N) (viewRequests follow)) N edited',
      'skg://follow-origin', 'view_id-follow-origin')
    local confirm = save_confirmations.show_follow_confirmation(
      '# FOLLOW CONFIRMATION\n'
      .. '* (skg node (skgRepos (nodeRepo owned))) N-edited\n'
      .. '** (skg node (gnid N) (skgRepos (nodeRepo foreign)) noClaim'
      .. ' writeProtected (view (rels "aO"))) N-original\n', source)
    assert.are.equal(source, vim.b[confirm].skg_follow_source)
    assert.is_true(vim.bo[confirm].modifiable)
    assert.is_nil(vim.b[confirm].skg_view_id)
    assert.is_truthy(table.concat(
      vim.api.nvim_buf_get_lines(confirm, 0, -1, false), '\n')
      :find('(gnid N)', 1, true))
    go_to(confirm)
    vim.api.nvim_feedkeys((vim.g.maplocalleader or '\\') .. 'ck', 'x', false)
    assert.are.equal('Follow declined; nothing was saved. This buffer is left'
                     .. ' open for reference.', notified[#notified])
    assert.is_falsy(vim.api.nvim_buf_get_lines(source, 0, 1, false)[1]
                      :find('follow', 1, true))
    assert.is_true(vim.api.nvim_buf_is_valid(confirm))
  end)

  -- Mirrors test-follow-choose-placeholder-repos-prompts-with-suggestion.
  it('writes the suggested skgrepo over the placeholder, keeping'
     .. ' (view repoBoundary)', function ()
    local config = require('skg.config')
    local real_owned_repos = config.owned_repos
    config.owned_repos = function () return { 'owned', 'owned2' } end
    local offered = {}
    picker.completing_read_with_cycle = function (_prompt, _owned, opts)
      table.insert(offered, opts.default)
      return '' end -- the user accepts the default
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, {
      '* Follow confirmation -- what this buffer is',
      'Some explanation.',
      '# Suggested repo for the clone below: owned2',
      '* (skg node (skgRepos (nodeRepo PICK-A-REPO)) (view repoBoundary))'
        .. ' N-edited',
      '** (skg node (gnid N) (skgRepos (nodeRepo foreign)) noClaim'
        .. ' writeProtected) N-original' })
    local ok, result = pcall(save_confirmations.follow_choose_placeholder_repos,
                             buf)
    config.owned_repos = real_owned_repos
    assert(ok, result)
    local text = table.concat(
      vim.api.nvim_buf_get_lines(buf, 0, -1, false), '\n')
    vim.api.nvim_buf_delete(buf, { force = true })
    assert.is_true(result)
    assert.are.same({ 'owned2' }, offered)
    assert.is_truthy(text:find(
      '(skgRepos (nodeRepo owned2)) (view repoBoundary)', 1, true))
    assert.is_falsy(text:find('PICK-A-REPO', 1, true))
  end)

  -- Mirrors test-follow-choose-placeholder-repos-skips-specified-clones.
  it('asks nothing for a clone whose skgrepo is already chosen', function ()
    picker.completing_read_with_cycle = function ()
      error('must not prompt for a specified repo') end
    local lines = {
      '* (skg node (skgRepos (nodeRepo owned2)) (view repoBoundary))'
        .. ' N-edited',
      '** (skg node (gnid N) (skgRepos (nodeRepo foreign)) noClaim'
        .. ' writeProtected) N-original' }
    local buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    local ok, result = pcall(save_confirmations.follow_choose_placeholder_repos,
                             buf)
    local after = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
    vim.api.nvim_buf_delete(buf, { force = true })
    assert(ok, result)
    assert.is_true(result)
    assert.are.same(lines, after)
  end)
end)

describe('skg.save envelope', function ()
  local client = require('skg.client')
  local payload = require('skg.payload')
  local real_send_string = client.send_string

  after_each(function ()
    client.send_string = real_send_string
    helpers.reset_client_state()
    helpers.wipe_skg_buffers()
    lock.end_stream()
  end)

  it('carries the baseline between the saved buffer and the other views',
     function ()
    assert.are.equal(
      '((saved-buffer "* edited \\"λ\\"\n")'
      .. ' (baseline "* drawn \\"λ\\"\n") (other-views ()))',
      save.serialize_save_envelope(
        '* edited "λ"\n', '* drawn "λ"\n', {}))
  end)

  it('sends, as the baseline, the text the server last drew', function ()
    local sent = {}
    client.send_string = function (text) table.insert(sent, text) end
    local buf = open_view('* (skg node (gnid a)) a\n', 'skg://envelope',
                          'view_id-envelope')
    vim.api.nvim_buf_set_lines(buf, 1, 1, false, { 'a body line' })
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    save.send_save_buffer(buf, 'view_id-envelope')
    local envelope = sexpr.read(sent[#sent])
    assert.are.equal('* (skg node (gnid a)) a\n',
                     payload.field_text(envelope, 'baseline'))
    assert.is_truthy(payload.field_text(envelope, 'saved-buffer')
                       :find('a body line', 1, true))
  end)

  it('saves from above the first headline as from the first headline',
     function ()
    local sent = {}
    client.send_string = function (text) table.insert(sent, text) end
    local buf = open_view('a preamble line\n* (skg node (gnid a)) a\nbody',
                          'skg://preamble', 'view_id-preamble')
    vim.api.nvim_win_set_cursor(0, { 1, 4 })
    save.send_save_buffer(buf, 'view_id-preamble')
    assert.are.same({ 2, 0 }, vim.api.nvim_win_get_cursor(0))
    assert.are.equal(
      'a preamble line\n* (skg focused node (gnid a)) a\nbody',
      payload.field_text(sexpr.read(sent[#sent]), 'saved-buffer'))
    assert.is_truthy(sent[1]:find(
      '(point-lines-below-focused-headline . "0") (point-column . "0")',
      1, true))
  end)

  it('counts the point column in characters, as Emacs does, both ways',
     function ()
    local sent = {}
    client.send_string = function (text) table.insert(sent, text) end
    local buf = open_view('* (skg node (gnid a)) a\nλλ body',
                          'skg://columns', 'view_id-columns')
    vim.api.nvim_win_set_cursor(0, { 2, 4 }) -- the space after 'λλ'
    save.send_save_buffer(buf, 'view_id-columns')
    assert.is_truthy(sent[1]:find('(point-column . "2")', 1, true))
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    require('skg.redraw_whole_view').restore_point_below_focused_headline(1, 2)
    assert.are.same({ 2, 4 }, vim.api.nvim_win_get_cursor(0))
  end)

  it('refuses a view without a baseline before sending anything',
     function ()
    local buf = open_view('* (skg node (gnid a)) a\n', 'skg://no-baseline',
                          'view_id-no-baseline')
    vim.b[buf].skg_clean_baseline = nil
    assert.has_error(function () save.saved_buffer_baseline(buf) end)
  end)
end)
