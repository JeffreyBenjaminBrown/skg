-- Mirrors tests/elisp/test-skg-detach-attach.el: under a parent that
-- reads claims, skg.detach_attach.detach (<localleader>st) writes 'noClaim'
-- on the headline at point and skg.detach_attach.attach (<localleader>sa)
-- removes it. Both refuse under a parent that reads no claims,
-- say so when there is nothing to do, and never save.

local helpers = dofile(
  debug.getinfo(1, 'S').source:sub(2):match('^(.*)/') .. '/helpers.lua')
local detach_attach = require('skg.detach_attach')
local keymaps = require('skg.keymaps')
local metadata = require('skg.metadata')

local buffer_with = helpers.buffer_with
local buffer_text = helpers.buffer_text

local editable_parent = '* (skg node (gnid p) (skgRepos (nodeRepo r))) p'

describe('skg.detach_attach detach and attach', function ()
  local real_notify
  local notified

  before_each(function ()
    notified = {}
    real_notify = vim.notify
    vim.notify = function (message) table.insert(notified, message) end
  end)

  after_each(function ()
    vim.notify = real_notify
    pcall(vim.api.nvim_buf_delete,
          vim.api.nvim_get_current_buf(), { force = true })
  end)

  it('detach writes noClaim', function ()
    buffer_with(editable_parent
      .. '\n** (skg node (gnid c) (skgRepos (nodeRepo r))) c', 2)
    detach_attach.detach()
    assert.are.equal('** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) c',
                     metadata.line_text(2))
    assert.is_truthy(notified[1]:match('^Detached'))
  end)

  it('attach removes noClaim', function ()
    buffer_with(editable_parent
      .. '\n** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) c', 2)
    detach_attach.attach()
    assert.are.equal('** (skg node (gnid c) (skgRepos (nodeRepo r))) c',
                     metadata.line_text(2))
    assert.is_truthy(notified[1]:match('^Attached'))
  end)

  it('attach says what the save does: keeps a pending detachment,'
     .. ' puts an unwarranted child', function ()
    buffer_with(editable_parent
      .. '\n** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) c', 2)
    detach_attach.attach()
    vim.api.nvim_buf_delete(vim.api.nvim_get_current_buf(), { force = true })
    buffer_with(editable_parent
      .. '\n** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim'
      .. ' (view noWarrant)) c', 2)
    detach_attach.attach()
    assert.are.same({
      "Attached: the detachment is cancelled; the next save keeps this"
        .. " headline in its parent's list.",
      "Attached: the next save puts this headline in its parent's list." },
      notified)
  end)

  it('detach gives a headline without metadata the node atom', function ()
    buffer_with(editable_parent .. '\n** a typed child', 2)
    detach_attach.detach()
    assert.are.equal('** (skg node noClaim) a typed child',
                     metadata.line_text(2))
  end)

  it('detaches under an editable folder', function ()
    buffer_with(editable_parent
      .. '\n** (skg followsFolder)'
      .. '\n*** (skg node (gnid s) (skgRepos (nodeRepo r))) s', 3)
    detach_attach.detach()
    assert.are.equal(
      '*** (skg node (gnid s) (skgRepos (nodeRepo r)) noClaim) s',
      metadata.line_text(3))
  end)

  it('both refuse where no claim is read, changing nothing', function ()
    for _, case in ipairs({
        { '* (skg node (gnid p) (skgRepos (nodeRepo r)) writeProtected) p'
          .. '\n** (skg node (gnid c) (skgRepos (nodeRepo r))) c', 2 },
        { editable_parent .. '\n** (skg hiderFolder)'
          .. '\n*** (skg node (gnid s) (skgRepos (nodeRepo r)) noClaim) s', 3 },
        { editable_parent, 1 } }) do
      for _, command in ipairs({ detach_attach.detach, detach_attach.attach }) do
        buffer_with(case[1], case[2])
        local ok, err = pcall(command)
        assert.is_false(ok)
        assert.is_truthy(tostring(err):match('reads no claims'))
        assert.are.equal(case[1], buffer_text())
        vim.api.nvim_buf_delete(0, { force = true })
      end
    end
    buffer_with('* placeholder', 1)
  end)

  it('both say so on a no-op, changing nothing', function ()
    for _, case in ipairs({
        { '** (skg node (gnid c) (skgRepos (nodeRepo r))) c',
          detach_attach.attach, 'nothing to attach' },
        { '** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) c',
          detach_attach.detach, 'nothing to detach' } }) do
      local text = editable_parent .. '\n' .. case[1]
      buffer_with(text, 2)
      notified = {}
      case[2]()
      assert.is_truthy(notified[1]:match(case[3]))
      assert.are.equal(text, buffer_text())
      vim.api.nvim_buf_delete(0, { force = true })
    end
    buffer_with('* placeholder', 1)
  end)

  it('refuses a kind that claims nothing', function ()
    buffer_with(editable_parent .. '\n** (skg aliasFolder)', 2)
    local ok, err = pcall(detach_attach.detach)
    assert.is_false(ok)
    assert.is_truthy(tostring(err):match('claims no membership'))
  end)

  it('says each message word for word', function ()
    for _, verb_and_command in ipairs({
        { 'detach', detach_attach.detach },
        { 'attach', detach_attach.attach } }) do
      local verb, command = verb_and_command[1], verb_and_command[2]
      for _, case in ipairs({
          { editable_parent .. '\na line of body', 2,
            'Not on a headline' },
          { editable_parent .. '\n** (skg aliasFolder)', 2,
            'Cannot ' .. verb .. ': a headline of this kind (folder)'
            .. ' claims no membership' },
          { '* (skg node (gnid p) (skgRepos (nodeRepo r)) writeProtected) p'
            .. '\n** (skg node (gnid c) (skgRepos (nodeRepo r))) c', 2,
            'Cannot ' .. verb .. ': the parent reads no claims (it is'
            .. ' write-protected, or no editable node), so no child claims'
            .. ' membership of it' } }) do
        buffer_with(case[1], case[2])
        local ok, err = pcall(command)
        assert.is_false(ok)
        assert.are.equal(case[3], err)
        vim.api.nvim_buf_delete(0, { force = true })
      end
    end
    for _, case in ipairs({
        { '** (skg node (gnid c) (skgRepos (nodeRepo r))) c',
          detach_attach.attach,
          'This headline claims membership already; nothing to attach.' },
        { '** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) c',
          detach_attach.detach,
          'This headline claims nothing already; nothing to detach.' },
        { '** (skg node (gnid c) (skgRepos (nodeRepo r))) c',
          detach_attach.detach,
          "Detached: the next save takes this headline out of its parent's list." } }) do
      buffer_with(editable_parent .. '\n' .. case[1], 2)
      notified = {}
      case[2]()
      assert.are.same({ case[3] }, notified)
      vim.api.nvim_buf_delete(0, { force = true })
    end
    buffer_with('* placeholder', 1)
  end)

  it('is bound to <localleader>st and <localleader>sa', function ()
    local bound = {}
    for _, binding in ipairs(keymaps.content_view_bindings) do
      bound[binding[1]] = binding[2] end
    assert.are.equal('Detach', bound.st)
    assert.are.equal('Attach', bound.sa)
    assert.are.equal('skg.detach_attach', keymaps.commands.Detach.module)
    assert.are.equal('detach', keymaps.commands.Detach.fn)
    assert.are.equal('attach', keymaps.commands.Attach.fn)
  end)

  it('in a followed-and-followers folder, holds a member claiming nothing for a pending'
     .. ' detachment only where the viewparent still follows it', function ()
    -- Mirrors test-skg-pending-detachment-in-a-followed-and-followers-folder: a detached
    -- followee E or mutual M names ancestor generation 2 on the 'in' side
    -- of 'follows'; a follower F the viewparent does not follower does not.
    local sexpr = require('skg.sexpr.parse')
    local parent = sexpr.read('(skg followsFolder)')
    local grandparent = sexpr.read('(skg node (gnid n) (skgRepos (nodeRepo r)))')
    local function pending (text)
      return detach_attach.pending_detachment_p(sexpr.read(text), parent, grandparent)
    end
    assert.is_true(pending('(skg node (gnid e) noClaim writeProtected'
      .. ' (view (rels (follows (in 1 (ancestors 2)))) (birth (follows in 2))))'))
    assert.is_true(pending('(skg node (gnid m) noClaim writeProtected'
      .. ' (view (rels (follows (in 1 (ancestors 2)) (out 1 (ancestors 2))))'
      .. ' (birth (follows out 2))))'))
    assert.is_false(pending('(skg node (gnid f) noClaim writeProtected'
      .. ' (view (rels (follows (out 1 (ancestors 2)))) (birth (follows out 2))))'))
  end)
end)
