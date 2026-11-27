local buffer = require('skg.buffer')
local recovery = require('skg.recovery')

describe('skg.recovery', function ()
  local paths = {}

  before_each(function ()
    require('skg.herald_rules').install_rules(
      require('skg.sexpr.parse').read('(skg node (gnid))'))
  end)

  after_each(function ()
    for _, buf in ipairs(vim.api.nvim_list_bufs()) do
      if vim.api.nvim_buf_is_valid(buf)
         and (buffer.buffer_p(buf)
              or vim.api.nvim_buf_get_name(buf):find('skg-recovery-test', 1, true)) then
        vim.bo[buf].modified = false
        pcall(vim.api.nvim_buf_delete, buf, { force = true })
      end
    end
    for _, path in ipairs(paths) do pcall(vim.fn.delete, path) end
    paths = {}
  end)

  it('round-trips exact snapshots and includes a readable diff', function ()
    local baseline = '* old\n#+end_src\n\tλ\n'
    local current = '* new\n#+begin_src json\n\t雪'
    local buf = buffer.open_org_buffer_from_text(
      baseline, 'skg://recovery-repo', 'recovery-view_id')
    vim.api.nvim_buf_set_lines(buf, 0, -1, false,
                               vim.split(current, '\n'))
    local document = recovery.document(buf)
    local encoded = {}
    for json in document:gmatch('#%+begin_src json\n([^\n]+)\n#%+end_src') do
      table.insert(encoded, vim.json.decode(json)) end
    assert.are.same({ baseline, current }, encoded)
    assert.is_truthy(document:find('%-%* old'))
    -- headed as Emacs's 'diff -u --label' heads it
    assert.is_truthy(document:find(
      '#+begin_src diff\n--- clean baseline\n+++ current text\n@@ ', 1, true))
    assert.is_true(vim.bo[buf].modified)
  end)

  it('asks from the current folder and names the file it resolved',
     function ()
    -- As Emacs's 'read-file-name' starts from 'default-directory', and
    -- its message names the 'file-truename'.
    local folder = vim.fn.tempname() .. '-skg-recovery-test-real'
    local link = vim.fn.tempname() .. '-skg-recovery-test-link'
    vim.fn.mkdir(folder)
    vim.uv.fs_symlink(folder, link)
    table.insert(paths, folder .. '/archive.org')
    table.insert(paths, link)
    table.insert(paths, folder)
    local skgrepo = buffer.open_org_buffer_from_text(
      '* baseline\n', 'skg://recovery-prompt', 'prompt-view_id')
    vim.api.nvim_buf_set_lines(skgrepo, 1, 1, false, { 'unsaved' })
    local real_input, real_notify = vim.fn.input, vim.notify
    local offered, said
    vim.fn.input = function (_, default)
      offered = default
      return link .. '/archive.org' end
    vim.notify = function (message) said = message end
    local ok, err = pcall(recovery.show_unsaved_changes, nil, false)
    vim.fn.input, vim.notify = real_input, real_notify
    assert(ok, err)
    assert.are.equal(vim.fn.fnamemodify(vim.fn.getcwd(), ':~') .. '/', offered)
    assert.are.equal('Created detached unsaved-changes recovery document: '
                     .. vim.uv.fs_realpath(folder) .. '/archive.org', said)
  end)

  it('writes an ordinary file without cleaning the repo', function ()
    local path = vim.fn.tempname() .. '-skg-recovery-test.org'
    table.insert(paths, path)
    local skgrepo = buffer.open_org_buffer_from_text(
      '* baseline\n', 'skg://recovery-live', 'live-view_id')
    vim.api.nvim_buf_set_lines(skgrepo, 1, 1, false, { 'unsaved' })
    recovery.show_unsaved_changes(path, true)
    local archive = vim.api.nvim_get_current_buf()
    assert.are.equal(path, vim.api.nvim_buf_get_name(archive))
    assert.is_nil(vim.b[archive].skg_view_id)
    assert.is_true(vim.bo[skgrepo].modified)
    assert.are.equal('live-view_id', vim.b[skgrepo].skg_view_id)
    vim.api.nvim_buf_delete(skgrepo, { force = true })
    assert.is_true(vim.api.nvim_buf_is_valid(archive))
  end)

  it('cancellation, refused overwrite and write error preserve edits',
     function ()
    local skgrepo = buffer.open_org_buffer_from_text(
      '* baseline\n', 'skg://recovery-errors', 'error-view_id')
    vim.api.nvim_buf_set_lines(skgrepo, 1, 1, false, { 'unsaved' })
    assert.is_nil(recovery.show_unsaved_changes('', false))

    local existing = vim.fn.tempname() .. '-skg-recovery-test.org'
    table.insert(paths, existing)
    vim.fn.writefile({ 'do not replace' }, existing)
    local original_confirm = require('skg.picker').yes_or_no
    require('skg.picker').yes_or_no = function () return false end
    local overwrite_ok = pcall(
      recovery.show_unsaved_changes, existing, false)
    require('skg.picker').yes_or_no = original_confirm
    assert.is_false(overwrite_ok)
    assert.are.same({ 'do not replace' }, vim.fn.readfile(existing))

    local directory = vim.fn.tempname() .. '-skg-recovery-test-dir'
    vim.fn.mkdir(directory)
    table.insert(paths, directory)
    local write_ok = pcall(recovery.show_unsaved_changes, directory, true)
    assert.is_false(write_ok)
    assert.is_true(vim.bo[skgrepo].modified)
    assert.are.equal('error-view_id', vim.b[skgrepo].skg_view_id)
  end)
end)
