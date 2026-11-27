-- The prompts of skg.picker, each Emacs's twin: 'read_string'
-- ('read-string'), 'yes_or_no' ('yes-or-no-p'), 'y_or_n'
-- ('y-or-n-p') and 'completing_read_with_cycle' ('completing-read'),
-- Esc playing C-g. The input is faked: 'vim.fn.input' answers from a
-- list, Esc being the 'cancelreturn' it was given.

local picker = require('skg.picker')

local ESC = {} -- an answer in the list: the user pressed Esc

---Call F with 'vim.fn.input' answering from ANSWERS in order; return
---F's result and the input calls' arguments.
local function with_inputs (answers, f)
  local real_input = vim.fn.input
  local asked = {}
  vim.fn.input = function (opts)
    table.insert(asked, opts)
    local answer = table.remove(answers, 1)
    assert(answer ~= nil, 'asked once too often: ' .. vim.inspect(opts))
    if answer == ESC then return opts.cancelreturn end
    return answer
  end
  local ok, result = pcall(f)
  vim.fn.input = real_input
  assert(ok, result)
  return result, asked
end

---Call F with 'vim.fn.getcharstr' answering from KEYS in order.
local function with_keys (keys, f)
  local real = vim.fn.getcharstr
  local count = 0
  vim.fn.getcharstr = function ()
    count = count + 1
    return assert(table.remove(keys, 1), 'asked once too often')
  end
  local ok, result = pcall(f)
  vim.fn.getcharstr = real
  assert(ok, result)
  return result, count
end

---Call F with the config file holding TEXT; return F's result.
local function with_config (text, f)
  local config = require('skg.config')
  local file = vim.fn.tempname() .. '.toml'
  vim.fn.writefile(vim.split(text, '\n'), file)
  local real_path = config.config_file_path
  config.config_file_path = file
  local ok, result = pcall(f)
  config.config_file_path = real_path
  os.remove(file)
  assert(ok, result)
  return result
end

local config_public_and_private = table.concat({
  '[[repos]]', 'name = "public"', 'path = "owned/public"', '',
  '[[repos]]', 'name = "private"', 'path = "owned/private"' }, '\n')

describe('skg.picker', function ()

  describe('read_string', function ()
    it('returns the answer, the default for an empty one, nil on Esc',
       function ()
      assert.are.equal('x', with_inputs({ 'x' }, function ()
        return picker.read_string('P: ', 'd') end))
      assert.are.equal('d', with_inputs({ '' }, function ()
        return picker.read_string('P: ', 'd') end))
      assert.are.equal('', with_inputs({ '' }, function ()
        return picker.read_string('P: ') end))
      assert.is_nil(with_inputs({ ESC }, function ()
        return picker.read_string('P: ', 'd') end))
    end)
  end)

  describe('yes_or_no', function ()
    it('asks until the answer is yes or no, in any case', function ()
      local answer, asked = with_inputs({ 'y', 'YES' }, function ()
        return picker.yes_or_no('Go? ') end)
      assert.is_true(answer)
      assert.are.equal('Go? (yes or no) ', asked[1].prompt)
      assert.are.equal('Please answer yes or no.  Go? (yes or no) ',
                       asked[2].prompt)
      assert.is_false(with_inputs({ 'no' }, function ()
        return picker.yes_or_no('Go? ') end))
    end)

    it('is nil on Esc, which Emacs\'s C-g plays', function ()
      assert.is_nil(with_inputs({ 'maybe', ESC }, function ()
        return picker.yes_or_no('Go? ') end))
    end)
  end)

  describe('y_or_n', function ()
    it('takes one key: y, Y or space for yes, n, N or backspace for no',
       function ()
      for _, key in ipairs({ 'y', 'Y', ' ' }) do
        assert.is_true(with_keys({ key }, function ()
          return picker.y_or_n('Go?') end)) end
      for _, key in ipairs({ 'n', 'N', vim.keycode('<BS>') }) do
        assert.is_false(with_keys({ key }, function ()
          return picker.y_or_n('Go?') end)) end
    end)

    it('asks again after any other key, and is nil on Esc', function ()
      local answer, count = with_keys({ 'x', '\r', 'n' }, function ()
        return picker.y_or_n('Go? ') end)
      assert.is_false(answer)
      assert.are.equal(3, count)
      assert.is_nil(with_keys({ '\27' }, function ()
        return picker.y_or_n('Go? ') end))
    end)
  end)

  describe('completing_read_with_cycle', function ()
    local choices = { 'public', 'private' }

    it('starts empty and takes the default for an empty answer',
       function ()
      local answer, asked = with_inputs({ '' }, function ()
        return picker.completing_read_with_cycle('Repo: ', choices,
          { default = 'private', require_match = true }) end)
      assert.are.equal('private', answer)
      assert.are.equal('', asked[1].default)
    end)

    it('fills the input with the initial input', function ()
      local answer, asked = with_inputs({ 'public' }, function ()
        return picker.completing_read_with_cycle('Repo: ', choices,
          { initial_input = 'private' }) end)
      assert.are.equal('public', answer)
      assert.are.equal('private', asked[1].default)
    end)

    it('says "[No match]" and asks again, keeping the answer, when a'
       .. ' match is required', function ()
      local answer, asked = with_inputs({ 'nope', 'public' }, function ()
        return picker.completing_read_with_cycle('Repo: ', choices,
          { require_match = true }) end)
      assert.are.equal('public', answer)
      assert.are.equal('Repo: [No match] ', asked[2].prompt)
      assert.are.equal('nope', asked[2].default)
    end)

    it('completes an answer that begins one choice, and takes an empty'
       .. ' one, when a match is required', function ()
      assert.are.equal('public', with_inputs({ 'pu' }, function ()
        return picker.completing_read_with_cycle('Repo: ', choices,
          { require_match = true }) end))
      assert.are.equal('', with_inputs({ '' }, function ()
        return picker.completing_read_with_cycle('Repo: ', choices,
          { require_match = true }) end))
    end)

    it('is nil on Esc, even after a wrong answer', function ()
      assert.is_nil(with_inputs({ 'p', ESC }, function ()
        return picker.completing_read_with_cycle('Repo: ', choices,
          { require_match = true, default = 'public' }) end))
    end)

    it('cycles the owned skgrepos with S-Right and S-Left, wrapping around',
       function ()
      -- Mirrors test-repo-cycling-wraps-around.
      local shown = {}
      local real_get, real_set = vim.fn.getcmdline, vim.fn.setcmdline
      local real_input = vim.fn.input
      local cmdline = ''
      vim.fn.getcmdline = function () return cmdline end
      vim.fn.setcmdline = function (text) cmdline = text return 0 end
      vim.fn.input = function ()
        for _, key in ipairs({ '<S-Right>', '<S-Right>', '<S-Left>' }) do
          vim.fn.maparg(key, 'c', false, true).callback()
          table.insert(shown, cmdline)
        end
        return cmdline
      end
      local ok, answer = pcall(with_config, config_public_and_private,
                               function ()
        assert.are.same({ 'public', 'private' },
                        require('skg.config').owned_repos())
        return picker.prompt_for_owned_repo()
      end)
      vim.fn.getcmdline, vim.fn.setcmdline = real_get, real_set
      vim.fn.input = real_input
      assert(ok, answer)
      assert.are.same({ 'private', 'public', 'private' }, shown)
      assert.are.equal('private', answer)
      assert.are.same({}, vim.fn.maparg('<S-Right>', 'c', false, true))
    end)
  end)

  describe('prompt_for_repo_change', function ()
    it('starts with the current skgrepo in the input, offering every'
       .. ' skgrepo', function ()
      -- Mirrors test-repo-change-prompt-starts-with-current-repo.
      local answer, asked
      with_config(config_public_and_private, function ()
        answer, asked = with_inputs({ 'private' }, function ()
          return picker.prompt_for_repo_change('public') end)
      end)
      assert.are.same({ 'public', 'private' },
                      picker.current_completion_collection)
      assert.are.equal('private', answer)
      assert.are.equal('Repo (S-left/right cycle; press <C-x>? for a list'
                       .. ' of repos): ', asked[1].prompt)
      assert.is_nil(asked[1].prompt:find('current public', 1, true))
      assert.are.equal('public', asked[1].default)
    end)
  end)
end)
