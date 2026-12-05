-- Mirrors tests/elisp/test-skg-define.el: the terms read from the real
-- docs, how typed text matches them, and visiting one.

local define = require('skg.define')

---The candidate shown as DISPLAY, from the real docs, or nil.
---@param candidates table[]
---@param display string
local function candidate (candidates, display)
  for _, term in ipairs(candidates) do
    if define.display(term) == display then return term end
  end
  return nil
end

---The text of the line TERM points to, from its file.
local function line_of (term)
  return define.file_lines(term.file)[term.line]
end

describe('skg.define', function ()
  local real_notify, real_read
  local shown

  before_each(function ()
    real_notify = vim.notify
    real_read = require('skg.picker').completing_read_with_cycle
    shown = {}
    vim.notify = function (message) table.insert(shown, message) end
  end)

  after_each(function ()
    vim.notify = real_notify
    require('skg.picker').completing_read_with_cycle = real_read
    vim.cmd('silent! %bwipeout!')
  end)

  it('reads the terms from the real docs', function ()
    local candidates = define.candidates()
    local stale = candidate(candidates, 'stale (glossary.org)')
    assert.is_not_nil(stale)
    assert.are.equal('*** baseline, stale, edited, unedited',
                     line_of(stale))
    local bold = candidate(candidates, 'clean baseline (glossary.org)')
    assert.is_not_nil(bold)
    assert.is_truthy(line_of(bold):find('*clean baseline*', 1, true))
    assert.are.equal('*', line_of(bold):sub(bold.column + 1,
                                            bold.column + 1))
    local key = candidate(candidates, '<localleader>fi (COMMANDS-nvim.org)')
    local command = candidate(candidates,
                              ':SkgSearchInteractive (COMMANDS-nvim.org)')
    assert.is_not_nil(key)
    assert.is_not_nil(command)
    assert.are.equal(key.line, command.line)
    -- Emacs's terms too, as Emacs's define offers them.
    local emacs_key = candidate(candidates, 'C-c f i (COMMANDS.org)')
    assert.is_not_nil(emacs_key)
    assert.is_truthy(line_of(emacs_key):find('skg-search-interactive', 1, true))
    assert.is_not_nil(candidate(candidates,
                                'skg-search-interactive (COMMANDS.org)'))
    -- A section title is not a candidate: only keys and commands are.
    assert.is_nil(candidate(candidates, 'text search (COMMANDS-nvim.org)'))
  end)

  it('matches a shown candidate, then an equal name, then a part',
     function ()
    local function make (name, file)
      return { name = name, file = file, line = 1, column = 0 } end
    local stale = make('stale', 'docs/glossary.org')
    local stale_graphnode = make('edited stale graphnode',
                                 'docs/glossary.org')
    local search = make('<localleader>fi', 'docs/COMMANDS-nvim.org')
    local candidates = { stale, stale_graphnode, search }
    assert.are.same({ stale },
                    define.matches('stale (glossary.org)', candidates))
    assert.are.same({ stale }, define.matches('STALE', candidates))
    assert.are.same({ stale, stale_graphnode },
                    define.matches('Stal', candidates))
    assert.are.same({ search }, define.matches('LEADER>f', candidates))
    assert.are.same({}, define.matches('nothing like it', candidates))
  end)

  it('visits the defining line, offers several again, says none',
     function ()
    define.define('stale')
    assert.is_truthy(vim.api.nvim_buf_get_name(0)
                       :find('/docs/glossary.org$'))
    assert.are.equal('*** baseline, stale, edited, unedited',
                     vim.api.nvim_get_current_line())
    local offered = nil
    require('skg.picker').completing_read_with_cycle =
      function (_prompt, collection)
        offered = collection
        return ':SkgGotoByIdAndCloseThis (COMMANDS-nvim.org)' end
    define.define('andCLOSEthis')
    assert.is_true(vim.tbl_contains(
      offered, ':SkgGotoByIdAndCloseThis (COMMANDS-nvim.org)'))
    assert.is_true(vim.tbl_contains(
      offered, ':SkgGotoMostFocusedAndCloseThis (COMMANDS-nvim.org)'))
    for _, display in ipairs(offered) do
      assert.is_truthy(display:lower():find('andclosethis', 1, true)) end
    assert.is_truthy(vim.api.nvim_get_current_line()
                       :find(':SkgGotoByIdAndCloseThis', 1, true))
    define.define('no such term at all')
    assert.are.equal(
      'No term in the glossary or COMMANDS.org matches no such term at all',
      shown[#shown])
  end)

  it('finds the line by its text in an open, edited doc', function ()
    define.define('stale')
    local buf = vim.api.nvim_get_current_buf()
    vim.api.nvim_buf_set_lines(buf, 0, 0, false,
                               { '* an added headline', 'added text' })
    vim.cmd('enew')
    define.define('stale')
    assert.are.equal(buf, vim.api.nvim_get_current_buf())
    assert.are.equal('*** baseline, stale, edited, unedited',
                     vim.api.nvim_get_current_line())
    vim.bo[buf].modified = false
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  -- Mirrors test-skg-define-reads-the-docs-once.
  it('asked for a term, reads the docs once, for the prompt and the match'
     .. ' both', function ()
    local reads, visited = 0, nil
    local real_candidates, real_visit = define.candidates, define.visit
    define.candidates = function ()
      reads = reads + 1
      return real_candidates() end
    define.visit = function (term) visited = term end
    require('skg.picker').completing_read_with_cycle =
      function () return 'stale (glossary.org)' end
    local ok, err = pcall(define.define)
    define.candidates, define.visit = real_candidates, real_visit
    assert(ok, err)
    assert.are.equal(1, reads)
    assert.are.equal('stale (glossary.org)', define.display(visited))
  end)

  ---Fold the current window's buffer by its Org headlines, every fold
  ---closed, as Org's overview shows it.
  local function fold_by_headlines ()
    vim.wo.foldmethod = 'expr'
    vim.wo.foldexpr = "getline(v:lnum) =~ '^\\*\\+ '"
      .. " ? '>' . matchend(getline(v:lnum), '^\\*\\+') : '='"
    vim.wo.foldenable = true
    vim.wo.foldlevel = 0
    vim.cmd('normal! zM')
  end

  -- Mirrors test-skg-define-visits-the-defining-line.
  it('leaves the defining line in no closed fold', function ()
    vim.cmd.edit(vim.fn.fnameescape(require('skg.text_search').repo_root()
                                    .. '/' .. define.glossary_file))
    fold_by_headlines()
    local stale = candidate(define.candidates(), 'stale (glossary.org)')
    assert.is_true(vim.fn.foldclosed(stale.line) ~= -1)
    define.define('stale')
    assert.are.equal('*** baseline, stale, edited, unedited',
                     vim.api.nvim_get_current_line())
    assert.are.equal(-1, vim.fn.foldclosed('.'))
  end)

  -- Mirrors test-skg-define-in-an-open-edited-narrowed-doc.
  it('in an open, edited doc, opens only the folds around the term',
     function ()
    vim.cmd.edit(vim.fn.fnameescape(require('skg.text_search').repo_root()
                                    .. '/' .. define.glossary_file))
    local buf = vim.api.nvim_get_current_buf()
    vim.api.nvim_buf_set_lines(buf, 0, 0, false,
                               { '* an added headline', 'added text' })
    fold_by_headlines()
    vim.cmd('enew')
    define.define('stale')
    assert.are.equal(buf, vim.api.nvim_get_current_buf())
    assert.are.equal('*** baseline, stale, edited, unedited',
                     vim.api.nvim_get_current_line())
    assert.are.equal(-1, vim.fn.foldclosed('.'))
    assert.are.equal(1, vim.fn.foldclosed(2)) -- that fold stays closed
    vim.bo[buf].modified = false
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('offers several matches again until the choice is one of them',
     function ()
    local real_input = vim.fn.input
    local prompts = {}
    vim.fn.input = function (opts)
      table.insert(prompts, opts.prompt)
      return #prompts == 1 and 'not one of them'
        or ':SkgGotoMostFocusedAndCloseThis (COMMANDS-nvim.org)' end
    local ok, err = pcall(define.define, 'andCLOSEthis')
    vim.fn.input = real_input
    assert(ok, err)
    assert.are.same({ 'Define: ', 'Define: [No match] ' }, prompts)
    assert.is_truthy(vim.api.nvim_get_current_line()
                       :find(':SkgGotoMostFocusedAndCloseThis', 1, true))
  end)

  it("is bound to '<localleader>fd' in every buffer, and in views,"
     .. ' reports and .skg files, so that zippy reaches it there, as in'
     .. ' Emacs', function ()
    local keymaps = require('skg.keymaps')
    for _, bindings in ipairs({ keymaps.content_view_bindings,
                                keymaps.report_bindings,
                                keymaps.file_bindings,
                                keymaps.global_bindings }) do
      local by_lhs = {}
      for _, binding in ipairs(bindings) do
        by_lhs[binding[1]] = binding[2] end
      assert.are.equal('Define', by_lhs['fd'])
    end
    assert.are.equal('define', keymaps.commands.Define.fn)
  end)
end)
