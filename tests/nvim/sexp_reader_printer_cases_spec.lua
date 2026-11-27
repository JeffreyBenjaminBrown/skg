-- Mirrors tests/elisp/test-skg-sexp-reader-printer-cases.el: each case
-- of 'tests/shared/sexp-reader-printer-cases.txt' read and printed
-- again as Emacs's 'read' and 'prin1-to-string' do it.

local sexpr = require('skg.sexpr.parse')

---The cases of the shared file, as { text, printed } pairs.
---@return table[]
local function shared_cases ()
  local cases, text = {}, nil
  for line in io.lines(_G.skg_test_repo_root()
                       .. '/tests/shared/sexp-reader-printer-cases.txt') do
    if line:sub(1, 2) == '< ' then text = line:sub(3)
    elseif line:sub(1, 2) == '> ' then
      table.insert(cases, { text, line:sub(3) }) end
  end
  return cases
end

describe('the reader and printer', function ()
  it('pass the shared cases', function ()
    local cases = shared_cases()
    assert.is_true(#cases > 10)
    for _, case in ipairs(cases) do
      assert.are.same(case, { case[1], sexpr.to_string(sexpr.read(case[1])) })
    end
  end)

  it("read a string's control escapes as Emacs does", function ()
    assert.are.equal('\a\b\t\n\v\f\r\27 \127',
                     sexpr.read('"\\a\\b\\t\\n\\v\\f\\r\\e\\s\\d"'))
    assert.are.equal('\1\2\127', sexpr.read('"\\^a\\C-b\\^?"'))
    assert.are.equal('ab', sexpr.read('"a\\\nb"'))
  end)

  it('skip a comment', function ()
    assert.are.equal('(a b)', sexpr.to_string(sexpr.read('(a ;comment\n b)')))
  end)

  it('keep an escaped name a symbol, apart at its spaces only when unescaped',
     function ()
    assert.are.same({ sexpr.symbol('relRepo'), sexpr.symbol('my repo') },
                    sexpr.read('(relRepo my\\ repo)'))
    assert.are.equal(sexpr.symbol('1'), sexpr.read('\\1'))
  end)

  it('find the end of metadata holding an escaped parenthesis', function ()
    assert.are.equal(#'(skg (relRepo a\\)b))',
                     sexpr.find_sexp_end('(skg (relRepo a\\)b)) title'))
  end)
end)
