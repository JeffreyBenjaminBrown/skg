-- Mirrors tests/elisp/test-skg-metadata-editor-cases.el: the cases
-- both read are in tests/shared/metadata-editor-cases.txt.

local fields = require('skg.sexpr.metadata_fields')
local sexpr_edit = require('skg.sexpr_edit')
local metadata = require('skg.metadata')
local sexpr = require('skg.sexpr.parse')

---Each case of the file, which the Emacs tests read too: a table from
---each field's key to its value, a string; a block's lines are joined
---by newlines. The key 'name' holds the case's name.
---@return table[]
local function shared_cases ()
  local path = _G.skg_test_repo_root()
    .. '/tests/shared/metadata-editor-cases.txt'
  local cases, current, block_key = {}, nil, nil
  for line in io.lines(path) do
    if line:sub(1, 5) == '==== ' then
      current = { name = line:sub(6) }
      table.insert(cases, current)
      block_key = nil
    elseif line:sub(1, 5) == '---- ' then
      local key, value = line:match('^%-%-%-%- ([^:]+):(.*)$')
      if value == '' then
        block_key = key
        current[key] = ''
      else
        block_key = nil
        current[key] = value:sub(2) end
    elseif block_key and line ~= '' then
      current[block_key] = current[block_key] == '' and line
        or current[block_key] .. '\n' .. line
    end
  end
  return cases
end

---SHOWN, the editor's text, with the value under the field SET names
---replaced by the value it names: SET is 'FIELD VALUE'. Mirrors
---test-skg-metadata-editor--with-field-set.
---@param shown string
---@param set string
---@return string
local function with_field_set (shown, set)
  local field, value = set:match('^(%S+) (%S+)$')
  local lines = vim.split(shown, '\n', { plain = true })
  for i, line in ipairs(lines) do
    local stars = line:match('^(%*+) ' .. field .. '$')
    if stars then
      lines[i + 1] = stars .. '* ' .. value
      break end
  end
  return table.concat(lines, '\n')
end

describe('the metadata editor', function ()
  it('passes the cases shared with Emacs', function ()
    local cases = shared_cases()
    assert.is_true(#cases > 10)
    for _, case in ipairs(cases) do
      if case.metadata then
        local sexp = sexpr.read(case.metadata)
        local shown = sexpr_edit.org_text_to_show(sexp, case.title)
        assert.are.same({ case.name, case['fill-in'] },
                        { case.name, shown })
        assert.are.same(
          { case.name, case.strip },
          { case.name, sexpr_edit.metadata_text_to_save(
              shown, fields.kind_of_sexp(sexp)) })
        if case.set then
          assert.are.same(
            { case.name, case['with it set'] },
            { case.name, sexpr_edit.metadata_text_to_save(
                with_field_set(shown, case.set), fields.kind_of_sexp(sexp)) })
        end
        for _, writer in ipairs({
            { 'edit request', 'with the edit request',
              metadata.metadata_with_edit_request },
            { 'processed request', 'with the processed request',
              metadata.metadata_with_processed_request } }) do
          local request = case[writer[1]]
          if request then
            assert.are.same(
              { case.name, case[writer[2]] },
              { case.name, sexpr.to_string(
                  writer[3](sexpr.read(case.metadata),
                            sexpr.read(request))) })
          end
        end
      end
    end
  end)
end)
