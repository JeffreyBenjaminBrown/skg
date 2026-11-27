-- Integration test: literal search of titles with Tantivy operator
-- chars, and the default search (<localleader>ff) of punctuated text,
-- which finds the literal hit first; nvim client. The Lua mirror of
-- test-emacs.el in this directory.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(20)

local search = require('skg.text_search')
local buffer = require('skg.buffer')

---Run QUERY and verify the search buffer contains (gnid EXPECTED_ID).
---@param query string
---@param expected_gnid string
local function test_one_escape_query (query, expected_gnid)
  print(string.format('=== Searching literal: %s ===', query))
  search.request_text_search(query,
    { regex = false, body = false, operators = false })
  local search_buf = T.wait_for_buffer(buffer.search_buffer_name(query))
  T.check(search_buf ~= nil,
    string.format('search buffer created for query %q', query))
  T.check(T.wait_for_response(),
          string.format('search enrichment settled for query %q', query))
  local content = T.buffer_text(search_buf)
  local needle = string.format('(gnid %s)', expected_gnid)
  if content:find(needle, 1, true) then
    print(string.format('PASS: found %s for query %q', needle, query))
  else
    T.fail(string.format(
      'expected %s not found for query %q. Content: %s',
      needle, query, content))
  end
end

---Run the default search of QUERY and verify the first hit of its
---search buffer is (gnid EXPECTED_GNID).
---@param query string
---@param expected_gnid string
local function test_one_default_query (query, expected_gnid)
  print(string.format('=== Searching by default: %s ===', query))
  search.search(query)
  local search_buf = T.wait_for_buffer(buffer.search_buffer_name(query))
  T.check(search_buf ~= nil,
    string.format('search buffer created for the default search of %q', query))
  T.check(T.wait_for_response(),
          string.format('default search settled for query %q', query))
  local content = T.buffer_text(search_buf)
  local first = content:match('^%* [^\n]*') or ''
  if first:find(string.format('(gnid %s)', expected_gnid), 1, true) then
    print(string.format('PASS: %s first for the default search of %q',
                        expected_gnid, query))
  else
    T.fail(string.format(
      '%s not first for the default search of %q. Content: %s',
      expected_gnid, query, content))
  end
end

print('=== SKG Search Escape-Chars Integration Test ===')
test_one_escape_query('C++ tips',     'c_plus')
test_one_escape_query('[draft] plan', 'brackets')
test_one_escape_query('cat:dog',      'colons')
test_one_default_query('C++',          'c_plus')
test_one_default_query('[draft]',      'brackets')
test_one_default_query('cat:',         'colons')

T.pass('PASS: all escape-char searches succeeded')
