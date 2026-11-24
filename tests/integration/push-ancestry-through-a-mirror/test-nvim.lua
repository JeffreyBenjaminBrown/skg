-- Integration test: the drawing 'skg-push-ancestry' reads where a
-- mirror stands in place of its original. Neovim has no push of an
-- ancestry; this checks, for the Emacs test in this directory, that
-- the view of R shows N2 in N's place under P, born of its fork of N
-- ('(birth (forks out))'), with C under it. See run-test.sh.

local T = dofile('../test-nvim-lib.lua')
T.arm_timeout(60)

print('=== SKG Push-Ancestry-Through-A-Mirror Integration Test ===')

require('skg.single_root_content_view')
  .request_single_root_content_view_from_id('R')
local buf = T.wait_for(function ()
  return T.first_buffer_where(function (candidate)
    return vim.b[candidate].skg_view_id
           and T.buffer_text(candidate):find('(gnid C)', 1, true)
  end)
end, 10)
T.check(buf, 'the view of R opened, showing C')
local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
local function index_of (needle)
  for index, line in ipairs(lines) do
    if line:find(needle, 1, true) then return index end
  end
  return nil
end
local p, n2, c = index_of('(gnid P)'), index_of('(gnid N2)'), index_of('(gnid C)')
T.check(p and n2 and c and p < n2 and n2 < c
        and lines[p]:match('^%*%* ') and lines[n2]:match('^%*%*%* ')
        and lines[c]:match('^%*%*%*%* '),
        'N2 stands under P, and C under N2:\n' .. T.buffer_text(buf))
T.check(lines[n2]:find('(inPlaceOf N)', 1, true)
        and lines[n2]:find('(birth (forks out))', 1, true),
        'N2 stands in N\'s place, born of its fork of N:\n' .. lines[n2])
T.pass('the view draws N2 in N\'s place')
