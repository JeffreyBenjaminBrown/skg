-- PURPOSE: 'view_new_empty' (':SkgViewNewEmpty', '<localleader>ve'):
-- open a blank skg content view, "skg://skg-empty" (or
-- "skg://skg-empty<N>" when that name is taken), for creating new nodes; saving it creates
-- them. Setting up the buffer, and naming it, is skg.buffer's
-- ('open_org_buffer_from_text'). The Lua port of
-- elisp/skg-view-new-empty.el.

local buffer = require('skg.buffer')

local M = {}

---Open a blank skg content view for creating new nodes. Its baseline
---is the empty text it opens with.
function M.view_new_empty ()
  buffer.open_org_buffer_from_text('', 'skg://skg-empty', nil)
end

return M
