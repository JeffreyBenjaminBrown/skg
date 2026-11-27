-- PURPOSE: Keep the cursor's headline across a save: the 'focused'
-- atom marks it in the text sent, and the cursor goes back to it in
-- the text that comes back. skg.save writes the atom into a copy of
-- the text it sends, on the headline 'owning_headline_line' finds;
-- skg.redraw_delta strips it from the text that comes back, and
-- skg.redraw_whole_view's 'fold_and_focus_by_atom_headlines' moves the
-- cursor to the headline that held it. Many commands that act on the
-- headline at point (skg.views, skg.modify_graph, ...) find it with
-- 'owning_headline_line'. Restoring the cursor's line and column below
-- that headline is skg.redraw_whole_view's; the fold atoms are
-- skg.folds's. The Emacs client does this in elisp/skg-request-save.el.

local metadata = require('skg.metadata')

local M = {}

---The headline owning the cursor position: the cursor line if it is a
---headline, else the nearest headline above. The stand-in for
---org-back-to-heading.
---@return integer|nil
function M.owning_headline_line ()
  for line = metadata.current_line_number(), 1, -1 do
    if metadata.at_headline_p(line) then return line end
  end
  return nil
end

return M
