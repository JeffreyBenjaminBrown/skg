-- time-gestures.lua: the Neovim twin of 'time-gestures.el' (see
-- 'README.org' beside this file). Run headless:
--   nvim --headless -l time-gestures.lua
-- Environment: SKGDV_NVIM, the nvim/ folder of the client to time;
-- SKGDV_DATA, the data root, its server running; SKGDV_OUT, a file
-- this appends its results to. The columns are those of the elisp
-- harness; "after" includes the herald refreshes the edits scheduled.

local nvim_dir = assert(os.getenv('SKGDV_NVIM'), 'set SKGDV_NVIM')
local data = assert(os.getenv('SKGDV_DATA'), 'set SKGDV_DATA')
local out = os.getenv('SKGDV_OUT')
vim.opt.runtimepath:prepend(nvim_dir)
vim.o.swapfile = false
vim.notify = function () end

local function say (line)
  print(line)
  if out then
    local f = assert(io.open(out, 'a')); f:write(line .. '\n'); f:close() end
end

local state = require('skg.state')
local save = require('skg.save')
local processed = require('skg.processed')

local function idle ()
  return state.lp_pending_count == 0 and state.lp_bytes_left == nil
         and #state.lp_buffer == 0
end

local function wait (predicate, secs)
  vim.wait((secs or 600) * 1000, predicate, 1)
end

---Run every callback scheduled so far.
local function flush ()
  local done = false
  vim.schedule(function () done = true end)
  wait(function () return done end)
end

local saves, t_sent, after = 0, nil, 0
do
  local send = save.send_save_buffer
  save.send_save_buffer = function (...)
    local results = { send(...) }
    saves = saves + 1; t_sent = vim.uv.hrtime()
    return unpack(results)
  end
  local handle = save.save_result_handler
  save.save_result_handler = function (...)
    local t0 = vim.uv.hrtime()
    handle(...)
    after = after + (vim.uv.hrtime() - t0)
  end
end

local function ms (ns) return math.floor(ns / 1e6 + 0.5) end

---This process's CPU time so far, in ns.
local function cpu_ns ()
  local usage = vim.uv.getrusage()
  return (usage.utime.sec + usage.stime.sec) * 1e9
         + (usage.utime.usec + usage.stime.usec) * 1e3
end

local function step (label, body)
  saves, t_sent, after = 0, nil, 0
  collectgarbage()
  local t0, cpu0 = vim.uv.hrtime(), cpu_ns()
  local original_input = vim.fn.input
  vim.fn.input = function () return 'yes' end
  body()
  vim.fn.input = original_input
  wait(idle)
  local t_answered = vim.uv.hrtime()
  flush()
  local t_end = vim.uv.hrtime()
  local sent = t_sent or t0
  local client_after = after + (t_end - t_answered)
  say(string.format('| %s | %d | %d | %d | %d | 0 | %d | %d | %d | - |', label,
    ms(t_end - t0), ms(sent - t0), ms(t_end - sent - client_after),
    ms(client_after), saves, vim.api.nvim_buf_line_count(0),
    ms(cpu_ns() - cpu0)))
end

local function find_buffer (pattern)
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_valid(buf)
       and vim.api.nvim_buf_get_name(buf):find(pattern) then return buf end
  end
end

local function level (line)
  local stars = line:match('^(%*+) ')
  return stars and #stars or nil
end

---Headlines in the subtree at 1-based line ROW, itself included.
local function subtree_headlines (lines, row)
  local top, n = level(lines[row]), 1
  for i = row + 1, #lines do
    local l = level(lines[i])
    if l then
      if l <= top then break end
      n = n + 1 end
  end
  return n
end

local function row_of_subtree_size (target)
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  local best, gap = nil, nil
  for i, line in ipairs(lines) do
    if level(line) and line:find('(skg ', 1, true) and line:find('(diff ', 1, true)
       and not line:find('(node added)', 1, true) then
      local g = math.abs(target - subtree_headlines(lines, i))
      if not best or g < gap then best, gap = i, g end end
  end
  return best, subtree_headlines(lines, best)
end

local function largest_tree_row ()
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  local best, n = nil, 0
  for i, line in ipairs(lines) do
    if level(line) == 1 then
      local m = subtree_headlines(lines, i)
      if m > n then best, n = i, m end end
  end
  return best, n
end

require('skg.init').init(data .. '/skgconfig.toml')
local manifest = vim.json.decode(table.concat(
  vim.fn.readfile(data .. '/manifest.json'), '\n'))

say('| step | total ms | before | server | after | redisplay | saves | lines | client CPU | server busy |')
step('open the diff view', function ()
  require('skg.diff_view').diffView_open()
  wait(function () return find_buffer('diff%-view: all changes') ~= nil end)
  wait(idle)
end)
local all = find_buffer('diff%-view: all changes')
vim.api.nvim_set_current_buf(all)
say(string.format('all-changes buffer: %d lines', vim.api.nvim_buf_line_count(all)))

for _, target in ipairs({ 10, 100, 500 }) do
  local row, n = row_of_subtree_size(target)
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  step(string.format('mbP, %d headlines', n), processed.mark_both_processed_contentward)
end
do
  local row, n = row_of_subtree_size(500)
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  step(string.format('mbU, %d headlines', n), processed.mark_both_unprocessed_contentward)
end
do
  local row, n = largest_tree_row()
  local mark = vim.api.nvim_buf_set_extmark(all, vim.api.nvim_create_namespace('skgdv'),
                                            row - 1, 0, {})
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  step(string.format('mbP at the top of the largest tree, %d headlines', n),
       processed.mark_both_processed_contentward)
  local pos = vim.api.nvim_buf_get_extmark_by_id(all, vim.api.nvim_create_namespace('skgdv'), mark, {})
  vim.api.nvim_win_set_cursor(0, { pos[1] + 1, 0 })
  step(string.format('mbU at the top of the largest tree, %d headlines', n),
       processed.mark_both_unprocessed_contentward)
end
do
  local row = row_of_subtree_size(1)
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  step('mbp, one headline', processed.mark_both_processed)
end
step('unchanged save of the diff view', function ()
  vim.bo.modified = true
  save.request_save_buffer()
end)
do
  local row = row_of_subtree_size(1)
  step('save of the diff view after a one-word title edit', function ()
    local line = vim.api.nvim_buf_get_lines(0, row - 1, row, false)[1]
    vim.api.nvim_buf_set_text(0, row - 1, #line, row - 1, #line, { ' word' })
    save.request_save_buffer()
  end)
end
step('open a content view', function ()
  require('skg.single_root_content_view').request_single_root_content_view_from_id(manifest.big)
  wait(function () return find_buffer('the big topic') ~= nil end, 60)
  wait(idle)
end)
local content = find_buffer('the big topic')
if content then
  vim.api.nvim_set_current_buf(content)
  step('unchanged save of the content view', function ()
    vim.bo.modified = true
    save.request_save_buffer()
  end)
end
os.exit(0)
