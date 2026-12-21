-- nvim --clean --headless -n -i NONE -l tests/client.lua
vim.opt.runtimepath:prepend(assert(vim.env.NVIM_DAP))
vim.opt.runtimepath:prepend(assert(vim.env.SEXTANT_NVIM))
vim.cmd("runtime plugin/sextant.lua")
vim.cmd("edit tests/debug-fixture.lisp")
local sextant = require("sextant")
if vim.lsp.config and vim.lsp.enable then
  sextant.setup({ cmd = assert(vim.env.SEXTANT) })
  assert(vim.wait(5000, function()
    local client = vim.lsp.get_clients({ name = "sextant", bufnr = 0 })[1]
    return client and client.initialized and client.root_dir == vim.fn.getcwd()
  end), "Sextant did not attach to the project")
else
  sextant.config.cmd = assert(vim.env.SEXTANT)
  sextant.setup_dap()
end
local dap = require("dap")
local buf = vim.api.nvim_get_current_buf()
local ns = vim.api.nvim_create_namespace("sextant.values")
local function annotations()
  return vim.api.nvim_buf_get_extmarks(buf, ns, 0, -1, { details = true })
end
vim.cmd("SextantLaunch")
assert(vim.wait(10000, function() return #annotations() > 0 end), "No live values")
local session = dap.session()
assert(session.current_frame.name == "FIXTURE-FAILURE")
assert(vim.inspect(annotations()):find("WEIGHT = NIL (matches error datum)", 1, true))
local result
session:request("evaluate", {
  context = "repl", frameId = session.current_frame.id, expression = "(+ issues 7)",
}, function(err, response)
  assert(not err, vim.inspect(err))
  result = response.result
end)
assert(vim.wait(4000, function() return result ~= nil end) and result == "19")
local function trace()
  return vim.fn.bufnr("sextant://live-trace")
end
local function row(label)
  if trace() < 0 then return end
  for n, line in ipairs(vim.api.nvim_buf_get_lines(trace(), 0, -1, false)) do
    if line:find(label, 1, true) then return n end
  end
end
local function inspect(label)
  vim.api.nvim_set_current_win(vim.fn.bufwinid(trace()))
  vim.api.nvim_win_set_cursor(0, { assert(row(label), label), 0 })
  vim.api.nvim_feedkeys("\r", "mx", false)
end
assert(vim.wait(4000, function() return row("FIXTURE-RUN") ~= nil end), "Missing trace")
assert(row("USE-WEIGHT") and row("WEIGHT = NIL (matches error datum)"))
inspect("PROJECT =")
assert(vim.wait(4000, function() return row('NAME = "Project"') ~= nil end), "No object children")
inspect("FIXTURE-SCORE")
assert(vim.wait(4000, function()
  return session.current_frame.name:find("FIXTURE-SCORE", 1, true) ~= nil and #annotations() > 0
end), "Cannot navigate to method")
dap.continue()
assert(vim.wait(4000, function() return #annotations() == 0 and trace() < 0 end))
print("PASS Neovim live trace, expansion, frame selection, evaluation and resume")
