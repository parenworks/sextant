-- nvim --clean --headless -n -i NONE -l tests/client.lua
vim.opt.runtimepath:prepend(assert(vim.env.NVIM_DAP))
vim.opt.runtimepath:prepend(assert(vim.env.SEXTANT_NVIM))
vim.cmd("runtime plugin/sextant.lua")
vim.cmd("edit tests/debug-fixture.lisp")
local sextant = require("sextant")
sextant.config.cmd = assert(vim.env.SEXTANT)
sextant.setup_dap()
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
dap.continue()
assert(vim.wait(4000, function() return #annotations() == 0 end))
print("PASS Neovim live values, evaluation and resume")
