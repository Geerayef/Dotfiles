--- ~ org-lsp clock → terminal user var (OSC 1337 `SetUserVar`) --------------------------- ~ ---
---
---Pure core : clock text → escape sequence; clock text → refresh plan (`Maybe<period>`).
---Impure edge: `package.loaded` read, UI write, the libuv timer, autocmds.

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")

---@class GRIM.org.clock.Config
---@field var string # Terminal user-var name.
---@field period integer # Refresh interval (ms) while a clock runs.
---@field group string # Augroup name (re-sourcing replaces, never duplicates, the autocmds).

---@class GRIM.org.OrgLsp
---@field clock_status fun(): string

---@type GRIM.org.clock.Config
local CONFIG = F.immutable({ var = "org_clock", period = 30000, group = "GRIM.org.clock" })

-- Pure --------------------------------------------------------------------------------------------

---OSC 1337 `SetUserVar`: base64 payload, BEL-terminated.
---@param name string
---@param value string
---@return string
local function set_user_var(name, value)
  return string.format("\027]1337;SetUserVar=%s=%s\007", name, vim.base64.encode(value))
end

---@param s string
---@return boolean
local function nonempty(s) return s ~= "" end

---Refresh period while a clock runs; `Nothing` when idle.
---@param s string
---@return Maybe<integer>
local function plan(s) return Maybe.map(F.const(CONFIG.period), Maybe.of_pred(nonempty, s)) end

-- Impure edge -------------------------------------------------------------------------------------

---Clock text; `""` when org-lsp is not loaded or `clock_status` raises.
---Reads `package.loaded` (never `require`: no eager plugin load).
---@return string
local function clock_status()
  return Maybe.maybe(
    "",
    ---@param org GRIM.org.OrgLsp
    function(org) return Either.from_right("", Either.try(org.clock_status)) end,
    Maybe.of_nil(package.loaded["org-lsp"])
  )
end

---@type fun(data: string)
local ui_send = vim.api.nvim_ui_send or function(data) vim.fn.chansend(vim.v.stderr, data) end

---@param s string
local function publish(s) ui_send(set_user_var(CONFIG.var, s)) end

---Re-read and re-publish (the periodic tick).
local function refresh() publish(clock_status()) end

local tick = vim.schedule_wrap(refresh)

---@type Maybe<uv.uv_timer_t>
local handle = Maybe.of_nil((vim.uv.new_timer()))

---@param t uv.uv_timer_t
---@return boolean
local function open(t) return not vim.uv.is_closing(t) end

---The handle iff still open (`Nothing` once released): makes every timer effect idempotent.
---@return Maybe<uv.uv_timer_t>
local function timer() return Maybe.filter(open, handle) end

---Re-arm the timer per `p`: always stop; start iff `Just period`.
---@param p Maybe<integer>
local function schedule(p)
  Maybe.iter(function(t)
    vim.uv.timer_stop(t)
    Maybe.iter(function(period) vim.uv.timer_start(t, period, period, tick) end, p)
  end, timer())
end

---Clock started/stopped: publish now, then (re)plan the refresh.
local function on_clock()
  local s = clock_status()
  publish(s)
  schedule(plan(s))
end

local group = vim.api.nvim_create_augroup(CONFIG.group, { clear = true })

---Exit: detach the event (no late re-arm), release the timer, clear the var.
local function teardown()
  vim.api.nvim_clear_autocmds({ group = group, event = "User" })
  Maybe.iter(function(t)
    vim.uv.timer_stop(t)
    vim.uv.close(t)
  end, timer())
  publish("")
end

-- Wiring (lambdas return `nil`: a truthy callback result would delete the autocmd) ---------------

vim.api.nvim_create_autocmd("User", {
  group = group,
  pattern = "OrgLspClock",
  desc = "Publish org-lsp clock to the terminal user var",
  callback = function() on_clock() end,
})

vim.api.nvim_create_autocmd("VimLeavePre", {
  group = group,
  desc = "Clear the org-lsp clock user var",
  callback = function() teardown() end,
})
