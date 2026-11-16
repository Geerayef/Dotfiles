--- ~ Notify: messages to the user ----------------------------------------------------------- ~ ---
---
---This module shows messages through `vim.notify`, in one format: `[LEVEL] -- message`.
---
---There are four functions. They differ in two properties:
---
---| Function     | When                        | Repeated message |
---| ------------ | --------------------------- | ---------------- |
---| `now`        | at once                     | shown again      |
---| `once`       | at once                     | shown one time   |
---| `later`      | on the next event-loop tick | shown again      |
---| `once_later` | on the next event-loop tick | shown one time   |
---
---Use `later` or `once_later` where Neovim does not permit a message at once: during a redraw
---(textlock) and in a fast-event callback (`:h lua-loop-callbacks`).
---
---```lua
---GRIM.notify.now("info", "CWD: " .. vim.fn.getcwd())
---GRIM.notify.once_later("error", "GRIM.line.status: render failed") -- safe during a redraw
---```
---@class GRIM.notify
local Notify = {}

local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")

-- Types -------------------------------------------------------------------------------------------

---The severity of a message. This is a closed union.
---@alias GRIM.notify.Level "error" | "warn" | "info" | "debug"

-- Constants ---------------------------------------------------------------------------------------

---Level ⇒ `vim.log.levels` value.
---@type table<GRIM.notify.Level, integer>
local LEVELS = F.immutable({
  error = vim.log.levels.ERROR,
  warn = vim.log.levels.WARN,
  info = vim.log.levels.INFO,
  debug = vim.log.levels.DEBUG,
})

---The `vim.log.levels` value of `level`. A level outside the union counts as `"error"`, so that
---the message is not lost.
---@param level GRIM.notify.Level
---@return integer
local function severity(level) return Maybe.from_maybe(LEVELS.error, Maybe.of_nil(LEVELS[level])) end

---@param level GRIM.notify.Level
---@param msg string
---@return string
local function format(level, msg) return string.format("[%s] -- %s", string.upper(level), msg) end

---Show `msg` at once.
---@param level GRIM.notify.Level
---@param msg string
function Notify.now(level, msg) vim.notify(format(level, msg), severity(level)) end

---Show `msg` at once, but only if this session did not show the same message before.
---@param level GRIM.notify.Level
---@param msg string
function Notify.once(level, msg) vim.notify_once(format(level, msg), severity(level)) end

---Show `msg` on the next event-loop tick.
---@param level GRIM.notify.Level
---@param msg string
function Notify.later(level, msg)
  vim.schedule(function() Notify.now(level, msg) end)
end

---Show `msg` on the next event-loop tick, but only if this session did not show the same message
---before.
---@param level GRIM.notify.Level
---@param msg string
function Notify.once_later(level, msg)
  vim.schedule(function() Notify.once(level, msg) end)
end

---@type GRIM.notify
return F.immutable(Notify)
