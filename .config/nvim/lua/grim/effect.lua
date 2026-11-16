--- ~ Effect: interpreters of the effects that machines share -------------------------------- ~ ---
---
---A machine (`grim.base.mealy`) does not do effects. Its `step` returns outputs, which are
---values that describe effects. An interpreter (`run`) then does each effect. This module
---contains the part of the interpreters that more than one machine needs:
---
---  - **Commands** are outputs that do one effect:
---    - `redraw(cmd)`: run the Ex command `cmd` (for example `"redrawstatus"`) on the next
---      event-loop tick. If many outputs request the same command in one tick, the command runs
---      one time.
---    - `after(ms, input)`: give `input` to the machine after `ms` milliseconds.
---    - `post(input)`: give `input` to the machine on the next event-loop tick.
---    - `notify(level, msg)` and `notify_once(level, msg)`: show a message on the next tick
---      (see `grim.notify`).
---  - **Subscriptions** connect autocmd events to machine inputs. A module gives them as data
---    (`GRIM.effect.Sub[]`), and `Effect.subscribe` installs them in one augroup.
---  - **Trace**: when `vim.g.grim_trace` is `true`, each machine that uses `Effect.tracer`
---    records its inputs and outputs. Use `:lua =GRIM.effect.trace()` to see the record.
---
---**Rules for this module.** An interpreter goes into this module only if all these are true:
---  1. Two or more machines use it.
---  2. It contains no knowledge of a domain (for example Git, or the layout of a window).
---  3. Its result goes back to the machine only as a new input, through `send`.
---
---A machine interprets its own domain outputs (for example "start a probe") itself. It gives
---these cases to `Effect.interpreter`, which adds the shared cases.
---
---**Time is data.** `after` does not give a timer handle to the machine. To cancel a delay, the
---machine keeps a generation number in its state and puts it in the delayed input. When the
---input arrives, `step` compares the numbers and ignores an old input. So no timer must be
---stopped, and no timer can leak.
---
---```lua
---local REDRAW = Effect.redraw("redrawstatus")
---local dispatch = Match.tagged({ "poke", "settle" }, {
---  poke = function(_, s)                  -- a case is `(input, state)`
---    local gen = s.gen + 1
---    return { gen = gen }, { Effect.after(100, { tag = "settle", gen = gen }) }
---  end,
---  settle = function(i, s)
---    if i.gen ~= s.gen then return s, Mealy.NONE end
---    return s, { REDRAW }
---  end,
---})
---local machine = Mealy.new({
---  init = { gen = 0 },
---  step = function(s, i) return dispatch(i, s) end,
---  run = Effect.interpreter({}),          -- this machine has no domain outputs
---  trace = Effect.tracer("example"),
---})
---```
---@class GRIM.effect
local Effect = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Match = require("grim.base.match")
local Notify = require("grim.notify")
local Pred = require("grim.base.pred")
local Ref = require("grim.base.ref")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---Run the Ex command `cmd` on the next tick, one time for each tick.
---@class GRIM.effect.Redraw
---@field tag "redraw"
---@field cmd string

---Give `input` to the machine after `ms` milliseconds.
---@class GRIM.effect.After<I>
---@field tag "after"
---@field ms integer
---@field input I

---Give `input` to the machine on the next tick.
---@class GRIM.effect.Post<I>
---@field tag "post"
---@field input I

---Show `msg` on the next tick. If `once` is `true`, show it only if this session did not show
---it before.
---@class GRIM.effect.Notify
---@field tag "notify"
---@field level GRIM.notify.Level
---@field msg string
---@field once boolean

---An output that this module interprets.
---@alias GRIM.effect.Command<I>
---| GRIM.effect.Redraw
---| GRIM.effect.After<I>
---| GRIM.effect.Post<I>
---| GRIM.effect.Notify

---The interpreter of one output `O`: it does the effect, and it can give new inputs `I` to the
---machine.
---@alias GRIM.effect.Case<O, I> fun(o: O, send: fun(i: I))

---One subscription: when one of `events` occurs (and matches `pattern`), call `input`. Usually
---`input` gives an input to a machine.
---@class GRIM.effect.Sub
---@field events string[]
---@field pattern? string | string[] # Default: all.
---@field input fun(ev: vim.api.keyset.create_autocmd.callback_args)

-- Constants ---------------------------------------------------------------------------------------

---The maximum number of trace entries. When the record is full, the oldest entry goes.
local TRACE_LIMIT = 500

-- Commands ----------------------------------------------------------------------------------------

---@param cmd string # An Ex command, for example `"redrawstatus"`.
---@return GRIM.effect.Redraw
function Effect.redraw(cmd) return F.immutable({ tag = "redraw", cmd = cmd }) end

---@generic I
---@param ms integer
---@param input I
---@return GRIM.effect.After<I>
function Effect.after(ms, input) return F.immutable({ tag = "after", ms = ms, input = input }) end

---@generic I
---@param input I
---@return GRIM.effect.Post<I>
function Effect.post(input) return F.immutable({ tag = "post", input = input }) end

---@param level GRIM.notify.Level
---@param msg string
---@return GRIM.effect.Notify
function Effect.notify(level, msg)
  return F.immutable({ tag = "notify", level = level, msg = msg, once = false })
end

---@param level GRIM.notify.Level
---@param msg string
---@return GRIM.effect.Notify
function Effect.notify_once(level, msg)
  return F.immutable({ tag = "notify", level = level, msg = msg, once = true })
end

-- Redraw coalescing -------------------------------------------------------------------------------

---The commands that wait for the next tick, as a set. The set is empty when no flush waits.
---@type Ref<table<string, true>>
local pending = Ref.new(Map.EMPTY)

---Run each waiting command one time, in sorted order. A command that fails gives a message; the
---other commands still run.
---@return nil
local function flush()
  local cmds = Map.keys(Ref.get(pending))
  Ref.set(pending, Map.EMPTY)
  Seq.iter(function(cmd)
    Either.iter_left(
      function(err) Notify.now("error", "GRIM.effect: " .. cmd .. " failed: " .. err) end,
      Either.try(vim.api.nvim_command, cmd)
    )
  end, cmds)
end

---Add `cmd` to the waiting commands. The first command of a tick schedules the flush.
---@param cmd string
local function redraw(cmd)
  local waiting = Ref.get(pending)
  if waiting[cmd] then return end
  if next(waiting) == nil then vim.schedule(flush) end
  Ref.set(pending, Map.insert(cmd, true, waiting))
end

-- Interpreters ------------------------------------------------------------------------------------

---@type table<string, GRIM.effect.Case<table, any>> # any: heterogeneous
local SHARED = F.immutable({
  redraw = function(o) redraw(o.cmd) end,
  after = function(o, send)
    vim.defer_fn(function() send(o.input) end, o.ms)
  end,
  post = function(o, send)
    vim.schedule(function() send(o.input) end)
  end,
  notify = function(o)
    if o.once then return Notify.once_later(o.level, o.msg) end
    Notify.later(o.level, o.msg)
  end,
})

---Make the `run` function of a machine. `domain` gives the cases for the outputs of this machine
---only, by tag. The result also interprets the commands of this module.
---
---Each output must be a table with a `tag` field. An output with an unknown tag raises an error.
---A domain case with the tag of a command also raises an error, when you call this function.
---@generic O, I
---@param domain table<string, GRIM.effect.Case<O, I>>
---@return fun(o: O, send: fun(i: I))
function Effect.interpreter(domain)
  Seq.iter(function(tag)
    if SHARED[tag] == nil then return end
    error("Effect.interpreter: the domain case " .. tag .. " hides a command of grim.effect", 0)
  end, Map.keys(domain))
  local cases = Map.merge(SHARED, domain)
  local dispatch = Match.tagged(Map.keys(cases), cases)
  return function(o, send) dispatch(o, send) end
end

-- Delivery ----------------------------------------------------------------------------------------

---Give `input` to a machine through its `send`. In a fast-event context (a callback of `libuv`,
---for example of a process or a file watcher), give it on the next tick instead, where the whole
---API is available (`:h lua-loop-callbacks`).
---@generic I
---@param send fun(i: I)
---@param input I
---@return nil
function Effect.deliver(send, input)
  if vim.in_fast_event() then
    return vim.schedule(function() send(input) end)
  end
  send(input)
end

-- Subscriptions -----------------------------------------------------------------------------------

---The subscription that gives the input `{ tag = tag, bufid = ev.buf }` for each of `events`.
---Use it for the events of one buffer, for example `BufWipeout`.
---@param events string[]
---@param tag string
---@param send fun(i: { tag: string, bufid: integer })
---@return GRIM.effect.Sub
function Effect.on_buffer(events, tag, send)
  return F.immutable({
    events = events,
    input = function(ev) send({ tag = tag, bufid = ev.buf }) end,
  })
end

---The subscription that gives the input `{ tag = "wipe", bufid = ev.buf }` when a buffer is wiped.
---Each machine that keeps an entry for each buffer needs it, to forget the buffer.
---@param send fun(i: { tag: string, bufid: integer })
---@return GRIM.effect.Sub
function Effect.on_wipe(send) return Effect.on_buffer({ "BufWipeout" }, "wipe", send) end

---Install `subs` in the augroup `group`. If the augroup exists, first remove its autocmds. So a
---second call replaces the subscriptions; it does not add to them. Return the augroup id.
---
---Name the group `GRIM.<module>`, so that `:autocmd GRIM.*` shows all subscriptions of GRIM.
---@param group string
---@param subs GRIM.effect.Sub[]
---@return integer
function Effect.subscribe(group, subs)
  local id = vim.api.nvim_create_augroup(group, { clear = true })
  Seq.iter(function(sub)
    vim.api.nvim_create_autocmd(sub.events, {
      group = id,
      pattern = sub.pattern,
      -- The callback returns nothing: a `true` result would delete the autocmd.
      callback = function(ev) sub.input(ev) end,
    })
  end, subs)
  return id
end

-- Trace -------------------------------------------------------------------------------------------

---The trace record, oldest entry first.
---@type Ref<string[]>
local record = Ref.new(Map.EMPTY)

---A short text for an input or an output: its `tag` if it has one, else `tostring`.
---@param x unknown
---@return string
local function describe(x)
  if Pred.is_table(x) and Pred.is_string(x.tag) then return x.tag end
  return tostring(x)
end

---Make a `trace` function for the machine `name` (see `GRIM.base.Mealy.Spec`). The function does
---nothing unless `vim.g.grim_trace` is `true`. Then it records the time, the machine, the input
---and the outputs.
---@param name string
---@generic S, I, O
---@return fun(i: I, s: S, os: O[])
function Effect.tracer(name)
  return function(i, _, os)
    if vim.g.grim_trace ~= true then return end
    local entry = string.format(
      "%10d %-24s %-12s -> %s",
      vim.uv.now(),
      name,
      describe(i),
      table.concat(Seq.map(describe, os), ", ")
    )
    Ref.modify(record, function(r)
      local all = Seq.concat(r, { entry })
      return Seq.drop(#all - TRACE_LIMIT, all)
    end)
  end
end

---Return the trace record, oldest entry first.
---@return string[]
function Effect.trace() return Ref.get(record) end

---Remove all trace entries.
function Effect.clear_trace() Ref.set(record, Map.EMPTY) end

---@type GRIM.effect
return F.immutable(Effect)
