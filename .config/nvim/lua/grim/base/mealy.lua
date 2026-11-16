--- ~ Mealy: run a state machine whose transition is a pure function ------------------------- ~ ---
---
---A **Mealy machine** has a state type `S`, an input type `I`, an output type `O`, an initial
---state and a transition function:
---
---    step : S × I → S × O*
---
---The outputs depend on the state and on the input. (In a Moore machine, the outputs depend on
---the state only.) Haskell has the same idea as `newtype Mealy i o = Mealy (i -> (o, Mealy i o))`,
---and Elm has it as `update : Msg -> Model -> (Model, Cmd Msg)`.
---
---In `grim.*`, an output is a value that *describes* an effect (for example "start a probe" or
---"redraw the status line"). The output does not *do* the effect. A separate function, the
---**interpreter** (`run`), does each effect. So the code divides into two parts:
---  - `step` contains all the decisions. It is pure, so a test can examine it with literal
---    tables, without an editor, timers or processes (see `Mealy.replay`).
---  - `run` contains all the effects. It makes no decisions about the state.
---
---This module connects the two parts. It does exactly three things:
---  1. It keeps the current state in a `Ref`.
---  2. It applies `step` to each input, one input at a time, in the order of arrival. If `run`
---     sends an input while the machine is busy, the machine queues the input and applies
---     `step` to it after the current outputs ("run to completion"). Thus `step` never runs
---     inside another `step`, and `run` can send inputs at any time.
---  3. It gives each output to `run`, in order.
---
---It does not know what a state means, and it does not call the Neovim API. If `step` or `run`
---raises an error, the machine becomes ready for the next input again, and the error goes to the
---caller of `send`. The inputs that wait in the queue stay there for the next `send`.
---
---```lua
---local counter = Mealy.new({
---  init = 0,
---  step = function(n, i)
---    if i == "tick" then return n + 1, { "redraw" } end
---    return n, Mealy.NONE
---  end,
---  run = function(o, send) vim.cmd("redrawstatus") end,
---})
---counter.send("tick") -- the state becomes 1, and `run` gets "redraw"
---```
---@class GRIM.base.Mealy
local Mealy = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")
local Ref = require("grim.base.ref")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---The description of a machine.
---@class GRIM.base.Mealy.Spec<S, I, O>
---@field init S                              # The initial state.
---@field step fun(s: S, i: I): S, O[]        # The transition. It must be pure.
---@field run fun(o: O, send: fun(i: I))      # The interpreter of one output.
---@field trace? fun(i: I, s: S, os: O[])     # Optional observer, called after each `step`.

---A running machine.
---@class GRIM.base.Mealy.t<S, I>
---@field send fun(i: I) # Give one input to the machine.
---@field state fun(): S # Return the current state.

---The empty list of outputs. A `step` that has no output returns this shared value, so that it
---allocates no table.
Mealy.NONE = F.immutable({})

---Apply `step` to each input in `inputs`, starting from the state `s`. Return the last state and
---all the outputs, in order. This function is pure: use it to test a transition.
---@generic S, I, O
---@param step fun(s: S, i: I): S, O[]
---@param s S
---@param inputs I[]
---@return S
---@return O[]
function Mealy.replay(step, s, inputs)
  local r = Seq.foldl(function(acc, i)
    local s2, os = step(acc[1], i)
    return { s2, Seq.concat(acc[2], os) }
  end, { s, {} }, inputs)
  return r[1], r[2]
end

---Start the machine `spec`. The machine is in the state `spec.init` and its queue is empty.
---@generic S, I, O
---@param spec GRIM.base.Mealy.Spec<S, I, O>
---@return GRIM.base.Mealy.t<S, I>
function Mealy.new(spec)
  local trace = Maybe.from_maybe(F.noop, Maybe.of_nil(spec.trace))
  local state = Ref.new(spec.init)
  local inbox = Ref.new({}) ---@type Ref<any[]> # any: closure: no generic scope
  local busy = Ref.new(false)

  ---Apply `step` to each input in the queue until the queue is empty. `send` goes to `run`, so
  ---that the interpreter can give new inputs to the machine.
  ---@param send fun(i: any) # any: closure: no generic scope
  ---@return nil
  local function drain(send)
    local queue = Ref.get(inbox)
    if #queue == 0 then return end
    local i = queue[1]
    Ref.set(inbox, Seq.drop(1, queue))
    local s, os = spec.step(Ref.get(state), i)
    Ref.set(state, s)
    trace(i, s, os)
    Seq.iter(function(o) spec.run(o, send) end, os)
    return drain(send)
  end

  ---Queue the input `i`. If the machine is not busy, apply `step` to all queued inputs now.
  ---`F.fix` gives `send` to itself, so no name is assigned twice.
  ---@type fun(i: any) # any: closure: no generic scope
  local send = F.fix(function(self, i)
    Ref.modify(inbox, function(queue) return Seq.concat(queue, { i }) end)
    if Ref.get(busy) then return end
    Ref.set(busy, true)
    local r = Either.try(drain, self)
    Ref.set(busy, false)
    Either.iter_left(function(err) error(err, 0) end, r)
  end)

  return F.immutable({ send = send, state = function() return Ref.get(state) end })
end

---@type GRIM.base.Mealy
return F.immutable(Mealy)
