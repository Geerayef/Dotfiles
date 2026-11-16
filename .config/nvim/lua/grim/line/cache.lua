--- ~ Cache: per-buffer memoisation of values, as state machines ----------------------------- ~ ---
---
---A cache remembers a **value** for each buffer: data that is a function of its inputs (for
---example the diff statistic of a buffer, or the output of `git`). To forget a value is always
---safe: the next read computes it again. (A cache does not own resources. For handles that must
---be released, see `grim.line.registry`.)
---
---There are three kinds of cache. Each is a machine of `grim.base.mealy`: a pure transition
---(`step`) decides, and the interpreter (`grim.effect`) does the effects.
---
---| Kind   | Value                                   | Made old by                       |
---| ------ | --------------------------------------- | --------------------------------- |
---| `memo` | `compute(bufid)`, synchronous           | an event, or `expire(bufid)`      |
---| `last` | `compute(bufid, version, base)`, sync   | a new `version` or `base`         |
---| `swr`  | the result of an asynchronous `launch`  | an event, or `invalidate(bufid)`  |
---
---**No effects at `require`.** A cache does not create autocmds. It gives its events as data
---(`subscriptions`, see `GRIM.effect.Sub`), and the owner of the cache installs them with
---`Effect.subscribe`. Each cache also forgets a buffer on `BufWipeout`.
---
---**Hot path.** A read that finds a current value (a hit) only reads the state: it sends no
---input, creates no closure and allocates no table (rule A10 of the plan).
---
---**Tests.** `Cache.transitions` gives the pure transitions, so that a test can examine them
---with `Mealy.replay`, without an editor.
---@class GRIM.line.Cache
local Cache = {}

local Effect = require("grim.effect")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Match = require("grim.base.match")
local Maybe = require("grim.base.monad.maybe")
local Mealy = require("grim.base.mealy")

-- Types -------------------------------------------------------------------------------------------

---@class GRIM.line.Cache.MemoSpec<A>
---@field events string[]               # Events that make the value of `ev.buf` old (can be empty).
---@field compute fun(bufid: integer): A # Must not return `nil`.

---@class GRIM.line.Cache.Memo<A>
---@field get fun(bufid: integer): A
---@field expire fun(bufid: integer) # Make the value of `bufid` old (for a source that `events` cannot name).
---@field subscriptions GRIM.effect.Sub[]

---An event of the buffer made its value old (each kind of cache).
---@class GRIM.line.Cache.Expire
---@field tag "expire"
---@field bufid integer

---The buffer is gone: forget its entry (each kind of cache).
---@class GRIM.line.Cache.Wipe
---@field tag "wipe"
---@field bufid integer

---A read computed `value`.
---@class GRIM.line.Cache.Memo.Store<A>
---@field tag "store"
---@field bufid integer
---@field value A

---@alias GRIM.line.Cache.Memo.Input<A>
---| GRIM.line.Cache.Memo.Store<A>
---| GRIM.line.Cache.Expire
---| GRIM.line.Cache.Wipe

---A cache of `A`, computed from a version `V` and a base `B`. `V` and `B` are compared with
---`rawequal`, so give interned values (strings, or tables that you keep).
---@class GRIM.line.Cache.LastSpec<A, V, B>
---@field throttle integer # Minimum ms between two computations while only `version` changes.
---@field redraw string    # Ex command of the trailing edge, for example `"redrawstatus"`.
---@field compute fun(bufid: integer, version: V, base: B): A

---@class GRIM.line.Cache.Last<A, V, B>
---@field get fun(bufid: integer, version: V, base: B): A
---@field subscriptions GRIM.effect.Sub[]

---The entry of `last` for one buffer.
---@class GRIM.line.Cache.LastEntry<A, V, B>
---@field version V     # The version of the inputs (compared with `rawequal`).
---@field base B        # The second input (compared with `rawequal`).
---@field result A      # `compute(bufid, version, base)`.
---@field at integer    # The time of the computation (`vim.uv.now()`, ms).
---@field armed boolean # A trailing redraw waits.

---@alias GRIM.line.Cache.LastEntries<A, V, B> table<integer, GRIM.line.Cache.LastEntry<A, V, B>>

---A read computed a new entry.
---@class GRIM.line.Cache.Last.Store<A, V, B>
---@field tag "store"
---@field bufid integer
---@field entry GRIM.line.Cache.LastEntry<A, V, B>

---Request a trailing redraw after `wait` ms.
---@class GRIM.line.Cache.Last.Arm
---@field tag "arm"
---@field bufid integer
---@field wait integer

---The wait is over.
---@class GRIM.line.Cache.Last.Trail
---@field tag "trail"
---@field bufid integer

---@alias GRIM.line.Cache.Last.Input<A, V, B>
---| GRIM.line.Cache.Last.Store<A, V, B>
---| GRIM.line.Cache.Last.Arm
---| GRIM.line.Cache.Last.Trail
---| GRIM.line.Cache.Wipe

---The outputs of `last`: the delayed `trail` input, and the trailing redraw.
---@alias GRIM.line.Cache.Last.Output GRIM.effect.After<GRIM.line.Cache.Last.Trail> | GRIM.effect.Redraw

---The transition of `last`: the entries of the buffers, and one input, give the next entries and
---the outputs.
---@alias GRIM.line.Cache.Last.Step<A, V, B>
---| fun(s: GRIM.line.Cache.LastEntries<A, V, B>, i: GRIM.line.Cache.Last.Input<A, V, B>): GRIM.line.Cache.LastEntries<A, V, B>, GRIM.line.Cache.Last.Output[]

---@class GRIM.line.Cache.SwrSpec<A>
---@field events string[] # Events that make the value of `ev.buf` old (no redraw).
---@field pending A       # The value before the first result.
---@field launch fun(bufid: integer, ctx: GRIM.line.Cache.SwrContext<A>)
---@field redraw string   # Ex command after a result, for example `"redrawstatus"`.

---What a launch receives.
---@class GRIM.line.Cache.SwrContext<A>
---@field resolve fun(a: A)              # Give the result. Call it once, from each context.
---@field invalidate fun(bufid: integer) # Make a value old and redraw (see `Cache.swr`).

---@class GRIM.line.Cache.Swr<A>
---@field get fun(bufid: integer): A
---@field invalidate fun(bufid: integer)
---@field subscriptions GRIM.effect.Sub[]

---The entry of `swr` for one buffer. No entry means: nothing known, no launch runs.
---@alias GRIM.line.Cache.SwrEntry<A>
---| { tag: "loading", ticket: integer, stale: Maybe<A> } # Launch `ticket` runs; show `stale`.
---| { tag: "ready", value: A }                           # The value is current.
---| { tag: "stale", value: A }                           # The value is old; no launch runs yet.

---@class GRIM.line.Cache.SwrState<A>
---@field entries table<integer, GRIM.line.Cache.SwrEntry<A>>
---@field ticket integer # The number of the next launch.

---A read needs the value.
---@class GRIM.line.Cache.Swr.Demand
---@field tag "demand"
---@field bufid integer

---As `expire`, and redraw.
---@class GRIM.line.Cache.Swr.Invalidate
---@field tag "invalidate"
---@field bufid integer

---The launch `ticket` finished with `value`.
---@class GRIM.line.Cache.Swr.Settle<A>
---@field tag "settle"
---@field bufid integer
---@field ticket integer
---@field value A

---@alias GRIM.line.Cache.Swr.Input<A>
---| GRIM.line.Cache.Swr.Demand
---| GRIM.line.Cache.Expire
---| GRIM.line.Cache.Swr.Invalidate
---| GRIM.line.Cache.Swr.Settle<A>
---| GRIM.line.Cache.Wipe

---@alias GRIM.line.Cache.Swr.Output
---| { tag: "launch", bufid: integer, ticket: integer }
---| GRIM.effect.Redraw

---The transition of `swr`.
---@alias GRIM.line.Cache.Swr.Step<A>
---| fun(s: GRIM.line.Cache.SwrState<A>, i: GRIM.line.Cache.Swr.Input<A>): GRIM.line.Cache.SwrState<A>, GRIM.line.Cache.Swr.Output[]

-- Shared ------------------------------------------------------------------------------------------

---The inputs that all kinds of cache share:
---  - `expire`: an event of the buffer made its value old (from `spec.events`).
---  - `wipe`: the buffer is gone (from `BufWipeout`): forget its entry.
---
---With no `events`, the only subscription is `wipe`.
---@param events string[]
---@param send fun(i: { tag: string, bufid: integer })
---@return GRIM.effect.Sub[]
local function buffer_subscriptions(events, send)
  if #events == 0 then return F.immutable({ Effect.on_wipe(send) }) end
  return F.immutable({
    Effect.on_buffer(events, "expire", send),
    Effect.on_wipe(send),
  })
end

-- memo --------------------------------------------------------------------------------------------

---@generic A
---@param i GRIM.line.Cache.Memo.Store<A>
---@param s table<integer, A>
---@return table<integer, A>, GRIM.effect.Command<GRIM.line.Cache.Memo.Input<A>>[] # Empty.
local function memo_store(i, s) return Map.insert(i.bufid, i.value, s), Mealy.NONE end

---Forget the value of the buffer (`expire` and `wipe`).
---@generic A
---@param i GRIM.line.Cache.Expire | GRIM.line.Cache.Wipe
---@param s table<integer, A>
---@return table<integer, A>, GRIM.effect.Command<GRIM.line.Cache.Memo.Input<A>>[] # Empty.
local function memo_forget(i, s) return Map.delete(i.bufid, s), Mealy.NONE end

local memo_dispatch = Match.tagged(
  { "store", "expire", "wipe" },
  { store = memo_store, expire = memo_forget, wipe = memo_forget }
)

---The transition of `memo`. The state maps each buffer to its value. There are no outputs.
---@generic A
---@param s table<integer, A>
---@param i GRIM.line.Cache.Memo.Input<A>
---@return table<integer, A>, GRIM.effect.Command<GRIM.line.Cache.Memo.Input<A>>[] # Empty.
local function memo_transition(s, i) return memo_dispatch(i, s) end

---Make a synchronous memo: `get(bufid)` returns the value that `compute(bufid)` returned before,
---until one of `events` occurs for the buffer, or until `expire(bufid)`.
---@generic A
---@param name string # The name in the trace (see `grim.effect`).
---@param spec GRIM.line.Cache.MemoSpec<A>
---@return GRIM.line.Cache.Memo<A>
function Cache.memo(name, spec)
  local m = Mealy.new({
    init = Map.EMPTY,
    step = memo_transition,
    run = Effect.interpreter({}),
    trace = Effect.tracer("cache." .. name),
  })
  ---@param bufid integer
  ---@return any # `A`, the value of `spec.compute` (any: closure: no generic scope)
  local function get(bufid)
    local v = m.state()[bufid]
    if v ~= nil then return v end
    local a = spec.compute(bufid)
    m.send({ tag = "store", bufid = bufid, value = a })
    return a
  end
  ---@param bufid integer
  ---@return nil
  local function expire(bufid) m.send({ tag = "expire", bufid = bufid }) end
  return F.immutable({
    get = get,
    expire = expire,
    subscriptions = buffer_subscriptions(spec.events, m.send),
  })
end

-- last --------------------------------------------------------------------------------------------

---What a read must do. This function is pure; the time `now` is an argument.
---  - `"hit"`: the entry is current.
---  - `"stale"`: only `version` changed, within `throttle` ms of the computation. Serve the old
---    result; the second result is the wait until the throttle ends.
---  - `"miss"`: compute now (no entry, a new `base`, or the throttle ended).
---@generic A, V, B
---@param e GRIM.line.Cache.LastEntry<A, V, B> | nil
---@param version V
---@param base B
---@param now integer
---@param throttle integer
---@return "hit" | "stale" | "miss", integer
local function decide(e, version, base, now, throttle)
  if e == nil then return "miss", 0 end
  if rawequal(e.version, version) and rawequal(e.base, base) then return "hit", 0 end
  if rawequal(e.base, base) and now - e.at < throttle then
    return "stale", throttle - (now - e.at)
  end
  return "miss", 0
end

---@generic A, V, B
---@param e GRIM.line.Cache.LastEntry<A, V, B>
---@param armed boolean
---@return GRIM.line.Cache.LastEntry<A, V, B>
local function rearm(e, armed)
  return { version = e.version, base = e.base, result = e.result, at = e.at, armed = armed }
end

---A new computation keeps a waiting trailing redraw: it still comes.
---@generic A, V, B
---@param i GRIM.line.Cache.Last.Store<A, V, B>
---@param s GRIM.line.Cache.LastEntries<A, V, B>
---@return GRIM.line.Cache.LastEntries<A, V, B>, GRIM.line.Cache.Last.Output[]
local function last_store(i, s)
  local e = s[i.bufid]
  return Map.insert(i.bufid, rearm(i.entry, e ~= nil and e.armed), s), Mealy.NONE
end

---Arm one trailing redraw: emit the `trail` input for `i.wait` ms later. Armed already: nothing.
---@generic A, V, B
---@param i GRIM.line.Cache.Last.Arm
---@param s GRIM.line.Cache.LastEntries<A, V, B>
---@return GRIM.line.Cache.LastEntries<A, V, B>, GRIM.line.Cache.Last.Output[]
local function last_arm(i, s)
  local e = s[i.bufid]
  if e == nil or e.armed then return s, Mealy.NONE end
  return Map.insert(i.bufid, rearm(e, true), s),
    { Effect.after(i.wait, { tag = "trail", bufid = i.bufid }) }
end

---The wait is over: disarm, and emit the trailing redraw.
---@generic A, V, B
---@param i GRIM.line.Cache.Last.Trail
---@param s GRIM.line.Cache.LastEntries<A, V, B>
---@param trailing GRIM.line.Cache.Last.Output[] # The trailing redraw, as a list.
---@return GRIM.line.Cache.LastEntries<A, V, B>, GRIM.line.Cache.Last.Output[]
local function last_trail(i, s, trailing)
  local e = s[i.bufid]
  if e == nil or not e.armed then return s, Mealy.NONE end
  return Map.insert(i.bufid, rearm(e, false), s), trailing
end

---@generic A, V, B
---@param i GRIM.line.Cache.Wipe
---@param s GRIM.line.Cache.LastEntries<A, V, B>
---@return GRIM.line.Cache.LastEntries<A, V, B>, GRIM.line.Cache.Last.Output[]
local function last_wipe(i, s) return Map.delete(i.bufid, s), Mealy.NONE end

local last_dispatch = Match.tagged(
  { "store", "arm", "trail", "wipe" },
  { store = last_store, arm = last_arm, trail = last_trail, wipe = last_wipe }
)

---Make the transition of `last`. `redraw` is the output of the trailing edge. An input with an
---unknown tag raises an error.
---@generic A, V, B
---@param redraw GRIM.effect.Redraw
---@return GRIM.line.Cache.Last.Step<A, V, B>
local function last_transition(redraw)
  local trailing = F.immutable({ redraw })
  return function(s, i) return last_dispatch(i, s, trailing) end
end

---Make a throttled memo of the last inputs of each buffer. `get(bufid, version, base)`:
---  - returns the remembered result if `version` and `base` did not change (`rawequal`);
---  - computes at once if `base` changed;
---  - if only `version` changed within `throttle` ms of the last computation, returns the old
---    result and requests one trailing redraw at the end of the throttle. That redraw reads
---    again, and the read then computes. (A leading and a trailing edge, as in a debounce.)
---
---Give interned values (strings, or tables that you keep) as `version` and `base`, so that
---`rawequal` is a correct and cheap comparison.
---@generic A, V, B
---@param name string
---@param spec GRIM.line.Cache.LastSpec<A, V, B>
---@return GRIM.line.Cache.Last<A, V, B>
function Cache.last(name, spec)
  local throttle = spec.throttle
  local m = Mealy.new({
    init = Map.EMPTY,
    step = last_transition(Effect.redraw(spec.redraw)),
    run = Effect.interpreter({}),
    trace = Effect.tracer("cache." .. name),
  })
  ---@param bufid integer
  ---@param version any # `V` (any: closure: no generic scope)
  ---@param base any # `B` (any: closure: no generic scope)
  ---@return any # `A`, the value of `spec.compute` (any: closure: no generic scope)
  local function get(bufid, version, base)
    local e = m.state()[bufid]
    local now = vim.uv.now()
    local decision, wait = decide(e, version, base, now, throttle)
    if decision == "hit" then return e.result end
    if decision == "stale" then
      if not e.armed then m.send({ tag = "arm", bufid = bufid, wait = wait }) end
      return e.result
    end
    local result = spec.compute(bufid, version, base)
    m.send({
      tag = "store",
      bufid = bufid,
      entry = { version = version, base = base, result = result, at = now, armed = false },
    })
    return result
  end
  return F.immutable({
    get = get,
    subscriptions = F.immutable({ Effect.on_wipe(m.send) }),
  })
end

-- swr ---------------------------------------------------------------------------------------------

---The state `s` in which `bufid` has the entry `e` (or no entry, for `nil`) and the next ticket is
---`ticket`.
---@generic A
---@param s GRIM.line.Cache.SwrState<A>
---@param bufid integer
---@param e GRIM.line.Cache.SwrEntry<A> | nil
---@param ticket integer
---@return GRIM.line.Cache.SwrState<A>
local function swr_put(s, bufid, e, ticket)
  if e == nil then return { entries = Map.delete(bufid, s.entries), ticket = ticket } end
  return { entries = Map.insert(bufid, e, s.entries), ticket = ticket }
end

---A read needs the value. With no entry, or an old one, launch a refresh (the next ticket).
---@generic A
---@param i GRIM.line.Cache.Swr.Demand
---@param s GRIM.line.Cache.SwrState<A>
---@return GRIM.line.Cache.SwrState<A>, GRIM.line.Cache.Swr.Output[]
local function swr_demand(i, s)
  local b = i.bufid
  local e = s.entries[b]
  if e ~= nil and e.tag ~= "stale" then return s, Mealy.NONE end
  local stale = Maybe.map(function(x) return x.value end, Maybe.of_nil(e))
  local t = s.ticket
  return swr_put(s, b, { tag = "loading", ticket = t, stale = stale }, t + 1),
    { { tag = "launch", bufid = b, ticket = t } }
end

---Make the value of the buffer old, and give the outputs `out`.
---@generic A
---@param b integer
---@param s GRIM.line.Cache.SwrState<A>
---@param out GRIM.line.Cache.Swr.Output[]
---@return GRIM.line.Cache.SwrState<A>, GRIM.line.Cache.Swr.Output[]
local function swr_expire_with(b, s, out)
  local e = s.entries[b]
  if e == nil then return s, Mealy.NONE end
  if e.tag == "ready" then
    return swr_put(s, b, { tag = "stale", value = e.value }, s.ticket), out
  end
  if e.tag == "loading" then
    if Maybe.is_nothing(e.stale) then return swr_put(s, b, nil, s.ticket), out end
    local old = { tag = "stale", value = Maybe.from_maybe(nil, e.stale) }
    return swr_put(s, b, old, s.ticket), out
  end
  return s, out
end

---@generic A
---@param i GRIM.line.Cache.Expire
---@param s GRIM.line.Cache.SwrState<A>
---@return GRIM.line.Cache.SwrState<A>, GRIM.line.Cache.Swr.Output[]
local function swr_expire(i, s) return swr_expire_with(i.bufid, s, Mealy.NONE) end

---@generic A
---@param i GRIM.line.Cache.Swr.Invalidate
---@param s GRIM.line.Cache.SwrState<A>
---@param redraws GRIM.line.Cache.Swr.Output[] # The redraw, as a list.
---@return GRIM.line.Cache.SwrState<A>, GRIM.line.Cache.Swr.Output[]
local function swr_invalidate(i, s, redraws) return swr_expire_with(i.bufid, s, redraws) end

---The result of the launch `i.ticket`. Only the current launch counts; a late result changes
---nothing.
---@generic A
---@param i GRIM.line.Cache.Swr.Settle<A>
---@param s GRIM.line.Cache.SwrState<A>
---@param redraws GRIM.line.Cache.Swr.Output[] # The redraw, as a list.
---@return GRIM.line.Cache.SwrState<A>, GRIM.line.Cache.Swr.Output[]
local function swr_settle(i, s, redraws)
  local e = s.entries[i.bufid]
  if e == nil or e.tag ~= "loading" or e.ticket ~= i.ticket then return s, Mealy.NONE end
  return swr_put(s, i.bufid, { tag = "ready", value = i.value }, s.ticket), redraws
end

---@generic A
---@param i GRIM.line.Cache.Wipe
---@param s GRIM.line.Cache.SwrState<A>
---@return GRIM.line.Cache.SwrState<A>, GRIM.line.Cache.Swr.Output[]
local function swr_wipe(i, s) return swr_put(s, i.bufid, nil, s.ticket), Mealy.NONE end

local swr_dispatch = Match.tagged({ "demand", "expire", "invalidate", "settle", "wipe" }, {
  demand = swr_demand,
  expire = swr_expire,
  invalidate = swr_invalidate,
  settle = swr_settle,
  wipe = swr_wipe,
})

---Make the transition of `swr`; `redraw` is the redraw output. For each entry, the inputs do this
---(`t` is the next ticket):
---  - (none):
---    - `demand` gives `loading(t, Nothing)` and `launch`.
---    - `expire`, `settle` and `wipe` change nothing (a `settle` here is a late result).
---  - `loading(t, m)`:
---    - `demand` changes nothing.
---    - `expire` gives `stale(v)` if `m` is `Just v`, else (none).
---    - `settle(t', a)` gives `ready(a)` and `redraw` if `t'` is `t`. Another ticket changes
---      nothing.
---  - `ready(v)`: `expire` gives `stale(v)`. `demand` and `settle` change nothing.
---  - `stale(v)`: `demand` gives `loading(t, Just v)` and `launch`. The others change nothing.
---  - Any entry: `wipe` gives (none).
---
---`invalidate` is `expire` and also gives `redraw` if the buffer has an entry, so that the next
---read launches the refresh.
---
---An input with an unknown tag raises an error.
---@generic A
---@param redraw GRIM.effect.Redraw
---@return GRIM.line.Cache.Swr.Step<A>
local function swr_transition(redraw)
  local redraws = F.immutable({ redraw })
  return function(s, i) return swr_dispatch(i, s, redraws) end
end

---The value to show for `e`.
---@generic A
---@param e GRIM.line.Cache.SwrEntry<A> | nil
---@param pending A
---@return A
local function swr_view(e, pending)
  if e == nil then return pending end
  if e.tag == "loading" then return Maybe.from_maybe(pending, e.stale) end
  return e.value
end

---Make an asynchronous memo, "stale while revalidate": `get(bufid)` never waits.
---  - With no value, it starts `launch` and returns `pending`.
---  - With an old value (after one of `events`, or `invalidate`), it starts `launch` and returns
---    the old value until the new value arrives.
---  - When the result arrives, the cache requests one redraw.
---
---Only the result of the newest launch counts: a launch has a ticket, and the cache ignores a
---result with an old ticket. A launch that raises an error at once gives `pending`.
---
---`invalidate(bufid)` is for sources that are not autocmds (for example a file watcher). It also
---requests a redraw, so that the refresh starts. It does nothing for a buffer without an entry.
---@generic A
---@param name string
---@param spec GRIM.line.Cache.SwrSpec<A>
---@return GRIM.line.Cache.Swr<A>
function Cache.swr(name, spec)
  local pending = spec.pending
  local run = Effect.interpreter({
    launch = function(o, send)
      ---@param a any # The result of the launch, an `A` (any: closure: no generic scope)
      local function resolve(a)
        Effect.deliver(send, { tag = "settle", bufid = o.bufid, ticket = o.ticket, value = a })
      end
      local ctx = F.immutable({
        resolve = resolve,
        invalidate = function(bufid) send({ tag = "invalidate", bufid = bufid }) end,
      })
      Either.iter_left(function() resolve(pending) end, Either.try(spec.launch, o.bufid, ctx))
    end,
  })
  local m = Mealy.new({
    init = { entries = Map.EMPTY, ticket = 1 },
    step = swr_transition(Effect.redraw(spec.redraw)),
    run = run,
    trace = Effect.tracer("cache." .. name),
  })
  ---@param bufid integer
  ---@return any # `A`, the value of a launch (any: closure: no generic scope)
  local function get(bufid)
    local e = m.state().entries[bufid]
    if e ~= nil and e.tag ~= "stale" then return swr_view(e, pending) end
    m.send({ tag = "demand", bufid = bufid })
    return swr_view(m.state().entries[bufid], pending)
  end
  return F.immutable({
    get = get,
    invalidate = function(bufid) m.send({ tag = "invalidate", bufid = bufid }) end,
    subscriptions = buffer_subscriptions(spec.events, m.send),
  })
end

-- Transitions -------------------------------------------------------------------------------------

---The pure transitions, for tests: `memo` is a transition; `last` and `swr` make a transition
---from the redraw output. Also `decide`, the pure decision of a `last` read.
Cache.transitions = F.immutable({
  memo = memo_transition,
  last = last_transition,
  decide = decide,
  swr = swr_transition,
})

---@type GRIM.line.Cache
return F.immutable(Cache)
