--- ~ Registry: resources shared by buffers, with reference counts --------------------------- ~ ---
---
---A registry owns **resources**: handles with an identity and a lifetime, for example a file
---watcher (`uv_fs_event_t`). To forget a resource is not safe: its release must run exactly one
---time, else it leaks or closes twice. (For values that are safe to forget, see
---`grim.line.cache`.)
---
---Many buffers can share one resource. The key of the resource is a value (for example the git
---directory of the repository of the buffer):
---  - The registry acquires the resource when the first buffer attaches to its key.
---  - It releases the resource when the last buffer detaches: by `attach` to another key or to
---    `Nothing`, or when the buffer is wiped.
---  - When the resource reports an event, the registry waits until no event came for `quiet` ms
---    (a debounce). Then it calls the `notify` function of each buffer attached to the key.
---
---The registry is a machine of `grim.base.mealy`. Its decisions are the pure transition
---`Registry.transitions.registry`. The interpreter does the effects: acquire, release, signal,
---and the timer (through `grim.effect`).
---
---| Analogue | Value                                                      |
---| -------- | ---------------------------------------------------------- |
---| Haskell  | `ResourceT`, or `bracket` with a reference count           |
---| OCaml    | `Fun.protect`, with a reference count                      |
---
---@class GRIM.line.Registry
local Registry = {}

local Effect = require("grim.effect")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Match = require("grim.base.match")
local Maybe = require("grim.base.monad.maybe")
local Mealy = require("grim.base.mealy")
local Notify = require("grim.notify")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---The attachment of one buffer.
---@class GRIM.line.Registry.Owner<K>
---@field key K                       # The key of the resource.
---@field notify fun(bufid: integer)  # Called when the resource reports a change.

---The resource of one key.
---@alias GRIM.line.Registry.Live
---| { tag: "acquiring" }                          # `acquire` runs; its result comes as an input.
---| { tag: "live", release: fun(), gen: integer } # `gen` counts the events (for the debounce).

---@class GRIM.line.Registry.State<K>
---@field owners table<integer, GRIM.line.Registry.Owner<K>>
---@field live table<K, GRIM.line.Registry.Live>

---A buffer attaches to the key (`Just`), or to no key (`Nothing`).
---@class GRIM.line.Registry.Attach<K>
---@field tag "attach"
---@field bufid integer
---@field key Maybe<K>
---@field notify fun(bufid: integer)

---The buffer is gone.
---@class GRIM.line.Registry.Wipe
---@field tag "wipe"
---@field bufid integer

---`acquire` finished: the release, or the error.
---@class GRIM.line.Registry.Acquired<K>
---@field tag "acquired"
---@field key K
---@field result Either<string, fun()>

---The resource reported a change.
---@class GRIM.line.Registry.Event<K>
---@field tag "event"
---@field key K

---The quiet time after the event `gen` is over.
---@class GRIM.line.Registry.Fire<K>
---@field tag "fire"
---@field key K
---@field gen integer

---@alias GRIM.line.Registry.Input<K>
---| GRIM.line.Registry.Attach<K>
---| GRIM.line.Registry.Wipe
---| GRIM.line.Registry.Acquired<K>
---| GRIM.line.Registry.Event<K>
---| GRIM.line.Registry.Fire<K>

---@alias GRIM.line.Registry.Output<K>
---| { tag: "acquire", key: K }
---| { tag: "release", release: fun() }
---| { tag: "signal", bufid: integer, notify: fun(bufid: integer) } # Call `notify(bufid)`.
---| GRIM.effect.After<GRIM.line.Registry.Fire<K>>

---The transition of a registry.
---@alias GRIM.line.Registry.Outputs<K> GRIM.line.Registry.Output<K>[]
---@alias GRIM.line.Registry.Step<K>
---| fun(s: GRIM.line.Registry.State<K>, i: GRIM.line.Registry.Input<K>): GRIM.line.Registry.State<K>, GRIM.line.Registry.Outputs<K>

---@class GRIM.line.Registry.Spec<K>
---@field acquire fun(key: K, on_event: fun()): Either<string, fun()> # Returns the release.
---@field quiet integer # Debounce time in ms (`0`: notify at once).

---@class GRIM.line.Registry.t<K>
---@field attach fun(bufid: integer, key: Maybe<K>, notify: fun(bufid: integer))
---@field subscriptions GRIM.effect.Sub[]

-- Constants ---------------------------------------------------------------------------------------

---The tags of `GRIM.line.Registry.Input` (the runtime copy of the union, for `Match.tagged`).
local INPUT_TAGS = F.immutable({ "attach", "wipe", "acquired", "event", "fire" })

---The state of a resource while `acquire` runs.
local ACQUIRING = F.immutable({ tag = "acquiring" })

---@generic K
---@param owners table<integer, GRIM.line.Registry.Owner<K>>
---@param key K
---@return integer[] # The buffers attached to `key`, sorted.
local function owners_of(owners, key)
  return Seq.filter(function(b) return rawequal(owners[b].key, key) end, Map.keys(owners))
end

---Remove the attachment of `bufid`. If it was the last buffer of a live resource, release the
---resource. (An `acquiring` resource stays: `acquired` releases it when no buffer is attached.)
---@generic K
---@param s GRIM.line.Registry.State<K>
---@param bufid integer
---@return GRIM.line.Registry.State<K>, GRIM.line.Registry.Output<K>[]
local function detach(s, bufid)
  local o = s.owners[bufid]
  if o == nil then return s, Mealy.NONE end
  local owners = Map.delete(bufid, s.owners)
  local r = s.live[o.key]
  if #owners_of(owners, o.key) > 0 or r == nil or r.tag ~= "live" then
    return { owners = owners, live = s.live }, Mealy.NONE
  end
  return { owners = owners, live = Map.delete(o.key, s.live) }, {
    { tag = "release", release = r.release },
  }
end

---The `signal` outputs for the buffers attached to `key`.
---@generic K
---@param s GRIM.line.Registry.State<K>
---@param key K
---@return GRIM.line.Registry.Output<K>[]
local function signals(s, key)
  return Seq.map(
    function(b) return { tag = "signal", bufid = b, notify = s.owners[b].notify } end,
    owners_of(s.owners, key)
  )
end

---Attach the buffer to `i.key`. The first buffer of a key acquires the resource; a buffer that
---leaves a key can release it (see `detach`). Attaching to the same key again changes nothing.
---@generic K
---@param i GRIM.line.Registry.Attach<K>
---@param s GRIM.line.Registry.State<K>
---@return GRIM.line.Registry.State<K>, GRIM.line.Registry.Output<K>[]
local function on_attach(i, s)
  local b = i.bufid
  local current = s.owners[b]
  local same = Maybe.is_just_and(
    function(k) return current ~= nil and rawequal(current.key, k) end,
    i.key
  )
  if same then return s, Mealy.NONE end
  local s1, out = detach(s, b)
  if Maybe.is_nothing(i.key) then return s1, out end
  local k = Maybe.from_maybe(nil, i.key)
  local owners = Map.insert(b, { key = k, notify = i.notify }, s1.owners)
  if s1.live[k] ~= nil then return { owners = owners, live = s1.live }, out end
  return { owners = owners, live = Map.insert(k, ACQUIRING, s1.live) },
    Seq.concat(out, { { tag = "acquire", key = k } })
end

---@generic K
---@param i GRIM.line.Registry.Wipe
---@param s GRIM.line.Registry.State<K>
---@return GRIM.line.Registry.State<K>, GRIM.line.Registry.Output<K>[]
local function on_wipe(i, s) return detach(s, i.bufid) end

---Record the result of `acquire`. A failure forgets the buffers of the key (they try again at
---their next `attach`). A resource that no buffer needs any more is released at once.
---@generic K
---@param i GRIM.line.Registry.Acquired<K>
---@param s GRIM.line.Registry.State<K>
---@return GRIM.line.Registry.State<K>, GRIM.line.Registry.Output<K>[]
local function on_acquired(i, s)
  local k = i.key
  if Either.is_left(i.result) then
    local owners = Seq.foldl(F.flip(Map.delete), s.owners, owners_of(s.owners, k))
    return { owners = owners, live = Map.delete(k, s.live) }, Mealy.NONE
  end
  local release = Either.from_right(F.id, i.result)
  if #owners_of(s.owners, k) == 0 then
    return { owners = s.owners, live = Map.delete(k, s.live) }, {
      { tag = "release", release = release },
    }
  end
  return {
    owners = s.owners,
    live = Map.insert(k, { tag = "live", release = release, gen = 0 }, s.live),
  },
    Mealy.NONE
end

---An event of a live resource. With `quiet = 0`, signal at once; else start a new quiet time (a
---new `gen`), so that an older `fire` changes nothing.
---@generic K
---@param i GRIM.line.Registry.Event<K>
---@param s GRIM.line.Registry.State<K>
---@param quiet integer
---@return GRIM.line.Registry.State<K>, GRIM.line.Registry.Output<K>[]
local function on_event(i, s, quiet)
  local r = s.live[i.key]
  if r == nil or r.tag ~= "live" then return s, Mealy.NONE end
  if quiet <= 0 then return s, signals(s, i.key) end
  local gen = r.gen + 1
  return {
    owners = s.owners,
    live = Map.insert(i.key, { tag = "live", release = r.release, gen = gen }, s.live),
  }, { Effect.after(quiet, { tag = "fire", key = i.key, gen = gen }) }
end

---The quiet time is over: signal, if no later event started a new one.
---@generic K
---@param i GRIM.line.Registry.Fire<K>
---@param s GRIM.line.Registry.State<K>
---@return GRIM.line.Registry.State<K>, GRIM.line.Registry.Output<K>[]
local function on_fire(i, s)
  local r = s.live[i.key]
  if r == nil or r.tag ~= "live" or r.gen ~= i.gen then return s, Mealy.NONE end
  return s, signals(s, i.key)
end

---The dispatch of the transition: one case for each tag of `GRIM.line.Registry.Input`.
local dispatch = Match.tagged(INPUT_TAGS, {
  attach = on_attach,
  wipe = on_wipe,
  acquired = on_acquired,
  event = on_event,
  fire = on_fire,
})

---Make the transition of a registry. `quiet` is the debounce time in ms; with `0`, an event
---notifies at once. An input with an unknown tag raises an error.
---@generic K
---@param quiet integer
---@return GRIM.line.Registry.Step<K>
local function registry_transition(quiet)
  return function(s, i) return dispatch(i, s, quiet) end
end

---Make a registry. `attach(bufid, Just key, notify)` moves the buffer to the resource of `key`
---(and acquires it if no buffer had it). `attach(bufid, Nothing, notify)` removes the buffer from
---its resource. An `attach` to the same key again changes nothing.
---
---`acquire(key, on_event)` must return the release, or `Left` if it fails. The resource calls
---`on_event` for each change; a call from a fast-event context is safe.
---@generic K
---@param name string
---@param spec GRIM.line.Registry.Spec<K>
---@return GRIM.line.Registry.t<K>
function Registry.new(name, spec)
  local run = Effect.interpreter({
    acquire = function(o, send)
      ---Give the event of the resource to the machine (also from a fast-event context).
      ---@return nil
      local function report_event() Effect.deliver(send, { tag = "event", key = o.key }) end
      local result = Either.join(Either.try(spec.acquire, o.key, report_event))
      send({ tag = "acquired", key = o.key, result = result })
    end,
    release = function(o)
      Either.iter_left(
        function(err) Notify.later("warn", "GRIM.line.registry: release failed: " .. err) end,
        Either.try(o.release)
      )
    end,
    signal = function(o) o.notify(o.bufid) end,
  })
  local m = Mealy.new({
    init = { owners = Map.EMPTY, live = Map.EMPTY },
    step = registry_transition(spec.quiet),
    run = run,
    trace = Effect.tracer("registry." .. name),
  })
  return F.immutable({
    attach = function(bufid, key, notify)
      m.send({ tag = "attach", bufid = bufid, key = key, notify = notify })
    end,
    subscriptions = F.immutable({ Effect.on_wipe(m.send) }),
  })
end

---The pure transitions, for tests (as `Cache.transitions`): `registry(quiet)` makes the transition
---of a registry with the debounce time `quiet`.
Registry.transitions = F.immutable({ registry = registry_transition })

---@type GRIM.line.Registry
return F.immutable(Registry)
