--- ~ Cache: the effect boundary of the line modules ----------------------------------------- ~ ---
---
---The ONLY mutable state of `grim.line` (besides each module's compiled-renderer cell) lives
---here, encapsulated like an `IORef`: callers see pure-looking functions `bufid -> A`, while
---autocmds invalidate entries. Cached values must be non-nil (use `Maybe` for absence).

---@class GRIM.line.Cache
local Cache = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Seq = require("grim.base.seq")

---@param name string
---@return integer
local function augroup(name)
  return vim.api.nvim_create_augroup("GRIM.line.cache." .. name, { clear = true })
end

---Synchronous per-buffer memo of `f`; an entry is dropped when any of `events` fires for
---its buffer, and on `BufWipeout`.
---@generic A
---@param name string # Unique cache name (augroup suffix; re-creation replaces the old one).
---@param events string[]
---@param f fun(bufid: integer): A
---@return fun(bufid: integer): A
function Cache.per_buf(name, events, f)
  ---@type table<integer, any>
  local store = {}
  vim.api.nvim_create_autocmd(Seq.concat(events, { "BufWipeout" }), {
    group = augroup(name),
    callback = function(a) store[a.buf] = nil end,
  })
  ---@param bufid integer
  ---@return any
  local function fill(bufid)
    store[bufid] = f(bufid)
    return store[bufid]
  end
  return function(bufid) return store[bufid] or fill(bufid) end
end

---Throttled per-buffer memo of `f(bufid, a, b)` on its LAST arguments (one entry per buffer).
---Keys are cheap versions of `f`'s inputs (e.g. a buffer version and an interned string),
---compared by `rawequal`:
---  - same `a` and `b`              ⇒ the memoised result;
---  - new `b`                       ⇒ recomputed at once;
---  - new `a`, within `throttle` ms ⇒ the stale result, plus ONE trailing `redraw` once the
---    window elapses (which then recomputes) — leading + trailing edge, like a debounce.
---@generic A, B, R
---@param name string     # Unique cache name (augroup suffix).
---@param throttle integer # Minimum milliseconds between recomputations for a changing `a`.
---@param redraw string    # Ex command run on the trailing edge (e.g. `"redrawstatus"`).
---@param f fun(bufid: integer, a: A, b: B): R
---@return fun(bufid: integer, a: A, b: B): R
function Cache.last_per_buf(name, throttle, redraw, f)
  ---@type table<integer, { a: any, b: any, r: any, at: integer }>, table<integer, true>
  local store, armed = {}, {}
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = augroup(name),
    callback = function(a) store[a.buf] = nil end,
  })
  ---@param bufid integer
  ---@param now integer
  ---@return any
  local function fill(bufid, a, b, now)
    store[bufid] = { a = a, b = b, r = f(bufid, a, b), at = now }
    return store[bufid].r
  end
  ---@param bufid integer
  ---@param wait integer
  local function trail(bufid, wait)
    if armed[bufid] then return end
    armed[bufid] = true
    vim.defer_fn(function()
      armed[bufid] = nil
      vim.cmd(redraw)
    end, wait)
  end
  return function(bufid, a, b)
    local e = store[bufid]
    if e and rawequal(e.a, a) and rawequal(e.b, b) then return e.r end
    local now = vim.uv.now()
    if e and rawequal(e.b, b) and now - e.at < throttle then
      trail(bufid, throttle - (now - e.at))
      return e.r
    end
    return fill(bufid, a, b, now)
  end
end

---Asynchronous per-buffer memo, stale-while-revalidate: on a miss `start(bufid, resolve)`
---launches the effect and `pending` is served; on invalidation (any of `events`) the stale
---value keeps being served until the refreshed one arrives. A superseded effect's late
---`resolve` is discarded (ticketed). `resolve` may be called from a fast-event context.
---@generic A
---@param name string # Unique cache name (augroup suffix).
---@param events string[]
---@param pending A
---@param start fun(bufid: integer, resolve: fun(a: A))
---@param redraw string # Ex command run after a value arrives (e.g. `"redrawstatus"`).
---@return fun(bufid: integer): A
function Cache.async_per_buf(name, events, pending, start, redraw)
  ---@type table<integer, any>, table<integer, true>, table<integer, table>
  local store, dirty, inflight = {}, {}, {}
  local group = augroup(name)
  vim.api.nvim_create_autocmd(events, {
    group = group,
    callback = function(a)
      dirty[a.buf], inflight[a.buf] = true, nil
    end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = group,
    callback = function(a)
      store[a.buf], dirty[a.buf], inflight[a.buf] = nil, nil, nil
    end,
  })
  local function settle(bufid, ticket)
    return function(a)
      if inflight[bufid] ~= ticket then return end
      store[bufid], inflight[bufid] = a, nil
      vim.schedule(function() vim.cmd(redraw) end)
    end
  end
  local function launch(bufid)
    local ticket = {}
    dirty[bufid], inflight[bufid] = nil, ticket
    local resolve = settle(bufid, ticket)
    -- A synchronously failing effect (e.g. missing executable) settles to `pending`.
    Either.iter_left(function() resolve(pending) end, Either.try(start, bufid, resolve))
  end
  ---@param bufid integer
  ---@return boolean
  local function pstale(bufid)
    return inflight[bufid] == nil and (store[bufid] == nil or dirty[bufid] == true)
  end
  return function(bufid)
    if pstale(bufid) then launch(bufid) end
    local v = store[bufid]
    if v == nil then return pending end
    return v
  end
end

---@type GRIM.line.Cache
return F.immutable(Cache)
