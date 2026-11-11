--- ~ Async: Neovim's coroutine runtime, lowered into `grim.base` values ----------------------- ~ ---
---
---A suspended computation is an ordinary Lua coroutine (a one-shot delimited continuation),
---so no continuation monad is encoded: `@async` functions are written in direct style and may
---freely suspend inside `Either.bind`/`Maybe.map` (LuaJIT yields across Lua frames and
---`pcall`; NOT inside C callbacks such as `gsub` or `table.sort` comparators).
---
---Failure is a value: every effect returns `Either<string, A>`; `run` lowers a task's raised
---error into `Left`. The backend is Neovim's own runtime — the public `vim.async` (0.13+) when
---present, else the private `vim._async` (0.12) — and only `start` below depends on which.
---
---```lua
---Async.run(function()
---  return Either.map(function(out) return out.stdout end, Async.system({ "git", "status" }))
---end, function(r) Either.iter(print, r) end)
---```

---@class GRIM.async
local Async = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")

-- Backend -----------------------------------------------------------------------------------------

---What both runtimes share; `run`'s arity and result differ (see `start`).
---@class GRIM.async.Backend
---@field run function
---@field await fun(argc: integer, fn: function, ...: any): ...

---`vim.async` (0.13+) iff it loads, else `vim._async` (0.12).
---@type Either<string, GRIM.async.Backend>
local native = Either.try(require, "vim.async")
---@type GRIM.async.Backend
local backend = Either.from_right_with(function() return require("vim._async") end, native)

---Start `f` immediately and deliver its outcome to `done` in error-first form.
---@param f async fun(): any
---@param done fun(err: any, a: any)
local function start(f, done)
  if Either.is_right(native) then return backend.run(f):on_complete(done) end -- 0.13: `Task`
  return backend.run(f, done) -- 0.12: `run(f, on_finish)`
end

-- Combinators -------------------------------------------------------------------------------------

---Run the async thunk `f` as a top-level task; `k` receives `Right` of its (single) result, or
---`Left` of the error it raised. `f` runs synchronously up to its first suspension.
---@generic A
---@param f async fun(): A
---@param k fun(r: Either<string, A>)
function Async.run(f, k)
  start(f, function(err, a)
    if err ~= nil then return k(Either.left(tostring(err))) end
    return k(Either.right(a))
  end)
end

---Suspend until the callback-taking `fn` calls back; its callback is argument `argc`.
---Returns the callback's arguments unchanged. Callable only inside a task.
---@async
---@param argc integer
---@param fn function
---@param ... any # The other arguments of `fn`.
---@return any ...
function Async.await(argc, fn, ...) return backend.await(argc, fn, ...) end

---Suspend until the next main-loop tick: leaves a fast-event context (`:h lua-loop-callbacks`),
---after which the whole API is callable again.
---@async
function Async.schedule() Async.await(1, vim.schedule) end

-- Effects -----------------------------------------------------------------------------------------

---Run `cmd` to completion; resumes on the main loop (never in a fast-event context).
---`Left` iff the process could not be spawned (e.g. missing executable); any exit code is a
---`Right` — its meaning belongs to the caller.
---@async
---@param cmd string[]
---@param opts? vim.SystemOpts
---@return Either<string, vim.SystemCompleted>
function Async.system(cmd, opts)
  ---@type Either<string, vim.SystemCompleted>
  local r = Async.await(1, function(k)
    Either.iter_left(
      function(err) k(Either.left(err)) end,
      Either.try(vim.system, cmd, opts or {}, function(out) k(Either.right(out)) end)
    )
  end)
  Async.schedule()
  return r
end

---@type GRIM.async
return F.immutable(Async)
