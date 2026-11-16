--- ~ Async: Neovim's coroutine runtime, lowered into `grim.base` values --------------------- ~ ---
---
---A suspended computation is an ordinary Lua coroutine (a one-shot delimited continuation), so
---no continuation monad is encoded. Write `@async` functions in direct style. They can suspend
---inside `Either.bind` or `Maybe.map`, because LuaJIT can yield across Lua frames and `pcall`.
---They cannot suspend inside a C callback, for example in `gsub` or a `table.sort` comparator.
---
---Failure is a value: each effect returns `Either<string, A>`, and `run` changes an error that a
---task raises into `Left`. Each effect resumes on the main loop, so the caller can use the whole
---API after it.
---
---The backend is the runtime of Neovim: the public `vim.async` (0.13+) if it loads, else the
---private `vim._async` (0.12). The module selects the adapter one time, when it loads.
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

-- Types -------------------------------------------------------------------------------------------

---The operations that `Async` needs from a runtime.
---@class GRIM.async.Backend
---@field start fun<A>(f: (async fun(): A), done: fun(err: unknown, a: A)) # Start `f` now.
---@field await fun(argc: integer, fn: function, ...: any): ... # any: variadic

-- Backend -----------------------------------------------------------------------------------------

---The adapter of `vim.async` (0.13+): `run(f)` returns a task, and `task:on_complete(done)`
---gives its result.
---@param m table # The module `vim.async`.
---@return GRIM.async.Backend
local function adapter_013(m)
  return F.immutable({ start = function(f, done) m.run(f):on_complete(done) end, await = m.await })
end

---TODO (Neovim 0.13): remove this adapter.
---The adapter of `vim._async` (0.12): `run(f, done)`.
---@param m table # The module `vim._async`.
---@return GRIM.async.Backend
local function adapter_012(m)
  return F.immutable({ start = function(f, done) m.run(f, done) end, await = m.await })
end

---The backend. To load a Lua module is not an effect that the editor can see (axiom A3).
---@type GRIM.async.Backend
local backend = Either.either(
  function() return adapter_012(require("vim._async")) end,
  adapter_013,
  Either.try(require, "vim.async")
)

-- Combinators -------------------------------------------------------------------------------------

---Run the async thunk `f` as a top-level task. `k` receives `Right` of the (single) result of
---`f`, or `Left` of the error that `f` raised. `f` runs at once, up to its first suspension.
---@generic A
---@param f async fun(): A
---@param k fun(r: Either<string, A>)
function Async.run(f, k)
  backend.start(f, function(err, a)
    if err ~= nil then return k(Either.left(tostring(err))) end
    return k(Either.right(a))
  end)
end

---Suspend until the callback-taking `fn` calls back. Argument `argc` of `fn` is the callback.
---Return the arguments of the callback unchanged. Call this function only inside a task.
---@async
---@param argc integer
---@param fn function
---@param ... any # The other arguments of `fn`. (any: variadic)
---@return any ... # any: variadic
function Async.await(argc, fn, ...) return backend.await(argc, fn, ...) end

---Suspend until the next tick of the main loop. This leaves a fast-event context
---(`:h lua-loop-callbacks`); after it, the whole API is available again.
---@async
function Async.schedule() Async.await(1, vim.schedule) end

---Suspend until the next tick, then return `x`. Each effect ends with this step, because the
---callbacks of `libuv` run in a fast-event context.
---@async
---@generic A
---@param x A
---@return A
local function on_main_loop(x)
  Async.schedule()
  return x
end

-- Processes ---------------------------------------------------------------------------------------

---Start the process `cmd`, and call `k` one time with the outcome: `Left` if the process cannot
---start (for example if the executable is missing), else `Right` of the result when it exits.
---@param cmd string[]
---@param opts vim.SystemOpts
---@param k fun(r: Either<string, vim.SystemCompleted>)
local function spawn(cmd, opts, k)
  local started = Either.try(vim.system, cmd, opts, function(out) k(Either.right(out)) end)
  Either.iter_left(F.compose(k, Either.left), started)
end

---Run `cmd` to completion. The result is `Left` only if the process cannot start. Each exit code
---gives `Right`, because only the caller knows what the code means.
---@async
---@param cmd string[]
---@param opts? vim.SystemOpts
---@return Either<string, vim.SystemCompleted>
function Async.system(cmd, opts) return on_main_loop(Async.await(3, spawn, cmd, opts or {})) end

-- Files -------------------------------------------------------------------------------------------

---Change the arguments `(err, x)` of a `libuv` callback into an `Either`.
---@generic A
---@param err unknown
---@param x A
---@return Either<string, A>
local function of_callback(err, x)
  if err ~= nil then return Either.left(tostring(err)) end
  return Either.right(x)
end

---Use the acquired resource, then release it, also when `use` fails or raises. This is
---Haskell's `bracket`, for a resource that was acquired before.
---@async
---@generic R, A
---@param acquired Either<string, R>
---@param use async fun(r: R): Either<string, A>
---@param release async fun(r: R)
---@return Either<string, A>
local function bracket(acquired, use, release)
  return Either.bind(function(r)
    local result = Either.join(Either.try(use, r))
    release(r)
    return result
  end, acquired)
end

---@async
---@param path string
---@return Either<string, integer> # The file descriptor.
local function open(path) return of_callback(Async.await(4, vim.uv.fs_open, path, "r", 0)) end

---@async
---@param fd integer
local function close(fd) Async.await(2, vim.uv.fs_close, fd) end

---Return `true` if `path` exists (if `fs_stat` succeeds).
---@async
---@param path string
---@return boolean
function Async.exists(path) return on_main_loop(Async.await(2, vim.uv.fs_stat, path) == nil) end

---Read at most `size` bytes from the start of the file `path`.
---@async
---@param path string
---@param size integer
---@return Either<string, string>
function Async.read(path, size)
  return on_main_loop(
    bracket(
      open(path),
      function(fd) return of_callback(Async.await(4, vim.uv.fs_read, fd, size, 0)) end,
      close
    )
  )
end

---@type GRIM.async
return F.immutable(Async)
