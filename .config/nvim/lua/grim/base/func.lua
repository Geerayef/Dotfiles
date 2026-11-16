--- ~ Func: functional combinators and immutable tables -------------------------------------- ~ ---
---
---The combinators of this module are the usual ones of Haskell and OCaml: `id`, `const`, `flip`,
---`curry`, `compose`, `pipe`, `fix` and others. The guards (`immutable`, `freeze`,
---`immutable_deep`, `brand`) make tables that no code can change after construction.
---
---```lua
---local inc = F.partial(function(a, b) return a + b end, 1)
---F.compose(tostring, inc)(41) -- "42"
---```
---@class GRIM.base.Func
local F = {}

-- Constants ---------------------------------------------------------------------------------------

---The guard of `immutable` and `freeze`. A write of a new key raises an error. `getmetatable`
---gives `false`, so no code can remove the guard.
local MT = {
  __newindex = function() error("Attempt to modify immutable table") end,
  __metatable = false,
}

---The guard of `immutable_deep`. It has no `__metatable` field, so `getmetatable` gives this
---table. (`vim.deepcopy` calls `setmetatable(copy, getmetatable(orig))`. For a table of
---`immutable`, `getmetatable` gives `false`, and `setmetatable` raises an error.)
local DEEP_MT = { __newindex = MT.__newindex }

---The boxes of the values that a table cannot hold: `nil` (as a key or a value) and NaN (as a
---key). Each box is a unique table.
local NIL, NAN = setmetatable({}, MT), setmetatable({}, MT)

-- Utility -----------------------------------------------------------------------------------------

---@param i integer
---@return boolean
local function is_zero(i) return i == 0 end

---Return `true` if `p(...)` is truthy (any value except `false` and `nil`).
---@param p fun(...: any): any # any: variadic
---@param ... any # The arguments of `p`. (any: variadic)
---@return boolean
local function holds(p, ...) return not not p(...) end

---Apply `fns[i]`, ..., `fns[n]` to the same arguments, and return all results. This recursion is
---not a tail call, because it makes a list of results. Its depth is `n - i + 1`.
---@param fns (fun(...: any): any)[] # any: variadic
---@param i integer
---@param n integer
---@param ... any # The arguments of each function. (any: variadic)
---@return any, any ... # The first result of `fns[i]`, then the results of the others. (any: variadic)
local function fan(fns, i, n, ...)
  if i > n then return end
  return fns[i](...), fan(fns, i + 1, n, ...)
end

---Return a guarded copy of `t`. A read works (also `pairs` and `#`); a write of a new key raises
---an error. The copy is shallow: a table in `t` is shared, and it has no guard.
---@generic T: table
---@param t T
---@return T
function F.immutable(t)
  local copy = {}
  for k, v in pairs(t) do
    copy[k] = v
  end
  return setmetatable(copy, MT)
end

---Guard `t` in place and return it. The guard is the guard of `immutable`, without the copy. Give
---only a new table that no other code has. (The caller gives the table to `freeze`: after the call,
---no code can change it.)
---@generic T: table
---@param t T
---@return T
function F.freeze(t) return setmetatable(t, MT) end

---@generic T
---@param v T
---@return T
local function deep_copy(v)
  if type(v) ~= "table" then return v end
  return F.immutable_deep(v)
end

---Return a guarded copy of the tree of tables `t`: as `immutable`, for `t` and for each table in
---`t`. Use it for static data that goes out of GRIM (for example the options of a plugin).
---`vim.deepcopy` can copy the result, and the copy has the guard too.
---
---`t` must be a tree. A table that occurs two times is copied two times. A cycle never ends.
---@generic T: table
---@param t T
---@return T
function F.immutable_deep(t)
  local copy = {}
  for k, v in pairs(t) do
    copy[k] = deep_copy(v)
  end
  return setmetatable(copy, DEEP_MT)
end

---Make a brand: the private tag of an abstract type. `seal` freezes a new table (as `freeze`) and
---tags it. `is` is `true` only for a sealed table, in O(1). The tag is the `__metatable` field of
---the metatable: `getmetatable` gives it, and no other table has it. Make one brand for each
---algebraic data type, in the module that implements the type.
---@return fun(t: table): table # Seal: freeze and tag a new table.
---@return fun(x: unknown): boolean # Is: `true` if `x` is sealed by this brand.
function F.brand()
  local tag = {}
  local mt = { __newindex = MT.__newindex, __metatable = tag }
  return function(t) return setmetatable(t, mt) end, function(x)
    return type(x) == "table" and getmetatable(x) == tag
  end
end

-- Combinators -------------------------------------------------------------------------------------

---Apply `step` to the state until `done` is true, then return the state (Haskell: `until`). The
---state can have more than one value. The recursion is a tail call, so the stack does not grow.
---@generic A
---@overload fun(done: (fun(a: A): boolean), step: (fun(a: A): A), a: A): A
---@param done fun(...: any): boolean # any: variadic
---@param step fun(...: any): any  # Returns the next state (one or more values). (any: variadic)
---@param ... any # any: variadic
---@return any ... # any: variadic
local function until_(done, step, ...)
  if done(...) then return ... end
  return until_(done, step, step(...))
end
F.until_ = until_

---Return `a` (identity).
---@generic A
---@param a A
---@return A
function F.id(a) return a end

---Do nothing: ignore all arguments and return nothing. Use it as the default of an optional
---callback (Haskell: `const (pure ())`).
---@type fun(...: any) # any: arguments ignored
F.noop = function() end

---Return a function that ignores its arguments and returns `c` (Haskell: `const`).
---@generic A
---@param c A
---@return fun(...: any): A # any: arguments ignored
function F.const(c)
  return function() return c end
end

---Return `f` with its first two arguments in the opposite order (Haskell: `flip`). The other
---arguments go to `f` unchanged.
---@generic A, B, C
---@param f fun(a: A, b: B, ...: any): C # any: variadic
---@return fun(b: B, a: A, ...: any): C # any: variadic
function F.flip(f)
  return function(b, a, ...) return f(a, b, ...) end
end

---Change a function of two arguments into a function of one argument that returns a function of
---one argument (Haskell: `curry`).
---@generic A, B, C
---@param f fun(a: A, b: B): C
---@return fun(a: A): fun(b: B): C
function F.curry(f)
  return function(a)
    return function(b) return f(a, b) end
  end
end

---Change a function of three arguments into three nested functions of one argument each.
---@generic A, B, C, D
---@param f fun(a: A, b: B, c: C): D
---@return fun<A>(a: A): fun(b: B): fun(c: C): D
function F.curry3(f)
  return function(a)
    return function(b)
      return function(c) return f(a, b, c) end
    end
  end
end

---Change two nested functions of one argument into one function of two arguments (Haskell:
---`uncurry`).
---@generic A, B, C
---@param f fun(a: A): fun(b: B): C
---@return fun(a: A, b: B): C
function F.uncurry(f)
  return function(a, b) return f(a)(b) end
end

---Change three nested functions of one argument into one function of three arguments.
---@generic A, B, C, D
---@param f fun(a: A): fun(b: B): fun(c: C): D
---@return fun(a: A, b: B, c: C): D
function F.uncurry3(f)
  return function(a, b, c) return f(a)(b)(c) end
end

---Apply `f` to the arguments (Haskell: `f $ x`).
---@generic A, B, C, R
---@overload fun(f: fun(a: A): R, a: A): R
---@overload fun(f: fun(a: A, b: B): R, a: A, b: B): R
---@overload fun(f: fun(a: A, b: B, c: C): R, a: A, b: B, c: C): R
---@param f fun(...: any): any # any: variadic
---@param ... any # any: variadic
---@return any # any: variadic
function F.apply(f, ...) return f(...) end

---Give the first arguments to `f` now, and the other arguments later (partial application). An
---argument can be `nil`. The types use `any`, because LuaCATS has no variadic generics.
---@generic A, B, C, R
---@overload fun(f: (fun(a: A): R), a: A): fun(): R
---@overload fun(f: (fun(a: A, b: B): R), a: A): fun(b: B): R
---@overload fun(f: (fun(a: A, b: B): R), a: A, b: B): fun(): R
---@overload fun(f: (fun(a: A, b: B, c: C): R), a: A): fun(b: B, c: C): R
---@overload fun(f: (fun(a: A, b: B, c: C): R), a: A, b: B): fun(c: C): R
---@param f fun(...: any): any # any: variadic
---@param ... any # any: variadic
---@return fun(...: any): any # any: variadic
function F.partial(f, ...)
  local pre, n = { ... }, select("#", ...)
  ---Put the argument `pre[i]` before the others; count down to 0.
  ---@param i integer
  ---@param ... any # any: variadic
  ---@return integer, any, any ... # any: variadic
  local function step(i, ...) return i - 1, pre[i], ... end
  return function(...) return f(select(2, until_(is_zero, step, n, ...))) end
end

---Compose the functions from left to right: `pipe(f, g)(x) == g(f(x))`. Each function gets all
---the results of the function before it. The functions can have different types.
---@param ... fun(...: any): any # any: variadic
---@return fun(...: any): any # any: variadic
function F.pipe(...)
  local fns, n = { ... }, select("#", ...)
  ---@param i integer
  ---@return boolean
  local function done(i) return i > n end
  ---Apply `fns[i]` to the results of the function before it.
  ---@param i integer
  ---@param ... any # any: variadic
  ---@return integer, any ... # any: variadic
  local function step(i, ...) return i + 1, fns[i](...) end
  return function(...) return select(2, until_(done, step, 1, ...)) end
end

---Compose the functions from right to left: `compose(f, g, h)(x) == f(g(h(x)))`.
---@param ... fun(...: any): any # any: variadic
---@return fun(...: any): any # any: variadic
function F.compose(...)
  local fns, n = { ... }, select("#", ...)
  ---Apply `fns[i]` to the results of the function after it; count down to 0.
  ---@param i integer
  ---@param ... any # any: variadic
  ---@return integer, any ... # any: variadic
  local function step(i, ...) return i - 1, fns[i](...) end
  return function(...) return select(2, until_(is_zero, step, n, ...)) end
end

---Apply each function to the same input, and return all the results (Haskell: `&&&`).
---@generic A, B, C, D
---@overload fun(f: (fun(a: A): B), g: fun(a: A): C): fun(a: A): B, C
---@overload fun(f: (fun(a: A): B), g: (fun(a: A): C), h: fun(a: A): D): fun(a: A): B, C, D
---@param ... fun(...: any): any # any: variadic
---@return fun(...: any): any ... # any: variadic
local function juxt(...)
  local fns, n = { ... }, select("#", ...)
  return function(...) return fan(fns, 1, n, ...) end
end
F.juxt = juxt

---Apply each function to the input, then give the results to `combine`:
---`converge(h, f, g)(x) == h(f(x), g(x))`.
---@generic A, B, C, D, R
---@overload fun(combine: (fun(b: B, c: C): R), f: (fun(a: A): B), g: fun(a: A): C): fun(a: A): R
---@overload fun(combine: (fun(b: B, c: C, d: D): R), f: (fun(a: A): B), g: (fun(a: A): C), h: fun(a: A): D): fun(a: A): R
---@param combine fun(...: any): any # any: variadic
---@param ... fun(...: any): any # any: variadic
---@return fun(...: any): any # any: variadic
function F.converge(combine, ...)
  local branches = juxt(...)
  return function(...) return combine(branches(...)) end
end

---Make the quantifier of `all_of` and `any_of`. When a predicate gives `stop`, the result is `stop`
---and the other predicates do not run. (`stop` is `false` for `all_of`, `true` for `any_of`.)
---@param stop boolean
---@param ps (fun(...: any): any)[] # any: variadic
---@param n integer
---@return fun(...: any): boolean # any: variadic
local function quantify(stop, ps, n)
  ---@param i integer
  ---@param flag boolean # The result so far.
  ---@return boolean
  local function done(i, flag) return flag == stop or i > n end
  ---Apply the predicate `ps[i]`. The arguments go on to the next predicate.
  ---@param i integer
  ---@param _ boolean # The result so far (replaced).
  ---@param ... any # any: variadic
  ---@return integer, boolean, any ... # any: variadic
  local function step(i, _, ...) return i + 1, holds(ps[i], ...), ... end
  return function(...)
    local _, flag = until_(done, step, 1, not stop, ...)
    return flag
  end
end

---Return the conjunction of the predicates. It stops at the first `false`. `all_of()` is `true`.
---@generic A
---@param ... fun(a: A): boolean
---@return fun(a: A): boolean
function F.all_of(...) return quantify(false, { ... }, select("#", ...)) end

---Return the disjunction of the predicates. It stops at the first `true`. `any_of()` is `false`.
---@generic A
---@param ... fun(a: A): boolean
---@return fun(a: A): boolean
function F.any_of(...) return quantify(true, { ... }, select("#", ...)) end

---Return a function that applies `f` to its argument `a`, then returns `a`. Use it to observe a
---value in a pipeline.
---@generic A
---@param f fun(a: A): any # any: result ignored
---@return fun(a: A): A
function F.tap(f)
  return function(a)
    f(a)
    return a
  end
end

---Select a value by a boolean: `t` if `p` is true, else `f`. Haskell: `Data.Bool.bool f t p`.
---
---Lua has no conditional expression, and `p and t or f` gives `f` when `t` is `false` or `nil`.
---Use `F.bool` instead. Lua evaluates both `f` and `t` before the call: if a value is expensive
---or has an effect, use a guard clause (`if p then return t end return f`).
---@generic A
---@param f A
---@param t A
---@param p boolean
---@return A
function F.bool(f, t, p)
  if p then return t end
  return f
end

---Return the negation of the predicate `p`.
---@param p fun(...: any): boolean # any: variadic
---@return fun(...: any): boolean # any: variadic
function F.negate(p)
  return function(...) return not p(...) end
end

---Apply `f` to both arguments, then `op` to the results (Haskell: `on`):
---`on(op, f)(a, b) == op(f(a), f(b))`.
---@generic A, B, C
---@param op fun(x: B, y: B): C
---@param f fun(a: A): B
---@return fun(a: A, b: A): C
function F.on(op, f)
  return function(a, b) return op(f(a), f(b)) end
end

---Recursion without a name (Haskell: `fix`): `fix(f)(...) == f(fix(f), ...)`. A recursive call
---in a tail position stays a tail call.
---@param f fun(self: (fun(...: any): any), ...: any): any # any: variadic
---@return fun(...: any): any # any: variadic
function F.fix(f)
  local g
  g = function(...) return f(g, ...) end
  return g
end

---Put `x` in a box if a table cannot hold it as a key.
---@param x unknown
---@return unknown # `x`, or its box.
local function box(x)
  if x == nil then return NIL end
  if x ~= x then return NAN end
  return x
end

---Take `x` out of its box (the inverse of `box`).
---@param x unknown # A box, or another value.
---@return unknown
local function unbox(x)
  if x == NIL then return nil end
  if x == NAN then return 0 / 0 end
  return x
end

---Memoise a function of one argument. The cache key is the identity of the argument, so `f` runs
---one time for each different argument (also `nil` and NaN). A `nil` result is kept too. Only the
---first result of `f` is kept.
---@generic A, B
---@param f fun(a: A): B
---@return fun(a: A): B
function F.memoize(f)
  local cache = {}
  return function(x)
    local k = box(x)
    if cache[k] == nil then cache[k] = box(f(x)) end
    return unbox(cache[k])
  end
end

---Return a function that runs `f` one time only. Each later call returns the first result.
---@generic A
---@param f fun(): A
---@return fun(): A
function F.once(f)
  local done, result = false, nil
  return function()
    if not done then
      result = f()
      done = true
    end
    return result
  end
end

---@type GRIM.base.Func
return F.immutable(F)
