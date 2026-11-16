--- ~ Maybe: an optional value, `Just<A> | Nothing` ------------------------------------------ ~ ---
---
---`Maybe` replaces `nil` as the sign of an absent value (rule A7). A function that can find no
---value returns `Nothing`; the caller must then examine the result. Only this module makes
---`Maybe` values (a brand), so `is_maybe` is exact. (Haskell: `Data.Maybe`; OCaml: `Option`.)
---
---```lua
---local m = Maybe.of_nil(vim.env.EDITOR)             -- Just "nvim", or Nothing
---Maybe.maybe("vi", string.upper, m)                  -- "NVIM", or "vi"
---Maybe.bind(function(s) return Maybe.of_pred(Pred.is_nonempty, s) end, m)
---```
---@class GRIM.base.monad.Maybe
local Maybe = {}

local F = require("grim.base.func")

-- Types -------------------------------------------------------------------------------------------

---@class Just<A>
---@field pjust true
---@field value A

---@class Nothing
---@field pjust false

---A value that can be absent: `Just<A>` is present, `Nothing` is absent.
---
---Invariant: `value` has the type `A` only if `pjust` is `true`. On a `Nothing`, `value` is `nil`
---at run time, and a read of it is a type error. So examine the value with `is_just`, `bind` or an
---eliminator first. The field has the type `A`, not `A?`, so that a guarded read needs no `nil`
---check (as the field of `Just a` in Haskell).
---@alias Maybe<A> Just<A> | Nothing

-- Constants ---------------------------------------------------------------------------------------

---The private brand: only this module makes `Maybe` values, so only it recognises them.
local seal, is_maybe = F.brand()

---@type Nothing
local NOTHING = seal({ pjust = false })

---The shared empty list. A write raises an error, so all callers can share it.
local EMPTY = F.freeze({})

-- Constructors ------------------------------------------------------------------------------------

---Make a `Just`. The value must not be `nil`: that is an invariant of construction (rule A4).
---@generic A
---@param a A
---@return Just<A>
function Maybe.just(a)
  assert(a ~= nil, "Maybe.just: payload must not be nil")
  return seal({ pjust = true, value = a })
end

---Return `Nothing`. It is one shared value, and it is a `Maybe<A>` of each type `A`.
---@return Nothing
function Maybe.nothing() return NOTHING end

---Change a value that can be `nil` into a `Maybe`: `nil` gives `Nothing`, another value gives
---`Just`.
---@generic A
---@param a A | nil
---@return Maybe<A>
function Maybe.of_nil(a)
  if a == nil or a == vim.NIL then return Maybe.nothing() end
  return Maybe.just(a)
end

---Return `Just a` if `pred(a)` is true, else `Nothing`.
---@generic A
---@param pred fun(a: A): boolean
---@param a A
---@return Maybe<A>
function Maybe.of_pred(pred, a)
  if pred(a) then return Maybe.just(a) end
  return Maybe.nothing()
end

---Return the first element of `xs`, or `Nothing` if `xs` is empty.
---@generic A
---@param xs A[]
---@return Maybe<A>
function Maybe.head(xs) return Maybe.of_nil(xs[1]) end

---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@param i integer
---@param n integer
---@return Maybe<A>
local function find_from(p, xs, i, n)
  if i > n then return NOTHING end
  local x = xs[i]
  if p(x) then return Maybe.just(x) end
  return find_from(p, xs, i + 1, n)
end

---Return the first element of `xs` that satisfies `pred`, or `Nothing`.
---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@return Maybe<A>
function Maybe.find(p, xs) return find_from(p, xs, 1, #xs) end

-- Predicates --------------------------------------------------------------------------------------

---Return `true` if `x` is a `Maybe` that this module made. It accepts each value.
---@param x unknown
---@return boolean
function Maybe.is_maybe(x) return is_maybe(x) end

---Return `true` if `m` is a `Just`.
---@generic A
---@param m Maybe<A>
---@return boolean
function Maybe.is_just(m) return m.pjust end

---Return `true` if `m` is `Nothing`.
---@generic A
---@param m Maybe<A>
---@return boolean
function Maybe.is_nothing(m) return not m.pjust end

---Return `true` if `m` is a `Just` **and** its value satisfies `pred`.
---@generic A
---@param pred fun(a: A): boolean
---@param m Maybe<A>
---@return boolean
function Maybe.is_just_and(pred, m)
  if Maybe.is_just(m) then return pred(m.value) == true end
  return false
end

---Return `true` if `m` is `Nothing`, **or** its value satisfies `pred`.
---@generic A
---@param pred fun(a: A): boolean
---@param m Maybe<A>
---@return boolean
function Maybe.is_nothing_or(pred, m)
  if Maybe.is_just(m) then return pred(m.value) == true end
  return true
end

-- Eliminators -------------------------------------------------------------------------------------

---Eliminate `m` (Haskell: `maybe`): `f(value)` for a `Just`, else `default`.
---`from_maybe(default, m) == maybe(default, F.id, m)`.
---@generic A, B
---@param default B
---@param f fun(a: A): B
---@param m Maybe<A>
---@return B
function Maybe.maybe(default, f, m)
  if Maybe.is_just(m) then return f(m.value) end
  return default
end

---Eliminate `m` lazily: both branches are functions, and only one runs.
---`fold(function() return default end, f, m) == maybe(default, f, m)`.
---@generic A, B
---@param none fun(): B
---@param some fun(a: A): B
---@param m Maybe<A>
---@return B
function Maybe.fold(none, some, m)
  if Maybe.is_just(m) then return some(m.value) end
  return none()
end

---Return the value of a `Just`, else `default` (Haskell: `fromMaybe`).
---@generic A
---@param default A
---@param m Maybe<A>
---@return A
function Maybe.from_maybe(default, m)
  if Maybe.is_just(m) then return m.value end
  return default
end

---Return the value of a `Just`, else `f()`. `f` runs only for `Nothing`.
---`from_maybe_lazy(f, m) == fold(f, F.id, m)`.
---@generic A
---@param f fun(): A
---@param m Maybe<A>
---@return A
function Maybe.from_maybe_lazy(f, m) return Maybe.fold(f, F.id, m) end

---Return a list with zero elements (`Nothing`) or one element (`Just`).
---@generic A
---@param m Maybe<A>
---@return A[]
function Maybe.to_list(m)
  if Maybe.is_just(m) then return F.freeze({ m.value }) end
  return EMPTY
end

-- Functor, Applicative, Monad ---------------------------------------------------------------------

---Apply `f` to the value of a `Just`. A `Nothing` stays `Nothing` (Haskell: `fmap`).
---@generic A, B
---@param f fun(a: A): B
---@param m Maybe<A>
---@return Maybe<B>
function Maybe.map(f, m)
  if Maybe.is_nothing(m) then return Maybe.nothing() end
  return Maybe.just(f(m.value))
end

---Do `map(function(a) return f(a, x) end, m)` without the closure: `x` goes to `f` as the second
---argument. Use it on a hot path (see `grim.base.seq`).
---@generic A, X, B
---@param f fun(a: A, x: X): B
---@param x X
---@param m Maybe<A>
---@return Maybe<B>
function Maybe.map_with(f, x, m)
  if Maybe.is_nothing(m) then return m end
  return Maybe.just(f(m.value, x))
end

---Apply `f` (which returns a `Maybe`) to the value of a `Just` (Haskell: `>>=`). A `Nothing` stops
---the chain.
---@generic A, B
---@param f fun(a: A): Maybe<B>
---@param m Maybe<A>
---@return Maybe<B>
function Maybe.bind(f, m)
  if Maybe.is_nothing(m) then return Maybe.nothing() end
  return f(m.value)
end

---Change a function of plain values into a function of `Maybe` values (Haskell: `fmap f`).
---@generic A, B
---@param f fun(a: A): B
---@return fun(m: Maybe<A>): Maybe<B>
function Maybe.lift(f)
  return function(m) return Maybe.map(f, m) end
end

---Apply `f` to the values of two `Maybe`s. If one is `Nothing`, the result is `Nothing`.
---@generic A, B, C
---@param f fun(a: A, b: B): C
---@param ma Maybe<A>
---@param mb Maybe<B>
---@return Maybe<C>
function Maybe.map2(f, ma, mb)
  if Maybe.is_just(ma) and Maybe.is_just(mb) then return Maybe.just(f(ma.value, mb.value)) end
  return Maybe.nothing()
end

---Apply `f` to the values of three `Maybe`s. If one is `Nothing`, the result is `Nothing`.
---@generic A, B, C, D
---@param f fun(a: A, b: B, c: C): D
---@param ma Maybe<A>
---@param mb Maybe<B>
---@param mc Maybe<C>
---@return Maybe<D>
function Maybe.map3(f, ma, mb, mc)
  if Maybe.is_just(ma) and Maybe.is_just(mb) and Maybe.is_just(mc) then
    return Maybe.just(f(ma.value, mb.value, mc.value))
  end
  return Maybe.nothing()
end

---Apply the function in `mf` to the value in `ma` (Haskell: `<*>`).
---@generic A, B
---@param mf Maybe<(fun(a: A): B)>
---@param ma Maybe<A>
---@return Maybe<B>
function Maybe.ap(mf, ma)
  if Maybe.is_just(mf) and Maybe.is_just(ma) then return Maybe.just(mf.value(ma.value)) end
  return Maybe.nothing()
end

---Return `mb` if `ma` is a `Just`, else `Nothing` (Haskell: `*>`). The value of `ma` is ignored.
---@generic A, B
---@param ma Maybe<A>
---@param mb Maybe<B>
---@return Maybe<B>
function Maybe.then_(ma, mb)
  if Maybe.is_just(ma) then return mb end
  return Maybe.nothing()
end

---Remove one level of `Maybe` (Haskell: `join`).
---@generic A
---@param mma Maybe<Maybe<A>>
---@return Maybe<A>
function Maybe.join(mma)
  if Maybe.is_nothing(mma) then return Maybe.nothing() end
  return mma.value
end

---Keep the value only if it satisfies `pred`; else return `Nothing`.
---@generic A
---@param pred fun(a: A): boolean
---@param m Maybe<A>
---@return Maybe<A>
function Maybe.filter(pred, m)
  if Maybe.is_just(m) and pred(m.value) then return m end
  return Maybe.nothing()
end

---Make a pair of the values of two `Maybe`s. If one is `Nothing`, the result is `Nothing`.
---@generic A, B
---@param ma Maybe<A>
---@param mb Maybe<B>
---@return Maybe<[A, B]>
function Maybe.zip(ma, mb)
  return Maybe.map2(function(a, b) return { a, b } end, ma, mb)
end

---Divide a `Maybe` of a pair into a pair of `Maybe`s (the inverse of `zip`).
---@generic A, B
---@param m Maybe<[A, B]>
---@return Maybe<A>, Maybe<B>
function Maybe.unzip(m)
  if Maybe.is_just(m) then return Maybe.just(m.value[1]), Maybe.just(m.value[2]) end
  return Maybe.nothing(), Maybe.nothing()
end

---Do the effect `f` with the value of a `Just`, then return `m` unchanged.
---@generic A
---@param f fun(a: A): any # any: result ignored
---@param m Maybe<A>
---@return Maybe<A>
function Maybe.tap(f, m)
  if Maybe.is_just(m) then f(m.value) end
  return m
end

-- Alternative -------------------------------------------------------------------------------------

---Return `ma` if it is a `Just`, else `mb` (Haskell: `<|>`). Both arguments are evaluated.
---@generic A
---@param ma Maybe<A>
---@param mb Maybe<A>
---@return Maybe<A>
function Maybe.alt(ma, mb)
  if Maybe.is_just(ma) then return ma end
  return mb
end

---@generic A
---@param ms Maybe<A>[]
---@param i integer
---@param n integer
---@return Maybe<A>
local function choice_from(ms, i, n)
  if i > n then return NOTHING end
  if Maybe.is_just(ms[i]) then return ms[i] end
  return choice_from(ms, i + 1, n)
end

---Return the first `Just` of `ms`, or `Nothing` (Haskell: `asum`).
---@generic A
---@param ms Maybe<A>[]
---@return Maybe<A>
function Maybe.choice(ms) return choice_from(ms, 1, #ms) end

-- Effects -----------------------------------------------------------------------------------------

---Do the effect `f` with the value, if `m` is a `Just`.
---@generic A
---@param f fun(a: A): any # any: result ignored
---@param m Maybe<A>
---@return nil
function Maybe.iter(f, m)
  if Maybe.is_just(m) then f(m.value) end
end

---@generic A
---@param f fun(a: A): any # any: result ignored
---@param ms Maybe<A>[]
---@param i integer
---@param n integer
---@return nil
local function iter_all_from(f, ms, i, n)
  if i > n then return end
  Maybe.iter(f, ms[i])
  return iter_all_from(f, ms, i + 1, n)
end

---Do the effect `f` with the value of each `Just` in `ms`, in order. `f` does not run for a
---`Nothing`. The results of `f` are ignored. A `Nothing` does not stop the effects of the elements
---after it.
---@generic A
---@param f fun(a: A): any # any: result ignored
---@param ms Maybe<A>[]
---@return nil
function Maybe.iter_all(f, ms) return iter_all_from(f, ms, 1, #ms) end

-- Collections -------------------------------------------------------------------------------------

---Put the values of `f(xs[i..n])` in `out` (a local accumulator, rule A2). Stop at the first
---`Nothing`.
---@generic A, B
---@param f fun(a: A): Maybe<B>
---@param out B[]
---@param xs A[]
---@param i integer
---@param n integer
---@return Maybe<B[]>
local function traverse_into(f, out, xs, i, n)
  if i > n then return Maybe.just(F.freeze(out)) end
  local m = f(xs[i])
  if Maybe.is_nothing(m) then return NOTHING end
  out[i] = m.value
  return traverse_into(f, out, xs, i + 1, n)
end

---Apply `f` (which returns a `Maybe`) to each element. If all results are `Just`, return `Just`
---the list of values. Else return `Nothing`; it stops at the first `Nothing` (Haskell:
---`traverse`).
---@generic A, B
---@param f fun(a: A): Maybe<B>
---@param xs A[]
---@return Maybe<B[]>
function Maybe.traverse(f, xs) return traverse_into(f, {}, xs, 1, #xs) end

---If all elements are `Just`, return `Just` the list of values. Else return `Nothing`.
---@generic A
---@param ms Maybe<A>[]
---@return Maybe<A[]>
function Maybe.sequence(ms) return Maybe.traverse(F.id, ms) end

---@generic A, B
---@param f fun(a: A): Maybe<B>
---@param out B[] # A local accumulator (rule A2).
---@param j integer # The next index to write in `out`.
---@param xs A[]
---@param i integer
---@param n integer
---@return B[]
local function map_maybes_into(f, out, j, xs, i, n)
  if i > n then return out end
  local m = f(xs[i])
  if Maybe.is_just(m) then
    out[j] = m.value
    return map_maybes_into(f, out, j + 1, xs, i + 1, n)
  end
  return map_maybes_into(f, out, j, xs, i + 1, n)
end

---Apply `f` to each element, and keep the values of the `Just` results (Haskell: `mapMaybe`). It
---is one pass: `flat_map(compose(to_list, f))`, without a list for each element.
---@generic A, B
---@param f fun(a: A): Maybe<B>
---@param xs A[]
---@return B[]
function Maybe.map_maybes(f, xs) return map_maybes_into(f, {}, 1, xs, 1, #xs) end

---@generic A, X, B
---@param f fun(a: A, x: X): Maybe<B>
---@param x X
---@param out B[] # A local accumulator (rule A2).
---@param j integer # The next index to write in `out`.
---@param xs A[]
---@param i integer
---@param n integer
---@return B[]
local function map_maybes_with_into(f, x, out, j, xs, i, n)
  if i > n then return out end
  local m = f(xs[i], x)
  if Maybe.is_just(m) then
    out[j] = m.value
    return map_maybes_with_into(f, x, out, j + 1, xs, i + 1, n)
  end
  return map_maybes_with_into(f, x, out, j, xs, i + 1, n)
end

---Do `map_maybes(function(a) return f(a, x) end, xs)` without the closure: `x` goes to `f` as the
---second argument. Use it on a hot path: there, a new closure for each call stops the compiler of
---LuaJIT (see `grim.base.seq`).
---
---```lua
---Maybe.map_maybes_with(F.apply, env, components) -- the present results of `c(env)`
---```
---@generic A, X, B
---@param f fun(a: A, x: X): Maybe<B>
---@param x X
---@param xs A[]
---@return B[]
function Maybe.map_maybes_with(f, x, xs) return map_maybes_with_into(f, x, {}, 1, xs, 1, #xs) end

---@generic A, X, B
---@param f fun(a: A, x: X): Maybe<B>
---@param x X
---@param xs A[]
---@param i integer
---@param n integer
---@return Maybe<B>
local function first_with_from(f, x, xs, i, n)
  if i > n then return Maybe.nothing() end
  local m = f(xs[i], x)
  if Maybe.is_just(m) then return m end
  return first_with_from(f, x, xs, i + 1, n)
end

---Return the first `Just` of `f(xs[1], x)`, `f(xs[2], x)`, ..., or `Nothing`. It stops at the
---first `Just`: it does not call `f` for the elements after it (Haskell: `asum`, with lazy
---evaluation). As `map_maybes_with`, it makes no closure.
---@generic A, X, B
---@param f fun(a: A, x: X): Maybe<B>
---@param x X
---@param xs A[]
---@return Maybe<B>
function Maybe.first_with(f, x, xs) return first_with_from(f, x, xs, 1, #xs) end

---Return the values of all `Just`s, in order (Haskell: `catMaybes`). It is one pass: it does not
---make a list for each element.
---@generic A
---@param ms Maybe<A>[]
---@return A[]
function Maybe.cat_maybes(ms) return Maybe.map_maybes(F.id, ms) end

---@type GRIM.base.monad.Maybe
return F.immutable(Maybe)
