--- ~ Either: a result or an error, `Left<L> | Right<R>` ------------------------------------- ~ ---
---
---`Either` makes a failure a value (rule A4): a function that can fail returns `Left` with the
---error, or `Right` with the result. The caller must examine the result. `try` and `capture`
---change an error that Lua raises into a `Left`, at the edge. Only this module makes `Either`
---values (a brand). (Haskell: `Data.Either`; OCaml: `Result`.)
---
---```lua
---local n = Either.chain(Either.right("42"), parse_int, check_positive) -- Right 42, or Left err
---Either.either(function(err) return 0 end, F.id, n)
---```
---@class GRIM.base.monad.Either
local Either = {}

local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")

-- Types -------------------------------------------------------------------------------------------

---@class Left<L>
---@field pright false
---@field value L

---@class Right<R>
---@field pright true
---@field value R

---A result: `Left<L>` is a failure (or a cancel), `Right<R>` is a success.
---@alias Either<L, R> Left<L> | Right<R>

-- Constants ---------------------------------------------------------------------------------------

---The private brand: only this module makes `Either` values, so only it recognises them.
local seal, is_either = F.brand()

-- Constructors ------------------------------------------------------------------------------------

---Make a `Left` (a failure).
---@generic L
---@param l L
---@return Left<L>
function Either.left(l) return seal({ pright = false, value = l }) end

---Make a `Right` (a success).
---@generic R
---@param r R
---@return Right<R>
function Either.right(r) return seal({ pright = true, value = r }) end

---Change a `Maybe` into an `Either`: `Just a` gives `Right a`, `Nothing` gives `Left l`.
---@generic L, A
---@param l L
---@param m Maybe<A>
---@return Either<L, A>
function Either.of_maybe(l, m)
  return Maybe.fold(function() return Either.left(l) end, Either.right, m)
end

---Return `Left l` for `nil` or `vim.NIL`, else `Right a` (as `Maybe.of_nil`).
---@generic L, A
---@param l L
---@param a A | nil
---@return Either<L, A>
function Either.of_nil(l, a)
  if a == nil or a == vim.NIL then return Either.left(l) end
  return Either.right(a)
end

---Return `Right a` if `pred(a)` is true, else `Left l`.
---@generic L, A
---@param pred fun(a: A): boolean
---@param l L
---@param a A
---@return Either<L, A>
function Either.of_pred(pred, l, a)
  if pred(a) then return Either.right(a) end
  return Either.left(l)
end

---Call `f(...)` in protected mode (an edge with effects). If `f` raises an error, return `Left`
---`handler(err)`; else return `Right` the first result of `f`. The call makes no closure and no
---table of arguments: the `xpcall` of LuaJIT gives `...` to `f`.
---@generic L, A, P, Q, R
---@overload fun(handler: (fun(err: unknown): L), f: (fun(): A)): Either<L, A>
---@overload fun(handler: (fun(err: unknown): L), f: (fun(p: P): A), p: P): Either<L, A>
---@overload fun(handler: (fun(err: unknown): L), f: (fun(p: P, q: Q): A), p: P, q: Q): Either<L, A>
---@param handler fun(err: unknown): L
---@param f fun(...: any): A # any: variadic
---@param ... any # any: variadic
---@return Either<L, A>
function Either.try_with(handler, f, ...)
  local ok, res = xpcall(f, handler, ...)
  if ok then return Either.right(res) end
  return Either.left(res)
end

---As `try_with`, with `tostring` as the handler.
---@generic A, P, Q, R
---@overload fun(f: (fun(): A)): Either<string, A>
---@overload fun(f: (fun(p: P): A), p: P): Either<string, A>
---@overload fun(f: (fun(p: P, q: Q): A), p: P, q: Q): Either<string, A>
---@param f fun(...: any): A # any: variadic
---@param ... any # any: variadic
---@return Either<string, A>
function Either.try(f, ...) return Either.try_with(tostring, f, ...) end

---Call `f(...)` and give its result to `on_right`. If `f` raises an error, give the text of the
---error (`tostring`) to `on_left`. Return the result of the function that was called.
---
---This is `Either.either(on_left, on_right, Either.try(f, ...))` in one step: it makes no
---`Either` between the steps. Use it on a hot path, for example one time for each component in
---each redraw. Only the first result of `f` goes to `on_right`.
---@generic A, B
---@param on_left fun(err: string): B
---@param on_right fun(a: A): B
---@param f fun(...: any): A # any: variadic
---@param ... any # any: variadic
---@return B
function Either.try_either(on_left, on_right, f, ...)
  local ok, res = pcall(f, ...)
  if ok then return on_right(res) end
  return on_left(tostring(res))
end

---Change a function that can raise an error into a function that returns an `Either`.
---@generic A, P, Q
---@overload fun(f: (fun(): A)): fun(): Either<string, A>
---@overload fun(f: (fun(p: P): A)): fun(p: P): Either<string, A>
---@overload fun(f: (fun(p: P, q: Q): A)): fun(p: P, q: Q): Either<string, A>
---@param f fun(...: any): A # any: variadic
---@return fun(...: any): Either<string, A> # any: variadic
function Either.capture(f)
  return function(...) return Either.try(f, ...) end
end

---@generic A, L, P, Q
---@overload fun(handler: (fun(err: unknown): L), f: (fun(): A)): fun(): Either<L, A>
---@overload fun(handler: (fun(err: unknown): L), f: (fun(p: P): A)): fun(p: P): Either<L, A>
---@overload fun(handler: (fun(err: unknown): L), f: (fun(p: P, q: Q): A)): fun(p: P, q: Q): Either<L, A>
---@param handler fun(err: unknown): L
---@param f fun(...: any): A # any: variadic
---@return fun(...: any): Either<L, A> # any: variadic
function Either.capture_with(handler, f)
  return function(...) return Either.try_with(handler, f, ...) end
end

-- Predicates --------------------------------------------------------------------------------------

---Return `true` if `x` is an `Either` that this module made. It accepts each value.
---@param x unknown
---@return boolean
function Either.is_either(x) return is_either(x) end

---Return `true` if `e` is a `Left`.
---@generic L, R
---@param e Either<L, R>
---@return boolean
function Either.is_left(e) return not e.pright end

---Return `true` if `e` is a `Right`.
---@generic L, R
---@param e Either<L, R>
---@return boolean
function Either.is_right(e) return e.pright end

---Return `true` if `e` is a `Left` **and** its value satisfies `pred`.
---@generic L, R
---@param pred fun(l: L): boolean
---@param e Either<L, R>
---@return boolean
function Either.is_left_and(pred, e)
  if Either.is_left(e) then return pred(e.value) == true end
  return false
end

---Return `true` if `e` is a `Right` **and** its value satisfies `pred`.
---@generic L, R
---@param pred fun(r: R): boolean
---@param e Either<L, R>
---@return boolean
function Either.is_right_and(pred, e)
  if Either.is_right(e) then return pred(e.value) == true end
  return false
end

---Return `true` if `a` and `b` are the same branch with equal values. `eq_l` and `eq_r` compare
---the values; the default is `==`.
---@generic L, R
---@param eq_l (fun(a: L, b: L): boolean) | nil
---@param eq_r (fun(a: R, b: R): boolean) | nil
---@param ea Either<L, R>
---@param eb Either<L, R>
---@return boolean
function Either.equal(eq_l, eq_r, ea, eb)
  if ea.pright ~= eb.pright then return false end
  local eq = F.bool(eq_r, eq_l, Either.is_left(ea))
  if eq == nil then return ea.value == eb.value end
  return eq(ea.value, eb.value) == true
end

-- Eliminators -------------------------------------------------------------------------------------

---Eliminate `e` (Haskell: `either`): `f(l)` for a `Left`, `g(r)` for a `Right`.
---@generic L, R, C
---@param f fun(l: L): C
---@param g fun(r: R): C
---@param e Either<L, R>
---@return C
function Either.either(f, g, e)
  if Either.is_left(e) then return f(e.value) end
  return g(e.value)
end

---Return the value of a `Right`, else `default`.
---@generic L, R
---@param default R
---@param e Either<L, R>
---@return R
function Either.from_right(default, e)
  if Either.is_right(e) then return e.value end
  return default
end

---Return the value of a `Right`, else `f(l)`. `f` runs only for a `Left`.
---@generic L, R
---@param f fun(l: L): R
---@param e Either<L, R>
---@return R
function Either.from_right_with(f, e)
  if Either.is_right(e) then return e.value end
  return f(e.value)
end

---Return the value of a `Left`, else `default`.
---@generic L, R
---@param default L
---@param e Either<L, R>
---@return L
function Either.from_left(default, e)
  if Either.is_left(e) then return e.value end
  return default
end

---Change a `Right` into `Just`, and a `Left` into `Nothing`. A `nil` value gives `Nothing`.
---@generic L, R
---@param e Either<L, R>
---@return Maybe<R>
function Either.to_maybe(e)
  if Either.is_right(e) then return Maybe.of_nil(e.value) end
  return Maybe.nothing()
end

---Change a `Left` into `Just`, and a `Right` into `Nothing`. A `nil` value gives `Nothing`.
---@generic L, R
---@param e Either<L, R>
---@return Maybe<L>
function Either.to_maybe_left(e)
  if Either.is_left(e) then return Maybe.of_nil(e.value) end
  return Maybe.nothing()
end

---Return `{ v }` for `Right v`, else an empty list.
---@generic L, R
---@param e Either<L, R>
---@return R[]
function Either.to_list(e)
  if Either.is_right(e) then return F.immutable({ e.value }) end
  return F.immutable({})
end

---Return the value of a `Right`, else raise the error `msg` at the caller (level 2).
---@generic L, R
---@param msg string
---@param e Either<L, R>
---@return R
function Either.expect(msg, e)
  if Either.is_right(e) then return e.value end
  error(msg, 2)
end

-- Functor, Bifunctor ------------------------------------------------------------------------------

---Apply `f` to the value of a `Right`. A `Left` does not change (Haskell: `fmap`).
---@nodiscard
---@generic L, A, B
---@param f fun(a: A): B
---@param e Either<L, A>
---@return Either<L, B>
function Either.map(f, e)
  if Either.is_left(e) then return e end
  return Either.right(f(e.value))
end

---Apply `f` to the value of a `Left` (Haskell: `first`; Rust: `map_err`).
---@nodiscard
---@generic L, M, R
---@param f fun(l: L): M
---@param e Either<L, R>
---@return Either<M, R>
function Either.map_left(f, e)
  if Either.is_left(e) then return Either.left(f(e.value)) end
  return e
end

---Apply `f` to a `Left` value, or `g` to a `Right` value (Haskell: `bimap`).
---@nodiscard
---@generic L, M, A, B
---@param f fun(l: L): M
---@param g fun(a: A): B
---@param e Either<L, A>
---@return Either<M, B>
function Either.bimap(f, g, e)
  if Either.is_left(e) then return Either.left(f(e.value)) end
  return Either.right(g(e.value))
end

---Change the branch: `Left l` gives `Right l`, and `Right r` gives `Left r`.
---@nodiscard
---@generic L, R
---@param e Either<L, R>
---@return Either<R, L>
function Either.swap(e)
  if Either.is_left(e) then return Either.right(e.value) end
  return Either.left(e.value)
end

---Change a function of plain values into a function of `Either` values.
---@generic L, A, B
---@param f fun(a: A): B
---@return fun(e: Either<L, A>): Either<L, B>
function Either.lift(f)
  return function(e) return Either.map(f, e) end
end

-- Applicative, Monad ------------------------------------------------------------------------------

---Apply `f` to the values of two `Right`s. Else return the first `Left`.
---@nodiscard
---@generic L, A, B, C
---@param f fun(a: A, b: B): C
---@param ea Either<L, A>
---@param eb Either<L, B>
---@return Either<L, C>
function Either.map2(f, ea, eb)
  if Either.is_left(ea) then return ea end
  if Either.is_left(eb) then return eb end
  return Either.right(f(ea.value, eb.value))
end

---Apply the function in `ef` to the value in `ea` (Haskell: `<*>`). The first `Left` wins.
---@nodiscard
---@generic L, A, B
---@param ef Either<L, fun(a: A): B>
---@param ea Either<L, A>
---@return Either<L, B>
function Either.ap(ef, ea)
  if Either.is_left(ef) then return ef end
  if Either.is_left(ea) then return ea end
  return Either.right(ef.value(ea.value))
end

---Return `eb` if `ea` is a `Right`, else `ea` (Haskell: `>>`). The value of `ea` is ignored.
---@nodiscard
---@generic L, A, B
---@param ea Either<L, A>
---@param eb Either<L, B>
---@return Either<L, B>
function Either.then_(ea, eb)
  if Either.is_left(ea) then return ea end
  return eb
end

---Make a pair of the values of two `Right`s. Else return the first `Left`.
---@nodiscard
---@generic L, A, B
---@param ea Either<L, A>
---@param eb Either<L, B>
---@return Either<L, [A, B]>
function Either.zip(ea, eb)
  return Either.map2(function(a, b) return F.immutable({ a, b }) end, ea, eb)
end

---Apply `f` (which returns an `Either`) to the value of a `Right` (Haskell: `>>=`). A `Left` stops
---the chain. The monad laws hold.
---@generic L, A, B
---@param f fun(a: A): Either<L, B> # The next step of the chain.
---@param e Either<L, A>
---@return Either<L, B>
function Either.bind(f, e)
  if Either.is_left(e) then return e end
  return f(e.value)
end

---Remove one level of `Either` (Haskell: `join`).
---@generic L, R
---@param e Either<L, Either<L, R>>
---@return Either<L, R>
function Either.join(e)
  if Either.is_left(e) then return e end
  return e.value
end

---Do the effect `f` with the value of a `Right`, then return `e` unchanged.
---@generic L, R
---@param f fun(r: R): any # any: result ignored
---@param e Either<L, R>
---@return Either<L, R>
function Either.tap(f, e)
  if Either.is_right(e) then f(e.value) end
  return e
end

---@generic L, R
---@param f fun(l: L): any # any: result ignored
---@param e Either<L, R>
---@return Either<L, R>
function Either.tap_left(f, e)
  if Either.is_left(e) then f(e.value) end
  return e
end

---@generic L, A, B
---@param f fun(acc: B, a: A): Either<L, B>
---@param e Either<L, B>
---@param xs A[]
---@param i integer
---@param n integer
---@return Either<L, B>
local function fold_from(f, e, xs, i, n)
  if i > n or Either.is_left(e) then return e end
  return fold_from(f, f(e.value, xs[i]), xs, i + 1, n)
end

---Fold `f` (which returns an `Either`) over `xs` (Haskell: `foldM`). It stops at the first `Left`.
---@generic L, B, A
---@param f fun(acc: B, a: A): Either<L, B>
---@param z B
---@param xs A[]
---@return Either<L, B>
function Either.fold(f, z, xs) return fold_from(f, Either.right(z), xs, 1, #xs) end

-- Alternative -------------------------------------------------------------------------------------

---Recover from a `Left`: apply `f` (which returns an `Either`) to the error. A `Right` stays.
---@generic L, A
---@param f fun(l: L): Either<L, A> # Tries again, and returns a new `Either`.
---@param e Either<L, A>
---@return Either<L, A>
function Either.or_else(f, e)
  if Either.is_left(e) then return f(e.value) end
  return e
end

---Return `ea` if it is a `Right`, else `eb` (Haskell: `<|>`). The errors are not combined.
---@nodiscard
---@generic L, M, A
---@param ea Either<L, A>
---@param eb Either<M, A>
---@return Either<M, A>
function Either.alt(ea, eb)
  if Either.is_right(ea) then return ea end
  return eb
end

---Change a `Right` whose value does not satisfy `pred` into `Left l`.
---@nodiscard
---@generic L, R
---@param pred fun(r: R): boolean
---@param l L
---@param e Either<L, R>
---@return Either<L, R>
function Either.ensure(pred, l, e)
  if Either.is_right(e) and not pred(e.value) then return Either.left(l) end
  return e
end

-- Effects -----------------------------------------------------------------------------------------

---Do the effect `f` with the value, if `e` is a `Right`.
---@generic L, R
---@param f fun(r: R): any # any: result ignored
---@param e Either<L, R>
---@return nil
function Either.iter(f, e)
  if Either.is_right(e) then f(e.value) end
end

---Do the effect `f` with the error, if `e` is a `Left`.
---@generic L, R
---@param f fun(l: L): any # any: result ignored
---@param e Either<L, R>
---@return nil
function Either.iter_left(f, e)
  if Either.is_left(e) then f(e.value) end
end

-- Collections -------------------------------------------------------------------------------------

---Put the values of the elements of `es` on one branch (`right`) into `out`, in order. (A local
---accumulator, rule A2.)
---@generic L, R
---@param right boolean
---@param es Either<L, R>[]
---@param i integer
---@param n integer
---@param out (L|R)[]
---@param j integer # The next index to write in `out`.
---@return (L|R)[]
local function _pick_from(right, es, i, n, out, j)
  if i > n then return out end
  local e = es[i]
  if Either.is_right(e) ~= right then return _pick_from(right, es, i + 1, n, out, j) end
  out[j] = e.value
  return _pick_from(right, es, i + 1, n, out, j + 1)
end

---Return the values of all `Left`s, in order.
---@nodiscard
---@generic L, R
---@param es Either<L, R>[]
---@return L[]
function Either.lefts(es) return _pick_from(false, es, 1, #es, {}, 1) end

---Return the values of all `Right`s, in order.
---@nodiscard
---@generic L, R
---@param es Either<L, R>[]
---@return R[]
function Either.rights(es) return _pick_from(true, es, 1, #es, {}, 1) end

---Put the values of `es[i..n]` in `ls` (the `Left`s) and `rs` (the `Right`s). (Local
---accumulators, rule A2.)
---@generic L, R
---@param ls L[]
---@param rs R[]
---@param es Either<L, R>[]
---@param i integer
---@param n integer
---@return L[], R[]
local function partition_into(ls, rs, es, i, n)
  if i > n then return ls, rs end
  local e = es[i]
  if Either.is_left(e) then
    ls[#ls + 1] = e.value
    return partition_into(ls, rs, es, i + 1, n)
  end
  rs[#rs + 1] = e.value
  return partition_into(ls, rs, es, i + 1, n)
end

---Return `lefts(es), rights(es)`, in one pass.
---@nodiscard
---@generic L, R
---@param es Either<L, R>[]
---@return L[], R[]
function Either.partition(es) return partition_into({}, {}, es, 1, #es) end

---Put the values of `f(xs[i..n])` in `out` (a local accumulator, rule A2). Stop at the first
---`Left`.
---@generic L, A, B
---@param f fun(a: A): Either<L, B>
---@param out B[]
---@param xs A[]
---@param i integer
---@param n integer
---@return Either<L, B[]>
local function traverse_into(f, out, xs, i, n)
  if i > n then return Either.right(out) end
  local e = f(xs[i])
  if Either.is_left(e) then return e end
  out[i] = e.value
  return traverse_into(f, out, xs, i + 1, n)
end

---Apply `f` (which returns an `Either`) to each element. If all results are `Right`, return
---`Right` the list of values. Else return the first `Left`; it stops there (Haskell: `traverse`).
---@nodiscard
---@generic L, A, B
---@param f fun(a: A): Either<L, B>
---@param xs A[]
---@return Either<L, B[]>
function Either.traverse(f, xs) return traverse_into(f, {}, xs, 1, #xs) end

---If all elements are `Right`, return `Right` the list of values. Else return the first `Left`.
---@nodiscard
---@generic L, R
---@param es Either<L, R>[]
---@return Either<L, R[]>
function Either.sequence(es) return Either.traverse(F.id, es) end

---Apply the steps `f, ...` to `e`. Stop at the first `Left`. The steps go as arguments, so the call
---makes no table.
---@generic L
---@param e Either<L, any> # any: heterogeneous
---@param f? fun(x: any): Either<L, any> # any: heterogeneous
---@param ... fun(x: any): Either<L, any> # any: heterogeneous
---@return Either<L, any> # any: heterogeneous
local function chain_from(e, f, ...)
  if f == nil or Either.is_left(e) then return e end
  return chain_from(f(e.value), ...)
end

---Apply the steps to `e` from left to right: `chain(e, f, g) == e >>= f >>= g`. It stops at the
---first `Left`.
---@generic L, A, B, C, D, E
---@overload fun(e: Either<L, A>, f: fun(a: A): Either<L, B>): Either<L, B>
---@overload fun(e: Either<L, A>, f: (fun(a: A): Either<L, B>), g: fun(b: B): Either<L, C>): Either<L, C>
---@overload fun(e: Either<L, A>, f: (fun(a: A): Either<L, B>), g: (fun(b: B): Either<L, C>), h: fun(c: C): Either<L, D>): Either<L, D>
---@overload fun(e: Either<L, A>, f: (fun(a: A): Either<L, B>), g: (fun(b: B): Either<L, C>), h: (fun(c: C): Either<L, D>), i: fun(d: D): Either<L, E>): Either<L, E>
---@param e Either<L, any> # any: heterogeneous
---@param ... fun(x: any): Either<L, any> # any: heterogeneous
---@return Either<L, any> # any: heterogeneous
function Either.chain(e, ...) return chain_from(e, ...) end

---Compose the steps `...` from left to right into one step. A step is a function
---`A -> Either<L, B>`. The composed step stops at the first `Left`. With no steps, the result is
---`Either.right`. This is Haskell's `>=>`, and the `Either` form of `F.pipe`.
---
---Use `Either.chain` to start from a value; use `Either.pipe` to make a step that you can give to
---other code.
---
---```lua
---local parse = Either.pipe(decode_json, validate, normalise) -- fun(s): Either<string, T>
---```
---@generic L
---@param ... fun(x: any): Either<L, any> # any: heterogeneous
---@return fun(x: any): Either<L, any> # any: heterogeneous
function Either.pipe(...)
  local steps = { ... }
  return function(x)
    return Either.fold(function(acc, f) return f(acc) end, x, steps)
  end
end

---@type GRIM.base.monad.Either
return F.immutable(Either)
