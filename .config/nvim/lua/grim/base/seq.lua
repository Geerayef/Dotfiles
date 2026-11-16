--- ~ Seq: operations on lists --------------------------------------------------------------- ~ ---
---
---A list is a table with the keys `1..n` and no holes. Each function returns a new list and does
---not change its arguments (Haskell: `Data.List`, OCaml: `List`).
---
---```lua
---Seq.map(function(x) return x * 2 end, { 1, 2, 3 })    -- { 2, 4, 6 }
---Seq.foldl(function(acc, x) return acc + x end, 0, { 1, 2, 3 }) -- 6
---Seq.sort_by(function(s) return #s end, { "ccc", "a", "bb" }) -- { "a", "bb", "ccc" }
---```
---@class GRIM.base.Seq
local Seq = {}

local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")

-- Primitives --------------------------------------------------------------------------------------
--
-- Each primitive is a tail-recursive function at module level. Its environment (`f`, `xs`, the
-- index and the bound) goes in as arguments, so a call creates no closure. This is lambda lifting
-- by hand: LuaJIT cannot compile the creation of a closure (`NYI: bytecode FNEW`), so a closure in
-- a fold would stop the trace, and the whole caller would run in the interpreter. LuaJIT compiles a
-- self tail call to a loop. A primitive writes only into the fresh table that it returns (that
-- is local mutation, like Haskell's `ST`).

---@generic A, B
---@param f fun(acc: B, a: A, i: integer): B, boolean | nil
---@param acc B
---@param xs A[]
---@param i integer
---@param n integer
---@return B
local function fold_while_from(f, acc, xs, i, n)
  if i > n then return acc end
  local next_acc, halt = f(acc, xs[i], i)
  if halt then return next_acc end
  return fold_while_from(f, next_acc, xs, i + 1, n)
end

---The general left fold (a catamorphism). `f` returns `acc, halt`. If `halt` is true, the fold
---stops and returns `acc`.
---@generic A, B
---@param f fun(acc: B, a: A, i: integer): B, boolean | nil
---@param z B
---@param xs A[]
---@return B
function Seq.fold_while(f, z, xs) return fold_while_from(f, z, xs, 1, #xs) end

---@generic S, A
---@param next_ fun(seed: S): A | nil, S | nil
---@param out A[] # A local accumulator (rule A2).
---@param seed S
---@param j integer
---@return A[]
local function unfold_into(next_, out, seed, j)
  local v, s2 = next_(seed)
  if v == nil then return out end
  out[j] = v
  return unfold_into(next_, out, s2, j + 1)
end

---The general unfold (an anamorphism). `next_(seed)` returns `value, next_seed`. A `nil` value
---stops the unfold. The unfold is strict: if `next_` never returns `nil`, the unfold never ends.
---@generic S, A
---@param next_ fun(seed: S): A | nil, S | nil
---@param seed S
---@return A[]
function Seq.unfold(next_, seed) return unfold_into(next_, {}, seed, 1) end

---@generic A
---@param out A[] # A local accumulator (rule A2).
---@param ys A[]
---@param m integer # The length of `out` before the append.
---@param j integer
---@param n integer
---@return A[]
local function append_from(out, ys, m, j, n)
  if j > n then return out end
  out[m + j] = ys[j]
  return append_from(out, ys, m, j + 1, n)
end

---Add the elements of `ys` to the end of `out`. (A local accumulator, rule A2.)
---@generic A
---@param out A[] # Changed. Only the caller has it.
---@param ys A[]
---@return A[]
local function append_into(out, ys) return append_from(out, ys, #out, 1, #ys) end

-- Folds -------------------------------------------------------------------------------------------

---@generic A, B
---@param f fun(acc: B, a: A, i: integer): B
---@param acc B
---@param xs A[]
---@param i integer
---@param n integer
---@return B
local function ifoldl_from(f, acc, xs, i, n)
  if i > n then return acc end
  return ifoldl_from(f, f(acc, xs[i], i), xs, i + 1, n)
end

---Fold from the left; `f` also gets the index (Haskell: `ifoldl`).
---@generic A, B
---@param f fun(acc: B, a: A, i: integer): B
---@param z B
---@param xs A[]
---@return B
function Seq.ifoldl(f, z, xs) return ifoldl_from(f, z, xs, 1, #xs) end

---@generic A, B
---@param f fun(acc: B, a: A): B
---@param acc B
---@param xs A[]
---@param i integer
---@param n integer
---@return B
local function foldl_from(f, acc, xs, i, n)
  if i > n then return acc end
  return foldl_from(f, f(acc, xs[i]), xs, i + 1, n)
end

---Fold from the left (Haskell: `foldl f z xs`).
---@generic A, B
---@param f fun(acc: B, a: A): B
---@param z B
---@param xs A[]
---@return B
function Seq.foldl(f, z, xs) return foldl_from(f, z, xs, 1, #xs) end

---Fold from the right (Haskell: `foldr f z xs`). The fold is strict.
---@generic A, B
---@param f fun(a: A, acc: B): B
---@param z B
---@param xs A[]
---@return B
function Seq.foldr(f, z, xs) return Seq.foldl(F.flip(f), z, Seq.reverse(xs)) end

-- Derived -----------------------------------------------------------------------------------------

---Return the elements of `xs` in the opposite order.
---@generic A
---@param xs A[]
---@return A[]
function Seq.reverse(xs)
  return Seq.unfold(function(i)
    if i < 1 then return nil end
    return xs[i], i - 1
  end, #xs)
end

---@generic A, B
---@param f fun(a: A): B
---@param out B[] # A local accumulator (rule A2).
---@param xs A[]
---@param i integer
---@param n integer
---@return B[]
local function map_into(f, out, xs, i, n)
  if i > n then return out end
  out[i] = f(xs[i])
  return map_into(f, out, xs, i + 1, n)
end

---Apply `f` to each element. `f` must not return `nil`, because a `nil` makes a hole.
---@generic A, B
---@param f fun(a: A): B
---@param xs A[]
---@return B[]
function Seq.map(f, xs) return map_into(f, {}, xs, 1, #xs) end

---@generic A, B
---@param f fun(a: A, i: integer): B
---@param out B[] # A local accumulator (rule A2).
---@param xs A[]
---@param i integer
---@param n integer
---@return B[]
local function imap_into(f, out, xs, i, n)
  if i > n then return out end
  out[i] = f(xs[i], i)
  return imap_into(f, out, xs, i + 1, n)
end

---Apply `f` to each element and its index. `f` must not return `nil`.
---@generic A, B
---@param f fun(a: A, i: integer): B
---@param xs A[]
---@return B[]
function Seq.imap(f, xs) return imap_into(f, {}, xs, 1, #xs) end

---@generic A, X, B
---@param f fun(a: A, x: X): B
---@param x X
---@param out B[] # A local accumulator (rule A2).
---@param xs A[]
---@param i integer
---@param n integer
---@return B[]
local function map_with_into(f, x, out, xs, i, n)
  if i > n then return out end
  out[i] = f(xs[i], x)
  return map_with_into(f, x, out, xs, i + 1, n)
end

---Do `map(function(a) return f(a, x) end, xs)` without the closure: `x` goes to `f` as the second
---argument. Use it on a hot path (see Primitives). `f` must not return `nil`.
---@generic A, X, B
---@param f fun(a: A, x: X): B
---@param x X
---@param xs A[]
---@return B[]
function Seq.map_with(f, x, xs) return map_with_into(f, x, {}, xs, 1, #xs) end

---@generic A, X, B
---@param f fun(a: A, i: integer, x: X): B
---@param x X
---@param out B[] # A local accumulator (rule A2).
---@param xs A[]
---@param i integer
---@param n integer
---@return B[]
local function imap_with_into(f, x, out, xs, i, n)
  if i > n then return out end
  out[i] = f(xs[i], i, x)
  return imap_with_into(f, x, out, xs, i + 1, n)
end

---Do `imap(function(a, i) return f(a, i, x) end, xs)` without the closure. `f` must not return
---`nil`.
---@generic A, X, B
---@param f fun(a: A, i: integer, x: X): B
---@param x X
---@param xs A[]
---@return B[]
function Seq.imap_with(f, x, xs) return imap_with_into(f, x, {}, xs, 1, #xs) end

---@generic A, B
---@param f fun(a: A): B[]
---@param out B[] # A local accumulator (rule A2).
---@param xs A[]
---@param i integer
---@param n integer
---@return B[]
local function flat_map_into(f, out, xs, i, n)
  if i > n then return out end
  return flat_map_into(f, append_into(out, f(xs[i])), xs, i + 1, n)
end

---Apply `f` to each element and join the lists (Haskell: `concatMap`, the `>>=` of the list
---monad). With it, a function can give zero, one or many results (nondeterminism).
---@generic A, B
---@param f fun(a: A): B[]
---@param xs A[]
---@return B[]
function Seq.flat_map(f, xs) return flat_map_into(f, {}, xs, 1, #xs) end

---@generic A
---@param p fun(a: A): boolean
---@param out A[] # A local accumulator (rule A2).
---@param j integer # The next index to write in `out`.
---@param xs A[]
---@param i integer
---@param n integer
---@return A[]
local function filter_into(p, out, j, xs, i, n)
  if i > n then return out end
  local a = xs[i]
  if not p(a) then return filter_into(p, out, j, xs, i + 1, n) end
  out[j] = a
  return filter_into(p, out, j + 1, xs, i + 1, n)
end

---Keep only the elements that satisfy `p`.
---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@return A[]
function Seq.filter(p, xs) return filter_into(p, {}, 1, xs, 1, #xs) end

---Copy `xs[i..last]` to `out[i - offset ..]`.
---@generic A
---@param out A[] # A local accumulator (rule A2).
---@param xs A[]
---@param offset integer
---@param i integer
---@param last integer
---@return A[]
local function copy_range(out, xs, offset, i, last)
  if i > last then return out end
  out[i - offset] = xs[i]
  return copy_range(out, xs, offset, i + 1, last)
end

---Return the first `n` elements (all elements if `xs` is shorter).
---@generic A
---@param n integer
---@param xs A[]
---@return A[]
function Seq.take(n, xs) return copy_range({}, xs, 0, 1, math.min(n, #xs)) end

---Return the elements after the first `n` (an empty list if `xs` is shorter).
---@generic A
---@param n integer
---@param xs A[]
---@return A[]
function Seq.drop(n, xs)
  local k = math.max(n, 0)
  return copy_range({}, xs, k, k + 1, #xs)
end

---Join a list of lists into one list (Haskell: `concat`, the `join` of the list monad).
---@generic A
---@param xss A[][]
---@return A[]
function Seq.join(xss) return flat_map_into(F.id, {}, xss, 1, #xss) end

---Return the elements of `xs`, then the elements of `ys`.
---@generic A
---@param xs A[]
---@param ys A[]
---@return A[]
function Seq.concat(xs, ys) return append_into(append_into({}, xs), ys) end

---@generic A, B, C
---@param f fun(a: A, b: B): C
---@param out C[] # A local accumulator (rule A2).
---@param xs A[]
---@param ys B[]
---@param i integer
---@param n integer
---@return C[]
local function zip_into(f, out, xs, ys, i, n)
  if i > n then return out end
  out[i] = f(xs[i], ys[i])
  return zip_into(f, out, xs, ys, i + 1, n)
end

---Apply `f` to the pairs of elements at the same index. The result has the length of the shorter
---list.
---@generic A, B, C
---@param f fun(a: A, b: B): C
---@param xs A[]
---@param ys B[]
---@return C[]
function Seq.zip_with(f, xs, ys) return zip_into(f, {}, xs, ys, 1, math.min(#xs, #ys)) end

---Make the pairs of elements at the same index. The result has the length of the shorter list.
---@generic A, B
---@param xs A[]
---@param ys B[]
---@return [A, B][]
function Seq.zip(xs, ys)
  return Seq.zip_with(function(a, b) return { a, b } end, xs, ys)
end

---The index of the first element of `xs[i..n]` that satisfies `p`, or `nil` (private: `any` uses
---it without an allocation).
---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@param i integer
---@param n integer
---@return integer | nil
local function find_from(p, xs, i, n)
  if i > n then return nil end
  if p(xs[i]) then return i end
  return find_from(p, xs, i + 1, n)
end

---Return the index of the first element that satisfies `p`, or `Nothing`.
---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@return Maybe<integer>
function Seq.find_index(p, xs) return Maybe.of_nil(find_from(p, xs, 1, #xs)) end

---Return the first element that satisfies `p`, or `Nothing` (OCaml: `List.find_opt`).
---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@return Maybe<A>
function Seq.find(p, xs) return Maybe.find(p, xs) end

---Return `true` if an element satisfies `p`. It stops at the first such element.
---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@return boolean
function Seq.any(p, xs) return find_from(p, xs, 1, #xs) ~= nil end

---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@param i integer
---@param n integer
---@return boolean
local function all_from(p, xs, i, n)
  if i > n then return true end
  if not p(xs[i]) then return false end
  return all_from(p, xs, i + 1, n)
end

---Return `true` if each element satisfies `p`. `all` of an empty list is `true`.
---@generic A
---@param p fun(a: A): boolean
---@param xs A[]
---@return boolean
function Seq.all(p, xs) return all_from(p, xs, 1, #xs) end

-- Sorting (a stable merge sort; the input does not change) ---------------------------------------

---Merge two sorted lists into one sorted list.
---@generic A
---@param lt fun(a: A, b: A): boolean
---@param a A[]
---@param b A[]
---@return A[]
local function merge(lt, a, b)
  local na, nb, out = #a, #b, {}
  ---@param i integer # The next index in `a`.
  ---@param j integer # The next index in `b`.
  ---@return boolean
  local function done(i, j) return i > na and j > nb end
  ---Move one element to `out[k]`, from `a` or from `b`.
  ---@param i integer
  ---@param j integer
  ---@param k integer # The next index to write in `out`.
  ---@return integer, integer, integer
  local function step(i, j, k)
    -- Take from `b` only if it is strictly less: of two equal elements, the left one goes first,
    -- so the sort is stable.
    if j > nb or (i <= na and not lt(b[j], a[i])) then
      out[k] = a[i]
      return i + 1, j, k + 1
    end
    out[k] = b[j]
    return i, j + 1, k + 1
  end
  F.until_(done, step, 1, 1, 1)
  return out
end

---Sort `xs[lo..hi]`. The recursion is not a tail call, but its depth is at most `log2(n)`.
---@generic A
---@param lt fun(a: A, b: A): boolean
---@param xs A[]
---@param lo integer
---@param hi integer
---@return A[]
local function msort(lt, xs, lo, hi)
  if lo > hi then return {} end
  if lo == hi then return { xs[lo] } end
  local mid = math.floor((lo + hi) / 2)
  return merge(lt, msort(lt, xs, lo, mid), msort(lt, xs, mid + 1, hi))
end

---Sort `xs` with the strict order `lt`. The sort is stable.
---@generic A
---@param lt fun(a: A, b: A): boolean
---@param xs A[]
---@return A[]
function Seq.sort_with(lt, xs) return msort(lt, xs, 1, #xs) end

---Sort `xs` by `key`. The sort is stable, and it computes the key one time for each element. It
---compares the keys with `<`, so all keys must be numbers, or all keys must be strings.
---@generic A, K : number|string
---@param key fun(a: A): K
---@param xs A[]
---@return A[]
function Seq.sort_by(key, xs)
  local decorated = Seq.map(function(x) return { key(x), x } end, xs)
  local sorted = Seq.sort_with(function(p, q) return p[1] < q[1] end, decorated)
  return Seq.map(function(p) return p[2] end, sorted)
end

-- Effects -----------------------------------------------------------------------------------------

---@generic A
---@param f fun(a: A): any # any: result ignored
---@param xs A[]
---@param i integer
---@param n integer
---@return nil
local function iter_from(f, xs, i, n)
  if i > n then return end
  f(xs[i])
  return iter_from(f, xs, i + 1, n)
end

---Do the effect `f` for each element, from left to right. The results of `f` are ignored (OCaml:
---`List.iter`; Haskell: `mapM_`).
---@generic A
---@param f fun(a: A): any # any: result ignored
---@param xs A[]
---@return nil
function Seq.iter(f, xs) return iter_from(f, xs, 1, #xs) end

---@type GRIM.base.Seq
return F.immutable(Seq)
