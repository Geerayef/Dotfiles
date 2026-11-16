--- ~ Map: operations on tables with keys ---------------------------------------------------- ~ ---
---
---Each function returns a new table and does not change its arguments (Haskell: `Data.Map`). The
---order of `pairs` is not specified, so each function that gives a list (`keys`, `values`,
---`entries`) sorts the keys first. Thus the result is always the same.
---
---```lua
---Map.keys({ b = 1, a = 2 })                 -- { "a", "b" }
---Map.merge({ a = 1, b = 2 }, { b = 3 })     -- { a = 1, b = 3 }
---Map.map_values(function(v) return v * 2 end, { a = 1 }) -- { a = 2 }
---```
---@class GRIM.base.Map
local Map = {}

local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")

-- Primitives --------------------------------------------------------------------------------------

---Fold `f` over the entries of `t`, with `next`. If `f` returns `true` as its second result, the
---fold stops. The order of the entries is not specified, so the result of `f` must not depend on
---it. `f` must not change `t`. The arguments are in the order of `Seq.fold_while` (the value
---first, the key last).
---@generic K, V, B
---@param f fun(acc: B, v: V, k: K): B, boolean | nil
---@param z B
---@param t table<K, V>
---@return B
function Map.fold_while(f, z, t)
  ---@param _ unknown # The key, then the accumulator (both ignored).
  ---@param halt boolean
  ---@return boolean
  local function done(_, _, halt) return halt end
  ---Fold the entry after the key `k` (the first entry for `nil`).
  ---@param k any # any: closure: no generic scope
  ---@param acc any # any: closure: no generic scope
  ---@return any, any, boolean # The key, the accumulator, and `true` to stop. (any: closure: no generic scope)
  local function step(k, acc)
    local k2, v = next(t, k)
    if k2 == nil then return nil, acc, true end
    local acc2, halt = f(acc, v, k2)
    return k2, acc2, halt or false
  end
  local _, acc = F.until_(done, step, nil, z, false)
  return acc
end

---A total order of keys, so that a sort always gives the same result: first by the name of the
---type, then by the value. A table, a function or a userdata has no order: it raises an error.
---@param a unknown # A key.
---@param b unknown # A key.
---@return boolean
local function key_lt(a, b)
  local ta, tb = type(a), type(b)
  if ta ~= tb then return ta < tb end
  if ta == "boolean" then return (not a) and b end
  if ta == "number" or ta == "string" then return a < b end
  error("map: unorderable key of type " .. ta, 3)
end

-- Folds -------------------------------------------------------------------------------------------

---Fold `f` over the entries of `t`; `f` also gets the key (Haskell: `foldlWithKey`). The order
---is not specified.
---@see GRIM.base.Map.fold_while
---@generic K, V, B
---@param f fun(acc: B, v: V, k: K): B
---@param z B
---@param t table<K, V>
---@return B
function Map.fold_with_key(f, z, t)
  return Map.fold_while(function(out, v, k) return f(out, v, k), false end, z, t)
end

-- Derived -----------------------------------------------------------------------------------------

---Return the keys of `t`, sorted.
---@generic K, V
---@param t table<K, V>
---@return K[] # Sorted, so the order is always the same.
function Map.keys(t)
  local ks = Map.fold_while(function(out, _, k)
    out[#out + 1] = k
    return out
  end, {}, t)
  return Seq.sort_with(key_lt, ks)
end

---Return the values of `t`, in the order of the sorted keys.
---@generic K, V
---@param t table<K, V>
---@return V[]
function Map.values(t)
  return Seq.map(function(k) return t[k] end, Map.keys(t))
end

---Return the `{ key, value }` pairs of `t`, in the order of the sorted keys.
---@generic K, V
---@param t table<K, V>
---@return [K, V][]
function Map.entries(t)
  return Seq.map(function(k) return { k, t[k] } end, Map.keys(t))
end

---Make a table from `{ key, value }` pairs (the inverse of `entries`). If a key occurs two
---times, the later pair wins.
---@generic K, V
---@param es [K, V][]
---@return table<K, V>
function Map.from_entries(es)
  return Seq.foldl(function(out, e)
    out[e[1]] = e[2]
    return out
  end, {}, es)
end

---Apply `f` to each value. `f` must not return `nil`, because a `nil` value removes the key.
---@generic K, A, B
---@param f fun(a: A): B
---@param t table<K, A>
---@return table<K, B>
function Map.map_values(f, t)
  return Map.fold_while(function(out, v, k)
    out[k] = f(v)
    return out
  end, {}, t)
end

---Keep only the entries whose value satisfies `p`.
---@generic K, V
---@param p fun(v: V): boolean
---@param t table<K, V>
---@return table<K, V>
function Map.filter_values(p, t)
  return Map.fold_while(function(out, v, k)
    if p(v) then out[k] = v end
    return out
  end, {}, t)
end

---The step of `merge`: put `v` at `k` in `out`. (A local accumulator, rule A2.)
---@generic K, V
---@param out table<K, V>  # Changed. Only the fold that made it has it.
---@param v V
---@param k K
---@return table<K, V>
local function assign(out, v, k)
  out[k] = v
  return out
end

---Merge two tables. The merge is shallow, and `b` wins: a key of `b` replaces the same key of
---`a`.
---@generic K1, V1, K2, V2
---@param a table<K1, V1>
---@param b table<K2, V2>
---@return table<K1|K2, V1|V2>
function Map.merge(a, b) return Map.fold_while(assign, Map.fold_while(assign, {}, a), b) end

---Merge a list of tables; a later table wins. The time is linear in the total size. (A sequence
---of `merge` calls copies again for each table.)
---@generic K, V
---@param ts table<K, V>[]
---@return table<K, V>
function Map.merge_all(ts)
  return Seq.foldl(function(out, t) return Map.fold_while(assign, out, t) end, {}, ts)
end

---Keep only the keys in `ks`. A key of `ks` that `t` does not have is ignored.
---@generic K, V
---@param ks K[]
---@param t table<K, V>
---@return table<K, V>
function Map.pick(ks, t)
  return Seq.foldl(function(out, k)
    local v = t[k]
    if v ~= nil then out[k] = v end
    return out
  end, {}, ks)
end

---Remove the keys in `ks`.
---@generic K, V
---@param ks K[]
---@param t table<K, V>
---@return table<K, V>
function Map.omit(ks, t)
  local dropped = Seq.foldl(function(s, k)
    s[k] = true
    return s
  end, {}, ks)
  return Map.fold_while(function(out, v, k)
    if not dropped[k] then out[k] = v end
    return out
  end, {}, t)
end

-- Persistent updates ------------------------------------------------------------------------------
--
-- These functions do not change `t`. They return a new table, or `t` itself when nothing changes.
-- (Haskell: `Data.Map.insert` and `Data.Map.delete`. The table is copied, so each call takes time
-- in proportion to the size of `t`: use them for small maps, off the hot path.)

---The empty map. It is frozen, so all users can share it.
Map.EMPTY = F.immutable({})

---Return a copy of `t` in which `k` maps to `v`.
---@generic K, V
---@param k K
---@param v V # Must not be `nil`.
---@param t table<K, V>
---@return table<K, V>
function Map.insert(k, v, t) return Map.merge(t, { [k] = v }) end

---Return a copy of `t` without the key `k`. If `t` has no key `k`, return `t` itself.
---@generic K, V
---@param k K
---@param t table<K, V>
---@return table<K, V>
function Map.delete(k, t)
  if t[k] == nil then return t end
  return Map.omit({ k }, t)
end

-- Lookup ------------------------------------------------------------------------------------------

---Follow the keys of `path` from `t` and return the value at the end. Return `Nothing` if a step
---finds no value, or finds a value that is not a table. An empty `path` gives `Just t`.
---
---```lua
---Map.get_in({ "a", "b" }, { a = { b = 1 } }) -- Just 1
---Map.get_in({ "a", "b" }, { a = 7 })        -- Nothing
---```
---@param path (string|integer)[]
---@param t unknown
---@return Maybe<unknown>
function Map.get_in(path, t)
  return Seq.foldl(function(m, k)
    return Maybe.bind(function(x)
      if type(x) ~= "table" then return Maybe.nothing() end
      return Maybe.of_nil(x[k])
    end, m)
  end, Maybe.of_nil(t), path)
end

---@type GRIM.base.Map
return F.immutable(Map)
