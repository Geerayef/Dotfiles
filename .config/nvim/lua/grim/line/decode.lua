--- ~ Decoders: parse untrusted option tables into typed, total values ----------------------- ~ ---
---
---A decoder `GRIM.line.Decode.t<T>` maps any value (and the path it was found at) to either the
---decoded `T` or the list of ALL problems found ("parse, don't validate"). Composition is
---applicative, not monadic: `record` and `list` decode every child and concatenate their
---errors, so one pass reports every mistake. Defaults are part of the decoder (`default`), so
---decoding a partial table also completes it; records reject unknown keys (typos).
---
---```lua
---local group = D.record({
---  ljust = D.default(false, D.bool),
---  min = D.default(0, D.int),
---  max = D.default(0, D.int),
---})
---D.run(group, "opts", { min = "x", mxa = 1 })
----- Left { "opts.min: expected an integer, got string \"x\"", "opts.mxa: unknown key" }
---```

---@alias GRIM.line.Decode.t<T> fun(x: any, path: string): Either<string[], T>

---@class GRIM.line.Decode
local D = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")

-- Errors ------------------------------------------------------------------------------------------

---@param x any
---@return string
local function describe(x)
  local t = type(x)
  if t == "string" or t == "number" or t == "boolean" then return t .. " " .. vim.inspect(x) end
  return t
end

---@param path string
---@param msg string
---@return Left<string[]>
local function fail(path, msg) return Either.left({ path .. ": " .. msg }) end

---Applicative combination (`Validation`): `Right` of all values iff no `Left`, else the
---concatenation of every `Left`'s errors, in order.
---@param es Either<string[], any>[]
---@return Either<string[], any[]>
local function collect(es)
  local errs, vals = Either.partition(es)
  if #errs == 0 then return Either.right(vals) end
  return Either.left(Seq.flat_map(F.id, errs))
end

-- Primitives --------------------------------------------------------------------------------------

---Accept any present value satisfying `p`; `what` names the expectation in errors.
---@generic T
---@param what string
---@param p fun(x: any): boolean
---@return GRIM.line.Decode.t<T>
function D.pred(what, p)
  return function(x, path)
    if x == nil then return fail(path, "missing; expected " .. what) end
    if p(x) then return Either.right(x) end
    return fail(path, "expected " .. what .. ", got " .. describe(x))
  end
end

---@param t string
---@return fun(x: any): boolean
local function of_type(t)
  return function(x) return type(x) == t end
end

---@type GRIM.line.Decode.t<any>
D.any = D.pred("a value", F.const(true))

---@type GRIM.line.Decode.t<string>
D.string = D.pred("a string", of_type("string"))

---@type GRIM.line.Decode.t<boolean>
D.bool = D.pred("a boolean", of_type("boolean"))

---@type GRIM.line.Decode.t<integer>
D.int = D.pred("an integer", function(x) return type(x) == "number" and x == math.floor(x) end)

---@type GRIM.line.Decode.t<function>
D.func = D.pred("a function", vim.is_callable)

---@type GRIM.line.Decode.t<table>
D.table = D.pred("a table", of_type("table"))

-- Combinators -------------------------------------------------------------------------------------

---Absent ⇒ `v` (not decoded: defaults are trusted); present ⇒ `d`.
---@generic T
---@param v T
---@param d GRIM.line.Decode.t<T>
---@return GRIM.line.Decode.t<T>
function D.default(v, d)
  return function(x, path)
    if x == nil then return Either.right(v) end
    return d(x, path)
  end
end

---Absent ⇒ `Nothing`; present ⇒ `Just` of `d`'s result.
---@generic T
---@param d GRIM.line.Decode.t<T>
---@return GRIM.line.Decode.t<Maybe<T>>
function D.maybe(d)
  local absent = Either.right(Maybe.nothing())
  return function(x, path)
    if x == nil then return absent end
    return Either.map(Maybe.just, d(x, path))
  end
end

---Functor map over the decoded value.
---@generic A, B
---@param f fun(a: A): B
---@param d GRIM.line.Decode.t<A>
---@return GRIM.line.Decode.t<B>
function D.map(f, d)
  return function(x, path) return Either.map(f, d(x, path)) end
end

---@param x any
---@return boolean
local function plist(x) return type(x) == "table" and vim.islist(x) end

local list_shape = D.pred("a list", plist)

---Homogeneous list (empty allowed); every element is decoded, errors carry `path[i]`.
---@generic T
---@param d GRIM.line.Decode.t<T>
---@return GRIM.line.Decode.t<T[]>
function D.list(d)
  return function(x, path)
    return Either.bind(function(xs)
      return Either.map(
        F.freeze,
        collect(Seq.imap(function(v, i) return d(v, path .. "[" .. i .. "]") end, xs))
      )
    end, list_shape(x, path))
  end
end

local record_shape = D.pred("a table", of_type("table"))

---Shared absent record: decoding `nil` as a record decodes `{}` (every field defaulted).
local EMPTY = F.freeze({})

---Keys of `t` absent from `fields`, stringified and sorted (foreign keys may be unorderable).
---@param fields table<string, any>
---@param t table
---@return string[]
local function unknown_keys(fields, t)
  return Seq.sort_with(
    function(a, b) return a < b end,
    Map.fold_while(function(out, _, k)
      if fields[k] == nil then out[#out + 1] = tostring(k) end
      return out
    end, {}, t)
  )
end

---Record with exactly the keys of `fields` (each decoded by its decoder); unknown keys are
---errors. An absent record decodes as `{}`, so nested all-default records may be omitted.
---@generic T
---@param fields table<string, GRIM.line.Decode.t<any>>
---@return GRIM.line.Decode.t<T>
function D.record(fields)
  local names = Map.keys(fields)
  return function(x, path)
    return Either.bind(function(t)
      local unknown = Seq.map(
        function(k) return path .. "." .. k .. ": unknown key" end,
        unknown_keys(fields, t)
      )
      local decoded =
        collect(Seq.map(function(k) return fields[k](t[k], path .. "." .. k) end, names))
      local errs = Seq.concat(unknown, Either.either(F.id, F.const({}), decoded))
      if #errs > 0 then return Either.left(errs) end
      return Either.map(
        function(vs) return F.freeze(Map.from_entries(Seq.zip(names, vs))) end,
        decoded
      )
    end, record_shape(x == nil and EMPTY or x, path))
  end
end

-- Eliminators -------------------------------------------------------------------------------------

---Combine independently decoded results: `Right` of all values iff none failed, else every
---error, in order (the `Validation` applicative's `sequenceA`).
---@param es Either<string[], any>[]
---@return Either<string[], any[]>
function D.all(es) return collect(es) end

---Decode `x` found at `path` (e.g. `"opts"`).
---@generic T
---@param d GRIM.line.Decode.t<T>
---@param path string
---@param x any
---@return Either<string[], T>
function D.run(d, path, x) return d(x, path) end

---Decode or raise (all errors in one message): for constructors whose callers are trusted
---configuration code (the raise is caught and reported at the `setup` boundary).
---@generic T
---@param d GRIM.line.Decode.t<T>
---@param path string
---@param x any
---@return T
function D.expect(d, path, x)
  return Either.from_right_with(
    function(errs) error("invalid options: " .. table.concat(errs, "; "), 0) end,
    d(x, path)
  )
end

---@type GRIM.line.Decode
return F.immutable(D)
