--- ~ Decode: parse option tables that are not trusted into typed values --------------------- ~ ---
---
---A decoder `GRIM.line.Decode.t<T>` takes a value and the path where it was found. It gives the
---decoded `T`, or the list of **all** problems ("parse, don't validate").
---
---  - **Composition is applicative**, not monadic: `record`, `fields` and `list` decode each child
---    and join their errors. So one pass reports each mistake.
---  - **Defaults** are part of the decoder (`default`): to decode a partial table also completes
---    it.
---  - `record` rejects an unknown key (a typo). `fields` ignores it (for a table that another
---    program makes).
---  - `edit` decodes a structural option: a value that replaces a default, or a function that
---    edits it. `dependent` decodes a record in which the decoder of one field depends on the
---    other fields.
---  - **When:** the lines decode their options one time, at `setup`. Data from another program is
---    decoded when it changes (`b:gitsigns_status_dict`, on `User GitSignsUpdate`), not at each
---    render.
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
---@class GRIM.line.Decode
local D = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Pred = require("grim.base.pred")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---@alias GRIM.line.Decode.t<T> fun(x: unknown, path: string): Either<string[], T>

---A value that replaces the default, or a function that edits the default (see `D.edit`).
---@alias GRIM.line.Decode.Edit<T> T | fun(default: T): T

-- Constants ---------------------------------------------------------------------------------------

---The empty table. It has two uses: an absent record decodes as it (so each field gets its
---default), and it is the empty list of errors.
local EMPTY = F.freeze({})

-- Errors ------------------------------------------------------------------------------------------

---A short description of `x` for an error: its type, and its value if it is a scalar.
---@param x unknown
---@return string
local function describe(x)
  local t = type(x)
  if t == "string" or t == "number" or t == "boolean" then return t .. " " .. vim.inspect(x) end
  return t
end

---The failure `path: msg`, with one error.
---@param path string
---@param msg string
---@return Left<string[]>
local function fail(path, msg) return Either.left({ path .. ": " .. msg }) end

---Combine results as the applicative `Validation` (Haskell: `sequenceA`): `Right` the list of all
---values if no result is a `Left`. Else `Left` the errors of all `Left`s, joined in order.
---@generic T
---@param es Either<string[], T>[]
---@return Either<string[], T[]>
local function collect(es)
  local errs, vals = Either.partition(es)
  if #errs == 0 then return Either.right(vals) end
  return Either.left(Seq.join(errs))
end

---Combine two results as the applicative `Validation` (Haskell: `liftA2`): `Right (f a b)` if both
---are `Right`. Else `Left` the errors of both, in order. (`Either.map2` stops at the first `Left`,
---so it loses the errors of `eb`.)
---@generic A, B, C
---@param f fun(a: A, b: B): C
---@param ea Either<string[], A>
---@param eb Either<string[], B>
---@return Either<string[], C>
local function map2(f, ea, eb)
  if Either.is_right(ea) and Either.is_right(eb) then
    return Either.right(f(Either.from_right(nil, ea), Either.from_right(nil, eb)))
  end
  return Either.left(Seq.concat(Either.from_left(EMPTY, ea), Either.from_left(EMPTY, eb)))
end

-- Primitives --------------------------------------------------------------------------------------

---Accept each present value that satisfies `p`. `what` names the expected value in an error.
---@generic T
---@param what string
---@param p fun(x: unknown): boolean
---@return GRIM.line.Decode.t<T>
function D.pred(what, p)
  return function(x, path)
    if x == nil then return fail(path, "missing; expected " .. what) end
    if p(x) then return Either.right(x) end
    return fail(path, "expected " .. what .. ", got " .. describe(x))
  end
end

---Accept a string.
---@type GRIM.line.Decode.t<string>
D.string = D.pred("a string", Pred.is_string)

---Accept a boolean.
---@type GRIM.line.Decode.t<boolean>
D.bool = D.pred("a boolean", Pred.is_boolean)

---Accept an integer (not NaN, not an infinity).
---@type GRIM.line.Decode.t<integer>
D.int = D.pred("an integer", Pred.is_integer)

---Accept a value that can be called.
---@type GRIM.line.Decode.t<function>
D.func = D.pred("a function", vim.is_callable)

---Accept a table.
---@type GRIM.line.Decode.t<table>
D.table = D.pred("a table", Pred.is_table)

---Accept only one of the values `xs` (compared with `==`): a closed set of choices.
---
---```lua
---D.one_of({ "devicons", "theme" })("x", "opts.palette")
----- Left { 'opts.palette: expected one of "devicons", "theme", got string "x"' }
---```
---@generic T
---@param xs T[]
---@return GRIM.line.Decode.t<T>
function D.one_of(xs)
  local set = Map.from_entries(Seq.map(function(x) return { x, true } end, xs))
  local what = "one of " .. table.concat(Seq.map(vim.inspect, xs), ", ")
  return D.pred(what, function(x) return set[x] == true end)
end

-- Combinators -------------------------------------------------------------------------------------

---Give `v` for an absent value; decode a present value with `d`. `v` is not decoded, because a
---default is trusted. This is the only rule for an absent value: `maybe`, `edit` and the record
---decoders use it.
---@generic T
---@param v T
---@param d GRIM.line.Decode.t<T>
---@return GRIM.line.Decode.t<T>
function D.default(v, d)
  local absent = Either.right(v) -- One value for all calls: an `Either` is immutable.
  return function(x, path)
    if x == nil then return absent end
    return d(x, path)
  end
end

---Apply `f` to the decoded value (Haskell: `fmap`).
---@generic A, B
---@param f fun(a: A): B
---@param d GRIM.line.Decode.t<A>
---@return GRIM.line.Decode.t<B>
local function map(f, d)
  return function(x, path) return Either.map(f, d(x, path)) end
end

---Decode with `shape`, then give its value and the path to `k`. A `Left` of `shape` stops the
---decode. (Haskell: `>>=` of `ReaderT path (Either errors)`, for a check of the shape before the
---check of the parts.)
---@generic A, B
---@param shape GRIM.line.Decode.t<A>
---@param k fun(a: A, path: string): Either<string[], B>
---@return GRIM.line.Decode.t<B>
local function shaped(shape, k)
  return function(x, path)
    return Either.bind(function(a) return k(a, path) end, shape(x, path))
  end
end

---Give `Nothing` for an absent value; decode a present value with `d`, and give `Just` the result.
---@generic T
---@param d GRIM.line.Decode.t<T>
---@return GRIM.line.Decode.t<Maybe<T>>
function D.maybe(d) return D.default(Maybe.nothing(), map(Maybe.just, d)) end

---@param x unknown
---@return boolean
local function is_list(x) return Pred.is_table(x) and vim.islist(x) end

---The shape of a list: a present list (it can be empty).
---@type GRIM.line.Decode.t<unknown[]>
local list_shape = D.pred("a list", is_list)

---The shape of a record: a table. An absent record decodes as `{}`.
---@type GRIM.line.Decode.t<table>
local record_shape = D.default(EMPTY, D.table)

---Decode a list (it can be empty). Each element is decoded with `d`; an error has the path
---`path[i]`.
---@generic T
---@param d GRIM.line.Decode.t<T>
---@return GRIM.line.Decode.t<T[]>
function D.list(d)
  return shaped(list_shape, function(xs, path)
    return Either.map(
      F.freeze,
      collect(Seq.imap(function(v, i) return d(v, path .. "[" .. i .. "]") end, xs))
    )
  end)
end

---Decode the field `k` of each name `k` of `names` with `fields[k]`. The errors come in the order
---of `names`.
---@param fields table<string, GRIM.line.Decode.t<any>> # any: heterogeneous
---@param names string[]
---@param t table
---@param path string
---@return Either<string[], table>
local function fields_of(fields, names, t, path)
  return Either.map(
    function(vs) return F.freeze(Map.from_entries(Seq.zip(names, vs))) end,
    collect(Seq.map(function(k) return fields[k](t[k], path .. "." .. k) end, names))
  )
end

---Decode an **open** record: decode each key of `fields` with its decoder, and ignore all other
---keys. Use it for a table that another program makes and that can get new keys (for example
---`b:gitsigns_status_dict`). The result contains only the keys of `fields`. An absent record
---decodes as `{}`.
---@generic T
---@param fields table<string, GRIM.line.Decode.t<any>> # any: heterogeneous
---@return GRIM.line.Decode.t<T>
function D.fields(fields)
  local names = Map.keys(fields)
  return shaped(record_shape, function(t, path) return fields_of(fields, names, t, path) end)
end

---Return the keys of `t` that are not in `known`, as sorted strings. (`Map.keys` cannot sort them:
---a key from outside can be a table, which has no order.)
---@param known table<string, unknown>
---@param t table
---@return string[]
local function unknown_keys(known, t)
  return Seq.sort_with(
    function(a, b) return a < b end,
    Seq.map(tostring, Seq.filter(function(k) return known[k] == nil end, vim.tbl_keys(t)))
  )
end

---@param k string
---@param path string
---@return string
local function unknown_key(k, path) return path .. "." .. k .. ": unknown key" end

---Add the check of a closed record to the decoder `open`: each key of the input that is not a
---key of `known` is an error. The errors of the unknown keys come first.
---@generic T
---@param known table<string, unknown>
---@param open GRIM.line.Decode.t<T>
---@return GRIM.line.Decode.t<T>
local function closed(known, open)
  return function(x, path)
    local r = open(x, path)
    if not Pred.is_table(x) then return r end
    local unknown = Seq.map_with(unknown_key, path, unknown_keys(known, x))
    if #unknown == 0 then return r end
    return Either.left(Seq.concat(unknown, Either.from_left(EMPTY, r)))
  end
end

---Decode a **closed** record: as `D.fields`, but each key that is not in `fields` is an error
---(this finds typos in user options). The errors of the unknown keys come first.
---@generic T
---@param fields table<string, GRIM.line.Decode.t<any>> # any: heterogeneous
---@return GRIM.line.Decode.t<T>
function D.record(fields) return closed(fields, D.fields(fields)) end

---Decode a `GRIM.line.Decode.Edit<T>` against `base`:
---  - absent: `base` (not decoded: a default is trusted);
---  - a function: apply it to `base`, then decode the result with `d` (an error that the function
---    raises becomes a `Left`);
---  - another value: decode it with `d`.
---
---```lua
---local d = D.edit(D.list(D.string), { "a" })
---d(nil, "p")                                                     -- Right { "a" }
---d(function(xs) return vim.list_extend({ "z" }, xs) end, "p")    -- Right { "z", "a" }
---d({ 1 }, "p")                       -- Left { 'p[1]: expected a string, got number 1' }
---```
---@generic T
---@param d GRIM.line.Decode.t<T>
---@param base T
---@return GRIM.line.Decode.t<T>
function D.edit(d, base)
  return D.default(base, function(x, path)
    if not vim.is_callable(x) then return d(x, path) end
    return Either.bind(
      function(y) return d(y, path) end,
      Either.try_with(
        function(err) return { path .. ": edit failed: " .. tostring(err) } end,
        x,
        base
      )
    )
  end)
end

---Decode a **closed** record with the fields `fields` and one more field `k`. The decoder of `k`
---depends on the other fields: it is `dep(o)`, where `o` is `Just` the decoded other fields.
---
---If the other fields do not decode, `o` is `Nothing`, and `dep` must give a decoder for this
---case too (for example from defaults). Thus `k` is decoded in all cases, and the result has
---the errors of all fields. (Monadic `bind` stops at the first failure, so it cannot do this.)
---The errors come in this order: unknown keys, the fields of `fields`, then `k`.
---
---```lua
---local d = D.dependent({ theme = THEME }, "layout", function(o)
---  return D.edit(LAYOUT, default_layout(Maybe.maybe(DEFAULT_THEME, get_theme, o)))
---end)
---```
---@generic T
---@param fields table<string, GRIM.line.Decode.t<any>> # any: heterogeneous
---@param k string
---@param dep fun(o: Maybe<table>): GRIM.line.Decode.t<any> # any: heterogeneous
---@return GRIM.line.Decode.t<T>
function D.dependent(fields, k, dep)
  local names = Map.keys(fields)
  return closed(
    Map.insert(k, true, fields),
    shaped(record_shape, function(t, path)
      local o = fields_of(fields, names, t, path)
      return map2(
        function(r, v) return F.freeze(Map.insert(k, v, r)) end,
        o,
        dep(Either.to_maybe(o))(t[k], path .. "." .. k)
      )
    end)
  )
end

-- Eliminators -------------------------------------------------------------------------------------

---Decode `x`, which was found at `path` (for example `"opts"`).
---@generic T
---@param d GRIM.line.Decode.t<T>
---@param path string
---@param x unknown
---@return Either<string[], T>
function D.run(d, path, x) return d(x, path) end

---Decode `x`, or raise one error with all problems. Use it only in constructors that trusted
---configuration code calls: the `setup` edge catches the error and reports it (rule A4 b).
---@generic T
---@param d GRIM.line.Decode.t<T>
---@param path string
---@param x unknown
---@return T
function D.expect(d, path, x)
  return Either.from_right_with(
    function(errs) error("invalid options: " .. table.concat(errs, "; "), 0) end,
    d(x, path)
  )
end

---Make the option decoder of a module of factories: `options(name, d, opts)` decodes `opts` with
---`d` at the path `prefix .. "." .. name`, or raises (see `D.expect`).
---
---```lua
---local options = D.options("status.components")
---local o = options("git", D.record({ add = D.default("+", D.string) }), opts)
---```
---@param prefix string
---@return fun<T>(name: string, d: GRIM.line.Decode.t<T>, opts: unknown): T
function D.options(prefix)
  return function(name, d, opts) return D.expect(d, prefix .. "." .. name, opts) end
end

---@type GRIM.line.Decode
return F.immutable(D)
