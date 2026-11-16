--- ~ Match: dispatch on a tag --------------------------------------------------------------- ~ ---
---
---A case table maps each tag of a closed union to a function. Lua has no exhaustiveness check, so
---`total` and `tagged` examine the table one time, when you make the dispatch. A tag without a
---case, and a case without a tag (a typo), are errors at construction, not at the first call.
---  - `total` dispatches on a tag value: `total(tags, cases)(d, ...)` calls `cases[d](d, ...)`.
---  - `tagged` dispatches on the field `tag` of a record (a variant of a tagged union):
---    `tagged(tags, cases)(x, ...)` calls `cases[x.tag](x, ...)`. Use it for the inputs of a
---    machine (`step`) and for the outputs of an interpreter (`run`).
---  - `match` is the partial form: a missing case gives `Nothing`.
---
---```lua
---local area = Match.tagged({ "circle", "square" }, {
---  circle = function(c) return math.pi * c.r * c.r end,
---  square = function(q) return q.a * q.a end,
---})
---area({ tag = "square", a = 3 }) -- 9
---```
---@class GRIM.base.Match
local Match = {}

local Map = require("grim.base.map")
local Maybe = require("grim.base.monad").maybe
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---A case table: for each tag `d`, the function that handles it. The function gets the tag and the
---other arguments of the dispatch, and gives an `R`.
---@alias GRIM.base.Match.Case<D, R> table<D, (fun(d: D, ...: any): R)> # any: variadic

---A case table for `tagged`: for each tag, the function that handles the variant with this tag.
---The function gets the variant and the other arguments of the dispatch, and gives an `R`.
---@alias GRIM.base.Match.Tagged<T, R> table<string, (fun(x: T, ...: any): R)> # any: variadic

-- Construction ------------------------------------------------------------------------------------

---Raise an error at the caller of `who` (an invariant of construction, rule A4) if `cases` has no
---case for a tag of `tags`, or has a case for a key that is not in `tags`.
---@param who string # `"Match.total"` or `"Match.tagged"`.
---@param tags any[] # any: heterogeneous
---@param cases table # The case table.
---@return nil
local function check(who, tags, cases)
  local missing = Seq.filter(function(t) return cases[t] == nil end, tags)
  if #missing > 0 then error(who .. ": missing case for " .. vim.inspect(missing[1]), 3) end
  local known = Map.from_entries(Seq.map(function(t) return { t, true } end, tags))
  local extra = Seq.filter(function(k) return known[k] == nil end, Map.keys(cases))
  if #extra > 0 then error(who .. ": case without a tag: " .. vim.inspect(extra[1]), 3) end
end

-- Dispatch ----------------------------------------------------------------------------------------

---Make a total dispatch over `tags`. If `cases` has no case for a tag, or has a case that is not a
---tag of `tags`, raise an error now (an invariant of construction, rule A4). The dispatch raises an
---error for a tag that is not in `cases`.
---@generic D, R
---@param tags D[] # All tags of the union.
---@param cases GRIM.base.Match.Case<D, R>
---@return fun(d: D, ...: any): R, ... # any: variadic (also the other results of the case)
function Match.total(tags, cases)
  check("Match.total", tags, cases)
  return function(d, ...)
    local case = cases[d]
    if case == nil then error("Match.total: unhandled " .. vim.inspect(d), 2) end
    return case(d, ...)
  end
end

---Make a total dispatch on the field `tag` of a record: `tagged(tags, cases)(x, ...)` calls
---`cases[x.tag](x, ...)`. The record comes first; the other arguments go to the case unchanged.
---
---Construction raises an error if `cases` has no case for a tag of `tags`, or has a case that is
---not a tag of `tags` (rule A4). A call raises an error if `x.tag` has no case (also for `nil`): no
---input falls through to a default case.
---
---`tags` is the runtime copy of the union type: keep it beside the type, as a constant. The case
---table cannot give each case its own variant type (LuaCATS has no indexed types), so annotate each
---case function with its variant.
---
---```lua
---local dispatch = Match.tagged(TAGS, { attach = on_attach, wipe = on_wipe })
---local function step(s, i) return dispatch(i, s, env) end -- a case is `(variant, state, env)`
---```
---@generic T: { tag: string }, R
---@param tags string[] # All tags of the union.
---@param cases GRIM.base.Match.Tagged<T, R>
---@return fun(x: T, ...: any): R, ... # any: variadic (also the other results of the case)
function Match.tagged(tags, cases)
  check("Match.tagged", tags, cases)
  return function(x, ...)
    local case = cases[x.tag]
    if case == nil then error("Match.tagged: unhandled tag " .. vim.inspect(x.tag), 2) end
    return case(x, ...)
  end
end

---Apply the case of `d`, and return its result as `Just`. If `cases` has no case for `d`, return
---`Nothing`. Each case is a pure function of `d`. `match` does not raise an error.
---@generic A, D
---@param d D # The tag (a value, for example the field `tag` of a record).
---@param cases GRIM.base.Match.Case<D, A>
---@return Maybe<A>
function Match.match(d, cases)
  local case = cases[d]
  if case == nil then return Maybe.nothing() end
  return Maybe.just(case(d))
end

---@type GRIM.base.Match
return require("grim.base.func").immutable(Match)
