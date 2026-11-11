--- ~ Components: Reader<E, Maybe<Fmt.t>> and their combinators ------------------------------ ~ ---
---
---A component reads an immutable render environment `E` (a `GRIM.line.Env` extension) and
---yields `Just` a fragment or `Nothing` (absent ⇒ contributes neither text nor separator).
---Every combinator is pure; staging (allocation) happens at construction, not per render.

---@alias GRIM.line.Component.t<E> fun(env: E): Maybe<GRIM.line.Fmt.t>

---@class GRIM.line.Component
local C = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")

-- Constructors ------------------------------------------------------------------------------------

---@param s string
---@return boolean
local function nonempty(s) return s ~= "" end

---Constant fragment (the `Just` is allocated once).
---@param s GRIM.line.Fmt.t
---@return GRIM.line.Component.t<any>
function C.const(s) return F.const(Maybe.just(s)) end

---Lift a text-producing reader; `""` ⇒ `Nothing`; the text is `%`-escaped.
---@generic E
---@param f fun(env: E): string
---@return GRIM.line.Component.t<E>
function C.text(f)
  return function(env) return Maybe.map(Fmt.text, Maybe.of_pred(nonempty, f(env))) end
end

---Lift a trusted-format reader; `""` ⇒ `Nothing`; NOT escaped.
---@generic E
---@param f fun(env: E): GRIM.line.Fmt.t
---@return GRIM.line.Component.t<E>
function C.raw(f)
  return function(env) return Maybe.of_pred(nonempty, f(env)) end
end

-- Functor / Alternative ---------------------------------------------------------------------------

---Functor map over the fragment.
---@generic E
---@param f fun(s: GRIM.line.Fmt.t): GRIM.line.Fmt.t
---@param c GRIM.line.Component.t<E>
---@return GRIM.line.Component.t<E>
function C.map(f, c)
  return function(env) return Maybe.map(f, c(env)) end
end

---Run `c` only where `p` holds (guard).
---@generic E
---@param p fun(env: E): boolean
---@param c GRIM.line.Component.t<E>
---@return GRIM.line.Component.t<E>
function C.when(p, c)
  return function(env)
    if p(env) then return c(env) end
    return Maybe.nothing()
  end
end

---Alternative: the first `Just`, left to right; later components are NOT run.
---@generic E
---@param cs GRIM.line.Component.t<E>[]
---@return GRIM.line.Component.t<E>
function C.alt(cs)
  return function(env)
    return Seq.fold_while(function(_, c)
      local m = c(env)
      return m, Maybe.is_just(m)
    end, Maybe.nothing(), cs)
  end
end

-- Monoidal composition ----------------------------------------------------------------------------

---Present fragments joined by `joint` (Haskell `intercalate`); `Nothing` iff all are absent.
---@generic E
---@param joint GRIM.line.Fmt.t
---@param cs GRIM.line.Component.t<E>[]
---@return GRIM.line.Component.t<E>
function C.cat(joint, cs)
  return function(env)
    local parts = Maybe.map_maybes(function(c) return c(env) end, cs)
    if #parts == 0 then return Maybe.nothing() end
    return Maybe.just(table.concat(parts, joint))
  end
end

---Width group `%-{min}.{max}(...%)`: always present (an empty group still pads to `min`).
---An unbounded group is the identity: `c` itself is returned.
---@generic E
---@param g GRIM.line.Fmt.Group
---@param c GRIM.line.Component.t<E>
---@return GRIM.line.Component.t<E>
function C.group(g, c)
  local wrap = Fmt.group(g)
  if wrap == F.id then return c end
  return function(env) return Maybe.just(wrap(Maybe.from_maybe("", c(env)))) end
end

-- Robustness --------------------------------------------------------------------------------------

---@param x any
---@return boolean
local function pstring(x) return type(x) == "string" end

---A well-formed result: a `Maybe` whose payload, if any, is a string.
---@param m any
---@return boolean
local function presult(m) return Maybe.is_maybe(m) and Maybe.is_nothing_or(pstring, m) end

---@param name string
---@return fun(err: any): Maybe<GRIM.line.Fmt.t>
local function report(name)
  return function(err)
    vim.schedule(
      function()
        vim.notify_once(
          string.format("GRIM.line: component %q failed: %s", name, tostring(err)),
          vim.log.levels.WARN
        )
      end
    )
    return Maybe.nothing()
  end
end

---Isolate a foreign/user component: an error, or a result other than `Maybe<string>`,
---becomes `Nothing` (reported once, asynchronously: rendering runs under textlock).
---@generic E
---@param name string
---@param c GRIM.line.Component.t<E>
---@return GRIM.line.Component.t<E>
function C.guard(name, c)
  local fail = report(name)
  local function check(m)
    if presult(m) then return m end
    return fail("result is not a Maybe<string>: " .. vim.inspect(m))
  end
  return function(env) return Either.either(fail, check, Either.try(c, env)) end
end

-- Eliminator --------------------------------------------------------------------------------------

---Lower a component to its text (`""` when absent).
---@generic E
---@param c GRIM.line.Component.t<E>
---@param env E
---@return GRIM.line.Fmt.t
function C.run(c, env) return Maybe.from_maybe("", c(env)) end

---@type GRIM.line.Component
return F.immutable(C)
