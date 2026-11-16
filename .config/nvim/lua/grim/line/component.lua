--- ~ Component: readers of the environment, `Reader<E, Maybe<Fmt.t>>` ----------------------- ~ ---
---
---A component reads an immutable render environment `E` (an extension of `GRIM.line.Env`). It
---gives `Just` a fragment, or `Nothing`. An absent component adds no text and no separator. Each
---combinator is pure. The combinators allocate when you make a component, not in each render
---(staging).
---
---```lua
---local cwd = C.text(function(env) return vim.fn.getcwd(env.winid) end)
---C.cat(" ", { C.const(Fmt.raw("%f")), cwd })
---```
---@class GRIM.line.Component
local C = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Maybe = require("grim.base.monad.maybe")
local Notify = require("grim.notify")
local Pred = require("grim.base.pred")

-- Types -------------------------------------------------------------------------------------------

---@alias GRIM.line.Component.t<E> fun(env: E): Maybe<GRIM.line.Fmt.t>

-- Constructors ------------------------------------------------------------------------------------

---Each value except the empty string. This is not `Pred.is_nonempty`: a result that is not a
---string must stay, so that `C.guard` reports the component that gave it.
---@type fun(x: unknown): boolean
local is_not_empty = F.negate(Pred.is_empty)

---A constant fragment. The `Just` is made one time.
---@param s GRIM.line.Fmt.t
---@generic E
---@return GRIM.line.Component.t<E>
function C.const(s) return F.const(Maybe.just(s)) end

---Make a component from a reader that gives text. `""` gives `Nothing`. Each `%` of the text is
---escaped.
---@generic E
---@param f fun(env: E): string
---@return GRIM.line.Component.t<E>
function C.text(f)
  return function(env) return Maybe.map(Fmt.text, Maybe.of_pred(is_not_empty, f(env))) end
end

---Make a component from a reader that gives a trusted format. `""` gives `Nothing`. The format
---is not escaped.
---@generic E
---@param f fun(env: E): GRIM.line.Fmt.t
---@return GRIM.line.Component.t<E>
function C.raw(f)
  return function(env) return Maybe.of_pred(is_not_empty, f(env)) end
end

-- Functor, Alternative ----------------------------------------------------------------------------

---Apply `f` to the fragment of `c` (Haskell: `fmap`).
---@generic E
---@param f fun(s: GRIM.line.Fmt.t): GRIM.line.Fmt.t
---@param c GRIM.line.Component.t<E>
---@return GRIM.line.Component.t<E>
function C.map(f, c)
  return function(env) return Maybe.map(f, c(env)) end
end

---Run `c` only if `p(env)` is true. Else give `Nothing`.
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

---Give the first `Just` of the components, from left to right (Haskell: `<|>`). The components
---after it do not run.
---@generic E
---@param cs GRIM.line.Component.t<E>[]
---@return GRIM.line.Component.t<E>
function C.alt(cs)
  return function(env) return Maybe.first_with(F.apply, env, cs) end
end

-- Monoidal composition ----------------------------------------------------------------------------

---Join the present fragments with `joint` (Haskell: `intercalate`). Give `Nothing` only if all are
---absent.
---@generic E
---@param joint GRIM.line.Fmt.t
---@param cs GRIM.line.Component.t<E>[]
---@return GRIM.line.Component.t<E>
function C.cat(joint, cs)
  return function(env)
    local parts = Maybe.map_maybes_with(F.apply, env, cs)
    if #parts == 0 then return Maybe.nothing() end
    return Maybe.just(table.concat(parts, joint))
  end
end

---Put `c` in the width group `%-{min}.{max}(...%)`. The result is always present: an empty group
---still pads to `min`. For an unbounded group, return `c` itself.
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

---Return `true` for a correct result: a `Maybe`, with a string value if it is a `Just`.
---@param m unknown
---@return boolean
local function is_result(m) return Maybe.is_maybe(m) and Maybe.is_nothing_or(Pred.is_string, m) end

---Make the handler of a failure of the component `name`: show one warning, and give `Nothing`.
---@param name string
---@return fun(err: unknown): Maybe<GRIM.line.Fmt.t>
local function report(name)
  return function(err)
    Notify.once_later(
      "warn",
      string.format("GRIM.line: component %q failed: %s", name, tostring(err))
    )
    return Maybe.nothing()
  end
end

---Isolate a component from outside (for example from the user). An error, or a result that is not
---a `Maybe<string>`, gives `Nothing`. The failure is reported one time, on the next tick, because
---a render runs under textlock.
---@generic E
---@param name string
---@param c GRIM.line.Component.t<E>
---@return GRIM.line.Component.t<E>
function C.guard(name, c)
  local fail = report(name)
  ---@param m unknown # The result of `c`.
  ---@return Maybe<GRIM.line.Fmt.t>
  local function check(m)
    if is_result(m) then return m end
    return fail("result is not a Maybe<string>: " .. vim.inspect(m))
  end
  return function(env) return Either.try_either(fail, check, c, env) end
end

-- Eliminator --------------------------------------------------------------------------------------

---Return the text of a component, or `""` if it is absent.
---@generic E
---@param c GRIM.line.Component.t<E>
---@param env E
---@return GRIM.line.Fmt.t
function C.run(c, env) return Maybe.from_maybe("", c(env)) end

---@type GRIM.line.Component
return F.immutable(C)
