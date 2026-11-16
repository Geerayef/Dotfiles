--- ~ Edge: the boundary of a line to the editor --------------------------------------------- ~ ---
---
---"Functional core, imperative shell": the modules of a line (`grim.line.status`,
---`grim.line.tab`) contain pure parts only (types, defaults, decoders and a `compile` function).
---This module is the shell. It is the one place where a line has state and reports errors:
---
---  - It keeps the compiled renderer in a `Ref`. Before `setup`, the renderer of the defaults
---    is there, so a line renders also without `setup`.
---  - `setup(opts)` decodes the options with `decode` (a `GRIM.line.Decode.t`). If they do not
---    decode, it reports all errors in one message and uses the defaults. Then it runs `start`
---    (for example to define highlight groups), compiles the configuration and puts the renderer
---    in the `Ref`.
---  - `render()` is total. If the renderer raises an error, `render` reports it (one time for
---    each message) and returns the text of `fallback`.
---
---```lua
---local edge = Edge.new({
---  name = "GRIM.line.status",
---  default = DEFAULT,
---  decode = D.record({ ... }),                      -- the options, to the configuration
---  compile = compile,                               -- fun(cfg): fun(): Fmt.t
---  fallback = function() return "%f %m%r%=%l:%c " end,
---})
---Status.setup, Status.render = edge.setup, edge.render
---```
---@class GRIM.line.Edge
local Edge = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")
local Notify = require("grim.notify")
local Ref = require("grim.base.ref")

-- Types -------------------------------------------------------------------------------------------

---What a line gives to `Edge.new`.
---@class GRIM.line.Edge.Spec<C>
---@field name string                        # For messages, for example `"GRIM.line.status"`.
---@field default C                          # The configuration without options.
---@field decode GRIM.line.Decode.t<C>       # The options to the configuration (all errors).
---@field compile fun(cfg: C): fun(): string # Pure staging; the result renders (and can raise).
---@field fallback fun(): string             # The text when the renderer raised.
---@field start? fun(cfg: C)                 # Effects of `setup` before the renderer changes.

---The boundary of a line.
---@class GRIM.line.Edge.t
---@field setup fun(opts: unknown)
---@field render fun(): string

---Return the configuration of `e`. If `e` is `Left`, report its errors (on the next tick) and
---return `default`.
---@generic C
---@param name string
---@param default C
---@param e Either<string[], C>
---@return C
local function or_default(name, default, e)
  return Either.from_right_with(function(errs)
    Notify.later(
      "error",
      string.format(
        "%s: invalid configuration; using defaults:\n  - %s",
        name,
        table.concat(errs, "\n  - ")
      )
    )
    return default
  end, e)
end

---Make the boundary of a line from `spec`.
---@generic C
---@param spec GRIM.line.Edge.Spec<C>
---@return GRIM.line.Edge.t
function Edge.new(spec)
  local start = Maybe.from_maybe(F.noop, Maybe.of_nil(spec.start))
  ---The compiled renderer: the only cell of a line.
  ---@type Ref<fun(): string>
  local renderer = Ref.new(spec.compile(spec.default))

  ---@param err string
  ---@return string
  local function failed(err)
    Notify.once_later("error", spec.name .. ": render failed: " .. err)
    return spec.fallback()
  end

  return F.immutable({
    setup = function(opts)
      local cfg = or_default(spec.name, spec.default, spec.decode(opts, "opts"))
      start(cfg)
      Ref.set(renderer, spec.compile(cfg))
    end,
    -- No closure is made here: a render calls this function for each redraw (axiom A10).
    render = function() return Either.try_either(failed, F.id, Ref.get(renderer)) end,
  })
end

---@type GRIM.line.Edge
return F.immutable(Edge)
