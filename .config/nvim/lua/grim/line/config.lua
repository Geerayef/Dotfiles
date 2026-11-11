--- ~ Configuration policy: edits and the `setup` error boundary ----------------------------- ~ ---
---
---Options are decoded (`grim.line.decode`), never merged by hand. A structural option (e.g. a
---layout) is given either as a value replacing the default or as an endomorphism editing it;
---both are decoded, so an edit is validated like a replacement. A `Left` never breaks a line:
---it is reported (every error at once) and the defaults are used instead.

---Replacement value or edit of the default.
---@alias GRIM.line.Config.Edit<T> T | fun(default: T): T

---@class GRIM.line.Config
local Config = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")

---Resolve an optional `GRIM.line.Config.Edit<T>` against `base`: `Nothing` ⇒ `base`; a
---function is applied to `base` (an error becomes a `Left`); the result is decoded by `d`.
---@generic T
---@param d GRIM.line.Decode.t<T>
---@param path string
---@param base T
---@param edit Maybe<GRIM.line.Config.Edit<T>>
---@return Either<string[], T>
function Config.edit(d, path, base, edit)
  return Maybe.maybe(Either.right(base), function(x)
    if not vim.is_callable(x) then return d(x, path) end
    return Either.bind(
      function(y) return d(y, path) end,
      Either.try_with(
        function(err) return { path .. ": edit failed: " .. tostring(err) } end,
        x,
        base
      )
    )
  end, edit)
end

---The (`Maybe`-valued) field `k` of the decoded options `o`; if decoding failed, the raw
---`opts[k]` instead, so a part depending on `o` is still checked and its errors collected.
---@param k string
---@param o Either<string[], table>
---@param opts any
---@return Maybe<any>
function Config.field(k, o, opts)
  return Either.either(function()
    if type(opts) ~= "table" then return Maybe.nothing() end
    return Maybe.of_nil(opts[k])
  end, function(r) return r[k] end, o)
end

---Lower a resolved configuration; a `Left` is reported (asynchronously) and replaced by
---`default`, so a broken user configuration never breaks the line.
---@generic T
---@param who string
---@param default T
---@param e Either<string[], T>
---@return T
function Config.or_default(who, default, e)
  return Either.from_right_with(function(errs)
    vim.schedule(
      function()
        vim.notify(
          string.format(
            "%s: invalid configuration; using defaults:\n  - %s",
            who,
            table.concat(errs, "\n  - ")
          ),
          vim.log.levels.ERROR
        )
      end
    )
    return default
  end, e)
end

---@type GRIM.line.Config
return F.immutable(Config)
