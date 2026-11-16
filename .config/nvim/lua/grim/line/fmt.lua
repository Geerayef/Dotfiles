--- ~ Fmt: pure builders of 'statusline' fragments ------------------------------------------- ~ ---
---
---A `GRIM.line.Fmt.t` is a fragment of a 'statusline' format, in which each `%` of the literal
---text is escaped. Invariant: text from outside (a file name, a message) goes in through
---`Fmt.text` only. Only trusted format items (`%t`, `%h`, ...) go in through `Fmt.raw`. (For LuaLS,
---`Fmt.t` is a subtype of `string` by structure only: the type is documentation.)
---
---```lua
---Fmt.hl("Comment") .. Fmt.text("100% done") -- "%#Comment#100%% done"
---```
---@class GRIM.line.Fmt
local Fmt = {}

local F = require("grim.base.func")
local Pred = require("grim.base.pred")

-- Types -------------------------------------------------------------------------------------------

---@class GRIM.line.Fmt.t: string

---The width and the justification of an item group `%(...%)` (`:h stl-%(`).
---@class GRIM.line.Fmt.Group
---@field ljust boolean # Justify to the left within `min`.
---@field min integer   # The minimum width; `0` is none. It is limited to `[0, 50]`.
---@field max integer   # The maximum width; `0` is none.

-- Constants ---------------------------------------------------------------------------------------

---The largest minimum width of a group.
local MIN_WIDTH_MAX = 50

---Make literal text: each `%` is escaped, so it is never a format item. Most strings have no `%`:
---for them a plain `find` (without patterns) skips `gsub`.
---@param s string
---@return GRIM.line.Fmt.t
function Fmt.text(s)
  if not string.find(s, "%", 1, true) then return s end
  return (string.gsub(s, "%%", "%%%%"))
end

---Make a trusted fragment, without escapes. Use it only for format items that you write.
---@param s string
---@return GRIM.line.Fmt.t
function Fmt.raw(s) return s end

---Change the highlight to the group `name`: `%#name#`.
---@param name string
---@return GRIM.line.Fmt.t
function Fmt.hl(name) return "%#" .. name .. "#" end

---Return `char` `n` times. If `n` is not positive, return one `char`.
---@param char string
---@param n integer
---@return GRIM.line.Fmt.t
function Fmt.pad(char, n)
  if n > 0 then return string.rep(char, n) end
  return char
end

---The point between two alignment sections (`:h stl-%=`).
---@type GRIM.line.Fmt.t
Fmt.align = "%="

---The point where a line that is too long is truncated (`%<`).
---@type GRIM.line.Fmt.t
Fmt.trunc = "%<"

---The group without a width: `Fmt.group(Fmt.unbounded)` is the identity.
---@type GRIM.line.Fmt.Group
Fmt.unbounded = F.immutable({ ljust = false, min = 0, max = 0 })

---The width part of the opening item of `g`.
---@param g GRIM.line.Fmt.Group
---@return string # For example `"32"`, `".8"`, `"16.24"` or `""`.
local function width(g)
  local min = math.min(math.max(g.min, 0), MIN_WIDTH_MAX)
  local max = math.max(g.max, 0)
  if min > 0 and max > 0 then return min .. "." .. max end
  if min > 0 then return tostring(min) end
  if max > 0 then return "." .. max end
  return ""
end

---Make a function that puts a fragment in the group `g`. The opening item is computed one time,
---here: each render then costs one concatenation. A group without a width or a justification
---gives the identity.
---@param g GRIM.line.Fmt.Group
---@return fun(s: GRIM.line.Fmt.t): GRIM.line.Fmt.t
function Fmt.group(g)
  local w = width(g)
  if Pred.is_empty(w) and not g.ljust then return F.id end
  local open = "%" .. F.bool("", "-", g.ljust) .. w .. "("
  return function(s) return open .. s .. "%)" end
end

---@type GRIM.line.Fmt
return F.immutable(Fmt)
