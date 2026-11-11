--- ~ Format algebra: pure builders of 'statusline' format fragments ------------------------- ~ ---
---
---A `GRIM.line.Fmt.t` is a 'statusline'-format fragment whose literal text is `%`-escaped.
---Invariant: foreign text enters through `Fmt.text`; only trusted format items (`%t`, `%h`, ...)
---enter through `Fmt.raw`. (LuaLS treats `Fmt.t <: string` structurally: documentation only.)

---@class GRIM.line.Fmt.t: string

---Width/justification of a `%(...%)` item group (`:h stl-%(`).
---@class GRIM.line.Fmt.Group
---@field ljust boolean # Left-justify within `min`.
---@field min integer   # Minimum width; `0` = none. Clamped to `[0, 50]`.
---@field max integer   # Maximum width; `0` = none.

---@class GRIM.line.Fmt
local Fmt = {}

local F = require("grim.base.func")

---Upper bound of a group's minimum width.
local MIN_WIDTH_MAX = 50

---Literal text: `%` escaped so it never parses as a format item. Fast path: a plain
---`find` (no pattern machinery) skips `gsub` for the common `%`-free string.
---@param s string
---@return GRIM.line.Fmt.t
function Fmt.text(s)
  if not string.find(s, "%", 1, true) then return s end
  return (string.gsub(s, "%%", "%%%%"))
end

---Trusted format fragment (no escaping): use only for format items you author.
---@param s string
---@return GRIM.line.Fmt.t
function Fmt.raw(s) return s end

---Highlight switch: `%#name#`.
---@param name string
---@return GRIM.line.Fmt.t
function Fmt.hl(name) return "%#" .. name .. "#" end

---`char` repeated `n` times; a non-positive `n` yields a single `char`.
---@param char string
---@param n integer
---@return GRIM.line.Fmt.t
function Fmt.pad(char, n) return n > 0 and string.rep(char, n) or char end

---Separation point between alignment sections (`:h stl-%=`).
---@type GRIM.line.Fmt.t
Fmt.align = "%="

---Truncation point when the line is too long.
---@type GRIM.line.Fmt.t
Fmt.trunc = "%<"

---The group imposing no width: `Fmt.group(Fmt.unbounded)` is the identity.
---@type GRIM.line.Fmt.Group
Fmt.unbounded = F.immutable({ ljust = false, min = 0, max = 0 })

---@param g GRIM.line.Fmt.Group
---@return string # e.g. `"32"`, `".8"`, `"16.24"`, `""`.
local function width(g)
  local min = math.min(math.max(g.min, 0), MIN_WIDTH_MAX)
  local max = math.max(g.max, 0)
  if min > 0 and max > 0 then return min .. "." .. max end
  if min > 0 then return tostring(min) end
  if max > 0 then return "." .. max end
  return ""
end

---Staged group wrapper: the opening item is computed ONCE, so wrapping at render time
---costs one concatenation; a group without width or justification is the identity.
---@param g GRIM.line.Fmt.Group
---@return fun(s: GRIM.line.Fmt.t): GRIM.line.Fmt.t
function Fmt.group(g)
  local w = width(g)
  if w == "" and not g.ljust then return F.id end
  local open = "%" .. (g.ljust and "-" or "") .. w .. "("
  return function(s) return open .. s .. "%)" end
end

---@type GRIM.line.Fmt
return F.immutable(Fmt)
