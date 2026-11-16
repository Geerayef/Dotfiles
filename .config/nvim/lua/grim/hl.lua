--- ~ Hl: colours and highlight groups ------------------------------------------------------- ~ ---
---
---Two parts:
---
---  - **Colour algebra (pure).** A colour is an `Rgb` record. `parse_hex` and `of_int` make one
---    from the two forms that Neovim uses (`"#rrggbb"` and `0xrrggbb`); `to_hex` and `to_int`
---    give them back. `blend` mixes two colours. `normalise` and `blend_attrs` work on the
---    attributes of a highlight group and return new tables (they never change an argument).
---  - **Edge (effects).** `get` reads a group, `set` and `set_default` define one. Each returns a
---    value: `get` gives `Maybe`, `set` gives `Either`.
---
---```lua
---local red = Hl.parse_hex("#ff0000")                    -- Just { r = 255, g = 0, b = 0 }
---local mid = Maybe.map(function(c) return Hl.to_hex(Hl.blend(c, Hl.BLACK, 0.5)) end, red)
---Hl.set("MyGroup", { fg = Maybe.from_maybe("#808080", mid) })
---```
---@class GRIM.hl
local Hl = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Pred = require("grim.base.pred")
local bit = require("bit")

-- Types -------------------------------------------------------------------------------------------

---A colour. Each channel is an integer from 0 to 255.
---@class GRIM.hl.Rgb
---@field r integer
---@field g integer
---@field b integer

-- Colour algebra ----------------------------------------------------------------------------------

---@param r integer
---@param g integer
---@param b integer
---@return GRIM.hl.Rgb
local function rgb(r, g, b) return F.freeze({ r = r, g = g, b = b }) end

---@type GRIM.hl.Rgb
Hl.BLACK = rgb(0, 0, 0)

---@type GRIM.hl.Rgb
Hl.WHITE = rgb(255, 255, 255)

---Parse `"#rrggbb"` (upper or lower case). Each other value gives `Nothing`.
---@param s unknown
---@return Maybe<GRIM.hl.Rgb>
function Hl.parse_hex(s)
  if not Pred.is_string(s) then return Maybe.nothing() end
  local r, g, b = string.match(s, "^#(%x%x)(%x%x)(%x%x)$")
  if r == nil then return Maybe.nothing() end
  return Maybe.just(rgb(tonumber(r, 16), tonumber(g, 16), tonumber(b, 16)))
end

---Read the integer form `0xrrggbb` (as `nvim_get_hl` gives it). Each other value gives `Nothing`.
---@param n unknown
---@return Maybe<GRIM.hl.Rgb>
function Hl.of_int(n)
  if not Pred.is_integer(n) or n < 0 or n > 0xffffff then return Maybe.nothing() end
  return Maybe.just(rgb(bit.rshift(n, 16), bit.band(bit.rshift(n, 8), 0xff), bit.band(n, 0xff)))
end

---@param c GRIM.hl.Rgb
---@return string # `"#rrggbb"`, in lower case.
function Hl.to_hex(c) return string.format("#%02x%02x%02x", c.r, c.g, c.b) end

---@param c GRIM.hl.Rgb
---@return integer # `0xrrggbb`.
function Hl.to_int(c) return c.r * 0x10000 + c.g * 0x100 + c.b end

---@param x number
---@return integer
local function round(x) return math.floor(x + 0.5) end

---Mix two colours: each channel is `alpha * a + (1 - alpha) * b`, rounded. `alpha = 1` gives
---`a`, and `alpha = 0` gives `b`. An `alpha` outside 0 to 1 is clamped.
---@param a GRIM.hl.Rgb
---@param b GRIM.hl.Rgb
---@param alpha number
---@return GRIM.hl.Rgb
function Hl.blend(a, b, alpha)
  local t = math.max(0, math.min(1, alpha))
  return rgb(
    round(t * a.r + (1 - t) * b.r),
    round(t * a.g + (1 - t) * b.g),
    round(t * a.b + (1 - t) * b.b)
  )
end

-- Attributes --------------------------------------------------------------------------------------

---@param n unknown
---@return boolean
local function is_cterm_colour(n) return Pred.is_integer(n) and n >= 0 and n <= 255 end

---@param v unknown
---@param k string
---@return boolean
local function is_valid(v, k)
  if k == "ctermfg" or k == "ctermbg" then return is_cterm_colour(v) end
  return true
end

---Return `attrs` without the terminal colours that `nvim_set_hl` rejects: a `ctermfg` or
---`ctermbg` that is not an integer from 0 to 255 (for example a `"#rrggbb"` string).
---@param attrs vim.api.keyset.highlight
---@return vim.api.keyset.highlight
function Hl.normalise(attrs)
  return Map.fold_with_key(function(out, v, k)
    if is_valid(v, k) then out[k] = v end
    return out
  end, {}, attrs)
end

---Return the colour of the attribute `key` of `attrs`, in either form.
---@param attrs table
---@param key "fg" | "bg"
---@return Maybe<GRIM.hl.Rgb>
local function colour_of(attrs, key)
  local v = attrs[key]
  if Pred.is_string(v) then return Hl.parse_hex(v) end
  return Hl.of_int(v)
end

---Mix the colour `key` of `a` and `b` (see `blend`). If only one of them has the colour, use it.
---@param a table
---@param b table
---@param key "fg" | "bg"
---@param alpha number
---@return Maybe<string>
local function blend_key(a, b, key, alpha)
  local ca, cb = colour_of(a, key), colour_of(b, key)
  local mixed = Maybe.map2(function(x, y) return Hl.blend(x, y, alpha) end, ca, cb)
  return Maybe.map(Hl.to_hex, Maybe.alt(mixed, Maybe.alt(ca, cb)))
end

---Return the attributes of `b` merged over `a`, with `fg` and `bg` mixed (see `blend`).
---@param a vim.api.keyset.highlight
---@param b vim.api.keyset.highlight
---@param alpha number
---@return vim.api.keyset.highlight
function Hl.blend_attrs(a, b, alpha)
  local colours = Map.from_entries(Maybe.cat_maybes({
    Maybe.map(function(c) return { "fg", c } end, blend_key(a, b, "fg", alpha)),
    Maybe.map(function(c) return { "bg", c } end, blend_key(a, b, "bg", alpha)),
  }))
  return Map.merge_all({ a, b, colours })
end

-- Edge --------------------------------------------------------------------------------------------

---Read the effective attributes of the group `name` in the global namespace. Links are followed
---(`link = false`), and a missing group is not created (`create = false`). `Nothing` if the group
---does not exist or is cleared.
---@param name string
---@return Maybe<vim.api.keyset.get_hl_info>
function Hl.get(name)
  return Maybe.filter(
    function(attrs) return next(attrs) ~= nil end,
    Either.to_maybe(
      Either.try(vim.api.nvim_get_hl, 0, { name = name, link = false, create = false })
    )
  )
end

---Define the group `name` in the global namespace with `normalise(attrs)`. `Left` if Neovim
---rejects the attributes; else `Right(name)`.
---@param name string
---@param attrs vim.api.keyset.highlight
---@return Either<string, string>
function Hl.set(name, attrs)
  return Either.map(F.const(name), Either.try(vim.api.nvim_set_hl, 0, name, Hl.normalise(attrs)))
end

---As `set`, but only if the group has no attributes yet (`:h :hi-default`). A colour scheme
---can then change the group.
---@param name string
---@param attrs vim.api.keyset.highlight
---@return Either<string, string>
function Hl.set_default(name, attrs) return Hl.set(name, Map.insert("default", true, attrs)) end

---@type GRIM.hl
return F.immutable(Hl)
