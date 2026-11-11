--- ~ GRIM tab line highlights (effect boundary) --------------------------------------------- ~ ---
---
---Highlight groups are defined on `setup` and re-defined on `ColorScheme` — never during a
---redraw. Icon groups are keyed by COLOUR (not by tab index) and defined once per colour.

---Highlight specifications, one per role.
---@class GRIM.line.tab.Hl.t
---@field fill vim.api.keyset.highlight          # `TabLineFill`
---@field tab vim.api.keyset.highlight           # `TabLine`
---@field active vim.api.keyset.highlight        # `GRIMActive`
---@field inactive vim.api.keyset.highlight      # `GRIMInactive`
---@field active_text vim.api.keyset.highlight   # `GRIMActiveText`
---@field inactive_text vim.api.keyset.highlight # `GRIMInactiveText`

---Partial specifications (omitted roles keep their defaults).
---@class GRIM.line.tab.Hl.Partial
---@field fill? vim.api.keyset.highlight
---@field tab? vim.api.keyset.highlight
---@field active? vim.api.keyset.highlight
---@field inactive? vim.api.keyset.highlight
---@field active_text? vim.api.keyset.highlight
---@field inactive_text? vim.api.keyset.highlight

---@class GRIM.line.tab.Hl
---@field names table<string, string>
---@field setup fun(spec: GRIM.line.tab.Hl.t)
---@field icon fun(color: string): Maybe<string>

local F = require("grim.base.func")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")

---Role ⇒ highlight group name.
---@type table<string, string>
local names = F.immutable({
  fill = "TabLineFill",
  tab = "TabLine",
  active = "GRIMActive",
  inactive = "GRIMInactive",
  active_text = "GRIMActiveText",
  inactive_text = "GRIMInactiveText",
})

---Effectful traversal (`mapM_`): run `f` on every element, discard results.
---@generic A
---@param f fun(a: A)
---@param xs A[]
local function each(f, xs)
  Seq.foldl(function(_, x)
    f(x)
    return nil
  end, nil, xs)
end

---@param spec GRIM.line.tab.Hl.t
local function define(spec)
  each(function(role) vim.api.nvim_set_hl(0, names[role], spec[role]) end, Map.keys(names))
end

---@param color string
---@return string
local function define_icon(color)
  local group = "GRIMIcon_" .. string.sub(color, 2)
  vim.api.nvim_set_hl(0, group, { fg = color })
  return group
end

---@param s string
---@return boolean
local function phex(s) return type(s) == "string" and string.match(s, "^#%x%x%x%x%x%x$") ~= nil end

---Colour ⇒ group, memoised; replaced by a fresh memo on `ColorScheme` (which clears groups).
local icon_group = F.memoize(define_icon)

---@type GRIM.line.tab.Hl
return F.immutable({
  names = names,
  setup = function(spec)
    define(spec)
    vim.api.nvim_create_autocmd("ColorScheme", {
      group = vim.api.nvim_create_augroup("GRIM.line.tab.hl", { clear = true }),
      callback = function()
        icon_group = F.memoize(define_icon)
        define(spec)
      end,
    })
  end,
  icon = function(color) return Maybe.map(icon_group, Maybe.of_pred(phex, color)) end,
})
