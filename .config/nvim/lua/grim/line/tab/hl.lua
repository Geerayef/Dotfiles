--- ~ Tab Hl: the highlight groups of the tab line ------------------------------------------- ~ ---
---
---The tab line uses two sets of groups:
---
---  - **Role groups**, one for each role (`names`). `setup(spec)` defines them from the
---    configuration; `default` gives the defaults.
---  - **Icon groups**, one for each colour of the icons of devicons (`GRIMIcon_<rrggbb>`).
---
---This module defines all groups at `setup`, and again when the colour scheme or `'background'`
---changes (`subscriptions`). A render never defines a group: `icon(colour)` only computes the
---name of a group. A colour that devicons gets after the last definition has no group until the
---next change of the colour scheme; its icon then shows in the colour of the text.

---@class GRIM.line.tab.Hl
local TabHl = {}

local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Hl = require("grim.hl")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Notify = require("grim.notify")
local Ref = require("grim.base.ref")
local Seq = require("grim.base.seq")
local TabEnv = require("grim.line.tab.env")

-- Types -------------------------------------------------------------------------------------------

---Highlight specifications, one for each role.
---@class GRIM.line.tab.Hl.t
---@field fill vim.api.keyset.highlight          # `TabLineFill`
---@field tab vim.api.keyset.highlight           # `TabLine`
---@field active vim.api.keyset.highlight        # `GRIMActive`
---@field inactive vim.api.keyset.highlight      # `GRIMInactive`
---@field active_text vim.api.keyset.highlight   # `GRIMActiveText`
---@field inactive_text vim.api.keyset.highlight # `GRIMInactiveText`

---Partial specifications (a role that is not given keeps its default).
---@class GRIM.line.tab.Hl.Partial
---@field fill? vim.api.keyset.highlight
---@field tab? vim.api.keyset.highlight
---@field active? vim.api.keyset.highlight
---@field inactive? vim.api.keyset.highlight
---@field active_text? vim.api.keyset.highlight
---@field inactive_text? vim.api.keyset.highlight

---The group name of each role.
---@type table<string, string>
TabHl.names = F.immutable({
  fill = "TabLineFill",
  tab = "TabLine",
  active = "GRIMActive",
  inactive = "GRIMInactive",
  active_text = "GRIMActiveText",
  inactive_text = "GRIMInactiveText",
})

-- Defaults ----------------------------------------------------------------------------------------

---The optional colour palette `clrs.road`.
---@type Maybe<table>
local road = Either.to_maybe(Either.try(require, "clrs.road"))

---`{ fg = <colour> }` if the palette has a colour at `path`, else `{ link = fallback }`.
---@param path (string|integer)[]
---@param fallback string
---@return vim.api.keyset.highlight
local function road_fg(path, fallback)
  return Maybe.maybe(
    { link = fallback },
    function(fg) return { fg = fg } end,
    Maybe.bind(F.partial(Map.get_in, path), road)
  )
end

---The default specifications.
---@type GRIM.line.tab.Hl.t
TabHl.default = F.immutable({
  fill = { link = "Normal" },
  tab = { link = "Normal" },
  active = { link = "Normal" },
  inactive = { link = "Normal" },
  active_text = road_fg({ "base", "lotusYellow" }, "TabLineSel"),
  inactive_text = road_fg({ "palette", "charcoal", 700 }, "Comment"),
})

-- Icon groups -------------------------------------------------------------------------------------

---The name of the icon group of `c`. Neovim compares group names without case, and the first
---definition fixes the case that it shows. So the name uses the lower-case form of the colour
---(`Hl.to_hex`): `#4E7755` and `#4e7755` give the same group.
---@param c GRIM.hl.Rgb
---@return string
local function icon_group_name(c) return "GRIMIcon_" .. string.sub(Hl.to_hex(c), 2) end

---Return the icon group of `colour` (`"#rrggbb"`); `Nothing` if `colour` is not of this form. The
---result is kept for each colour, so a render computes each name one time only.
---@type fun(colour: string): Maybe<string>
TabHl.icon = F.memoize(function(colour) return Maybe.map(icon_group_name, Hl.parse_hex(colour)) end)

-- Definition --------------------------------------------------------------------------------------

---@param role string
---@param spec GRIM.line.tab.Hl.t
---@return Either<string, string>
local function define_role(role, spec) return Hl.set(TabHl.names[role], spec[role]) end

---@param colour string
---@return Either<string, string>
local function define_icon(colour)
  return Maybe.maybe(
    Either.left("not a colour: " .. tostring(colour)),
    function(group) return Hl.set(group, { fg = colour }) end,
    TabHl.icon(colour)
  )
end

---Define the role groups of `spec` and the icon groups. Report the groups that fail, in one
---message.
---@param spec GRIM.line.tab.Hl.t
local function define(spec)
  local results = Seq.concat(
    Seq.map_with(define_role, spec, Map.keys(TabHl.names)),
    Seq.map(define_icon, TabEnv.icon_colours())
  )
  local errs = Either.lefts(results)
  if #errs == 0 then return end
  Notify.later("warn", "GRIM.line.tab.hl: " .. table.concat(errs, "; "))
end

---The specification of the last `setup`; `Nothing` before the first one.
---@type Ref<Maybe<GRIM.line.tab.Hl.t>>
local current = Ref.new(Maybe.nothing())

---Define all groups of the tab line from `spec`, and keep `spec` for the next change of the
---colour scheme.
---@param spec GRIM.line.tab.Hl.t
function TabHl.setup(spec)
  Ref.set(current, Maybe.just(spec))
  define(spec)
end

---Define the groups again from the last specification (after `:colorscheme` clears them). First
---forget the icons, because the colour scheme can change their colours.
---@return nil
local function redefine()
  TabEnv.forget_icons()
  Maybe.iter(define, Ref.get(current))
end

---The events that define the groups again, as data (see `GRIM.effect.subscribe`). devicons has
---other colours for a light `'background'`, so a change of the option also counts.
---@type GRIM.effect.Sub[]
TabHl.subscriptions = F.immutable({
  F.immutable({ events = { "ColorScheme" }, input = redefine }),
  F.immutable({ events = { "OptionSet" }, pattern = "background", input = redefine }),
})

---@type GRIM.line.tab.Hl
return F.immutable(TabHl)
