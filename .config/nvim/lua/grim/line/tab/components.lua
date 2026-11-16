--- ~ Built-in GRIM tab line components ------------------------------------------------------ ~ ---
---
---Every component is a `GRIM.line.Component.t<GRIM.line.tab.Env>`; a tab label is the
---concatenation of the layout's components over one tab's environment. Option-free components
---are values; configurable ones are factories `fun(opts): Component` (pass `{}` for defaults).
---
---Each component is a pure function of the environment: it reads no editor state (see
---`grim.line.tab.env`). So a test can call a component with a literal table.

---@class GRIM.line.tab.Components
local Components = {}

local C = require("grim.line.component")
local D = require("grim.line.decode")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Maybe = require("grim.base.monad.maybe")
local TabHl = require("grim.line.tab.hl")
local icon = require("grim.static").icon

-- Types -------------------------------------------------------------------------------------------

---@alias GRIM.line.tab.Component GRIM.line.Component.t<GRIM.line.tab.Env>

---@class GRIM.line.tab.Components.IconOpts
---@field palette? GRIM.line.tab.Palette # Where the colour comes from (default: `"devicons"`).

---@class GRIM.line.tab.Components.ModifiedOpts
---@field modified? string   # Shown when the label's buffer is modified.
---@field unmodified? string # Shown otherwise (keeps label width stable).

---@class GRIM.line.tab.Components.CloseOpts
---@field sep? string # Label terminator.

-- Helpers -----------------------------------------------------------------------------------------

---@param env GRIM.line.tab.Env
---@return GRIM.line.Fmt.t
local function base_hl(env)
  return Fmt.hl(F.bool(TabHl.names.inactive, TabHl.names.active, env.active))
end

---@param env GRIM.line.tab.Env
---@return GRIM.line.Fmt.t
local function text_hl(env)
  return Fmt.hl(F.bool(TabHl.names.inactive_text, TabHl.names.active_text, env.active))
end

---Decode `opts` for the factory `name` (see `D.options`).
local options = D.options("tab.components")

-- Components --------------------------------------------------------------------------------------

---Base highlight and leading space.
---@type GRIM.line.tab.Component
Components.open = function(env) return Maybe.just(base_hl(env) .. " ") end

---`N. `
---@type GRIM.line.tab.Component
Components.index = function(env) return Maybe.just(text_hl(env) .. env.index .. ". ") end

---File-type icon (nvim-web-devicons, if installed), in the colour of its file type.
---
---`palette = "devicons"` (the default) takes the colour from the palette of devicons, so each
---file type keeps its own colour, also when the colour scheme gives all icons one colour.
---`palette = "theme"` takes the colour that the colour scheme gives (see `grim.line.tab.env`).
---@param opts GRIM.line.tab.Components.IconOpts
---@return GRIM.line.tab.Component
function Components.icon(opts)
  local o = options(
    "icon",
    D.record({ palette = D.default("devicons", D.one_of({ "devicons", "theme" })) }),
    opts
  )
  local palette = o.palette
  ---@param i GRIM.line.tab.Icon
  ---@param env GRIM.line.tab.Env
  ---@return GRIM.line.Fmt.t
  local function render(i, env)
    return Maybe.maybe("", Fmt.hl, TabHl.icon(i.colours[palette]))
      .. Fmt.text(i.glyph)
      .. text_hl(env)
      .. " "
  end
  return function(env) return Maybe.map_with(render, env, env.icon) end
end

---Display name.
---@type GRIM.line.tab.Component
Components.name = function(env) return Maybe.just(Fmt.text(env.name) .. " ") end

---`[n] ` when the tab holds more than one window.
---@type GRIM.line.tab.Component
Components.wincount = C.when(
  function(env) return env.wincount > 1 end,
  function(env) return Maybe.just("[" .. env.wincount .. "] ") end
)

---Modified / unmodified symbol.
---@param opts GRIM.line.tab.Components.ModifiedOpts
---@return GRIM.line.tab.Component
function Components.modified(opts)
  local o = options(
    "modified",
    D.record({
      modified = D.default(icon.ui.dot_l, D.string),
      unmodified = D.default(" ", D.string),
    }),
    opts
  )
  local on, off = Maybe.just(Fmt.text(o.modified)), Maybe.just(Fmt.text(o.unmodified))
  return function(env) return F.bool(off, on, env.modified) end
end

---Separator and highlight reset.
---@param opts GRIM.line.tab.Components.CloseOpts
---@return GRIM.line.tab.Component
function Components.close(opts)
  local o = options("close", D.record({ sep = D.default(" |", D.string) }), opts)
  local sep, reset = Fmt.text(o.sep), Fmt.hl(TabHl.names.tab)
  return function(env) return Maybe.just(sep .. base_hl(env) .. reset) end
end

---@type GRIM.line.tab.Components
return F.immutable(Components)
