--- ~ GRIM tab line -------------------------------------------------------------------------- ~ ---
---
---`setup(opts)` decodes the options (all errors reported together, defaults on error), defines
---the highlights (see `grim.line.tab.hl`) and compiles the label layout; `render()` snapshots
---every tab page into an immutable `GRIM.line.tab.Env` (see `grim.line.tab.env`) and folds the
---label over it.
---Rendering is total.
---
---```lua
---local L = GRIM.line.layout
---GRIM.line.tab.setup({
---  layout = function(slots)                     -- clickable labels
---    return L.prepend(L.slot("click", function(env)
---      return GRIM.base.monad.maybe.just("%" .. env.index .. "T")
---    end), slots)
---  end,
---})
---```

---@class GRIM.line.tab
local Tab = {}

local D = require("grim.line.decode")
local Edge = require("grim.line.edge")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Layout = require("grim.line.layout")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")
local TabEnv = require("grim.line.tab.env")
local TabHl = require("grim.line.tab.hl")
local components = require("grim.line.tab.components")

-- Types -------------------------------------------------------------------------------------------

---Resolved (total) configuration.
---@class GRIM.line.tab.Config
---@field hl GRIM.line.tab.Hl.t
---@field layout GRIM.line.Layout.Slot<GRIM.line.tab.Env>[]

---@class GRIM.line.tab.Opts
---@field hl? GRIM.line.tab.Hl.Partial
---@field layout? GRIM.line.Decode.Edit<GRIM.line.Layout.Slot<GRIM.line.tab.Env>[]>

---Built-in components (values and option-taking factories).
Tab.components = components

-- Defaults ----------------------------------------------------------------------------------------

---@type GRIM.line.tab.Config
Tab.default = F.immutable({
  hl = TabHl.default,
  layout = F.immutable(Seq.map(function(e) return Layout.slot(e[1], e[2]) end, {
    { "open", components.open },
    { "index", components.index },
    { "icon", components.icon({}) },
    { "name", components.name },
    { "wincount", components.wincount },
    { "modified", components.modified({}) },
    { "close", components.close({}) },
  })),
})

-- Resolution --------------------------------------------------------------------------------------

---The decoder of the options. Highlights and layout are independent, and their errors are
---collected together. The layout is edited against the default layout (`D.edit`).
---@type GRIM.line.Decode.t<GRIM.line.tab.Config>
local decode = D.record({
  hl = D.record(Map.map_values(function(spec) return D.default(spec, D.table) end, TabHl.default)),
  layout = D.edit(Layout.decoders.slots, Tab.default.layout),
})

-- Compilation -------------------------------------------------------------------------------------

---@param tabs integer[]
---@return GRIM.line.Fmt.t
local function numbers(tabs)
  return table.concat(Seq.imap(function(_, i) return " " .. i .. " " end, tabs))
end

---Stage a configuration into a renderer: one label for each tab page, then the fill.
---@param cfg GRIM.line.tab.Config
---@return fun(): GRIM.line.Fmt.t
local function compile(cfg)
  local label = Layout.compile_slots(cfg.layout)
  local fill = Fmt.hl(TabHl.names.fill)
  ---@param env GRIM.line.tab.Env
  ---@return GRIM.line.Fmt.t
  local function run(env) return Maybe.from_maybe("", label(env)) end
  return function() return table.concat(Seq.map(run, TabEnv.snapshots())) .. fill end
end

---The boundary of the tab line (see `grim.line.edge`).
local edge = Edge.new({
  name = "GRIM.line.tab",
  default = Tab.default,
  decode = decode,
  compile = compile,
  -- Bare tab numbers.
  fallback = function() return numbers(vim.api.nvim_list_tabpages()) .. Fmt.hl(TabHl.names.fill) end,
  start = function(cfg) TabHl.setup(cfg.hl) end,
})

---Decode `opts` (defaults on error, reported), define the highlights, install the renderer.
---@type fun(opts: GRIM.line.tab.Opts)
Tab.setup = edge.setup

---The autocmd events of the tab line, as data (see `GRIM.effect.subscribe`).
---@type GRIM.effect.Sub[]
Tab.subscriptions = TabHl.subscriptions

---The tab line (`%!v:lua.GRIM.line.tab.render()`).
---@type fun(): GRIM.line.Fmt.t
Tab.render = edge.render

---@type GRIM.line.tab
return F.immutable(Tab)
