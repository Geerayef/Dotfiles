--- ~ GRIM tab line -------------------------------------------------------------------------- ~ ---
---
---`setup(opts)` decodes the options (all errors reported together, defaults on error), defines
---the highlights (re-defined on `ColorScheme`) and compiles the label layout; `render()`
---snapshots every tab page into an immutable `GRIM.line.tab.Env` and folds the label over it.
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

---Per-tab render environment: the tab's (first non-floating) window and its buffer, plus the
---tab's facts.
---@class GRIM.line.tab.Env: GRIM.line.Env
---@field tabid integer
---@field index integer    # 1-based tab position.
---@field active boolean   # Current tab page.
---@field wincount integer # Number of non-floating windows.
---@field name string      # Display name (raw text; components escape it).

---Resolved (total) configuration.
---@class GRIM.line.tab.Config
---@field hl GRIM.line.tab.Hl.t
---@field layout GRIM.line.Layout.Slot<GRIM.line.tab.Env>[]

---@class GRIM.line.tab.Opts
---@field hl? GRIM.line.tab.Hl.Partial
---@field layout? GRIM.line.Config.Edit<GRIM.line.Layout.Slot<GRIM.line.tab.Env>[]>

---@class GRIM.line.tab
local M = {}

local Config = require("grim.line.config")
local D = require("grim.line.decode")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local H = require("grim.line.tab.hl")
local Layout = require("grim.line.layout")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")
local components = require("grim.line.tab.components")

---Built-in components (values and option-taking factories).
M.components = components

-- Defaults ----------------------------------------------------------------------------------------

---Total path lookup: `Nothing` as soon as a step is not a table or a key is absent.
---@param path (string|integer)[]
---@param t any
---@return Maybe<any>
local function dig(path, t)
  return Seq.foldl(function(m, k)
    return Maybe.bind(function(x)
      if type(x) ~= "table" then return Maybe.nothing() end
      return Maybe.of_nil(x[k])
    end, m)
  end, Maybe.of_nil(t), path)
end

---Optional colour palette: `clrs.road`, when available.
---@type Maybe<table>
local road = Either.to_maybe(Either.try(require, "clrs.road"))

---`{ fg = road[path] }` when the palette provides it, else `{ link = fallback }`.
---@param path (string|integer)[]
---@param fallback string
---@return vim.api.keyset.highlight
local function road_fg(path, fallback)
  return Maybe.maybe(
    { link = fallback },
    function(fg) return { fg = fg } end,
    Maybe.bind(F.partial(dig, path), road)
  )
end

---@type GRIM.line.tab.Hl.t
local HL = F.immutable({
  fill = { link = "Normal" },
  tab = { link = "Normal" },
  active = { link = "Normal" },
  inactive = { link = "Normal" },
  active_text = road_fg({ "base", "lotusYellow" }, "TabLineSel"),
  inactive_text = road_fg({ "palette", "charcoal", 700 }, "Comment"),
})

---@type GRIM.line.tab.Config
M.default = F.immutable({
  hl = HL,
  layout = F.immutable(Seq.map(function(e) return Layout.slot(e[1], e[2]) end, {
    { "open", components.open },
    { "index", components.index },
    { "icon", components.icon },
    { "name", components.name },
    { "wincount", components.wincount },
    { "modified", components.modified({}) },
    { "close", components.close({}) },
  })),
})

-- Resolution --------------------------------------------------------------------------------------

local opts_d = D.record({
  hl = D.record(Map.map_values(function(spec) return D.default(spec, D.table) end, HL)),
  layout = D.maybe(D.any),
})

---Highlights and layout are decoded independently; their errors are collected together.
---@param opts any
---@return Either<string[], GRIM.line.tab.Config>
local function resolve(opts)
  local o = D.run(opts_d, "opts", opts)
  local layout = Config.edit(
    Layout.decoders.slots,
    "opts.layout",
    M.default.layout,
    Config.field("layout", o, opts)
  )
  return Either.map(
    function(r) return F.freeze({ hl = r[1].hl, layout = r[2] }) end,
    D.all({ o, layout })
  )
end

-- Snapshot ----------------------------------------------------------------------------------------

---@param winid integer
---@return boolean
local function pnormal(winid) return vim.api.nvim_win_get_config(winid).relative == "" end

---Tab page ⇒ environment. A floating current window yields to the first non-floating one.
---@param current integer
---@return fun(tabid: integer, index: integer): GRIM.line.tab.Env
local function snapshot(current)
  return function(tabid, index)
    local normals = Seq.filter(pnormal, vim.api.nvim_tabpage_list_wins(tabid))
    local cur = vim.api.nvim_tabpage_get_win(tabid)
    local winid = Maybe.from_maybe(cur, Maybe.alt(Maybe.of_pred(pnormal, cur), Maybe.head(normals)))
    local bufid = vim.api.nvim_win_get_buf(winid)
    return {
      tabid = tabid,
      index = index,
      active = tabid == current,
      winid = winid,
      bufid = bufid,
      wincount = #normals,
      name = components.display_name(bufid),
    }
  end
end

-- Compilation -------------------------------------------------------------------------------------

---Last-resort tab line (render itself failed): bare tab numbers.
---@param err any
---@return GRIM.line.Fmt.t
local function fallback(err)
  vim.schedule(
    function()
      vim.notify_once("GRIM.line.tab: render failed: " .. tostring(err), vim.log.levels.ERROR)
    end
  )
  return table.concat(
    Seq.imap(function(_, i) return " " .. i .. " " end, vim.api.nvim_list_tabpages())
  ) .. Fmt.hl(H.names.fill)
end

---@param cfg GRIM.line.tab.Config
---@return fun(): GRIM.line.Fmt.t
local function compile(cfg)
  local label = Layout.compile_slots(cfg.layout)
  local fill = Fmt.hl(H.names.fill)
  ---@param env GRIM.line.tab.Env
  ---@return GRIM.line.Fmt.t
  local function run(env) return Maybe.from_maybe("", label(env)) end
  ---@return GRIM.line.Fmt.t
  local function body()
    local envs =
      Seq.imap(snapshot(vim.api.nvim_get_current_tabpage()), vim.api.nvim_list_tabpages())
    return table.concat(Seq.map(run, envs)) .. fill
  end
  return function() return Either.from_right_with(fallback, Either.try(body)) end
end

---The single mutable cell of this module: the compiled renderer (an `IORef`).
local renderer = compile(M.default)

---Decode `opts` (defaults on error, reported), define highlights, install the renderer.
---@param opts GRIM.line.tab.Opts
function M.setup(opts)
  local cfg = Config.or_default("GRIM.line.tab", M.default, resolve(opts))
  H.setup(cfg.hl)
  renderer = compile(cfg)
end

---The tab line (`%!v:lua.GRIM.line.tab.render()`).
---@return GRIM.line.Fmt.t
function M.render() return renderer() end

---@type GRIM.line.tab
return F.immutable(M)
