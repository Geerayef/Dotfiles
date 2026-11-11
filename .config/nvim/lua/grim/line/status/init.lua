--- ~ GRIM status line ----------------------------------------------------------------------- ~ ---
---
---`setup(opts)` decodes the options ONCE (all errors reported together, defaults on error) and
---compiles the layout into a renderer; `render()` only snapshots the environment and folds the
---layout. Rendering is total: a failing component collapses to `Nothing`, a failing render
---falls back to a minimal line.
---
---```lua
---local L, S = GRIM.line.layout, GRIM.line.status
---S.setup({
---  theme = { sep = " " },
---  layout = function(layout)                    -- edit the default (built from `theme`)
---    local lsp = GRIM.line.component.text(function(env)
---      return #vim.lsp.get_clients({ bufnr = env.bufid }) > 0 and "LSP " or ""
---    end)
---    return L.edit_slots("right", function(slots)
---      return L.insert_before("diagnostics", L.slot("lsp", lsp),
---        L.set_component("git", S.components.git({ add = "+" }), slots))
---    end, layout)
---  end,
---})
---```

---Status line render environment: the window being drawn and its buffer.
---@class GRIM.line.status.Env: GRIM.line.Env

---Settings shared by several default components.
---@class GRIM.line.status.Theme
---@field sep string # Separator of `head`, `diagnostics`, `org_clock`.

---Resolved (total) configuration.
---@class GRIM.line.status.Config
---@field theme GRIM.line.status.Theme
---@field layout GRIM.line.Layout.t<GRIM.line.status.Env>

---@class GRIM.line.status.Opts
---@field theme? { sep?: string }
---@field layout? GRIM.line.Config.Edit<GRIM.line.Layout.t<GRIM.line.status.Env>>

---@class GRIM.line.status
local Status = {}

local Config = require("grim.line.config")
local D = require("grim.line.decode")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Layout = require("grim.line.layout")
local components = require("grim.line.status.components")
local icon = require("grim.static").icon

---Built-in components (values and option-taking factories).
Status.components = components

-- Defaults ----------------------------------------------------------------------------------------

---@param ljust boolean
---@param min integer
---@return GRIM.line.Fmt.Group
local function width(ljust, min) return { ljust = ljust, min = min, max = 0 } end

---The default layout over `theme`: `left` (head, file, macro) and a truncating `right`
---(org clock, diagnostics, git, tail).
---@param theme GRIM.line.status.Theme
---@return GRIM.line.Layout.t<GRIM.line.status.Env>
function Status.layout(theme)
  local K, L, sep = components, Layout, { sep = theme.sep }
  return F.freeze({
    L.segment("left", {
      L.slot("head", K.head(sep)),
      L.sized(width(true, 32), L.slot("file", K.file({}))),
      L.sized(width(true, 16), L.slot("macro", K.macro)),
    }),
    L.truncating(L.segment("right", {
      L.sized(width(false, 50), L.slot("org_clock", K.org_clock(sep))),
      L.sized(width(false, 24), L.slot("diagnostics", K.diagnostics(sep))),
      L.sized(width(false, 24), L.slot("git", K.git({}))),
      L.slot("tail", K.tail({})),
    })),
  })
end

---@type GRIM.line.status.Theme
local THEME = F.immutable({ sep = icon.ui.separator_statusline })

---@type GRIM.line.status.Config
Status.default = F.immutable({ theme = THEME, layout = Status.layout(THEME) })

-- Resolution --------------------------------------------------------------------------------------

local opts_d = D.record({
  theme = D.record({ sep = D.default(THEME.sep, D.string) }),
  layout = D.maybe(D.any),
})

---Theme and layout are decoded independently and their errors collected together; the layout
---is edited relative to the default built from the theme (the default theme if it failed).
---@param opts any
---@return Either<string[], GRIM.line.status.Config>
local function resolve(opts)
  local o = D.run(opts_d, "opts", opts)
  local theme = Either.either(F.const(THEME), function(r) return r.theme end, o)
  local layout = Config.edit(
    Layout.decoders.layout,
    "opts.layout",
    Status.layout(theme),
    Config.field("layout", o, opts)
  )
  return Either.map(
    function(r) return F.freeze({ theme = theme, layout = r[2] }) end,
    D.all({ o, layout })
  )
end

-- Compilation -------------------------------------------------------------------------------------

---Last-resort line (render itself failed): native items only.
---@param err any
---@return GRIM.line.Fmt.t
local function fallback(err)
  vim.schedule(
    function()
      vim.notify_once("GRIM.line.status: render failed: " .. tostring(err), vim.log.levels.ERROR)
    end
  )
  return "%f %m%r%=%l:%c "
end

---Stage a configuration into a renderer: everything config-dependent is computed here.
---@param cfg GRIM.line.status.Config
---@return fun(): GRIM.line.Fmt.t
local function compile(cfg)
  local body = Layout.compile(cfg.layout)
  return function()
    local winid = vim.api.nvim_get_current_win()
    return Either.from_right_with(
      fallback,
      Either.try(body, { winid = winid, bufid = vim.api.nvim_win_get_buf(winid) })
    )
  end
end

---The single mutable cell of this module: the compiled renderer (an `IORef`).
local renderer = compile(Status.default)

---Decode `opts` (defaults on error, reported) and install the compiled renderer.
---@param opts GRIM.line.status.Opts
function Status.setup(opts)
  renderer = compile(Config.or_default("GRIM.line.status", Status.default, resolve(opts)))
end

---The status line of the window being drawn (`%{%v:lua.GRIM.line.status.render()%}`).
---@return GRIM.line.Fmt.t
function Status.render() return renderer() end

---@type GRIM.line.status
return F.immutable(Status)
