--- ~ GRIM status line ----------------------------------------------------------------------- ~ ---
---
---`setup(opts)` decodes the options ONCE (all errors reported together, defaults on error) and
---compiles the layout into a renderer; `render()` only snapshots the environment and folds the
---layout. Rendering is total: a failing component collapses to `Nothing`, a failing render
---falls back to a minimal line. This module is pure apart from `compile`'s renderer; the state
---and the error reports are in `grim.line.edge`.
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
---@class GRIM.line.status
local Status = {}

local D = require("grim.line.decode")
local Edge = require("grim.line.edge")
local F = require("grim.base.func")
local Layout = require("grim.line.layout")
local Maybe = require("grim.base.monad.maybe")
local components = require("grim.line.status.components")
local icon = require("grim.static").icon

-- Types -------------------------------------------------------------------------------------------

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
---@field layout? GRIM.line.Decode.Edit<GRIM.line.Layout.t<GRIM.line.status.Env>>

-- Constants ---------------------------------------------------------------------------------------

---@type GRIM.line.status.Theme
local THEME = F.immutable({ sep = icon.ui.separator_statusline })

---Built-in components (values and option-taking factories).
Status.components = components

---The autocmd events that the caches of the status line need, as data (see `GRIM.effect.Sub`).
---@type GRIM.effect.Sub[]
Status.subscriptions = components.subscriptions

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

---@type GRIM.line.status.Config
Status.default = F.immutable({ theme = THEME, layout = Status.layout(THEME) })

-- Resolution --------------------------------------------------------------------------------------

---The theme of the options, or the default theme if the options did not decode.
---@param o Maybe<{ theme: GRIM.line.status.Theme }>
---@return GRIM.line.status.Theme
local function theme_of(o)
  return Maybe.maybe(THEME, function(r) return r.theme end, o)
end

---The decoder of the options. The layout is edited against the default layout of the decoded
---theme (`D.dependent`), and the errors of theme and layout are collected together.
---@type GRIM.line.Decode.t<GRIM.line.status.Config>
local decode = D.dependent(
  { theme = D.record({ sep = D.default(THEME.sep, D.string) }) },
  "layout",
  function(o) return D.edit(Layout.decoders.layout, Status.layout(theme_of(o))) end
)

-- Compilation -------------------------------------------------------------------------------------

---Stage a configuration into a renderer: everything that depends on the configuration is
---computed here. The renderer reads the window being drawn and its buffer.
---@param cfg GRIM.line.status.Config
---@return fun(): GRIM.line.Fmt.t
local function compile(cfg)
  local body = Layout.compile(cfg.layout)
  return function()
    local winid = vim.api.nvim_get_current_win()
    return body({ winid = winid, bufid = vim.api.nvim_win_get_buf(winid) })
  end
end

---The boundary of the status line (see `grim.line.edge`).
local edge = Edge.new({
  name = "GRIM.line.status",
  default = Status.default,
  decode = decode,
  compile = compile,
  -- Native items only: they do not depend on GRIM.
  fallback = F.const(" %f [%n] %m%r%h%w%q %=%y %l:%c "),
})

---Decode `opts` (defaults on error, reported) and install the compiled renderer.
---@type fun(opts: GRIM.line.status.Opts)
Status.setup = edge.setup

---The status line of the window being drawn (`%{%v:lua.GRIM.line.status.render()%}`).
---@type fun(): GRIM.line.Fmt.t
Status.render = edge.render

---@type GRIM.line.status
return F.immutable(Status)
