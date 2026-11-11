--- ~ Built-in GRIM tab line components ------------------------------------------------------ ~ ---
---
---Every component is a `GRIM.line.Component.t<GRIM.line.tab.Env>`; a tab label is the
---concatenation of the layout's components over one tab's environment. Option-free components
---are values; configurable ones are factories `fun(opts): Component` (pass `{}` for defaults).

---@class GRIM.line.tab.Components
local M = {}

local C = require("grim.line.component")
local D = require("grim.line.decode")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local H = require("grim.line.tab.hl")
local Match = require("grim.base.match")
local Maybe = require("grim.base.monad.maybe")
local icon = require("grim.static").icon

---@alias GRIM.line.tab.Component GRIM.line.Component.t<GRIM.line.tab.Env>

-- Helpers -----------------------------------------------------------------------------------------

---@param env GRIM.line.tab.Env
---@return GRIM.line.Fmt.t
local function base_hl(env) return Fmt.hl(env.active and H.names.active or H.names.inactive) end

---@param env GRIM.line.tab.Env
---@return GRIM.line.Fmt.t
local function text_hl(env)
  return Fmt.hl(env.active and H.names.active_text or H.names.inactive_text)
end

---Buffer option via the API (no `vim.bo` proxy allocation on the hot path).
---@param bufid integer
---@param name string
---@return any
local function bopt(bufid, name) return vim.api.nvim_get_option_value(name, { buf = bufid }) end

---@generic T
---@param name string
---@param d GRIM.line.Decode.t<T>
---@param opts any
---@return T
local function options(name, d, opts) return D.expect(d, "tab.components." .. name, opts) end

-- Display name ------------------------------------------------------------------------------------

---Closed union of buffer kinds that determine a label.
---@alias GRIM.line.tab.Kind "help" | "oil" | "terminal" | "quickfix" | "noname" | "file"

---Classification by guards (first match wins: help, Oil, terminal, quickfix, unnamed).
---@param bt string
---@param ft string
---@param tail string
---@return GRIM.line.tab.Kind
local function kind(bt, ft, tail)
  if bt == "help" then return "help" end
  if ft == "oil" then return "oil" end
  if bt == "terminal" or bt == "quickfix" then return bt end
  if tail == "" then return "noname" end
  return "file"
end

---Exhaustive dispatch over `GRIM.line.tab.Kind` (missing cases fail at load time).
---@type fun(k: GRIM.line.tab.Kind, tail: string): string
local label_of = Match.total({ "help", "oil", "terminal", "quickfix", "noname", "file" }, {
  help = function(_, tail) return "Help: " .. tail end,
  oil = function(_, tail) return "Oil: " .. (tail ~= "" and tail or vim.fn.getcwd()) end,
  terminal = F.const("Terminal"),
  quickfix = F.const("Quickfix"),
  noname = F.const("[No Name]"),
  file = function(_, tail) return tail end,
})

---Display name of a buffer (raw text; escape before rendering). Not a component: the tab
---snapshot stores it in `GRIM.line.tab.Env.name`.
---@param bufid integer
---@return string
function M.display_name(bufid)
  local tail = string.match(vim.api.nvim_buf_get_name(bufid), "[^/]*$")
  return label_of(kind(bopt(bufid, "buftype"), bopt(bufid, "filetype"), tail), tail)
end

-- Icons -------------------------------------------------------------------------------------------

---@class GRIM.line.tab.Icon
---@field glyph string
---@field color string

---Optional dependency, resolved once on first use.
---@type fun(): Maybe<table>
local devicons = F.once(
  function() return Either.to_maybe(Either.try(require, "nvim-web-devicons")) end
)

---Icon by display name (memoised per distinct name; devicons' table is static). The extension
---is deliberately `nil`: devicons then resolves compound suffixes longest-first
---(`opensearch.compose.yml` ⇒ `compose.yml` ⇒ `yml`); an explicit `ext` bypasses that.
---@type fun(name: string): Maybe<GRIM.line.tab.Icon>
local icon_of = F.memoize(function(name)
  return Maybe.bind(function(d)
    return Maybe.filter(
      function(i) return type(i.glyph) == "string" end,
      Either.to_maybe(Either.try(function()
        local glyph, color = d.get_icon_color(name, nil, { default = true })
        return { glyph = glyph, color = color }
      end))
    )
  end, devicons())
end)

-- Components --------------------------------------------------------------------------------------

---Base highlight and leading space.
---@type GRIM.line.tab.Component
M.open = function(env) return Maybe.just(base_hl(env) .. " ") end

---`N. `
---@type GRIM.line.tab.Component
M.index = function(env) return Maybe.just(text_hl(env) .. env.index .. ". ") end

---File-type icon (nvim-web-devicons, if installed).
---@type GRIM.line.tab.Component
M.icon = function(env)
  return Maybe.map(
    function(i)
      return Maybe.maybe("", Fmt.hl, H.icon(i.color)) .. Fmt.text(i.glyph) .. text_hl(env) .. " "
    end,
    icon_of(env.name)
  )
end

---Display name.
---@type GRIM.line.tab.Component
M.name = function(env) return Maybe.just(Fmt.text(env.name) .. " ") end

---`[n] ` when the tab holds more than one window.
---@type GRIM.line.tab.Component
M.wincount = C.when(
  function(env) return env.wincount > 1 end,
  function(env) return Maybe.just("[" .. env.wincount .. "] ") end
)

---@class GRIM.line.tab.Components.ModifiedOpts
---@field modified? string   # Shown when the label's buffer is modified.
---@field unmodified? string # Shown otherwise (keeps label width stable).

---Modified / unmodified symbol.
---@param opts GRIM.line.tab.Components.ModifiedOpts
---@return GRIM.line.tab.Component
function M.modified(opts)
  local o = options(
    "modified",
    D.record({
      modified = D.default(icon.ui.dot_l, D.string),
      unmodified = D.default(" ", D.string),
    }),
    opts
  )
  local on, off = Maybe.just(Fmt.text(o.modified)), Maybe.just(Fmt.text(o.unmodified))
  return function(env) return bopt(env.bufid, "modified") and on or off end
end

---@class GRIM.line.tab.Components.CloseOpts
---@field sep? string # Label terminator.

---Separator and highlight reset.
---@param opts GRIM.line.tab.Components.CloseOpts
---@return GRIM.line.tab.Component
function M.close(opts)
  local o = options("close", D.record({ sep = D.default(" |", D.string) }), opts)
  local sep, reset = Fmt.text(o.sep), Fmt.hl(H.names.tab)
  return function(env) return Maybe.just(sep .. base_hl(env) .. reset) end
end

---@type GRIM.line.tab.Components
return F.immutable(M)
