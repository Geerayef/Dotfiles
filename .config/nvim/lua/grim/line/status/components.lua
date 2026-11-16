--- ~ Built-in GRIM status line components --------------------------------------------------- ~ ---
---
---Every component is a `GRIM.line.Component.t<GRIM.line.status.Env>`: a pure reader of the
---render environment (editor state is read, never written). Option-free components are
---values; configurable ones are FACTORIES `fun(opts): Component` - each owns, decodes and
---defaults its options (pass `{}` for the defaults) and closes over them, so the render path
---never consults a configuration. Invalid options raise (caught and reported by `setup`).
---@class GRIM.line.status.Components
local Components = {}

local Buf = require("grim.buf")
local C = require("grim.line.component")
local Cache = require("grim.line.cache")
local D = require("grim.line.decode")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Maybe = require("grim.base.monad.maybe")
local Pred = require("grim.base.pred")
local Seq = require("grim.base.seq")
local StatusGit = require("grim.line.status.git")
local icon = require("grim.static").icon

-- Types -------------------------------------------------------------------------------------------

---@alias GRIM.line.status.Component GRIM.line.Component.t<GRIM.line.status.Env>

---@class GRIM.line.status.Components.SymbolOpts
---@field symbol? string

---@class GRIM.line.status.Components.FileOpts
---@field modified? string # Modified symbol.
---@field readonly? string # Read-only symbol.

---@class GRIM.line.status.Components.GitOpts
---@field branch? string
---@field add? string
---@field change? string
---@field del? string

---@class GRIM.line.status.Components.GitSymbols
---@field branch string
---@field add string
---@field change string
---@field del string

---@class GRIM.line.status.Components.SepOpts
---@field sep? string # Trailing separator.

---@class GRIM.line.status.Components.HeadOpts
---@field pad? integer # Leading spaces.
---@field sep? string  # Separator after the padding.

---@class GRIM.line.status.Components.TailOpts
---@field pad? integer # Trailing spaces.

-- Constants ---------------------------------------------------------------------------------------

---Bounded: a pathological pattern/buffer cannot stall redraws beyond this many ms.
local SEARCH = F.immutable({ maxcount = 0, timeout = 100 })

-- Helpers -----------------------------------------------------------------------------------------

---@param name string
---@return fun(env: GRIM.line.status.Env): boolean
local function buftype_is(name)
  return function(env) return Buf.option(env.bufid, "buftype") == name end
end

---@param name string
---@return fun(env: GRIM.line.status.Env): boolean
local function flag(name)
  return function(env) return Buf.option(env.bufid, name) end
end

---Staged suffix: `s .. " " .. sep`.
---@param sep string
---@return fun(s: GRIM.line.Fmt.t): GRIM.line.Fmt.t
local function separated(sep)
  local suffix = " " .. Fmt.text(sep)
  return function(s) return s .. suffix end
end

---Decode `opts` for the factory `name` (see `D.options`).
local options = D.options("status.components")

---@type GRIM.line.Decode.t<string>
local sep_d = D.default(icon.ui.separator_statusline, D.string)

-- File --------------------------------------------------------------------------------------------

---`%t`, or `Oil: <cwd>` in Oil buffers.
---@type GRIM.line.status.Component
Components.name = C.raw(function(env)
  if Buf.option(env.bufid, "filetype") == "oil" then return Fmt.text("Oil: " .. vim.fn.getcwd()) end
  return "%t"
end)

---Shown iff the buffer is modified.
---@param opts GRIM.line.status.Components.SymbolOpts
---@return GRIM.line.status.Component
function Components.modified(opts)
  local o = options("modified", D.record({ symbol = D.default(icon.ui.dot, D.string) }), opts)
  return C.when(flag("modified"), C.const(Fmt.text(o.symbol)))
end

---Shown iff the buffer is read-only.
---@param opts GRIM.line.status.Components.SymbolOpts
---@return GRIM.line.status.Component
function Components.readonly(opts)
  local o = options("readonly", D.record({ symbol = D.default(icon.ui.lock, D.string) }), opts)
  return C.when(flag("readonly"), C.const(Fmt.text(o.symbol)))
end

---@param info { current: integer, total: integer, incomplete: integer }
---@return GRIM.line.Fmt.t
local function search_format(info)
  return string.format(
    F.bool("[%d/%d]", "[%d/>%d]", info.incomplete == 1),
    info.current,
    info.total
  )
end

---@param info table
---@return boolean
local function is_count(info) return Pred.is_number(info.current) and Pred.is_number(info.total) end

---`[current/total]` while 'hlsearch' is active. `searchcount()` raises on an invalid pattern
---and yields `{}` without one: both ⇒ `Nothing`.
---@type GRIM.line.status.Component
Components.search = C.when(
  function() return vim.v.hlsearch == 1 end,
  function()
    return Maybe.map(
      search_format,
      Maybe.filter(is_count, Either.to_maybe(Either.try(vim.fn.searchcount, SEARCH)))
    )
  end
)

---`%h` in help buffers.
---@type GRIM.line.status.Component
Components.help = C.when(buftype_is("help"), C.const(Fmt.raw("%h")))

---`%q` in quickfix/location-list buffers.
---@type GRIM.line.status.Component
Components.qlist = C.when(buftype_is("quickfix"), C.const(Fmt.raw("%q")))

---name, modified, search, readonly, help, qlist - space-separated, absent parts collapse.
---@param opts GRIM.line.status.Components.FileOpts
---@return GRIM.line.status.Component
function Components.file(opts)
  local o =
    options("file", D.record({ modified = D.maybe(D.string), readonly = D.maybe(D.string) }), opts)
  ---@param m Maybe<string>
  ---@return GRIM.line.status.Components.SymbolOpts
  local function symbol(m)
    return Maybe.maybe({}, function(s) return { symbol = s } end, m)
  end
  return C.cat(" ", {
    Components.name,
    Components.modified(symbol(o.modified)),
    Components.search,
    Components.readonly(symbol(o.readonly)),
    Components.help,
    Components.qlist,
  })
end

-- Macro -------------------------------------------------------------------------------------------

---`recording @r `.
---@type GRIM.line.status.Component
Components.macro = C.text(function()
  local reg = vim.fn.reg_recording()
  if Pred.is_empty(reg) then return "" end
  return "recording @" .. reg .. " "
end)

-- Git ---------------------------------------------------------------------------------------------

---`symbol .. n` if `n` is positive.
---@param symbol string
---@param n integer
---@return Maybe<GRIM.line.Fmt.t>
local function stat(symbol, n)
  if not Pred.is_positive(n) then return Maybe.nothing() end
  return Maybe.just(Fmt.text(symbol .. n))
end

---Render a Git state: `  <+a> <~c> <-r> <branch-icon> <head>` (absent parts collapse).
---@param v GRIM.line.status.Git.View
---@param sym GRIM.line.status.Components.GitSymbols
---@return GRIM.line.Fmt.t
local function git_format(v, sym)
  return table.concat(
    Maybe.cat_maybes({
      Maybe.just(" "),
      stat(sym.add, v.added),
      stat(sym.change, v.changed),
      stat(sym.del, v.removed),
      Maybe.just(Fmt.text(sym.branch)),
      Maybe.map(Fmt.text, Maybe.of_pred(Pred.is_nonempty, v.head)),
    }),
    " "
  )
end

---The component that renders the Git state that `source` gives.
---@param source fun(bufid: integer): Maybe<GRIM.line.status.Git.View>
---@param sym GRIM.line.status.Components.GitSymbols
---@return GRIM.line.status.Component
local function git_from(source, sym)
  return function(env) return Maybe.map_with(git_format, sym, source(env.bufid)) end
end

---Diff statistic and branch: from gitsigns if it is attached, else from `grim.git` (see
---`grim.line.status.git`).
---@param opts GRIM.line.status.Components.GitOpts
---@return GRIM.line.status.Component
function Components.git(opts)
  local sym = options(
    "git",
    D.record({
      branch = D.default(icon.git.branch, D.string),
      add = D.default(icon.git.add_simple, D.string),
      change = D.default(icon.git.change_simple_up, D.string),
      del = D.default(icon.git.del_simple, D.string),
    }),
    opts
  )
  return C.alt({ git_from(StatusGit.gitsigns, sym), git_from(StatusGit.builtin, sym) })
end

-- Diagnostics & Org -------------------------------------------------------------------------------

---`vim.diagnostic.status(bufid)`, kept for each buffer until its diagnostics change.
---
---The call is expensive (it copies all diagnostics of the buffer), but its result changes only
---when `DiagnosticChanged` fires for the buffer. Limit: a change of `vim.diagnostic.config()`
---shows after the next change of the diagnostics of the buffer.
---@type GRIM.line.Cache.Memo<string>
local diagnostic_status = Cache.memo("status.diagnostics", {
  events = { "DiagnosticChanged" },
  compute = function(bufid) return vim.diagnostic.status(bufid) end,
})

---`vim.diagnostic.status()`, then the separator.
---@param opts GRIM.line.status.Components.SepOpts
---@return GRIM.line.status.Component
function Components.diagnostics(opts)
  local o = options("diagnostics", D.record({ sep = sep_d }), opts)
  return C.map(
    separated(o.sep),
    function(env) return Maybe.of_pred(Pred.is_nonempty, diagnostic_status.get(env.bufid)) end
  )
end

---@param org table
---@return Maybe<string>
local function clock_status(org)
  return Maybe.filter(Pred.is_nonempty, Either.to_maybe(Either.try(org.clock_status)))
end

---org-lsp clock (iff org-lsp is loaded), then the separator.
---@param opts GRIM.line.status.Components.SepOpts
---@return GRIM.line.status.Component
function Components.org_clock(opts)
  local o = options("org_clock", D.record({ sep = sep_d }), opts)
  return C.map(
    F.compose(separated(o.sep), Fmt.text),
    function() return Maybe.bind(clock_status, Maybe.of_nil(package.loaded["org-lsp"])) end
  )
end

-- Padding -----------------------------------------------------------------------------------------

---Leading padding and separator (constant: staged once).
---@param opts GRIM.line.status.Components.HeadOpts
---@return GRIM.line.status.Component
function Components.head(opts)
  local o = options("head", D.record({ pad = D.default(14, D.int), sep = sep_d }), opts)
  return C.const(Fmt.pad(" ", o.pad) .. Fmt.text(o.sep) .. " ")
end

---Trailing padding (constant: staged once).
---@param opts GRIM.line.status.Components.TailOpts
---@return GRIM.line.status.Component
function Components.tail(opts)
  local o = options("tail", D.record({ pad = D.default(4, D.int) }), opts)
  return C.const(Fmt.pad(" ", o.pad))
end

-- Subscriptions -----------------------------------------------------------------------------------

---The autocmd events of the caches of this module and of `grim.line.status.git`, as data. The owner of the
---configuration installs them (`core.auto`: `GRIM.effect.subscribe("GRIM.line", ...)`).
---@type GRIM.effect.Sub[]
Components.subscriptions = Seq.join({ StatusGit.subscriptions, diagnostic_status.subscriptions })

---@type GRIM.line.status.Components
return F.immutable(Components)
