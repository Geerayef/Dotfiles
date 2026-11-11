--- ~ Built-in GRIM status line components --------------------------------------------------- ~ ---
---
---Every component is a `GRIM.line.Component.t<GRIM.line.status.Env>`: a pure reader of the
---render environment (editor state is read, never written). Option-free components are
---values; configurable ones are FACTORIES `fun(opts): Component` — each owns, decodes and
---defaults its options (pass `{}` for the defaults) and closes over them, so the render path
---never consults a configuration. Invalid options raise (caught and reported by `setup`).

---@class GRIM.line.status.Components
local Components = {}

local Async = require("grim.async")
local C = require("grim.line.component")
local Cache = require("grim.line.cache")
local D = require("grim.line.decode")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Git = require("grim.git")
local Maybe = require("grim.base.monad.maybe")
local icon = require("grim.static").icon

---@alias GRIM.line.status.Component GRIM.line.Component.t<GRIM.line.status.Env>

-- Helpers -----------------------------------------------------------------------------------------

---@param s string
---@return boolean
local function nonempty(s) return s ~= "" end

---@param n number
---@return boolean
local function positive(n) return n > 0 end

---Buffer option via the API (no `vim.bo` proxy allocation on the hot path).
---@param bufid integer
---@param name string
---@return any
local function bopt(bufid, name) return vim.api.nvim_get_option_value(name, { buf = bufid }) end

---@param name string
---@return fun(env: GRIM.line.status.Env): boolean
local function buftype_is(name)
  return function(env) return bopt(env.bufid, "buftype") == name end
end

---@param name string
---@return fun(env: GRIM.line.status.Env): boolean
local function flag(name)
  return function(env) return bopt(env.bufid, name) end
end

---Staged suffix: `s .. " " .. sep`.
---@param sep string
---@return fun(s: GRIM.line.Fmt.t): GRIM.line.Fmt.t
local function separated(sep)
  local suffix = " " .. Fmt.text(sep)
  return function(s) return s .. suffix end
end

---Decode `opts` for the factory `name`.
---@generic T
---@param name string
---@param d GRIM.line.Decode.t<T>
---@param opts any
---@return T
local function options(name, d, opts) return D.expect(d, "status.components." .. name, opts) end

---@type GRIM.line.Decode.t<string>
local sep_d = D.default(icon.ui.separator_statusline, D.string)

-- File --------------------------------------------------------------------------------------------

---`%t`, or `Oil: <cwd>` in Oil buffers.
---@type GRIM.line.status.Component
Components.name = C.raw(function(env)
  if bopt(env.bufid, "filetype") == "oil" then return Fmt.text("Oil: " .. vim.fn.getcwd()) end
  return "%t"
end)

---@class GRIM.line.status.Components.SymbolOpts
---@field symbol? string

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

---Bounded: a pathological pattern/buffer cannot stall redraws beyond this many ms.
local SEARCH = { maxcount = 0, timeout = 100 }

---@param info { current: integer, total: integer, incomplete: integer }
---@return GRIM.line.Fmt.t
local function search_format(info)
  return string.format(info.incomplete == 1 and "[%d/>%d]" or "[%d/%d]", info.current, info.total)
end

---@param info table
---@return boolean
local function pcount(info) return type(info.current) == "number" and type(info.total) == "number" end

---`[current/total]` while 'hlsearch' is active. `searchcount()` raises on an invalid pattern
---and yields `{}` without one: both ⇒ `Nothing`.
---@type GRIM.line.status.Component
Components.search = C.when(
  function() return vim.v.hlsearch == 1 end,
  function()
    return Maybe.map(
      search_format,
      Maybe.filter(pcount, Either.to_maybe(Either.try(vim.fn.searchcount, SEARCH)))
    )
  end
)

---`%h` in help buffers.
---@type GRIM.line.status.Component
Components.help = C.when(buftype_is("help"), C.const(Fmt.raw("%h")))

---`%q` in quickfix/location-list buffers.
---@type GRIM.line.status.Component
Components.qlist = C.when(buftype_is("quickfix"), C.const(Fmt.raw("%q")))

---@class GRIM.line.status.Components.FileOpts
---@field modified? string # Modified symbol.
---@field readonly? string # Read-only symbol.

---name, modified, search, readonly, help, qlist — space-separated, absent parts collapse.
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
  return reg ~= "" and ("recording @" .. reg .. " ") or ""
end)

-- Git ---------------------------------------------------------------------------------------------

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

---`symbol .. n` iff `n` is a positive count.
---@param symbol string
---@param n any
---@return Maybe<GRIM.line.Fmt.t>
local function stat(symbol, n)
  return Maybe.map(
    function(k) return Fmt.text(symbol .. k) end,
    Maybe.filter(
      positive,
      Maybe.filter(function(x) return type(x) == "number" end, Maybe.of_nil(n))
    )
  )
end

---Pure renderer: `  <+a> <~c> <-r> <branch-icon> <head>` (absent parts collapse).
---@param sym GRIM.line.status.Components.GitSymbols
---@param added any
---@param changed any
---@param removed any
---@param head Maybe<string>
---@return GRIM.line.Fmt.t
local function git_format(sym, added, changed, removed, head)
  return table.concat(
    Maybe.cat_maybes({
      Maybe.just(" "),
      stat(sym.add, added),
      stat(sym.change, changed),
      stat(sym.del, removed),
      Maybe.just(Fmt.text(sym.branch)),
      Maybe.map(Fmt.text, Maybe.filter(nonempty, head)),
    }),
    " "
  )
end

---gitsigns: buffer-local, already computed by the plugin — no process is spawned.
---@param sym GRIM.line.status.Components.GitSymbols
---@return GRIM.line.status.Component
local function gitsigns(sym)
  return function(env)
    return Maybe.map(function(d)
      local h = Maybe.filter(function(x) return type(x) == "string" end, Maybe.of_nil(d.head))
      return git_format(sym, d.added, d.changed, d.removed, h)
    end, Maybe.of_nil(vim.b[env.bufid].gitsigns_status_dict))
  end
end

-- Builtin fallback: gitsigns' semantics, recomputed by `grim.git` ---------------------------------

---What the probe knows about a buffer's file.
---@class GRIM.line.status.Components.GitProbe
---@field head string        # HEAD label (see `GRIM.git.label`).
---@field base Maybe<string> # Index blob; `Nothing` iff the file is untracked.

---Probe the repository containing `path`; `Left` outside one.
---@async
---@param path string
---@return Either<string, GRIM.line.status.Components.GitProbe>
local function probe(path)
  local dir, name = vim.fs.dirname(path), vim.fs.basename(path)
  return Either.map(
    function(head) return { head = head, base = Either.to_maybe(Git.show_index(dir, name)) } end,
    Git.head(dir)
  )
end

---Shared by every `git` component: one asynchronous probe (two `git` processes) per buffer,
---re-run on the listed events; the stale value is served meanwhile (never blocks a redraw).
---@type fun(bufid: integer): Maybe<GRIM.line.status.Components.GitProbe>
local probe_of = Cache.async_per_buf(
  "status.git",
  { "BufEnter", "BufWritePost", "FocusGained", "DirChanged", "ShellCmdPost" },
  Maybe.nothing(),
  function(bufid, resolve)
    local path = vim.api.nvim_buf_get_name(bufid)
    if path == "" then return resolve(Maybe.nothing()) end
    Async.run(
      function() return probe(path) end,
      function(r) resolve(Either.to_maybe(Either.join(r))) end
    )
  end,
  "redrawstatus"
)

---Byte-order marks by `'fileencoding'` (gitsigns' `BOM_TABLE`).
local BOM = {
  ["utf-8"] = "\239\187\191",
  ["utf-16le"] = "\255\254",
  ["utf-16"] = "\254\255",
  ["utf-16be"] = "\254\255",
  ["utf-32le"] = "\255\254\0\0",
  ["utf-32"] = "\255\254\0\0",
  ["utf-32be"] = "\0\0\254\255",
  ["utf-7"] = "\43\47\118",
  ["utf-1"] = "\247\84\76",
}

---The buffer as it would be written (`'fileformat'`, `'endofline'`, `'bomb'`): the text
---gitsigns diffs against the index.
---@param bufid integer
---@return string
local function buffer_text(bufid)
  local nl = bopt(bufid, "fileformat") == "dos" and "\r\n" or "\n"
  local bom = bopt(bufid, "bomb") and BOM[bopt(bufid, "fileencoding")] or ""
  return bom
    .. table.concat(vim.api.nvim_buf_get_lines(bufid, 0, -1, false), nl)
    .. (bopt(bufid, "endofline") and nl or "")
end

---gitsigns' `max_file_length`: it does not attach to longer buffers (no counts).
local MAX_LINES = 40000

---@type GRIM.git.Stat
local NO_CHANGES = F.immutable({ added = 0, changed = 0, removed = 0 })

---Version of everything `buffer_text` and the diff read besides the lines' content: text
---edits bump `changedtick`, but option changes (`:set noeol`, `'diffopt'`) do not.
---@param bufid integer
---@return string # Interned: compared by `rawequal`.
local function version(bufid)
  return table.concat({
    vim.api.nvim_buf_get_changedtick(bufid),
    bopt(bufid, "fileformat"),
    tostring(bopt(bufid, "endofline")),
    tostring(bopt(bufid, "bomb")),
    bopt(bufid, "fileencoding"),
    vim.o.diffopt,
  }, "|")
end

---gitsigns' `update_debounce` (ms).
local THROTTLE = 100

---Live-buffer diff statistic against the index blob, recomputed iff the buffer's `version`
---or the blob changed — at most once per `THROTTLE` while typing (a stale count is served in
---between, then a trailing redraw). In-process and synchronous; bounded by `MAX_LINES`.
---@type fun(bufid: integer, version: string, base: string): GRIM.git.Stat
local stat_of = Cache.last_per_buf(
  "status.git.stat",
  THROTTLE,
  "redrawstatus",
  function(bufid, _, base)
    return Git.diffstat(base, buffer_text(bufid), Git.diff_opts(vim.o.diffopt))
  end
)

---@param bufid integer
---@param base string
---@return GRIM.git.Stat
local function live_stat(bufid, base)
  if vim.api.nvim_buf_line_count(bufid) > MAX_LINES then return NO_CHANGES end
  return stat_of(bufid, version(bufid), base)
end

---@param sym GRIM.line.status.Components.GitSymbols
---@return GRIM.line.status.Component
local function builtin(sym)
  return function(env)
    return Maybe.map(function(p)
      local s = Maybe.maybe(NO_CHANGES, function(base) return live_stat(env.bufid, base) end, p.base)
      return git_format(sym, s.added, s.changed, s.removed, Maybe.just(p.head))
    end, probe_of(env.bufid))
  end
end

---Diff stat and branch: gitsigns if attached, else the builtin equivalent (`grim.git`).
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
  return C.alt({ gitsigns(sym), builtin(sym) })
end

-- Diagnostics & Org -------------------------------------------------------------------------------

---@class GRIM.line.status.Components.SepOpts
---@field sep? string # Trailing separator.

---`vim.diagnostic.status()`, then the separator.
---@param opts GRIM.line.status.Components.SepOpts
---@return GRIM.line.status.Component
function Components.diagnostics(opts)
  local o = options("diagnostics", D.record({ sep = sep_d }), opts)
  return C.map(
    separated(o.sep),
    function(env) return Maybe.of_pred(nonempty, vim.diagnostic.status(env.bufid)) end
  )
end

---@param org table
---@return Maybe<string>
local function clock_status(org)
  return Maybe.filter(
    function(s) return type(s) == "string" and s ~= "" end,
    Either.to_maybe(Either.try(org.clock_status))
  )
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

---@class GRIM.line.status.Components.HeadOpts
---@field pad? integer # Leading spaces.
---@field sep? string  # Separator after the padding.

---Leading padding and separator (constant: staged once).
---@param opts GRIM.line.status.Components.HeadOpts
---@return GRIM.line.status.Component
function Components.head(opts)
  local o = options("head", D.record({ pad = D.default(14, D.int), sep = sep_d }), opts)
  return C.const(Fmt.pad(" ", o.pad) .. Fmt.text(o.sep) .. " ")
end

---@class GRIM.line.status.Components.TailOpts
---@field pad? integer # Trailing spaces.

---Trailing padding (constant: staged once).
---@param opts GRIM.line.status.Components.TailOpts
---@return GRIM.line.status.Component
function Components.tail(opts)
  local o = options("tail", D.record({ pad = D.default(4, D.int) }), opts)
  return C.const(Fmt.pad(" ", o.pad))
end

---@type GRIM.line.status.Components
return F.immutable(Components)
