--- ~ Status Git: the Git state of a buffer, from gitsigns or from `grim.git` ---------------- ~ ---
---
---This module gives the Git state of a buffer as one value, a `View`. Two sources make it:
---
---  - `gitsigns(bufid)`: the variable `b:gitsigns_status_dict`, if gitsigns is attached to the
---    buffer. gitsigns already computed it, so no process starts. The module decodes the
---    dictionary at this boundary (`D.fields`); a dictionary that does not decode gives `Nothing`.
---    The decoded value is kept until gitsigns changes the variable: gitsigns sends
---    `User GitSignsUpdate` after each change (`gitsigns/status.lua`). So a render only reads a
---    table, and it decodes nothing.
---  - `builtin(bufid)`: the same values, computed by `grim.git`. It gives `Nothing` while the
---    first probe runs, and outside a repository.
---
---The sources have state, in four machines:
---
---| Machine   | Kind                 | Key      | Value                                         |
---| --------- | -------------------- | -------- | --------------------------------------------- |
---| `views`   | `Cache.memo`         | buffer   | the decoded dictionary of gitsigns            |
---| `probes`  | `Cache.swr`          | buffer   | the HEAD label and the index blob of the file |
---| `watchers`| `Registry`           | git dir  | one file watcher for each repository          |
---| `stats`   | `Cache.last`         | buffer   | the diff statistic of the buffer and the blob |
---
---A change in the git directory makes the probes of its buffers old (`watchers` →
---`probes.invalidate`). An edit makes the statistic old (`stat_version`).
---
---The module creates no autocmd when it loads (axiom A3). The owner of the configuration
---installs `subscriptions` (`core.auto`).
---@class GRIM.line.status.Git
local StatusGit = {}

local Async = require("grim.async")
local Buf = require("grim.buf")
local Cache = require("grim.line.cache")
local D = require("grim.line.decode")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Git = require("grim.git")
local Maybe = require("grim.base.monad.maybe")
local Pred = require("grim.base.pred")
local Registry = require("grim.line.registry")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---The Git state of a buffer: the diff statistic against the index, and the HEAD label.
---@class GRIM.line.status.Git.View: GRIM.git.Stat
---@field head string # The HEAD label (see `GRIM.git.label`); `""` if there is none.

---What the probe knows about the file of a buffer.
---@class GRIM.line.status.Git.Probe
---@field gitdir string      # The git directory of its repository (the key of the watcher).
---@field head string        # The HEAD label (see `GRIM.git.label`).
---@field base Maybe<string> # The index blob; `Nothing` if the file is untracked.

-- Constants ---------------------------------------------------------------------------------------

---`Nothing`, for each argument. (A constant: `F.const` on the hot path would make a closure for
---each call.)
local ABSENT = F.const(Maybe.nothing())

---The quiet time of the watchers (ms): one `git` command changes many files, and the probe runs
---one time after the last change.
local WATCH_QUIET = 100

---gitsigns' `max_file_length`: gitsigns does not attach to a longer buffer (so it shows no
---counts).
local MAX_LINES = 40000

---@type GRIM.git.Stat
local NO_CHANGES = F.immutable({ added = 0, changed = 0, removed = 0 })

---gitsigns' `update_debounce` (ms).
local THROTTLE = 100

-- gitsigns ----------------------------------------------------------------------------------------

---The decoder of `b:gitsigns_status_dict`. gitsigns omits a count that is zero. The dictionary
---has more keys (for example `root`); the decoder ignores them.
---@type GRIM.line.Decode.t<GRIM.line.status.Git.View>
local gitsigns_view = D.fields({
  added = D.default(0, D.int),
  changed = D.default(0, D.int),
  removed = D.default(0, D.int),
  head = D.default("", D.string),
})

---The decoder of the `data` of `User GitSignsUpdate`. (`:h User_GitSignsUpdate` names the key
---`bufnr`, but gitsigns sends `buffer`: `gitsigns/status.lua`.)
---@type GRIM.line.Decode.t<{ buffer: integer }>
local update_data = D.fields({ buffer = D.int })

---@param dict unknown # The value of `b:gitsigns_status_dict`.
---@return Maybe<GRIM.line.status.Git.View>
local function view_of_dict(dict)
  return Either.to_maybe(gitsigns_view(dict, "b:gitsigns_status_dict"))
end

---Read and decode the dictionary of gitsigns. `Nothing` if gitsigns is not attached, or if the
---dictionary does not decode. (The API call is cheaper than `vim.b[bufid]`, which makes a proxy
---table first.)
---@param bufid integer
---@return Maybe<GRIM.line.status.Git.View>
local function read_view(bufid)
  return Either.try_either(
    ABSENT,
    view_of_dict,
    vim.api.nvim_buf_get_var,
    bufid,
    "gitsigns_status_dict"
  )
end

---The decoded dictionary of each buffer. `User GitSignsUpdate` makes it old (see `subscriptions`).
---@type GRIM.line.Cache.Memo<Maybe<GRIM.line.status.Git.View>>
local views = Cache.memo("status.git.gitsigns", { events = {}, compute = read_view })

---Return the Git state of `bufid` that gitsigns computed. Return `Nothing` if gitsigns is not
---attached, or if its dictionary does not decode.
---@param bufid integer
---@return Maybe<GRIM.line.status.Git.View>
function StatusGit.gitsigns(bufid) return views.get(bufid) end

---The input of `User GitSignsUpdate`: make the view of the buffer old. An event without a valid
---buffer number changes nothing.
---@param ev vim.api.keyset.create_autocmd.callback_args
---@return nil
local function on_gitsigns_update(ev)
  Either.iter(function(d) views.expire(d.buffer) end, update_data(ev.data, "GitSignsUpdate.data"))
end

-- Builtin: probe ----------------------------------------------------------------------------------

---Probe the repository that contains `path`; `Left` outside a repository.
---@async
---@param path string
---@return Either<string, GRIM.line.status.Git.Probe>
local function probe(path)
  local dir, name = vim.fs.dirname(path), vim.fs.basename(path)
  return Either.map(
    function(h)
      return { gitdir = h.gitdir, head = h.label, base = Either.to_maybe(Git.show_index(dir, name)) }
    end,
    Git.head(dir)
  )
end

---One watcher of the git directory for each repository, shared by its buffers. A change in the
---directory makes the probe of each of these buffers old (see `probes`).
---@type GRIM.line.Registry.t<string>
local watchers = Registry.new("status.git.watch", { acquire = Git.watch, quiet = WATCH_QUIET })

---@param p GRIM.line.status.Git.Probe
---@return string
local function gitdir_of(p) return p.gitdir end

---One asynchronous probe (two `git` processes) for each buffer. The probe runs again after the
---listed events, and after a change in the git directory (through `watchers`). Meanwhile the old
---value shows, so a redraw never waits.
---@type GRIM.line.Cache.Swr<Maybe<GRIM.line.status.Git.Probe>>
local probes = Cache.swr("status.git", {
  events = { "BufEnter", "BufWritePost", "FocusGained", "DirChanged", "ShellCmdPost" },
  pending = Maybe.nothing(),
  redraw = "redrawstatus",
  launch = function(bufid, ctx)
    local path = vim.api.nvim_buf_get_name(bufid)
    if Pred.is_empty(path) then return ctx.resolve(Maybe.nothing()) end
    Async.run(function() return probe(path) end, function(r)
      local m = Either.to_maybe(Either.join(r))
      watchers.attach(bufid, Maybe.map(gitdir_of, m), ctx.invalidate)
      ctx.resolve(m)
    end)
  end,
})

-- Builtin: statistic ------------------------------------------------------------------------------

---The version of the inputs of the diff: the version of the text of the buffer, and
---`'diffopt'`. (A change of an option does not increment `b:changedtick`; see `GRIM.buf.version`.)
---@param bufid integer
---@return string # Compared by `rawequal`.
local function stat_version(bufid) return Buf.version(bufid) .. "|" .. vim.o.diffopt end

---The diff statistic of the buffer against the index blob. It is computed again only if
---`stat_version` or the blob changed, and at most one time in `THROTTLE` ms while you type. (In
---between, the old count shows; then a trailing redraw shows the new one.) The diff runs in this
---process, synchronously; `MAX_LINES` limits its cost.
---@type GRIM.line.Cache.Last<GRIM.git.Stat, string, string>
local stats = Cache.last("status.git.stat", {
  throttle = THROTTLE,
  redraw = "redrawstatus",
  compute = function(bufid, _, base)
    return Git.diffstat(base, Buf.text_as_written(bufid), Git.diff_opts(vim.o.diffopt))
  end,
})

---The statistic of `bufid` for the probe `p`: no changes for an untracked file or a long buffer.
---@param p GRIM.line.status.Git.Probe
---@param bufid integer
---@return GRIM.git.Stat
local function probe_stat(p, bufid)
  if Maybe.is_nothing(p.base) then return NO_CHANGES end
  if vim.api.nvim_buf_line_count(bufid) > MAX_LINES then return NO_CHANGES end
  return stats.get(bufid, stat_version(bufid), Maybe.from_maybe("", p.base))
end

---@param p GRIM.line.status.Git.Probe
---@param bufid integer
---@return GRIM.line.status.Git.View
local function view_of_probe(p, bufid)
  local s = probe_stat(p, bufid)
  return F.freeze({ added = s.added, changed = s.changed, removed = s.removed, head = p.head })
end

---Return the Git state of `bufid` that `grim.git` computed. Return `Nothing` while the first
---probe runs, and outside a repository. The first call for a buffer starts the probe.
---@param bufid integer
---@return Maybe<GRIM.line.status.Git.View>
function StatusGit.builtin(bufid) return Maybe.map_with(view_of_probe, bufid, probes.get(bufid)) end

-- Subscriptions -----------------------------------------------------------------------------------

---The autocmd events of the machines of this module, as data (see `GRIM.effect.subscribe`).
---@type GRIM.effect.Sub[]
StatusGit.subscriptions = Seq.join({
  views.subscriptions,
  { F.immutable({ events = { "User" }, pattern = "GitSignsUpdate", input = on_gitsigns_update }) },
  probes.subscriptions,
  watchers.subscriptions,
  stats.subscriptions,
})

---@type GRIM.line.status.Git
return F.immutable(StatusGit)
