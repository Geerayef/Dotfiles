--- ~ Git: minimal interop - asynchronous effects over pure parsers -------------------------- ~ ---
---
---The effects are `@async` (see `grim.async`: run them inside `Async.run`) and return
---`Either<string, A>`. The parsers and the diff statistic are pure functions of strings. The
---results are the same as those of gitsigns.nvim, so a component can use either source:
---  - `head`: the branch. For a detached HEAD, the 7-hex SHA (with `(rebasing)` during a
---    rebase). For a repository without commits, `""`.
---  - `diffstat`: the diff of a base text against another text (for example the index blob
---    against the buffer), counted as gitsigns' `get_summary` counts it.
---  - `watch`: the changes of `HEAD`, `index` and `rebase-*` in the git directory (as the
---    watcher of gitsigns).
---@class GRIM.git
local Git = {}

local Async = require("grim.async")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Pred = require("grim.base.pred")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---Line statistics of a diff.
---@class GRIM.git.Stat
---@field added integer
---@field changed integer
---@field removed integer

---Repository facts from `rev-parse`.
---@class GRIM.git.Rev
---@field gitdir string     # Absolute git directory (worktree-specific).
---@field oid Maybe<string> # HEAD's object id; `Nothing` in a repository without commits.

---A repository's HEAD.
---@class GRIM.git.Head
---@field gitdir string # Absolute git directory (worktree-specific).
---@field label string  # See `Git.label`.

---`vim.text.diff` hunk: `{ start_a, count_a, start_b, count_b }` (1-based).
---@alias GRIM.git.Hunk integer[]

-- Constants ---------------------------------------------------------------------------------------

---Global options: never take optional locks (a status probe must not contend with the user's
---own git commands for `index.lock`).
local PREFIX = F.immutable({ "git", "--no-pager", "--no-optional-locks", "-C" })

---`'diffopt'` flags mapped onto `vim.text.diff.Opts` ('gitsigns' `parse_diffopt`).
local DIFFOPT_FLAGS = F.immutable({
  ["indent-heuristic"] = "indent_heuristic",
  iwhite = "ignore_whitespace_change",
  iblank = "ignore_blank_lines",
  iwhiteeol = "ignore_whitespace_change_at_eol",
  iwhiteall = "ignore_whitespace",
})

---The maximum size of `HEAD` that `head` reads: a reference name or an object id fits.
local HEAD_SIZE = 4096

---The arguments of the probe: the absolute git directory, then the object id of HEAD.
local REV_PARSE = F.immutable({ "rev-parse", "--absolute-git-dir", "--verify", "-q", "HEAD" })

-- Process -----------------------------------------------------------------------------------------

---Run `git -C dir <args>`; output is raw bytes (no line-ending normalisation).
---@async
---@param dir string
---@param args string[]
---@return Either<string, vim.SystemCompleted>
function Git.run(dir, args)
  return Async.system(Seq.concat(Seq.concat(PREFIX, { dir }), args), { text = false })
end

---The error text of a failed `git`: its `stderr`, or its exit code if `stderr` is empty.
---@param out vim.SystemCompleted
---@return string
local function failure(out)
  local err = vim.trim(out.stderr or "")
  if Pred.is_empty(err) then return "git exited with code " .. out.code end
  return err
end

-- Pure parsers ------------------------------------------------------------------------------------

---Parse `rev-parse --absolute-git-dir --verify -q HEAD`: exit 0 ⇒ git dir and HEAD oid;
---exit 1 with a git dir ⇒ a repository without commits; otherwise ⇒ not a repository.
---@param out vim.SystemCompleted
---@return Either<string, GRIM.git.Rev>
function Git.parse_rev(out)
  local gitdir, oid = string.match(out.stdout or "", "^([^\n]+)\n?([^\n]*)")
  if gitdir == nil or (out.code ~= 0 and out.code ~= 1) then return Either.left(failure(out)) end
  if out.code == 1 then return Either.right({ gitdir = gitdir, oid = Maybe.nothing() }) end
  return Either.right({ gitdir = gitdir, oid = Maybe.of_pred(Pred.is_nonempty, oid) })
end

---Return `true` if the first line of `<gitdir>/HEAD` is a commit, not a reference (`ref: ...`).
---@param head string
---@return boolean
function Git.is_detached(head) return string.find(head, "^ref:") == nil end

---gitsigns' `abbrev_head`: `ref: refs/heads/<b>` ⇒ `<b>` (other refs verbatim); a detached
---SHA ⇒ its 7-hex prefix, suffixed `(rebasing)` mid-rebase; no commits (`oid` absent) ⇒ `""`.
---@param head string # First line of `<gitdir>/HEAD`.
---@param oid Maybe<string>
---@param rebasing boolean
---@return string
function Git.label(head, oid, rebasing)
  if Maybe.is_nothing(oid) then return "" end
  local ref = string.match(head, "^ref:%s*(.-)%s*$")
  if ref then return string.match(ref, "^refs/heads/(.+)$") or ref end
  return string.sub(head, 1, 7) .. F.bool("", "(rebasing)", rebasing)
end

---The option one `'diffopt'` item sets, if any: `{ key, value }`.
---@param item string
---@return Maybe<[string, boolean|string]>
local function diffopt_item(item)
  local flag = DIFFOPT_FLAGS[item]
  if flag then return Maybe.just({ flag, true }) end
  local algorithm = string.match(item, "^algorithm:(%a+)$")
  if algorithm then return Maybe.just({ "algorithm", algorithm }) end
  return Maybe.map(
    function(n) return { "linematch", n } end,
    Maybe.of_nil(tonumber(string.match(item, "^linematch:(%d+)$")))
  )
end

---Diff options from a `'diffopt'` value (myers unless `algorithm:` says otherwise); later
---items win, as in `'diffopt'` itself.
---@param diffopt string
---@return vim.text.diff.Opts
function Git.diff_opts(diffopt)
  return Seq.foldl(
    function(o, kv) return Map.insert(kv[1], kv[2], o) end,
    { result_type = "indices", algorithm = "myers", indent_heuristic = false },
    Maybe.map_maybes(diffopt_item, vim.split(diffopt, ",", { plain = true }))
  )
end

---gitsigns' `get_summary`: pure additions/deletions count fully; a change hunk counts
---`min(a, r)` changed lines and its surplus as added or removed.
---@param hunks GRIM.git.Hunk[]
---@return GRIM.git.Stat
function Git.summary(hunks)
  return Seq.foldl(function(s, h)
    local removed, added = h[2], h[4]
    local changed = math.min(added, removed)
    return {
      added = s.added + added - changed,
      changed = s.changed + changed,
      removed = s.removed + removed - changed,
    }
  end, { added = 0, changed = 0, removed = 0 }, hunks)
end

---Statistic of the line diff from `base` to `text`.
---@param base string
---@param text string
---@param opts vim.text.diff.Opts # See `Git.diff_opts` (`result_type = "indices"` required).
---@return GRIM.git.Stat
function Git.diffstat(base, text, opts)
  return Git.summary(vim.text.diff(base, text, opts) --[[@as GRIM.git.Hunk[] ]])
end

-- Effects -----------------------------------------------------------------------------------------

---The first line of `text`; `Left` if `text` is empty.
---@param path string # Only for the error text.
---@param text string
---@return Either<string, string>
local function first_line(path, text)
  if Pred.is_empty(text) then return Either.left("empty file: " .. path) end
  return Either.right(string.match(text, "^[^\n]*"))
end

---Return `true` if a rebase runs in `gitdir`.
---@async
---@param gitdir string
---@return boolean
local function is_rebasing(gitdir)
  return Async.exists(gitdir .. "/rebase-merge") or Async.exists(gitdir .. "/rebase-apply")
end

---Read `HEAD` and make the label of `rev`. Look for a rebase only if HEAD is detached, because
---the label of a branch does not show it.
---@async
---@param rev GRIM.git.Rev
---@return Either<string, GRIM.git.Head>
local function read_head(rev)
  local path = rev.gitdir .. "/HEAD"
  return Either.map(function(head)
    local detached = Maybe.is_just(rev.oid) and Git.is_detached(head)
    return {
      gitdir = rev.gitdir,
      label = Git.label(head, rev.oid, detached and is_rebasing(rev.gitdir)),
    }
  end, Either.bind(F.partial(first_line, path), Async.read(path, HEAD_SIZE)))
end

---Return the HEAD of the repository that contains `dir`; `Left` outside a repository.
---@async
---@param dir string
---@return Either<string, GRIM.git.Head>
function Git.head(dir) return Either.chain(Git.run(dir, REV_PARSE), Git.parse_rev, read_head) end

---Raw index (stage 0) blob of the file `name` in `dir`; `Left` iff untracked/outside a repo.
---@async
---@param dir string
---@param name string # File name relative to `dir`.
---@return Either<string, string>
function Git.show_index(dir, name)
  return Either.bind(function(out)
    if out.code ~= 0 then return Either.left(failure(out)) end
    return Either.right(out.stdout or "")
  end, Git.run(dir, { "show", ":./" .. name }))
end

-- Watching ----------------------------------------------------------------------------------------

---Whether a change to the git-directory entry `name` can alter `head` or `show_index`: the
---final renames onto `HEAD`/`index` (their `*.lock` precursors are noise) and a rebase's
---state directories. Commits on a branch move `refs/heads/*` only - neither the label nor the
---index changes. `nil` (the platform withheld the name) is conservatively relevant.
---@param name string?
---@return boolean
function Git.relevant(name)
  return name == nil or name == "HEAD" or name == "index" or string.find(name, "^rebase%-") ~= nil
end

---Change the result `(x, err)` of a synchronous `libuv` function into an `Either`.
---@generic A
---@param x A?
---@param err unknown
---@return Either<string, A>
local function of_luv(x, err)
  if x == nil then return Either.left(tostring(err)) end
  return Either.right(x)
end

---The release of the watcher `fs`. It closes `fs`; a second call does nothing.
---@param fs uv.uv_fs_event_t
---@return fun()
local function release_of(fs)
  return function()
    if not fs:is_closing() then fs:close() end
  end
end

---Start the watcher `fs` on `gitdir`. If the start fails, close `fs`.
---@param fs uv.uv_fs_event_t
---@param gitdir string
---@param on_change fun()
---@return Either<string, fun()>
local function start(fs, gitdir, on_change)
  local release = release_of(fs)
  local started = of_luv(fs:start(gitdir, {}, function(err, name)
    if err ~= nil then return release() end
    if Git.relevant(name) then on_change() end
  end))
  return Either.map(F.const(release), Either.tap_left(release, started))
end

---Watch `gitdir` (not recursively). Call `on_change()` for each relevant change
---(`Git.relevant`). Return the release, which is idempotent; `Left` if the watch cannot start.
---If the watch fails later, it releases itself.
---
---`on_change` runs in a fast-event context, one time for each event: the caller must schedule
---its work and remove repeated events (see `GRIM.line.Registry`, `quiet`). Some file systems do
---not give events (for example WSL's `/mnt/*` for changes made by Windows).
---@param gitdir string
---@param on_change fun()
---@return Either<string, fun()>
function Git.watch(gitdir, on_change)
  return Either.bind(
    function(fs) return start(fs, gitdir, on_change) end,
    of_luv(vim.uv.new_fs_event())
  )
end

---@type GRIM.git
return F.immutable(Git)
