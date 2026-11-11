--- ~ Git: minimal interop — asynchronous effects over pure parsers -------------------------- ~ ---
---
---Effects are `@async` (see `grim.async`: run them inside `Async.run`) and return
---`Either<string, A>`; parsers and the diff statistic are pure functions of strings.
---Semantics mirror gitsigns.nvim, so a consumer can stand in for it exactly:
---  - `head`:     branch; detached ⇒ 7-hex SHA (`(rebasing)` suffix); no commits ⇒ `""`.
---  - `diffstat`: in-process diff of a base text against another (e.g. the index blob against
---                the live buffer), counted as gitsigns' `get_summary`.

---@class GRIM.git
local Git = {}

local Async = require("grim.async")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")

---Line statistics of a diff.
---@class GRIM.git.Stat
---@field added integer
---@field changed integer
---@field removed integer

---Repository facts from `rev-parse`.
---@class GRIM.git.Rev
---@field gitdir string     # Absolute git directory (worktree-specific).
---@field oid Maybe<string> # HEAD's object id; `Nothing` in a repository without commits.

---`vim.text.diff` hunk: `{ start_a, count_a, start_b, count_b }` (1-based).
---@alias GRIM.git.Hunk integer[]

-- Process -----------------------------------------------------------------------------------------

---Global options: never take optional locks (a status probe must not contend with the user's
---own git commands for `index.lock`).
local PREFIX = { "git", "--no-pager", "--no-optional-locks", "-C" }

---Run `git -C dir <args>`; output is raw bytes (no line-ending normalisation).
---@async
---@param dir string
---@param args string[]
---@return Either<string, vim.SystemCompleted>
function Git.run(dir, args)
  return Async.system(Seq.concat(Seq.concat(PREFIX, { dir }), args), { text = false })
end

---@param out vim.SystemCompleted
---@return string
local function failure(out)
  local err = vim.trim(out.stderr or "")
  return err ~= "" and err or ("git exited with code " .. out.code)
end

-- Pure parsers ------------------------------------------------------------------------------------

---Parse `rev-parse --absolute-git-dir --verify -q HEAD`: exit 0 ⇒ git dir and HEAD oid;
---exit 1 with a git dir ⇒ a repository without commits; otherwise ⇒ not a repository.
---@param out vim.SystemCompleted
---@return Either<string, GRIM.git.Rev>
function Git.parse_rev(out)
  local gitdir, oid = string.match(out.stdout or "", "^([^\n]+)\n?([^\n]*)")
  if gitdir == nil or (out.code ~= 0 and out.code ~= 1) then
    return Either.left(failure(out))
  end
  local function nonempty(s) return s ~= "" end
  return Either.right({
    gitdir = gitdir,
    oid = out.code == 0 and Maybe.of_pred(nonempty, oid) or Maybe.nothing(),
  })
end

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
  return string.sub(head, 1, 7) .. (rebasing and "(rebasing)" or "")
end

---`'diffopt'` flags mapped onto `vim.text.diff.Opts` (gitsigns' `parse_diffopt`).
local DIFFOPT_FLAGS = {
  ["indent-heuristic"] = "indent_heuristic",
  iwhite = "ignore_whitespace_change",
  iblank = "ignore_blank_lines",
  iwhiteeol = "ignore_whitespace_change_at_eol",
  iwhiteall = "ignore_whitespace",
}

---The option one `'diffopt'` item sets, if any: `{ key, value }`.
---@param item string
---@return Maybe<[string, any]>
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
    function(o, kv) return vim.tbl_extend("force", o, { [kv[1]] = kv[2] }) end,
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

---First line of a file.
---@param path string
---@return Either<string, string>
local function first_line(path)
  return Either.bind(
    function(lines) return Either.of_nil("empty file: " .. path, lines[1]) end,
    Either.try(vim.fn.readfile, path, "b", 1)
  )
end

---@param path string
---@return boolean
local function exists(path) return vim.uv.fs_stat(path) ~= nil end

local REV_PARSE = { "rev-parse", "--absolute-git-dir", "--verify", "-q", "HEAD" }

---HEAD label of the repository containing `dir` (see `Git.label`); `Left` outside one.
---@async
---@param dir string
---@return Either<string, string>
function Git.head(dir)
  return Either.bind(function(rev)
    local rebasing = exists(rev.gitdir .. "/rebase-merge") or exists(rev.gitdir .. "/rebase-apply")
    return Either.map(
      function(head) return Git.label(head, rev.oid, rebasing) end,
      first_line(rev.gitdir .. "/HEAD")
    )
  end, Either.bind(Git.parse_rev, Git.run(dir, REV_PARSE)))
end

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

---@type GRIM.git
return F.immutable(Git)
