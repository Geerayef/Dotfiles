--- ~ Fs: observations of the file system ---------------------------------------------------- ~ ---
---
---`root` finds the root directory of a file in two tiers: the markers of a project, then
---general directories. `is_large` tells if the file of a buffer is large. Each function reads
---the file system when it is called; `require` reads nothing.
---
---```lua
---GRIM.fs.root(vim.api.nvim_buf_get_name(0)) -- Just "/home/me/project", or Nothing
---GRIM.fs.is_large(0)                        -- false
---```
---@class GRIM.fs
local Fs = {}

local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")
local Pred = require("grim.base.pred")
local Seq = require("grim.base.seq")
local Static = require("grim.static")

-- Types -------------------------------------------------------------------------------------------

---A directory that a marker gives as the root.
---@class GRIM.fs.Candidate
---@field dir string       # The real path of the directory that contains the marker.
---@field distance integer # The number of levels from the file up to `dir`.

---A group of markers, and the rule that a found root must obey.
---@class GRIM.fs.Tier
---@field markers string[]
---@field admit fun(dir: string): boolean

---The file of the search.
---@class GRIM.fs.File
---@field path string
---@field depth integer

-- Constants ---------------------------------------------------------------------------------------

---A root at most `NEAR` levels above the file ends the search.
local NEAR = 2

---A root more than `FAR` levels above the file is ignored.
local FAR = 16

---The size above which a file is large (1 MiB).
local LARGE = 1024 * 1024

---The markers of a project, in the order of priority: the flat list of `grim.static.root_markers`.
---`core.lsp` also gives this list to Neovim, which searches it when `root` gives `Nothing`.
---(`F.immutable_deep`, because `vim.lsp` copies its configuration with `vim.deepcopy`.)
---@type string[]
Fs.markers = F.immutable_deep(Seq.join(Static.root_markers))

---The directory markers of a general project (`grim.static.root_fallbacks`). `root` searches
---them only when no marker of `markers` is found.
---@type string[]
Fs.fallbacks = Static.root_fallbacks

-- Root --------------------------------------------------------------------------------------------

---@param p string
---@return integer # The number of `/` in `p`.
local function depth(p) return select(2, string.gsub(p, "/", "")) end

---@param p string
---@return Maybe<string>
local function realpath(p) return Maybe.of_nil(vim.uv.fs_realpath(p)) end

---Find `mark` next to `path` or in a directory above it. A marker that ends with `/` is a
---directory; each other marker is a file. Markers are base names: `vim.fs.find` does not expand
---globs (`:h vim.fs.find()`).
---@param path string
---@param path_depth integer
---@param mark string
---@return Maybe<GRIM.fs.Candidate>
local function candidate(path, path_depth, mark)
  local kind = F.bool("file", "directory", vim.endswith(mark, "/"))
  local found = vim.fs.find(mark, { path = path, upward = true, type = kind })[1]
  local dir = Maybe.filter(
    Pred.is_nonempty,
    Maybe.map(vim.fs.dirname, Maybe.of_pred(Pred.is_nonempty, found))
  )
  return Maybe.map(
    function(d) return { dir = d, distance = path_depth - depth(d) } end,
    Maybe.bind(realpath, dir)
  )
end

---@param c GRIM.fs.Candidate
---@return integer
local function distance_of(c) return c.distance end

---The step of the search (pure). Keep the candidate `mc` if it is not farther than `best` (so of
---two equal candidates, the later one wins) and not farther than `FAR`. A kept candidate at most
---`NEAR` levels above the file ends the search.
---@param best Maybe<GRIM.fs.Candidate>
---@param mc Maybe<GRIM.fs.Candidate>
---@return Maybe<GRIM.fs.Candidate>, boolean # The new best, and `true` to stop.
local function nearer(best, mc)
  local limit = Maybe.maybe(FAR, distance_of, best)
  local kept = Maybe.filter(function(c) return c.distance <= limit end, mc)
  if Maybe.is_nothing(kept) then return best, false end
  return kept, Maybe.maybe(false, function(c) return c.distance <= NEAR end, kept)
end

---@param c GRIM.fs.Candidate
---@return string
local function dir_of(c) return c.dir end

---@param home string
---@param dir string
---@return boolean # `true` if `dir` is `/`, `home`, or a directory above `home`.
local function is_at_or_above(home, dir)
  return dir == "/" or dir == home or vim.startswith(home, dir .. "/")
end

---@return Maybe<string> # The real path of `$HOME`.
local function home() return Maybe.bind(realpath, Maybe.of_nil(vim.uv.os_homedir())) end

---Return `true` if a fallback marker can give `dir` as the root. The directories `/`, `$HOME`
---and each directory above `$HOME` contain general directories (`/bin`, `/lib`, `~/bin`), so
---they are never roots of a project.
---@param dir string
---@return boolean
local function is_fallback_root(dir)
  return dir ~= "/"
    and Maybe.is_nothing_or(function(h) return not is_at_or_above(h, dir) end, home())
end

---Search the markers of one tier, in order (see `nearer`). A candidate that `tier.admit`
---rejects is ignored.
---@param tier GRIM.fs.Tier
---@param file GRIM.fs.File
---@return Maybe<GRIM.fs.Candidate>
local function search(tier, file)
  ---@param c GRIM.fs.Candidate
  ---@return boolean
  local function admitted(c) return tier.admit(c.dir) end
  return Seq.fold_while(
    function(best, mark)
      return nearer(best, Maybe.filter(admitted, candidate(file.path, file.depth, mark)))
    end,
    Maybe.nothing(),
    tier.markers
  )
end

---Return the root directory of the file `path`:
---  1. `Nothing` if `path` is empty or does not exist.
---  2. If the name of `path` is a marker, the directory of `path`.
---  3. Else the nearest root that a marker gives (see `nearer`).
---  4. Else the nearest root that a fallback gives, if it is below `$HOME` and is not `$HOME`
---     (see `is_fallback_root`).
---  5. Else `Nothing`.
---@param path string
---@param markers? string[]   # The markers, in the order of priority. Default: `Fs.markers`.
---@param fallbacks? string[] # The fallback markers. Default: `Fs.fallbacks`.
---@return Maybe<string>
function Fs.root(path, markers, fallbacks)
  if Pred.is_empty(path) or vim.uv.fs_stat(path) == nil then return Maybe.nothing() end
  local marks = F.bool(Fs.markers, markers, markers ~= nil)
  local name = vim.fs.basename(path)
  if Seq.any(function(m) return m == name end, marks) then
    return Maybe.just(vim.fs.dirname(path))
  end
  local tiers = {
    { markers = marks, admit = F.const(true) },
    { markers = F.bool(Fs.fallbacks, fallbacks, fallbacks ~= nil), admit = is_fallback_root },
  }
  return Maybe.map(dir_of, Maybe.first_with(search, { path = path, depth = depth(path) }, tiers))
end

-- Size --------------------------------------------------------------------------------------------

---Return `true` if the file of the buffer `bufid` is larger than 1 MiB. A buffer without a file
---is not large.
---@param bufid integer
---@return boolean
function Fs.is_large(bufid)
  local stat = vim.uv.fs_stat(vim.api.nvim_buf_get_name(bufid))
  return stat ~= nil and stat.size > LARGE
end

---@type GRIM.fs
return F.immutable(Fs)
