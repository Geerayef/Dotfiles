--- ~ Tab Env: the render environment of each tab page --------------------------------------- ~ ---
---
---A tab component is a `Reader Env (Maybe Fmt)`: the environment is its only input. This module
---makes the environments. `snapshots()` reads the editor one time for each tab page, and puts
---each fact that a component needs into an immutable record. The components then are pure
---functions of this record, so a test can call them with a literal table.
---
---The module is also the boundary to the optional plugin `nvim-web-devicons`: `icon_of` finds
---the icon of a name, and `icon_colours` lists all colours of the icons (see `grim.line.tab.hl`).
---
---**Two colours for each icon.** A colour scheme can change the colours of devicons. For example
---each `mfd-*` scheme calls `require("mfd").override_icons(fg)`, which gives all icons one
---colour. So each icon has two colours:
---  - `devicons`: the colour from the palette of devicons (`nvim-web-devicons.icons-default`, or
---    `icons-light` for a light `'background'`). A colour scheme does not change this palette, so
---    the colour always shows the file type.
---  - `theme`: the colour that devicons gives now, after the changes of the colour scheme.

---@class GRIM.line.tab.Env.Module
local TabEnv = {}

local Buf = require("grim.buf")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Match = require("grim.base.match")
local Maybe = require("grim.base.monad.maybe")
local Pred = require("grim.base.pred")
local Ref = require("grim.base.ref")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---The colours of an icon, each `"#rrggbb"` (see the module header).
---@class GRIM.line.tab.Icon.Colours
---@field devicons string # From the palette of devicons; else the `theme` colour.
---@field theme string    # As devicons gives it now, after the changes of the colour scheme.

---Where a component takes the colour of an icon from.
---@alias GRIM.line.tab.Palette "devicons" | "theme"

---An icon of `nvim-web-devicons`.
---@class GRIM.line.tab.Icon
---@field glyph string
---@field colours GRIM.line.tab.Icon.Colours

---The render environment of one tab page: its window (the current window of the tab, or the
---first normal window if that one floats), the buffer of the window, and the facts of the tab.
---@class GRIM.line.tab.Env: GRIM.line.Env
---@field tabid integer
---@field index integer                  # The position of the tab, from 1.
---@field active boolean                 # `true` for the current tab page.
---@field wincount integer               # The number of windows that do not float.
---@field name string                    # The display name (raw text; components escape it).
---@field modified boolean               # `'modified'` of the buffer.
---@field icon Maybe<GRIM.line.tab.Icon> # The icon of `name`; `Nothing` without devicons.

---The kinds of buffer that have their own label.
---@alias GRIM.line.tab.Kind "help" | "oil" | "terminal" | "quickfix" | "noname" | "file"

-- Constants ---------------------------------------------------------------------------------------

---The palette modules of devicons, by `'background'`.
local PALETTE_MODULE = F.immutable({
  dark = "nvim-web-devicons.icons-default",
  light = "nvim-web-devicons.icons-light",
})

---Window types that are floating windows (`:h win_gettype()`): a float, and the temporary
---window for autocmds. `win_gettype` returns a short string, so it is cheaper than
---`nvim_win_get_config`, which builds the full configuration table.
local FLOATING = F.immutable({ popup = true, autocmd = true })

-- Display name ------------------------------------------------------------------------------------

---Classify a buffer. The first guard that holds gives the kind.
---@param bt string # `'buftype'`
---@param ft string # `'filetype'`
---@param tail string # The file name, without the directory.
---@return GRIM.line.tab.Kind
local function kind(bt, ft, tail)
  if bt == "help" then return "help" end
  if ft == "oil" then return "oil" end
  if bt == "terminal" or bt == "quickfix" then return bt end
  if Pred.is_empty(tail) then return "noname" end
  return "file"
end

---The label of each kind. `Match.total` makes sure, at load time, that each kind has a case.
---@type fun(k: GRIM.line.tab.Kind, tail: string): string
local label_of = Match.total({ "help", "oil", "terminal", "quickfix", "noname", "file" }, {
  help = function(_, tail) return "Help: " .. tail end,
  oil = function(_, tail)
    if Pred.is_empty(tail) then return "Oil: " .. vim.fn.getcwd() end
    return "Oil: " .. tail
  end,
  terminal = F.const("Terminal"),
  quickfix = F.const("Quickfix"),
  noname = F.const("[No Name]"),
  file = function(_, tail) return tail end,
})

---The part of `path` after its last `/`, or all of `path` if it has no `/`.
---
---The anchored pattern `^.*/(.*)$` takes linear time. The shorter pattern `[^/]*$` (also in
---`vim.fs.basename`) is unanchored, so Lua tries it at each position: that takes quadratic time,
---and about ten times longer for a typical path.
---@param path string
---@return string
local function basename(path)
  local tail = string.match(path, "^.*/(.*)$")
  if tail == nil then return path end
  return tail
end

---Return the display name of `bufid` (raw text: escape it before you render it).
---@param bufid integer
---@return string
function TabEnv.display_name(bufid)
  local tail = basename(vim.api.nvim_buf_get_name(bufid))
  return label_of(kind(Buf.option(bufid, "buftype"), Buf.option(bufid, "filetype"), tail), tail)
end

-- Icons -------------------------------------------------------------------------------------------

---The module `nvim-web-devicons`, if it is installed. The first call loads it.
---@type fun(): Maybe<table>
local devicons = F.once(
  function() return Either.to_maybe(Either.try(require, "nvim-web-devicons")) end
)

---@param data table # An icon of devicons: `{ icon, color, name, ... }`.
---@return Maybe<[string, string]> # `{ name, colour }`.
local function name_colour(data)
  if not (Pred.is_string(data.name) and Pred.is_string(data.color)) then return Maybe.nothing() end
  return Maybe.just({ data.name, data.color })
end

---@param m table # A palette module: `{ icons_by_filename = { ... }, ... }`.
---@return table<string, string>
local function palette_of_module(m)
  return F.freeze(
    Map.from_entries(Maybe.map_maybes(name_colour, Seq.flat_map(Map.values, Map.values(m))))
  )
end

---Return the palette of devicons for `background`: the colour of each icon name (for example
---`Lua`). The palette modules are static data, so the result is kept for each value.
---@type fun(background: string): table<string, string>
local palette = F.memoize(function(background)
  local name = Maybe.from_maybe(PALETTE_MODULE.dark, Maybe.of_nil(PALETTE_MODULE[background]))
  return Maybe.maybe(Map.EMPTY, palette_of_module, Either.to_maybe(Either.try(require, name)))
end)

---@param group string # A group of devicons: `"DevIcon" .. name`.
---@return Maybe<string>
local function palette_colour(group)
  return Maybe.of_nil(palette(vim.o.background)[string.match(group, "^DevIcon(.+)$") or ""])
end

---@param i GRIM.line.tab.Icon
---@return boolean
local function has_glyph(i) return Pred.is_string(i.glyph) end

---@param d table # The module `nvim-web-devicons`.
---@param name string
---@return Maybe<GRIM.line.tab.Icon>
local function lookup(d, name)
  return Maybe.filter(
    has_glyph,
    Either.to_maybe(Either.try(function()
      local glyph, theme = d.get_icon_color(name, nil, { default = true })
      local _, group = d.get_icon(name, nil, { default = true })
      local own = Maybe.bind(palette_colour, Maybe.of_pred(Pred.is_string, group))
      return F.freeze({
        glyph = glyph,
        colours = F.freeze({ devicons = Maybe.from_maybe(theme, own), theme = theme }),
      })
    end))
  )
end

---Ask devicons for the icon of `name`. (It runs only for a name that is not kept yet, so its
---closure is not on the render path.)
---@param name string
---@return Maybe<GRIM.line.tab.Icon>
local function find_icon(name)
  return Maybe.bind(function(d) return lookup(d, name) end, devicons())
end

---The icons found so far, by display name. `forget_icons` empties it when the colour scheme
---changes the colours.
---@type Ref<table<string, Maybe<GRIM.line.tab.Icon>>>
local icons = Ref.new(Map.EMPTY)

---Return the icon of the display name `name`. The first call for a name asks devicons; later
---calls read the kept result (no allocation).
---
---The extension is `nil` on purpose. devicons then finds compound suffixes, longest first
---(`opensearch.compose.yml` ⇒ `compose.yml` ⇒ `yml`); an explicit extension stops that.
---@param name string
---@return Maybe<GRIM.line.tab.Icon>
function TabEnv.icon_of(name)
  local kept = Ref.get(icons)[name]
  if kept ~= nil then return kept end
  local found = find_icon(name)
  Ref.set(icons, Map.insert(name, found, Ref.get(icons)))
  return found
end

---Forget the icons found so far. Call it when the colour scheme or `'background'` changes.
function TabEnv.forget_icons() Ref.set(icons, Map.EMPTY) end

---@param data table # An icon of devicons: `{ icon, color, name, ... }`.
---@return Maybe<string>
local function colour_of(data) return Maybe.of_pred(Pred.is_string, data.color) end

---@param c string
---@return [string, true]
local function member(c) return { c, true } end

---Return each distinct colour that an icon can have, sorted: the palette of devicons for the
---current `'background'`, and the colours that devicons gives now (the default icon too). Empty
---without devicons.
---@return string[]
function TabEnv.icon_colours()
  return Maybe.maybe({}, function(d)
    local theme =
      Maybe.map_maybes(colour_of, Seq.concat(Map.values(d.get_icons()), { d.get_default_icon() }))
    local own = Map.values(palette(vim.o.background))
    return Map.keys(Map.from_entries(Seq.map(member, Seq.concat(theme, own))))
  end, devicons())
end

-- Snapshot ----------------------------------------------------------------------------------------

---@param winid integer
---@return boolean
local function is_normal_window(winid) return not FLOATING[vim.fn.win_gettype(winid)] end

---Read the environment of one tab page. A floating current window gives way to the first normal
---window.
---@param tabid integer
---@param index integer
---@param current integer # The current tab page.
---@return GRIM.line.tab.Env
local function snapshot(tabid, index, current)
  local normals = Seq.filter(is_normal_window, vim.api.nvim_tabpage_list_wins(tabid))
  local cur = vim.api.nvim_tabpage_get_win(tabid)
  local winid =
    Maybe.from_maybe(cur, Maybe.alt(Maybe.of_pred(is_normal_window, cur), Maybe.head(normals)))
  local bufid = vim.api.nvim_win_get_buf(winid)
  local name = TabEnv.display_name(bufid)
  return F.freeze({
    tabid = tabid,
    index = index,
    active = tabid == current,
    winid = winid,
    bufid = bufid,
    wincount = #normals,
    name = name,
    modified = Buf.option(bufid, "modified"),
    icon = TabEnv.icon_of(name),
  })
end

---Return the environments of all tab pages, in tab order.
---@return GRIM.line.tab.Env[]
function TabEnv.snapshots()
  return Seq.imap_with(snapshot, vim.api.nvim_get_current_tabpage(), vim.api.nvim_list_tabpages())
end

---@type GRIM.line.tab.Env.Module
return F.immutable(TabEnv)
