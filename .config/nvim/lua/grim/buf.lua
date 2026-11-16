--- ~ Buf: observations of a buffer ---------------------------------------------------------- ~ ---
---
---Each function reads the state of a buffer and changes nothing. The functions are cheap, so a
---render can call them.
---
---  - `option(bufid, name)`: the value of a buffer option.
---  - `text_as_written(bufid)`: the bytes that `:write` would put in the file.
---  - `version(bufid)`: a value that changes when `text_as_written(bufid)` can change.
---
---**Why `text_as_written`.** `nvim_buf_get_lines` gives the lines only. The file also contains a
---byte-order mark (`'bomb'`), the line ends of `'fileformat'`, and a last line end
---(`'endofline'`). gitsigns compares this text with the index, so `grim.git` must do the same.
---@class GRIM.buf
local Buf = {}

local F = require("grim.base.func")
local Maybe = require("grim.base.monad.maybe")

-- Constants ---------------------------------------------------------------------------------------

---The byte-order marks by `'fileencoding'` (gitsigns' `BOM_TABLE`).
local BOM = F.immutable({
  ["utf-8"] = "\239\187\191",
  ["utf-16le"] = "\255\254",
  ["utf-16"] = "\254\255",
  ["utf-16be"] = "\254\255",
  ["utf-32le"] = "\255\254\0\0",
  ["utf-32"] = "\255\254\0\0",
  ["utf-32be"] = "\0\0\254\255",
  ["utf-7"] = "\43\47\118",
  ["utf-1"] = "\247\84\76",
})

---Return the value of the option `name` of `bufid`. The API call does not make the proxy table
---that `vim.bo[bufid]` makes, so it is cheaper on the render path.
---@param bufid integer
---@param name string
---@return string|integer|boolean
function Buf.option(bufid, name) return vim.api.nvim_get_option_value(name, { buf = bufid }) end

---The line end of `bufid`: `"\r\n"` for the `'fileformat'` `dos`, else `"\n"` (as gitsigns).
---@param bufid integer
---@return string
local function line_end(bufid) return F.bool("\n", "\r\n", Buf.option(bufid, "fileformat") == "dos") end

---The byte-order mark of `bufid`: empty if `'bomb'` is off or the encoding has no mark.
---@param bufid integer
---@return string
local function byte_order_mark(bufid)
  if not Buf.option(bufid, "bomb") then return "" end
  return Maybe.from_maybe("", Maybe.of_nil(BOM[Buf.option(bufid, "fileencoding")]))
end

---Return the text that `:write` would put in the file of `bufid`: the byte-order mark, then the
---lines joined by the line end, then a last line end if `'endofline'` is on. This is the text
---that gitsigns compares with the index.
---@param bufid integer
---@return string
function Buf.text_as_written(bufid)
  local nl = line_end(bufid)
  return byte_order_mark(bufid)
    .. table.concat(vim.api.nvim_buf_get_lines(bufid, 0, -1, false), nl)
    .. F.bool("", nl, Buf.option(bufid, "endofline"))
end

---Return the version of `text_as_written(bufid)`. An edit increments `b:changedtick`, but a
---change of an option (for example `:set noeol`) does not. So the version contains the tick and
---each option that `text_as_written` reads.
---
---The version is a string. Lua keeps one copy of each string, so two equal versions are
---`rawequal`, and a cache can compare them in one step (see `GRIM.line.Cache.last`).
---@param bufid integer
---@return string
function Buf.version(bufid)
  return table.concat({
    vim.api.nvim_buf_get_changedtick(bufid),
    Buf.option(bufid, "fileformat"),
    tostring(Buf.option(bufid, "endofline")),
    tostring(Buf.option(bufid, "bomb")),
    Buf.option(bufid, "fileencoding"),
  }, "|")
end

---@type GRIM.buf
return F.immutable(Buf)
