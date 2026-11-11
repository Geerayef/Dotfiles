---Render environment shared by every line (a Reader environment): an immutable snapshot taken
---once per redraw. Each line extends it: `GRIM.line.status.Env`, `GRIM.line.tab.Env`; a
---component over `GRIM.line.Env` therefore runs in both.
---@class GRIM.line.Env
---@field winid integer # Window being drawn (tab line: the tab's first non-floating window).
---@field bufid integer # Buffer of `winid`.

---GRIM.line provides the {status,tab} line modules and the vocabulary to extend them.
---@class GRIM.line
---@field status GRIM.line.status        # Status line: `setup`, `render`, `components`, `layout`.
---@field tab GRIM.line.tab              # Tab line: `setup`, `render`, `components`.
---@field fmt GRIM.line.Fmt              # Pure format-fragment builders.
---@field component GRIM.line.Component  # Component combinators.
---@field layout GRIM.line.Layout        # Slots/segments: constructors, editors, decoders.
---@field decode GRIM.line.Decode        # Option decoders (for option-taking components).
return require("grim.base.func").immutable({
  status = require("grim.line.status"),
  tab = require("grim.line.tab"),
  fmt = require("grim.line.fmt"),
  component = require("grim.line.component"),
  layout = require("grim.line.layout"),
  decode = require("grim.line.decode"),
}) --[[@as GRIM.line]]
