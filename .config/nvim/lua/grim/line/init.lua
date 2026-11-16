--- ~ Line: the status line and the tab line ------------------------------------------------- ~ ---
---
---`status` and `tab` render the two lines. `layout`, `component`, `fmt` and `decode` are the
---vocabulary to change them. `subscriptions` are the autocmd events of both lines, as data.

---The render environment of each line (the environment of a Reader): an immutable snapshot, made
---one time for each redraw. Each line extends it (`GRIM.line.status.Env`, `GRIM.line.tab.Env`), so
---a component over `GRIM.line.Env` runs in both lines.
---@class GRIM.line.Env
---@field winid integer # The window to draw (tab line: the first window of the tab, not a float).
---@field bufid integer # The buffer of `winid`.

---The modules of the status line and the tab line, and the vocabulary to extend them.
---@class GRIM.line
---@field status GRIM.line.status        # Status line: `setup`, `render`, `components`, `layout`.
---@field tab GRIM.line.tab              # Tab line: `setup`, `render`, `components`.
---@field fmt GRIM.line.Fmt              # Pure format-fragment builders.
---@field component GRIM.line.Component  # Component combinators.
---@field layout GRIM.line.Layout        # Slots/segments: constructors, editors, decoders.
---@field decode GRIM.line.Decode        # Option decoders (for option-taking components).
---@field cache GRIM.line.Cache          # Per-buffer memoisation (machines).
---@field registry GRIM.line.Registry    # Resources shared by buffers (machines).
---@field edge GRIM.line.Edge            # The boundary of a line: renderer cell, `setup`, `render`.
---@field subscriptions GRIM.effect.Sub[] # The autocmd events of the lines, as data.
return require("grim.base.func").immutable({
  status = require("grim.line.status"),
  tab = require("grim.line.tab"),
  fmt = require("grim.line.fmt"),
  component = require("grim.line.component"),
  layout = require("grim.line.layout"),
  decode = require("grim.line.decode"),
  cache = require("grim.line.cache"),
  registry = require("grim.line.registry"),
  edge = require("grim.line.edge"),
  subscriptions = require("grim.base.seq").join({
    require("grim.line.status").subscriptions,
    require("grim.line.tab").subscriptions,
  }),
}) --[[@as GRIM.line]]
