--- ~ GRIM: the modules of this configuration ------------------------------------------------ ~ ---
---
---This table lists each module explicitly, and it is frozen. It sets no global: `init.lua`
---assigns it to `GRIM`, because `v:lua` expressions (`%{%v:lua.GRIM.line.status.render()%}`)
---need a global name. A module of GRIM uses `require`, not the global.
---@class GRIM
---@field static   GRIM.static
---@field async    GRIM.async
---@field base     GRIM.base
---@field buf      GRIM.buf
---@field effect   GRIM.effect
---@field fs       GRIM.fs
---@field git      GRIM.git
---@field hl       GRIM.hl
---@field lsp      GRIM.lsp
---@field line     GRIM.line
---@field progress GRIM.progress
---@field notify   GRIM.notify

-- TODO: Define GRIM opts type!
---@type GRIM
return require("grim.base.func").immutable({
  static = require("grim.static"),
  async = require("grim.async"),
  base = require("grim.base"),
  buf = require("grim.buf"),
  effect = require("grim.effect"),
  fs = require("grim.fs"),
  git = require("grim.git"),
  hl = require("grim.hl"),
  lsp = require("grim.lsp"),
  line = require("grim.line"),
  progress = require("grim.progress"),
  notify = require("grim.notify"),
})
