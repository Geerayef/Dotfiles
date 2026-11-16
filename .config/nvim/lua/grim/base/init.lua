--- ~ GRIM.base: the functional standard library of GRIM ------------------------------------- ~ ---
---
---The modules of `grim.base` do not call the Neovim API, with two exceptions: `vim.inspect` in
---error messages, and `vim.NIL` in `Either.of_nil` and `Maybe.of_nil`.
---@class GRIM.base
---@field func GRIM.base.Func       # Function combinators, immutability, memoisation.
---@field seq GRIM.base.Seq         # Folds and transformations of sequences.
---@field map GRIM.base.Map         # Folds and transformations of key-value tables.
---@field monad GRIM.base.monad     # `Maybe` and `Either`.
---@field match GRIM.base.Match     # Exhaustive dispatch over closed unions.
---@field pred GRIM.base.Pred       # Total predicates.
---@field ref GRIM.base.Ref         # Explicit mutable cells.
---@field mealy GRIM.base.Mealy     # State machines with a pure transition.
local Base = {
  func = require("grim.base.func"),
  seq = require("grim.base.seq"),
  map = require("grim.base.map"),
  monad = require("grim.base.monad"),
  match = require("grim.base.match"),
  pred = require("grim.base.pred"),
  ref = require("grim.base.ref"),
  mealy = require("grim.base.mealy"),
}

---@type GRIM.base
return require("grim.base.func").immutable(Base)
