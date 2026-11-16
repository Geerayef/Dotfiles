--- ~ Monad: the modules `maybe` and `either` ------------------------------------------------ ~ ---
---
---@class GRIM.base.monad
---@field either GRIM.base.monad.Either
---@field maybe GRIM.base.monad.Maybe
return require("grim.base.func").immutable({
  maybe = require("grim.base.monad.maybe"),
  either = require("grim.base.monad.either"),
})
