--- ~ Pred: shared predicates ---------------------------------------------------------------- ~ ---
---
---Each function of this module is a total predicate: it accepts any value and returns a
---`boolean`. It never raises an error, so it is safe on untrusted values (for example a buffer
---variable that a plugin sets). Combine predicates with `F.all_of`, `F.any_of` and `F.negate`.
---
---A refinement calls its base predicate first (`is_nonempty` is `is_string` and not `""`). Do not
---write a refinement as the negation of another refinement: `F.negate(Pred.is_empty)` also
---accepts each value that is not a string.
---
---```lua
---Maybe.of_pred(Pred.is_nonempty, vim.fn.reg_recording()) -- Nothing when no macro records
---```

---@class GRIM.base.Pred
local Pred = {}

local F = require("grim.base.func")

---Return `true` if `x` is a string.
---@param x unknown
---@return boolean
function Pred.is_string(x) return type(x) == "string" end

---Return `true` if `x` is the empty string.
---@param x unknown
---@return boolean
function Pred.is_empty(x) return Pred.is_string(x) and x == "" end

---Return `true` if `x` is a string that is not empty.
---@param x unknown
---@return boolean
function Pred.is_nonempty(x) return Pred.is_string(x) and x ~= "" end

---Return `true` if `x` is a number. NaN is a number too.
---@param x unknown
---@return boolean
function Pred.is_number(x) return type(x) == "number" end

---Return `true` if `x` is a number without a fraction. NaN and the infinities are not integers.
---@param x unknown
---@return boolean
function Pred.is_integer(x) return Pred.is_number(x) and x == math.floor(x) and x - x == 0 end

---Return `true` if `x` is a boolean.
---@param x unknown
---@return boolean
function Pred.is_boolean(x) return type(x) == "boolean" end

---Return `true` if `x` is a number that is more than zero.
---@param x unknown
---@return boolean
function Pred.is_positive(x) return Pred.is_number(x) and x > 0 end

---Return `true` if `x` is a table.
---@param x unknown
---@return boolean
function Pred.is_table(x) return type(x) == "table" end

---@type GRIM.base.Pred
return F.immutable(Pred)
