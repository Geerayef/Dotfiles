--- ~ Ref<A>: an explicit mutable cell ------------------------------------------------------- ~ ---
---
---A `Ref` holds one value. Only the operations of this module read or replace that value. This
---is Haskell's `IORef` and OCaml's `ref`.
---
---**Why.** In `grim.*`, a name denotes one value: code does not assign a `local` again, and code
---does not change a table after its constructor returns. A program that must remember a value
---between events uses a `Ref` instead. Each write is then a call of `Ref.set` or `Ref.modify`,
---and a search for these names finds every write in the configuration.
---
---**Rules.**
---  - Put an immutable value in the `Ref`. To change the state, make a new value and replace
---    the old value. A reader then never sees a value that is only partly changed.
---  - A `Ref` cannot hold `nil`. Use `Maybe` for a value that can be absent.
---
---**Cost.** One table for each cell, and one function call for each read or write.
---
---```lua
---local count = Ref.new(0)
---Ref.modify(count, function(n) return n + 1 end) -- 1
---Ref.get(count)                                   -- 1
---```
---@class GRIM.base.Ref
local Ref = {}

local F = require("grim.base.func")

-- Types -------------------------------------------------------------------------------------------

---A mutable cell that holds a value of type `A`.
---@class Ref<A>

-- Constants ---------------------------------------------------------------------------------------

---Private key of the value. Code outside this module cannot name it, so code outside this module
---cannot read or write the value directly.
local VALUE = {}

---Private brand: only this module makes (and thus recognises) a `Ref`.
local seal, is_ref = F.brand()

---@param who string
---@param a unknown
local function nonnil(who, a)
  if a == nil then error(who .. ": a Ref cannot hold nil (use Maybe)", 3) end
end

---Make a `Ref` that holds `a`.
---@generic A
---@param a A # Must not be `nil`.
---@return Ref<A>
function Ref.new(a)
  nonnil("Ref.new", a)
  return seal({ [VALUE] = a })
end

---Return the value that `r` holds.
---@generic A
---@param r Ref<A>
---@return A
function Ref.get(r) return r[VALUE] end

---Replace the value that `r` holds with `a`.
---@generic A
---@param r Ref<A>
---@param a A # Must not be `nil`.
function Ref.set(r, a)
  nonnil("Ref.set", a)
  r[VALUE] = a -- The key exists, so the immutability guard of the brand does not apply.
end

---Replace the value `a` that `r` holds with `f(a)`, and return the new value.
---@generic A
---@param r Ref<A>
---@param f fun(a: A): A # Must not return `nil`.
---@return A
function Ref.modify(r, f)
  local a = f(r[VALUE])
  Ref.set(r, a)
  return a
end

---Return `true` if `x` is a `Ref`.
---@param x unknown
---@return boolean
function Ref.is_ref(x) return is_ref(x) end

---@type GRIM.base.Ref
return F.immutable(Ref)
