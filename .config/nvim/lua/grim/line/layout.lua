--- ~ Layout: named slots in segments; pure editors, decoders and the compiler --------------- ~ ---
---
---A line is a list of SEGMENTS joined by `%=` (`:h stl-%=`): one segment is left-aligned, two
---are left/right, three are left/middle/right, ... A segment is a list of named SLOTS; a slot
---is a component with a width group. Editors address slots and segments by `name` (absent
---names are no-ops) and never mutate: they return new lists, untouched elements are shared.
---
---```lua
---local L = GRIM.line.layout
---GRIM.line.status.setup({
---  layout = function(layout)
---    return L.insert_after("left", L.segment("middle", { L.slot("cwd", my_cwd) }), layout)
---  end,
---})
---```

---Anything addressable by name: slots and segments.
---@class GRIM.line.Layout.Named
---@field name string

---@class GRIM.line.Layout.Slot<E>: GRIM.line.Layout.Named
---@field component GRIM.line.Component.t<E>
---@field group GRIM.line.Fmt.Group # `Fmt.unbounded` ⇒ no `%(...%)` item.

---@class GRIM.line.Layout.Segment<E>: GRIM.line.Layout.Named
---@field slots GRIM.line.Layout.Slot<E>[]
---@field truncate boolean # `%<` at the segment's start: truncation begins here.

---@alias GRIM.line.Layout.t<E> GRIM.line.Layout.Segment<E>[]

---@class GRIM.line.Layout.Decoders
---@field group GRIM.line.Decode.t<GRIM.line.Fmt.Group>
---@field slot GRIM.line.Decode.t<GRIM.line.Layout.Slot<any>>
---@field slots GRIM.line.Decode.t<GRIM.line.Layout.Slot<any>[]>
---@field segment GRIM.line.Decode.t<GRIM.line.Layout.Segment<any>>
---@field layout GRIM.line.Decode.t<GRIM.line.Layout.t<any>>

---@class GRIM.line.Layout
local Layout = {}

local C = require("grim.line.component")
local D = require("grim.line.decode")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")

-- Constructors ------------------------------------------------------------------------------------

---Slot without a width group.
---@generic E
---@param name string
---@param component GRIM.line.Component.t<E>
---@return GRIM.line.Layout.Slot<E>
function Layout.slot(name, component)
  return F.freeze({ name = name, component = component, group = Fmt.unbounded })
end

---The slot `s` in the width group `g`.
---@generic E
---@param g GRIM.line.Fmt.Group
---@param s GRIM.line.Layout.Slot<E>
---@return GRIM.line.Layout.Slot<E>
function Layout.sized(g, s) return F.freeze(Map.merge(s, { group = g })) end

---Non-truncating segment (`slots` is copied: the caller keeps ownership of its list).
---@generic E
---@param name string
---@param slots GRIM.line.Layout.Slot<E>[]
---@return GRIM.line.Layout.Segment<E>
function Layout.segment(name, slots)
  return F.freeze({ name = name, slots = F.immutable(slots), truncate = false })
end

---The segment `s`, truncation beginning at its start.
---@generic E
---@param s GRIM.line.Layout.Segment<E>
---@return GRIM.line.Layout.Segment<E>
function Layout.truncating(s) return F.freeze(Map.merge(s, { truncate = true })) end

-- Editors (polymorphic over `GRIM.line.Layout.Named`) ---------------------------------------------

---@param name string
---@return fun(x: GRIM.line.Layout.Named): boolean
local function named(name)
  return function(x) return x.name == name end
end

---@generic N: GRIM.line.Layout.Named
---@param name string
---@param xs N[]
---@return Maybe<N>
function Layout.find(name, xs) return Maybe.find(named(name), xs) end

---@generic N: GRIM.line.Layout.Named
---@param name string
---@param x N
---@param xs N[]
---@return N[]
function Layout.insert_before(name, x, xs)
  return Seq.flat_map(function(y) return y.name == name and { x, y } or { y } end, xs)
end

---@generic N: GRIM.line.Layout.Named
---@param name string
---@param x N
---@param xs N[]
---@return N[]
function Layout.insert_after(name, x, xs)
  return Seq.flat_map(function(y) return y.name == name and { y, x } or { y } end, xs)
end

---@generic N: GRIM.line.Layout.Named
---@param x N
---@param xs N[]
---@return N[]
function Layout.append(x, xs) return Seq.concat(xs, { x }) end

---@generic N: GRIM.line.Layout.Named
---@param x N
---@param xs N[]
---@return N[]
function Layout.prepend(x, xs) return Seq.concat({ x }, xs) end

---@generic N: GRIM.line.Layout.Named
---@param name string
---@param xs N[]
---@return N[]
function Layout.remove(name, xs) return Seq.filter(F.negate(named(name)), xs) end

---@generic N: GRIM.line.Layout.Named
---@param name string
---@param f fun(x: N): N
---@param xs N[]
---@return N[]
function Layout.replace(name, f, xs)
  return Seq.map(function(x) return x.name == name and f(x) or x end, xs)
end

---Edit the slots of the segment `name`.
---@generic E
---@param name string
---@param f fun(slots: GRIM.line.Layout.Slot<E>[]): GRIM.line.Layout.Slot<E>[]
---@param layout GRIM.line.Layout.t<E>
---@return GRIM.line.Layout.t<E>
function Layout.edit_slots(name, f, layout)
  return Layout.replace(name, function(s) return Map.merge(s, { slots = f(s.slots) }) end, layout)
end

---Replace the component of the slot `name` (its group is kept).
---@generic E
---@param name string
---@param component GRIM.line.Component.t<E>
---@param slots GRIM.line.Layout.Slot<E>[]
---@return GRIM.line.Layout.Slot<E>[]
function Layout.set_component(name, component, slots)
  return Layout.replace(name, function(s) return Map.merge(s, { component = component }) end, slots)
end

-- Decoders ----------------------------------------------------------------------------------------

local group = D.record({
  ljust = D.default(false, D.bool),
  min = D.default(0, D.int),
  max = D.default(0, D.int),
})

local slot = D.record({
  name = D.string,
  component = D.func,
  group = D.default(Fmt.unbounded, group),
})

local slots = D.list(slot)

local segment = D.record({
  name = D.string,
  slots = slots,
  truncate = D.default(false, D.bool),
})

---Decoders of user-supplied layouts (omitted `group` / `truncate` are defaulted).
---@type GRIM.line.Layout.Decoders
Layout.decoders = F.immutable({
  group = group,
  slot = slot,
  slots = slots,
  segment = segment,
  layout = D.list(segment),
})

-- Compilation -------------------------------------------------------------------------------------

---Slots ⇒ one component: each slot is isolated (`C.guard`) and grouped, staged once.
---@generic E
---@param xs GRIM.line.Layout.Slot<E>[]
---@return GRIM.line.Component.t<E>
function Layout.compile_slots(xs)
  return C.cat(
    "",
    Seq.map(function(s) return C.group(s.group, C.guard(s.name, s.component)) end, xs)
  )
end

---Segments ⇒ a renderer: segments joined by `%=`, each prefixed by `%<` iff truncating.
---@generic E
---@param layout GRIM.line.Layout.t<E>
---@return fun(env: E): GRIM.line.Fmt.t
function Layout.compile(layout)
  local renderers = Seq.map(function(s)
    local c, prefix = Layout.compile_slots(s.slots), s.truncate and Fmt.trunc or ""
    return function(env) return prefix .. C.run(c, env) end
  end, layout)
  return function(env)
    return table.concat(Seq.map(function(r) return r(env) end, renderers), Fmt.align)
  end
end

---@type GRIM.line.Layout
return F.immutable(Layout)
