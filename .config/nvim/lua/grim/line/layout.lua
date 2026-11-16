--- ~ Layout: named slots in segments; editors, decoders, compiler --------------------------- ~ ---
---
---A line is a list of **segments**, joined by `%=` (`:h stl-%=`). One segment is aligned to the
---left; two are left and right; three are left, middle and right; and so on. A segment is a list
---of named **slots**. A slot is a component in a width group.
---
---The editors find slots and segments by `name`. A name that is not there changes nothing. The
---editors do not change their arguments: they return new lists, and they share the elements that
---do not change.
---
---```lua
---local L = GRIM.line.layout
---GRIM.line.status.setup({
---  layout = function(layout)
---    return L.insert_after("left", L.segment("middle", { L.slot("cwd", my_cwd) }), layout)
---  end,
---})
---```
---@class GRIM.line.Layout
local Layout = {}

local C = require("grim.line.component")
local D = require("grim.line.decode")
local F = require("grim.base.func")
local Fmt = require("grim.line.fmt")
local Map = require("grim.base.map")
local Maybe = require("grim.base.monad.maybe")
local Seq = require("grim.base.seq")

-- Types -------------------------------------------------------------------------------------------

---Each value that has a name: a slot or a segment.
---@class GRIM.line.Layout.Named
---@field name string

---@class GRIM.line.Layout.Slot<E>: GRIM.line.Layout.Named
---@field component GRIM.line.Component.t<E>
---@field group GRIM.line.Fmt.Group # `Fmt.unbounded` gives no `%(...%)` item.

---@class GRIM.line.Layout.Segment<E>: GRIM.line.Layout.Named
---@field slots GRIM.line.Layout.Slot<E>[]
---@field truncate boolean # `%<` at the start of the segment: the truncation starts here.

---@alias GRIM.line.Layout.t<E> GRIM.line.Layout.Segment<E>[]

---The decoders of layouts that the user gives.
---@class GRIM.line.Layout.Decoders
---@field group GRIM.line.Decode.t<GRIM.line.Fmt.Group>
---@field slot GRIM.line.Decode.t<GRIM.line.Layout.Slot<any>> # any: the env type is chosen later, by the caller
---@field slots GRIM.line.Decode.t<GRIM.line.Layout.Slot<any>[]> # any: the env type is chosen later, by the caller
---@field segment GRIM.line.Decode.t<GRIM.line.Layout.Segment<any>> # any: the env type is chosen later, by the caller
---@field layout GRIM.line.Decode.t<GRIM.line.Layout.t<any>> # any: the env type is chosen later, by the caller

-- Constructors ------------------------------------------------------------------------------------

---Make a slot without a width group.
---@generic E
---@param name string
---@param component GRIM.line.Component.t<E>
---@return GRIM.line.Layout.Slot<E>
function Layout.slot(name, component)
  return F.freeze({ name = name, component = component, group = Fmt.unbounded })
end

---Return the slot `s` in the width group `g`.
---@generic E
---@param g GRIM.line.Fmt.Group
---@param s GRIM.line.Layout.Slot<E>
---@return GRIM.line.Layout.Slot<E>
function Layout.sized(g, s) return F.freeze(Map.merge(s, { group = g })) end

---Make a segment that does not truncate. The function copies `slots`, so the caller keeps its
---list.
---@generic E
---@param name string
---@param slots GRIM.line.Layout.Slot<E>[]
---@return GRIM.line.Layout.Segment<E>
function Layout.segment(name, slots)
  return F.freeze({ name = name, slots = F.immutable(slots), truncate = false })
end

---Return the segment `s`, with the truncation point at its start.
---@generic E
---@param s GRIM.line.Layout.Segment<E>
---@return GRIM.line.Layout.Segment<E>
function Layout.truncating(s) return F.freeze(Map.merge(s, { truncate = true })) end

-- Editors (for each `GRIM.line.Layout.Named`) ----------------------------------------------------

---Make the predicate "the name of `x` is `name`".
---@param name string
---@return fun(x: GRIM.line.Layout.Named): boolean
local function named(name)
  return function(x) return x.name == name end
end

---Return the element `name` of `xs`, or `Nothing`.
---@generic N: GRIM.line.Layout.Named
---@param name string
---@param xs N[]
---@return Maybe<N>
function Layout.find(name, xs) return Maybe.find(named(name), xs) end

---Put `x` before the element `name`.
---@generic N: GRIM.line.Layout.Named
---@param name string
---@param x N
---@param xs N[]
---@return N[]
function Layout.insert_before(name, x, xs)
  return Seq.flat_map(function(y)
    if y.name == name then return { x, y } end
    return { y }
  end, xs)
end

---Put `x` after the element `name`.
---@generic N: GRIM.line.Layout.Named
---@param name string
---@param x N
---@param xs N[]
---@return N[]
function Layout.insert_after(name, x, xs)
  return Seq.flat_map(function(y)
    if y.name == name then return { y, x } end
    return { y }
  end, xs)
end

---Put `x` at the end.
---@generic N: GRIM.line.Layout.Named
---@param x N
---@param xs N[]
---@return N[]
function Layout.append(x, xs) return Seq.concat(xs, { x }) end

---Put `x` at the start.
---@generic N: GRIM.line.Layout.Named
---@param x N
---@param xs N[]
---@return N[]
function Layout.prepend(x, xs) return Seq.concat({ x }, xs) end

---Remove the element `name`.
---@generic N: GRIM.line.Layout.Named
---@param name string
---@param xs N[]
---@return N[]
function Layout.remove(name, xs) return Seq.filter(F.negate(named(name)), xs) end

---Replace the element `name` with `f(element)`.
---@generic N: GRIM.line.Layout.Named
---@param name string
---@param f fun(x: N): N
---@param xs N[]
---@return N[]
function Layout.replace(name, f, xs)
  return Seq.map(function(x)
    if x.name == name then return f(x) end
    return x
  end, xs)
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

---Replace the component of the slot `name`. The slot keeps its group.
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

---The decoders of the layouts that the user gives. An absent `group` or `truncate` gets its
---default.
---@type GRIM.line.Layout.Decoders
Layout.decoders = F.immutable({
  group = group,
  slot = slot,
  slots = slots,
  segment = segment,
  layout = D.list(segment),
})

-- Compilation -------------------------------------------------------------------------------------

---Compile slots into one component. Each slot is isolated (`C.guard`) and put in its group. The
---work is done one time, here.
---@generic E
---@param xs GRIM.line.Layout.Slot<E>[]
---@return GRIM.line.Component.t<E>
function Layout.compile_slots(xs)
  return C.cat(
    "",
    Seq.map(function(s) return C.group(s.group, C.guard(s.name, s.component)) end, xs)
  )
end

---Compile a layout into a renderer: the segments joined by `%=`. A segment that truncates starts
---with `%<`.
---@generic E
---@param layout GRIM.line.Layout.t<E>
---@return fun(env: E): GRIM.line.Fmt.t
function Layout.compile(layout)
  local renderers = Seq.map(function(s)
    local c, prefix = Layout.compile_slots(s.slots), F.bool("", Fmt.trunc, s.truncate)
    return function(env) return prefix .. C.run(c, env) end
  end, layout)
  return function(env) return table.concat(Seq.map_with(F.apply, env, renderers), Fmt.align) end
end

---@type GRIM.line.Layout
return F.immutable(Layout)
