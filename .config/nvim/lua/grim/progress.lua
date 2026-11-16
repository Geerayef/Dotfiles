--- ~ Progress: floating windows that show the progress of LSP servers ----------------------- ~ ---
---
---Each LSP work-done stream (a `client_id` and a `token`) gets one float at the bottom right of
---the editor. The floats stack upwards. When a stream ends, its float shows `DONE!` for 2
---seconds, then it closes, and the floats above it move down.
---
---**Architecture** (Elm: `update` and `view`, with a runtime that draws the view):
---  - **Core (pure).** A Mealy machine (`grim.base.mealy`). The state is a `World`: the text and
---    the slot of each stream. An input is a `Msg`. `Progress.step(world, msg)` gives the next
---    world and the outputs. It calls no Neovim function, so a test compares its results with
---    literal tables.
---  - **View (pure).** `Progress.view(world)` gives the floats that must show: a key, a text and
---    a slot for each one. The output `paint(views)` carries this list.
---  - **Painter (edge).** It makes the windows agree with the last view (a reconciler, like the
---    virtual DOM of Elm). It keeps the buffer and the window of each float in a `Ref`. It opens,
---    moves and closes windows, and it computes the geometry (`Progress.layout`).
---  - **Observations (edge).** A subscription reads the editor (the name of the client, its
---    buffers) and puts the result in the input. So `step` never reads the editor.
---
---**Failure.** The painter changes each error into an `ErrorEnv` one time. An expected error
---(textlock) stops the change of that float, and the painter gives the input `blocked`. `step`
---then plans one `repaint` 100 ms later. The painter reports an unexpected error.
---
---**Time is data.** A delayed message contains the generation number `gen` of its stream.
---`step` ignores a message with an old number. So no timer must be stopped, and no timer can
---leak.
---
---```lua
---GRIM.effect.subscribe("GRIM.progress", GRIM.progress.subscriptions) -- in `core.auto`
---```
---@class GRIM.progress
local Progress = {}

local Effect = require("grim.effect")
local Either = require("grim.base.monad.either")
local F = require("grim.base.func")
local Map = require("grim.base.map")
local Match = require("grim.base.match")
local Maybe = require("grim.base.monad.maybe")
local Mealy = require("grim.base.mealy")
local Notify = require("grim.notify")
local Ref = require("grim.base.ref")
local Seq = require("grim.base.seq")
local Static = require("grim.static")

-- Types: core -------------------------------------------------------------------------------------

---@class GRIM.progress.Config
---@field spinner_frame_repeats integer
---@field done_delay_ms integer
---@field retry_interval_ms integer
---@field window_zindex integer

---The record of one work-done stream (`client_id` and `token`). It is immutable.
---@class GRIM.progress.Stream
---@field client_id integer
---@field text string        # The line of the float.
---@field is_done boolean
---@field spinner_idx integer
---@field gen integer        # Increased by each `end`. A `settle` with an old `gen` is ignored.
---@field pos Maybe<integer> # The slot in the stack, from the bottom. `Nothing`: no float.

---@alias GRIM.progress.Streams table<string, GRIM.progress.Stream>

---The state of the machine. The slots of the streams that show are always 1..k.
---@class GRIM.progress.World
---@field streams GRIM.progress.Streams
---@field retry boolean # `true` if a `repaint` is planned.

---One float that must show.
---@class GRIM.progress.View
---@field key string
---@field text string
---@field pos integer

---The work-done value of `LspProgress`. (Neovim adds `title` to `report` and `end`.)
---@class GRIM.progress.Value
---@field kind "begin" | "report" | "end"
---@field title string?
---@field message string?
---@field percentage integer?

---A progress value, with the name of its client. The name is `Nothing` if the client is gone.
---@class GRIM.progress.MsgProgress
---@field tag "progress"
---@field client_id integer
---@field name Maybe<string>
---@field token lsp.ProgressToken?
---@field value GRIM.progress.Value

---A client detached from a buffer. `detached` is `true` if the client is gone or has no buffer.
---@class GRIM.progress.MsgDetach
---@field tag "detach"
---@field client_id integer
---@field detached boolean

---The float of the stream `key` can close, if `gen` is still current.
---@class GRIM.progress.MsgSettle
---@field tag "settle"
---@field key string
---@field gen integer

---@class GRIM.progress.MsgSignal
---@field tag "resize" | "tab_enter" | "blocked" | "repaint"

---Each input of the machine, as data (it can be replayed, recorded and tested):
---  - `progress`, `detach`: LSP events.
---  - `resize` (`VimResized`, `TermLeave`), `tab_enter` (`TabEnter`): paint again.
---  - `settle`: a delayed message of `step`.
---  - `blocked`: from the painter, when an expected error stopped it.
---  - `repaint`: a delayed message of `step`, after `blocked`.
---@alias GRIM.progress.Msg
---| GRIM.progress.MsgProgress
---| GRIM.progress.MsgDetach
---| GRIM.progress.MsgSettle
---| GRIM.progress.MsgSignal

---Make the floats agree with `views`.
---@class GRIM.progress.Paint
---@field tag "paint"
---@field views GRIM.progress.View[]

---@alias GRIM.progress.Output GRIM.progress.Paint | GRIM.effect.Command

-- Types: edge -------------------------------------------------------------------------------------

---A failure of `Env`, classified one time.
---@class GRIM.progress.ErrorEnv
---@field expected boolean # A temporary state of the editor (textlock): retry, do not report.
---@field message string

---@alias GRIM.progress.Id Either<GRIM.progress.ErrorEnv, integer>
---@alias GRIM.progress.Unit Either<GRIM.progress.ErrorEnv, true>

---The values of the editor that the geometry of a float needs.
---@class GRIM.progress.Screen
---@field lines integer
---@field cmdheight integer
---@field columns integer
---@field border Maybe<string>

---What the painter knows about one float.
---@class GRIM.progress.Float
---@field bufnr integer
---@field winid Maybe<integer> # `Nothing` if the window could not open.

---The effects and queries of the edge. It is a parameter, so a test can give a different one.
---@class GRIM.progress.Env
---@field open_win fun(bufnr: integer, enter: boolean, config: vim.api.keyset.win_config): GRIM.progress.Id
---@field close_win fun(winid: integer): GRIM.progress.Unit
---@field set_config fun(winid: integer, config: vim.api.keyset.win_config): GRIM.progress.Unit
---@field set_lines fun(bufnr: integer, lines: string[]): GRIM.progress.Unit
---@field create_buf fun(): GRIM.progress.Id
---@field delete_buf fun(bufnr: integer): GRIM.progress.Unit
---@field win_get_tabpage fun(winid: integer): GRIM.progress.Id
---@field strdisplaywidth fun(s: string): GRIM.progress.Id
---@field get_client_by_id fun(id: integer): Maybe<vim.lsp.Client>
---@field win_is_valid fun(winid: integer): boolean
---@field buf_is_valid fun(bufnr: integer): boolean
---@field current_tabpage fun(): integer
---@field screen fun(): GRIM.progress.Screen

---The painter of one machine.
---@class GRIM.progress.Painter
---@field paint fun(views: GRIM.progress.View[], send: fun(i: GRIM.progress.Msg))
---@field floats fun(): table<string, GRIM.progress.Float>

-- Constants ---------------------------------------------------------------------------------------

---@type GRIM.progress.Config
local CONFIG = F.immutable({
  spinner_frame_repeats = 2,
  done_delay_ms = 2000,
  retry_interval_ms = 100,
  window_zindex = 30,
})

---@type { spinner: string[], done: string }
local ICONS = F.immutable({
  spinner = Static.icon.spinner.dots_l,
  done = Static.icon.ui.check,
})

---@type string[]
local EXPECTED_ERRORS = F.immutable({
  "E11: Invalid in command%-line window",
  "E523: Not allowed here",
  "E565: Not allowed to change",
})

---@type string[]
local MSG_TAGS = F.immutable({
  "progress",
  "detach",
  "settle",
  "resize",
  "tab_enter",
  "blocked",
  "repaint",
})

local NONE = Mealy.NONE
---@type GRIM.progress.MsgSignal
local BLOCKED = F.immutable({ tag = "blocked" })
---@type GRIM.progress.MsgSignal
local REPAINT = F.immutable({ tag = "repaint" })

-- Utility -----------------------------------------------------------------------------------------

---Join the present segments with `sep`. An absent segment and its separator do not show.
---@param sep string
---@param segments Maybe<string>[]
---@return string
local function join(sep, segments) return table.concat(Maybe.cat_maybes(segments), sep) end

-- Core: records -----------------------------------------------------------------------------------

---@param streams GRIM.progress.Streams
---@param retry boolean
---@return GRIM.progress.World
local function world_of(streams, retry)
  return F.immutable({ streams = F.immutable(streams), retry = retry })
end

---@param client_id integer
---@return GRIM.progress.Stream
local function initial(client_id)
  return F.immutable({
    client_id = client_id,
    text = "",
    is_done = false,
    spinner_idx = 0,
    gen = 0,
    pos = Maybe.nothing(),
  })
end

---@param s GRIM.progress.Stream
---@param patch table # Fields of `GRIM.progress.Stream`.
---@return GRIM.progress.Stream
local function with(s, patch) return F.immutable(Map.merge(s, patch)) end

---@param s GRIM.progress.Stream
---@return boolean
local function is_shown(s) return Maybe.is_just(s.pos) end

---@param s GRIM.progress.Stream
---@return integer
local function pos_of(s) return Maybe.from_maybe(0, s.pos) end

---The keys of the streams that show, from the bottom slot to the top slot.
---@param streams GRIM.progress.Streams
---@return string[]
local function shown_keys(streams)
  return Seq.sort_by(
    function(k) return pos_of(streams[k]) end,
    Seq.filter(function(k) return is_shown(streams[k]) end, Map.keys(streams))
  )
end

---Give the streams that show the slots 1..k, in the order of their old slots. (After a float
---closes, each float above it moves down.)
---@param streams GRIM.progress.Streams
---@return GRIM.progress.Streams
local function compact(streams)
  local slot = Map.from_entries(Seq.imap(function(k, i) return { k, i } end, shown_keys(streams)))
  return Map.from_entries(Seq.map(function(e)
    local k, s = e[1], e[2]
    if slot[k] == nil then return e end
    return { k, with(s, { pos = Maybe.just(slot[k]) }) }
  end, Map.entries(streams)))
end

-- Core: presentation ------------------------------------------------------------------------------

---The key `client_id[:token]`. A token that is a table is not used.
---@param client_id integer
---@param token lsp.ProgressToken?
---@return string
local function key_of(client_id, token)
  return join(":", {
    Maybe.just(tostring(client_id)),
    Maybe.map(
      tostring,
      Maybe.filter(function(t) return type(t) ~= "table" end, Maybe.of_nil(token))
    ),
  })
end

---The next index of the spinner (it wraps), and its frame.
---@param idx integer
---@return integer, string
local function advance(idx)
  local next_idx = idx % (#ICONS.spinner * CONFIG.spinner_frame_repeats) + 1
  return next_idx, ICONS.spinner[math.ceil(next_idx / CONFIG.spinner_frame_repeats)]
end

---`[client] [title]:`
---@param name string
---@param value GRIM.progress.Value
---@return string
local function base(name, value)
  return join(" ", {
    Maybe.just(string.format("[%s]", name)),
    Maybe.map(F.partial(string.format, "%s:"), Maybe.of_nil(value.title)),
  })
end

---`✓ [client] [title]: DONE!`
---@param b string
---@return string
local function done(b) return table.concat({ ICONS.done, b, "DONE!" }, " ") end

---`⣾ [client] [title]: [message] (NN%)`
---@param b string
---@param value GRIM.progress.Value
---@param frame string
---@return string
local function progress(b, value, frame)
  return join(" ", {
    Maybe.just(frame),
    Maybe.just(b),
    Maybe.of_nil(value.message),
    Maybe.map(F.partial(string.format, "(%3d%%)"), Maybe.of_nil(value.percentage)),
  })
end

---Add one LSP value to the stream. `end` marks the stream as done (the spinner stops); another
---value moves the spinner.
---@param s GRIM.progress.Stream
---@param name string
---@param value GRIM.progress.Value
---@return GRIM.progress.Stream
local function fold_value(s, name, value)
  local b = base(name, value)
  if value.kind == "end" then return with(s, { is_done = true, text = done(b) }) end
  local idx, frame = advance(s.spinner_idx)
  return with(s, { is_done = false, spinner_idx = idx, text = progress(b, value, frame) })
end

---Return the floats that must show, from the bottom slot to the top slot.
---@param world GRIM.progress.World
---@return GRIM.progress.View[]
function Progress.view(world)
  return Seq.map(function(k)
    local s = world.streams[k]
    return F.immutable({ key = k, text = s.text, pos = pos_of(s) })
  end, shown_keys(world.streams))
end

---@param world GRIM.progress.World
---@return GRIM.progress.Paint
local function paint(world) return F.immutable({ tag = "paint", views = Progress.view(world) }) end

-- Core: transitions -------------------------------------------------------------------------------
-- One for each tag of `Msg`: `(msg, world) -> world, outputs` (Elm: `update msg model`). Each one
-- is pure.

---Add the value to its stream. A new float takes the slot above the others. When the stream
---ends, plan its `settle`.
---@param i GRIM.progress.MsgProgress
---@param w GRIM.progress.World
---@return GRIM.progress.World, GRIM.progress.Output[]
local function on_progress(i, w)
  if Maybe.is_nothing(i.name) then return w, NONE end
  local key = key_of(i.client_id, i.token)
  local old = Maybe.from_maybe_lazy(F.partial(initial, i.client_id), Maybe.of_nil(w.streams[key]))
  local next_slot = Maybe.just(#shown_keys(w.streams) + 1)
  local s = with(fold_value(old, Maybe.from_maybe("", i.name), i.value), {
    pos = Maybe.alt(old.pos, next_slot),
  })
  if not s.is_done then
    local w2 = world_of(Map.insert(key, s, w.streams), w.retry)
    return w2, { paint(w2) }
  end
  local armed = with(s, { gen = s.gen + 1 })
  local w2 = world_of(Map.insert(key, armed, w.streams), w.retry)
  local settle = F.immutable({ tag = "settle", key = key, gen = armed.gen })
  return w2, { paint(w2), Effect.after(CONFIG.done_delay_ms, settle) }
end

---Close the float of a stream that is done, unless the stream continued or ended again (then
---`gen` is old). The stream stays, without a slot, so that `gen` only increases.
---@param i GRIM.progress.MsgSettle
---@param w GRIM.progress.World
---@return GRIM.progress.World, GRIM.progress.Output[]
local function on_settle(i, w)
  local s = w.streams[i.key]
  if s == nil or not s.is_done or s.gen ~= i.gen then return w, NONE end
  local reset = with(initial(s.client_id), { gen = s.gen })
  local w2 = world_of(compact(Map.insert(i.key, reset, w.streams)), w.retry)
  return w2, { paint(w2) }
end

---Forget each stream of a client that is detached.
---@param i GRIM.progress.MsgDetach
---@param w GRIM.progress.World
---@return GRIM.progress.World, GRIM.progress.Output[]
local function on_detach(i, w)
  if not i.detached then return w, NONE end
  local kept = Map.filter_values(function(s) return s.client_id ~= i.client_id end, w.streams)
  local w2 = world_of(compact(kept), w.retry)
  return w2, { paint(w2) }
end

---Paint again (the screen or the tab page changed).
---@param _ GRIM.progress.MsgSignal
---@param w GRIM.progress.World
---@return GRIM.progress.World, GRIM.progress.Output[]
local function on_signal(_, w) return w, { paint(w) } end

---An expected error stopped the painter: plan one `repaint`. If one is planned, do nothing.
---@param _ GRIM.progress.MsgSignal
---@param w GRIM.progress.World
---@return GRIM.progress.World, GRIM.progress.Output[]
local function on_blocked(_, w)
  if w.retry then return w, NONE end
  return world_of(w.streams, true), { Effect.after(CONFIG.retry_interval_ms, REPAINT) }
end

---@param _ GRIM.progress.MsgSignal
---@param w GRIM.progress.World
---@return GRIM.progress.World, GRIM.progress.Output[]
local function on_repaint(_, w)
  local w2 = world_of(w.streams, false)
  return w2, { paint(w2) }
end

---The dispatch on the tag of the message. An unknown tag raises an error.
---@type fun(i: GRIM.progress.Msg, w: GRIM.progress.World): GRIM.progress.World, GRIM.progress.Output[]
local transition = Match.tagged(MSG_TAGS, {
  progress = on_progress,
  detach = on_detach,
  settle = on_settle,
  resize = on_signal,
  tab_enter = on_signal,
  blocked = on_blocked,
  repaint = on_repaint,
})

---The world without streams.
---@type GRIM.progress.World
Progress.init = world_of({}, false)

---The transition of the machine. It is pure and total over `Msg`.
---@param world GRIM.progress.World
---@param msg GRIM.progress.Msg
---@return GRIM.progress.World, GRIM.progress.Output[]
function Progress.step(world, msg) return transition(msg, world) end

-- Edge: geometry (pure) ---------------------------------------------------------------------------

---@param pos integer
---@param screen GRIM.progress.Screen
---@return integer
local function row(pos, screen)
  return screen.lines - screen.cmdheight - 1 - pos * Maybe.maybe(1, F.const(3), screen.border)
end

---The window configuration of a float in slot `pos`, with a text of `width` cells. The width is
---at least 1, because `nvim_open_win` rejects 0.
---@param pos integer
---@param width integer
---@param screen GRIM.progress.Screen
---@return vim.api.keyset.win_config
function Progress.layout(pos, width, screen)
  local w = math.max(width, 1)
  return {
    relative = "editor",
    width = w,
    height = 1,
    row = row(pos, screen),
    col = screen.columns - w,
    focusable = false,
    style = "minimal",
    noautocmd = true,
    border = Maybe.from_maybe("", screen.border),
    zindex = CONFIG.window_zindex,
  }
end

-- Edge: errors ------------------------------------------------------------------------------------

---@param message string
---@return boolean
local function is_expected(message) return Seq.any(F.partial(string.find, message), EXPECTED_ERRORS) end

---The `xpcall` handler: change a raw error into an `ErrorEnv`. An unexpected error keeps its
---traceback.
---@param err unknown
---@return GRIM.progress.ErrorEnv
local function classify(err)
  local text = tostring(err)
  if is_expected(text) then return F.immutable({ expected = true, message = text }) end
  return F.immutable({ expected = false, message = debug.traceback(text, 2) })
end

---@param err GRIM.progress.ErrorEnv
---@return boolean
local function expected(err) return err.expected end

-- Edge: painter -----------------------------------------------------------------------------------

---Close the window of a float, then delete its buffer. Each part that is already gone is
---skipped, so a retry after a partial success is correct.
---@param f GRIM.progress.Float
---@param env GRIM.progress.Env
---@return GRIM.progress.Unit
local function erase(f, env)
  return Either.chain(
    Maybe.maybe(Either.right(true), env.close_win, Maybe.filter(env.win_is_valid, f.winid)),
    function()
      return Maybe.maybe(
        Either.right(true),
        env.delete_buf,
        Maybe.filter(env.buf_is_valid, Maybe.just(f.bufnr))
      )
    end
  )
end

---Move the live window `winid` to `config`. A window in another tab page closes, and a new one
---opens in the current tab page. If the close fails, nothing opens (never two windows).
---@param winid integer
---@param bufnr integer
---@param config vim.api.keyset.win_config
---@param env GRIM.progress.Env
---@return GRIM.progress.Id
local function move(winid, bufnr, config, env)
  local here = Either.is_right_and(
    function(tp) return tp == env.current_tabpage() end,
    env.win_get_tabpage(winid)
  )
  if here then return Either.map(F.const(winid), env.set_config(winid, config)) end
  return Either.chain(
    env.close_win(winid),
    function() return env.open_win(bufnr, false, config) end
  )
end

---Show the buffer `bufnr` in slot `view.pos`: move the old window, or open a new one.
---@param view GRIM.progress.View
---@param bufnr integer
---@param old_win Maybe<integer> # A window that shows `bufnr`.
---@param env GRIM.progress.Env
---@return GRIM.progress.Id
local function place(view, bufnr, old_win, env)
  return Either.bind(
    function(config)
      return Maybe.fold(
        function() return env.open_win(bufnr, false, config) end,
        function(winid) return move(winid, bufnr, config, env) end,
        Maybe.filter(env.win_is_valid, old_win)
      )
    end,
    Either.map(
      function(width) return Progress.layout(view.pos, width, env.screen()) end,
      env.strdisplaywidth(view.text)
    )
  )
end

---Draw one view. Return the float that results (`Nothing` if no buffer exists) and the error
---that stopped the draw. A failed draw keeps each part that exists, so no part leaks.
---@param view GRIM.progress.View
---@param old Maybe<GRIM.progress.Float>
---@param env GRIM.progress.Env
---@return Maybe<GRIM.progress.Float>, Maybe<GRIM.progress.ErrorEnv>
local function draw(view, old, env)
  local old_buf = Maybe.filter(env.buf_is_valid, Maybe.map(function(f) return f.bufnr end, old))
  -- A new buffer has no window: the window of a deleted buffer is closed with it.
  local old_win = Maybe.then_(old_buf, Maybe.bind(function(f) return f.winid end, old))
  local buf = Maybe.fold(env.create_buf, Either.right, old_buf)
  if Either.is_left(buf) then return Maybe.nothing(), Either.to_maybe_left(buf) end
  local bufnr = Either.from_right(0, buf)
  local win = Either.chain(
    env.set_lines(bufnr, { view.text }),
    function() return place(view, bufnr, old_win, env) end
  )
  local winid = Either.either(
    function() return Maybe.filter(env.win_is_valid, old_win) end,
    Maybe.just,
    win
  )
  return Maybe.just(F.immutable({ bufnr = bufnr, winid = winid })), Either.to_maybe_left(win)
end

---Make the painter of a machine. It keeps the floats in a `Ref`; only `paint` changes them.
---@param env GRIM.progress.Env
---@return GRIM.progress.Painter
function Progress.painter(env)
  ---@type Ref<table<string, GRIM.progress.Float>>
  local floats = Ref.new(Map.EMPTY)

  ---@param views GRIM.progress.View[]
  ---@param send fun(i: GRIM.progress.Msg)
  local function paint_views(views, send)
    local old = Ref.get(floats)
    local wanted = Map.from_entries(Seq.map(function(v) return { v.key, true } end, views))
    local stale = Seq.filter(function(k) return wanted[k] == nil end, Map.keys(old))
    -- A float whose erase fails stays, so that the next paint erases it.
    local erased = Seq.map(function(k) return { k, erase(old[k], env) } end, stale)
    local kept = Seq.map(
      function(e) return { e[1], old[e[1]] } end,
      Seq.filter(function(e) return Either.is_left(e[2]) end, erased)
    )
    local drawn = Seq.map(function(v)
      local f, err = draw(v, Maybe.of_nil(old[v.key]), env)
      return { key = v.key, float = f, err = err }
    end, views)
    Ref.set(
      floats,
      F.immutable(Map.from_entries(Seq.concat(
        kept,
        Maybe.map_maybes(function(d)
          return Maybe.map(function(f) return { d.key, f } end, d.float)
        end, drawn)
      )))
    )
    local errors = Seq.concat(
      Either.lefts(Seq.map(function(e) return e[2] end, erased)),
      Maybe.map_maybes(function(d) return d.err end, drawn)
    )
    Seq.iter(
      function(err) Notify.later("error", err.message) end,
      Seq.filter(F.negate(expected), errors)
    )
    if Seq.any(expected, errors) then send(BLOCKED) end
  end

  return F.immutable({ paint = paint_views, floats = function() return Ref.get(floats) end })
end

-- Edge: Neovim ------------------------------------------------------------------------------------

---Change a call without a result into a call that gives `true` (each `Right` is not `nil`).
---@param f fun(...: any) # any: variadic
---@return fun(...: any): true # any: variadic
local function unit(f) return F.pipe(f, F.const(true)) end

---The effects and queries of Neovim.
---@type GRIM.progress.Env
Progress.env = F.immutable({
  open_win = Either.capture_with(classify, vim.api.nvim_open_win),
  close_win = Either.capture_with(
    classify,
    unit(function(winid) return vim.api.nvim_win_close(winid, true) end)
  ),
  set_config = Either.capture_with(classify, unit(vim.api.nvim_win_set_config)),
  set_lines = Either.capture_with(
    classify,
    unit(function(bufnr, lines) return vim.api.nvim_buf_set_lines(bufnr, 0, 1, false, lines) end)
  ),
  create_buf = Either.capture_with(
    classify,
    function() return vim.api.nvim_create_buf(false, true) end
  ),
  delete_buf = Either.capture_with(
    classify,
    unit(function(bufnr) return vim.api.nvim_buf_delete(bufnr, { force = true }) end)
  ),
  win_get_tabpage = Either.capture_with(classify, vim.api.nvim_win_get_tabpage),
  strdisplaywidth = Either.capture_with(classify, vim.fn.strdisplaywidth),
  get_client_by_id = function(id) return Maybe.of_nil(vim.lsp.get_client_by_id(id)) end,
  win_is_valid = vim.api.nvim_win_is_valid,
  buf_is_valid = vim.api.nvim_buf_is_valid,
  current_tabpage = vim.api.nvim_get_current_tabpage,
  screen = function()
    return F.immutable({
      lines = vim.o.lines,
      cmdheight = vim.o.cmdheight,
      columns = vim.o.columns,
      border = Maybe.of_pred(function(s) return s ~= "" end, vim.o.winborder),
    })
  end,
})

---Start a machine with the effects `env`. `require` starts one with `Progress.env`; a test can
---start its own.
---@param env GRIM.progress.Env
---@return GRIM.base.Mealy.t<GRIM.progress.World, GRIM.progress.Msg>
function Progress.machine(env)
  local painter = Progress.painter(env)
  return Mealy.new({
    init = Progress.init,
    step = Progress.step,
    run = Effect.interpreter({ paint = function(o, send) painter.paint(o.views, send) end }),
    trace = Effect.tracer("progress"),
  })
end

---The machine of the editor. `require` makes only its cells (A3): no autocmd, timer or window.
local machine = Progress.machine(Progress.env)

---Return the current world (for tests and `:lua =`).
---@return GRIM.progress.World
function Progress.world() return machine.state() end

---Read the editor on the next tick, and give the result to the machine. On the next tick the
---event is complete: for example, after `LspDetach`, `attached_buffers` is updated.
---@param observe fun(): GRIM.progress.Msg
local function post(observe)
  vim.schedule(function() machine.send(observe()) end)
end

---@param id integer
---@return Maybe<vim.lsp.Client>
local function client(id) return Progress.env.get_client_by_id(id) end

---@param c vim.lsp.Client
---@return boolean
local function has_no_buffer(c) return next(c.attached_buffers) == nil end

---The autocmd events of the machine, as data. `core.auto` installs them.
---@type GRIM.effect.Sub[]
Progress.subscriptions = F.immutable({
  F.immutable({
    events = { "LspProgress" },
    pattern = { "begin", "report", "end" },
    input = function(ev)
      local data = ev.data
      post(function()
        return F.immutable({
          tag = "progress",
          client_id = data.client_id,
          name = Maybe.map(function(c) return c.name end, client(data.client_id)),
          token = data.params.token,
          value = data.params.value,
        })
      end)
    end,
  }),
  F.immutable({
    events = { "LspDetach" },
    input = function(ev)
      local id = ev.data.client_id
      post(
        function()
          return F.immutable({
            tag = "detach",
            client_id = id,
            detached = Maybe.is_nothing_or(has_no_buffer, client(id)),
          })
        end
      )
    end,
  }),
  F.immutable({
    events = { "VimResized", "TermLeave" },
    input = function() post(F.const(F.immutable({ tag = "resize" }))) end,
  }),
  F.immutable({
    events = { "TabEnter" },
    input = function() post(F.const(F.immutable({ tag = "tab_enter" }))) end,
  }),
})

---@type GRIM.progress
return F.immutable(Progress)
