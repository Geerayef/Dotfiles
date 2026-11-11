-- ~ LSP progress —--------------------------------------------------------------------------- ~ ---
--
-- Architecture (Elm/TEA): a pure-by-contract transition
--   update : (World, Msg, Env) -> Either<ErrorEnv, World>
-- folded over the stream of `Msg`s delivered by Neovim's event loop. `vim.schedule` is
-- FIFO and never re-entrant, so the event loop *is* the queue: no queue, no flag.
-- The single mutable cell `W` is rebound in exactly one expression (`dispatch`) — the
-- moral equivalent of an `IORef` at Haskell's `main` edge.
--
-- Every operation is a `Step` (a Kleisli arrow `World -> Either<ErrorEnv, World>`);
-- transitions are `pipeline`s of steps. An expected failure (textlock) is an ordinary
-- `Left` that short-circuits its pipeline and is `absorb`ed at the operation boundary,
-- restoring the world the operation started from.
--
-- Time is data: delayed work (`settle`, retries) is a `Msg` posted for later and guarded
-- by a per-stream generation counter `gen`. No libuv timers: nothing to leak, stop, or
-- double-close.
--
-- Every Neovim call lives in `ENV`; errors are classified exactly once, at that edge,
-- into `ErrorEnv`. The core never pattern-matches error strings.

---@type GRIM.base.Func
local F = GRIM.base.func
---@type GRIM.base.Seq
local Seq = GRIM.base.seq
---@type GRIM.base.Map
local Map = GRIM.base.map
---@type GRIM.base.Match
local Match = GRIM.base.match
---@type GRIM.base.monad.Maybe
local Maybe = GRIM.base.monad.maybe
---@type GRIM.base.monad.Either
local Either = GRIM.base.monad.either
local notify = GRIM.notify.notify

--- Types ------------------------------------------------------------------------------------------

---@class Config
---@field spinner_frame_repeats integer
---@field done_delay_ms integer
---@field retry_interval_ms integer
---@field window_zindex integer

---An `Env` failure, classified once at the edge.
---@class ErrorEnv
---@field expected boolean # Transient editor state (textlock): skip or retry, never report.
---@field message string

---Lifecycle of a stream's resources. Illegal states are unrepresentable:
---a window implies a buffer and a stack slot; `idle` owns nothing.
---@class Idle
---@field tag "idle"
---@field bufnr nil

---@class Ready
---@field tag "ready"
---@field bufnr integer

---@class Showing
---@field tag "showing"
---@field bufnr integer
---@field winid integer # May have been closed externally; check with `live`.
---@field pos integer # Stack slot from the bottom, 1-based; slots form 1..k.

---@alias Phase Idle | Ready | Showing

---Immutable per-stream record (one per `(client_id, token)` work-done stream).
---@class ProgressState
---@field client_id integer
---@field is_done boolean
---@field spinner_idx integer
---@field gen integer # Bumped on every arm; a `settle` with a stale `gen` is ignored.
---@field message Maybe<string>
---@field phase Phase

---Typed partial update for `with` (a misspelt field is a type error).
---@class ProgressPatch
---@field is_done boolean?
---@field spinner_idx integer?
---@field gen integer?
---@field message Maybe<string>?
---@field phase Phase?

---How `render` brings a stream's float into the current tabpage.
---@alias ProgressAction "reopen" | "reposition" | "open"

---@alias StatesMap table<string, ProgressState>

---Immutable snapshot; replaced wholesale. The stack size is derived (`stack_size`).
---@class World
---@field states StatesMap

---A Kleisli arrow over `World`: the unit of composition of the core.
---@alias Step fun(w: World): Either<ErrorEnv, World>

---LSP work-done value as seen by `LspProgress` (runtime grafts `title` onto report/end).
---@class WorkDoneProgressValue
---@field kind "begin" | "report" | "end"
---@field title string?
---@field message string?
---@field percentage integer?
---@field cancellable boolean?

---@class MsgProgress
---@field kind "progress"
---@field data vim.event.lspprogress.data

---@class MsgDetach
---@field kind "detach"
---@field client_id integer

---@class MsgResize
---@field kind "resize"

---@class MsgTabEnter
---@field kind "tab_enter"

---@class MsgSettle
---@field kind "settle"
---@field key string
---@field gen integer

---@class MsgPurge
---@field kind "purge"
---@field key string

---Every event the core reacts to, as data (replayable, loggable, testable).
---@alias MSG MsgProgress | MsgDetach | MsgResize | MsgTabEnter | MsgSettle | MsgPurge
---@alias MsgKind "progress" | "detach" | "resize" | "tab_enter" | "settle" | "purge"

---The only impure surface (injected). Effects return `Either<ErrorEnv, _>` (unit effects
---yield `true`, so every `Right` is non-nil); queries are plain reads;
---`post`/`post_later`/`report` close the loop back into `dispatch`.
---@class Env
---@field open_win fun(bufnr: integer, enter: boolean, config: vim.api.keyset.win_config): Either<ErrorEnv, integer>
---@field close_win fun(winid: integer): Either<ErrorEnv, true>
---@field set_config fun(winid: integer, config: vim.api.keyset.win_config): Either<ErrorEnv, true>
---@field set_lines fun(bufnr: integer, lines: string[]): Either<ErrorEnv, true>
---@field create_buf fun(): Either<ErrorEnv, integer>
---@field delete_buf fun(bufnr: integer): Either<ErrorEnv, true>
---@field win_get_tabpage fun(winid: integer): Either<ErrorEnv, integer>
---@field strdisplaywidth fun(s: string): Either<ErrorEnv, integer>
---@field get_client_by_id fun(id: integer): Maybe<vim.lsp.Client>
---@field win_is_valid fun(winid: integer): boolean
---@field buf_is_valid fun(bufnr: integer): boolean
---@field current_tabpage fun(): integer
---@field lines fun(): integer
---@field cmdheight fun(): integer
---@field columns fun(): integer
---@field border fun(): Maybe<string>
---@field post fun(msg: MSG) # Deliver `msg` on the next event-loop tick.
---@field post_later fun(msg: MSG, ms: integer) # Deliver `msg` after `ms` milliseconds.
---@field report fun(err: ErrorEnv) # Surface an unexpected failure to the user.

--- Constants --------------------------------------------------------------------------------------

---@type Config
local CONFIG = F.immutable({
  spinner_frame_repeats = 2,
  done_delay_ms = 2000,
  retry_interval_ms = 100,
  window_zindex = 30,
})

---@type { spinner: string[], done: string }
local ICONS = F.immutable({
  spinner = GRIM.static.icon.spinner.dots_l,
  done = GRIM.static.icon.ui.check,
})

---@type string[]
local EXPECTED_ERRORS = F.immutable({
  "E11: Invalid in command%-line window",
  "E523: Not allowed here",
  "E565: Not allowed to change",
})

---@type ProgressAction[]
local RENDER_ACTIONS = F.immutable({ "reopen", "reposition", "open" })
---@type MsgKind[]
local MSG_KINDS = F.immutable({ "progress", "detach", "resize", "tab_enter", "settle", "purge" })

---@type Idle
local IDLE = F.immutable({ tag = "idle" })
---@type MsgResize
local MSG_RESIZE = F.immutable({ kind = "resize" })
---@type MsgTabEnter
local MSG_TAB_ENTER = F.immutable({ kind = "tab_enter" })

--- Utility ----------------------------------------------------------------------------------------

---Adapt `f` to a `Match.total` case by dropping the discriminant.
---@param f fun(...: any): any
---@return fun(tag: any, ...: any): any
local function untag(f)
  return function(_, ...) return f(...) end
end

---Join the present segments with `sep` (absent segments vanish, separators included).
---@param sep string
---@param segments Maybe<string>[]
---@return string
local function join(sep, segments) return table.concat(Maybe.cat_maybes(segments), sep) end

--- Errors -----------------------------------------------------------------------------------------
---Classification (edge) and recovery combinators (core)

---@param message string
---@return boolean
local function is_expected(message) return Seq.any(F.partial(string.find, message), EXPECTED_ERRORS) end

---`xpcall` handler: raw error -> `ErrorEnv`. Unexpected errors keep their traceback.
---@param err any
---@return ErrorEnv
local function classify(err)
  local message = tostring(err)
  local expected = is_expected(message)
  return F.immutable({
    expected = expected,
    message = expected and message or debug.traceback(message, 2),
  })
end

---An internal invariant violation (never expected, always reported).
---@param message string
---@return Left<ErrorEnv>
local function fault(message)
  return Either.left(F.immutable({ expected = false, message = "GRIM.progress: " .. message }))
end

---@param err ErrorEnv
---@return boolean
local function expected(err) return err.expected end

---Recovery: a failure of `step` satisfying `keep` runs `effect` and restores the world the
---step started from; any other failure propagates.
---@param keep fun(err: ErrorEnv): boolean
---@param effect fun(err: ErrorEnv)
---@param step Step
---@return Step
local function rescue(keep, effect, step)
  return function(w)
    return Either.or_else(
      function(err)
        return Either.map(F.const(w), Either.tap(effect, Either.of_pred(keep, err, err)))
      end,
      step(w)
    )
  end
end

---Operation boundary: an expected failure skips the operation (world unchanged).
---@param step Step
---@return Step
local function absorb(step) return rescue(expected, F.const(nil), step) end

---Release policy: an expected failure re-posts `retry` later and keeps the world (the state
---still owns its resources); an unexpected one propagates.
---@param retry MSG
---@param env Env
---@param step Step
---@return Step
local function retrying(retry, env, step)
  return rescue(expected, function() env.post_later(retry, CONFIG.retry_interval_ms) end, step)
end

---Commit the world even though `step` failed: the error is reported and the resources
---already recorded in the world stay tracked (no leak).
---@param env Env
---@param step Step
---@return Step
local function salvage(env, step) return rescue(F.const(true), env.report, step) end

--- Steps (Kleisli combinators) --------------------------------------------------------------------

---Left-to-right Kleisli composition (`>=>`); halts at the first `Left`. `pipeline()` == `return`.
---@param ... Step
---@return Step
local function pipeline(...)
  local steps = { ... }
  return function(w) return Either.fold(F.flip(F.apply), w, steps) end
end

---Focus a step on stream `key`: `f(w, s)` runs with the stream's state; `absent(w, key)`
---decides the outcome when there is none.
---@param absent fun(w: World, key: string): Either<ErrorEnv, World>
---@return fun(key: string, f: fun(w: World, s: ProgressState): Either<ErrorEnv, World>): Step
local function focus(absent)
  return function(key, f)
    return function(w)
      return Maybe.fold(
        function() return absent(w, key) end,
        F.partial(f, w),
        Maybe.of_nil(w.states[key])
      )
    end
  end
end

---Internal step: the state MUST exist; absence is a reported fault.
local at = focus(function(_, key) return fault(string.format("no state for key %s", key)) end)

---Entry point for delayed messages: the state MAY be gone (purged); absence is a no-op.
local at_opt = focus(Either.right)

---Run `step` only when the focused state satisfies `pred`.
---@param pred fun(s: ProgressState): boolean
---@param step Step
---@return fun(w: World, s: ProgressState): Either<ErrorEnv, World>
local function guard(pred, step)
  return function(w, s)
    if pred(s) then return step(w) end
    return Either.right(w)
  end
end

--- Records (pure) ---------------------------------------------------------------------------------

---@param bufnr integer
---@return Ready
local function ready(bufnr) return F.immutable({ tag = "ready", bufnr = bufnr }) end

---@param bufnr integer
---@param winid integer
---@param pos integer
---@return Showing
local function showing(bufnr, winid, pos)
  return F.immutable({ tag = "showing", bufnr = bufnr, winid = winid, pos = pos })
end

---@param client_id integer
---@return ProgressState
local function initial(client_id)
  return F.immutable({
    client_id = client_id,
    is_done = false,
    spinner_idx = 0,
    gen = 0,
    message = Maybe.nothing(),
    phase = IDLE,
  })
end

---@param s ProgressState
---@param patch ProgressPatch
---@return ProgressState
local function with(s, patch) return F.immutable(Map.merge(s, patch)) end

---@param states StatesMap
---@return World
local function world_of(states) return F.immutable({ states = F.immutable(states) }) end

---@param world World
---@param key string
---@param s ProgressState
---@return World
local function update_state(world, key, s) return world_of(Map.merge(world.states, { [key] = s })) end

---@param world World
---@param key string
---@return World
local function remove_state(world, key) return world_of(Map.omit({ key }, world.states)) end

---Lift a pure state edit to a step.
---@param key string
---@param f fun(s: ProgressState): ProgressState
---@return Step
local function modify(key, f)
  return at(key, function(w, s) return Either.right(update_state(w, key, f(s))) end)
end

---Fold `step_of(k)` over the keys whose state satisfies `pred` (selected up front, in sorted
---key order: deterministic).
---@param pred fun(s: ProgressState): boolean
---@param step_of fun(key: string): Step
---@return Step
local function each(pred, step_of)
  return function(w)
    return Either.fold(
      function(acc, k) return step_of(k)(acc) end,
      w,
      Seq.filter(function(k) return pred(w.states[k]) end, Map.keys(w.states))
    )
  end
end

--- Projections (pure) -----------------------------------------------------------------------------

---@param phase Phase
---@return boolean
local function is_showing(phase) return phase.tag == "showing" end

---@param s ProgressState
---@return boolean
local function slotted(s) return is_showing(s.phase) end

---@param s ProgressState
---@return boolean
local function is_done(s) return s.is_done end

---@param phase Phase
---@return Maybe<Showing>
local function showing_of(phase)
  return Maybe.of_pred(is_showing, phase) --[[@as Maybe<Showing>]]
end

---Only `Ready` and `Showing` own a buffer.
---@param phase Phase
---@return Maybe<integer>
local function bufnr_of(phase) return Maybe.of_nil(phase.bufnr) end

---@param phase Phase
---@return Maybe<integer>
local function pos_of(phase)
  return Maybe.map(function(p) return p.pos end, showing_of(phase))
end

---Showing with a window that still exists.
---@param s ProgressState
---@param env Env
---@return Maybe<Showing>
local function live(s, env)
  return Maybe.filter(function(p) return env.win_is_valid(p.winid) end, showing_of(s.phase))
end

---Number of reserved stack slots (derived).
---@param world World
---@return integer
local function stack_size(world) return #Seq.filter(slotted, Map.values(world.states)) end

---After the slot `closed_pos` is freed, shift every later slot down by one.
---@param states StatesMap
---@param closed_pos integer
---@return StatesMap
local function reflow(states, closed_pos)
  return Map.map_values(function(s)
    return Maybe.maybe(
      s,
      function(p) return with(s, { phase = showing(p.bufnr, p.winid, p.pos - 1) }) end,
      Maybe.filter(function(p) return p.pos > closed_pos end, showing_of(s.phase))
    )
  end, states)
end

--- Presentation (pure) ----------------------------------------------------------------------------

---Composite `client_id[:token]` key; a table token is dropped.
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

---Next spinner index (wrapping) and its frame.
---@param idx integer
---@return integer, string
local function advance(idx)
  local next_idx = idx % (#ICONS.spinner * CONFIG.spinner_frame_repeats) + 1
  return next_idx, ICONS.spinner[math.ceil(next_idx / CONFIG.spinner_frame_repeats)]
end

---`[client] [title]:`
---@param client vim.lsp.Client
---@param value WorkDoneProgressValue
---@return string
local function base(client, value)
  return join(" ", {
    Maybe.just(string.format("[%s]", client.name)),
    Maybe.map(F.partial(string.format, "%s:"), Maybe.of_nil(value.title)),
  })
end

---`✓ [client] [title]: DONE!`
---@param b string
---@return string
local function done(b) return table.concat({ ICONS.done, b, "DONE!" }, " ") end

---`⣾ [client] [title]: [message] (NN%)`
---@param b string
---@param value WorkDoneProgressValue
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

---Fold one LSP value into the state: `end` marks done (spinner frozen); otherwise the
---spinner advances. One allocation per call.
---@param s ProgressState
---@param client vim.lsp.Client
---@param value WorkDoneProgressValue
---@return ProgressState
local function message(s, client, value)
  local b = base(client, value)
  if value.kind == "end" then return with(s, { is_done = true, message = Maybe.just(done(b)) }) end
  local idx, frame = advance(s.spinner_idx)
  return with(
    s,
    { is_done = false, spinner_idx = idx, message = Maybe.just(progress(b, value, frame)) }
  )
end

---@param s ProgressState
---@return string
local function message_text(s) return Maybe.from_maybe("", s.message) end

---@param pos integer
---@param lines integer
---@param cmdheight integer
---@param border Maybe<string>
---@return integer
local function row(pos, lines, cmdheight, border)
  return lines - cmdheight - 1 - pos * Maybe.maybe(1, F.const(3), border)
end

---Float config for slot `pos`. `width` is clamped to >= 1 (`nvim_open_win` rejects 0).
---@param pos integer
---@param width integer
---@param env Env
---@return vim.api.keyset.win_config
local function config_of(pos, width, env)
  local w = math.max(width, 1)
  local border = env.border()
  return {
    relative = "editor",
    width = w,
    height = 1,
    row = row(pos, env.lines(), env.cmdheight(), border),
    col = env.columns() - w,
    focusable = false,
    style = "minimal",
    noautocmd = true,
    border = Maybe.from_maybe("", border),
    zindex = CONFIG.window_zindex,
  }
end

--- Effects: acquire / show ------------------------------------------------------------------------

---Ensure the stream exists and owns a buffer. Atomic: one allocation, recorded in the
---resulting `World` (later failures are `salvage`d, so the buffer is never orphaned).
---@param key string
---@param client_id integer
---@param env Env
---@return Step
local function ensure(key, client_id, env)
  return function(w)
    local s = Maybe.from_maybe_lazy(F.partial(initial, client_id), Maybe.of_nil(w.states[key]))
    return Either.map(
      F.partial(update_state, w, key),
      Maybe.fold(function()
        return Either.map(
          function(bufnr) return with(s, { phase = ready(bufnr) }) end,
          env.create_buf()
        )
      end, F.const(Either.right(s)), bufnr_of(s.phase))
    )
  end
end

---Open a float: a `Showing` (closed externally) keeps its slot; a `Ready` takes the
---next one. Expected failures leave the world unchanged (nothing half-allocated).
---@param key string
---@param env Env
---@return Step
local function open(key, env)
  return absorb(at(key, function(w, s)
    return Maybe.fold(
      function() return fault(string.format("open without a buffer: %s", key)) end,
      function(bufnr)
        local pos = Maybe.from_maybe_lazy(function() return stack_size(w) + 1 end, pos_of(s.phase))
        return Either.chain(
          env.strdisplaywidth(message_text(s)),
          function(width) return env.open_win(bufnr, false, config_of(pos, width, env)) end,
          function(winid)
            return Either.right(
              update_state(w, key, with(s, { phase = showing(bufnr, winid, pos) }))
            )
          end
        )
      end,
      bufnr_of(s.phase)
    )
  end))
end

---Move a live float to its slot (layout or width change).
---@param key string
---@param env Env
---@return Step
local function reposition(key, env)
  return absorb(at(key, function(w, s)
    return Maybe.maybe(Either.right(w), function(p)
      return Either.map(
        F.const(w),
        Either.chain(
          env.strdisplaywidth(message_text(s)),
          function(width) return env.set_config(p.winid, config_of(p.pos, width, env)) end
        )
      )
    end, live(s, env))
  end))
end

---Write the message into the stream's buffer (when both exist).
---@param key string
---@param env Env
---@return Step
local function write(key, env)
  return absorb(at(key, function(w, s)
    return Maybe.from_maybe(
      Either.right(w),
      Maybe.map2(
        function(bufnr, msg) return Either.map(F.const(w), env.set_lines(bufnr, { msg })) end,
        bufnr_of(s.phase),
        s.message
      )
    )
  end))
end

---Close the live float (raw: the caller decides the failure policy).
---@param key string
---@param env Env
---@return Step
local function close_live(key, env)
  return at(key, function(w, s)
    return Maybe.maybe(
      Either.right(w),
      function(p) return Either.map(F.const(w), env.close_win(p.winid)) end,
      live(s, env)
    )
  end)
end

---No live window -> open; live in this tabpage -> reposition; otherwise -> reopen
---(a tabpage query failure counts as "elsewhere").
---@param s ProgressState
---@param env Env
---@return ProgressAction
local function action(s, env)
  return Maybe.maybe("open", function(p)
    local here = Either.is_right_and(
      function(tp) return tp == env.current_tabpage() end,
      env.win_get_tabpage(p.winid)
    )
    return here and "reposition" or "reopen"
  end, live(s, env))
end

---Bring the float into the current tabpage, by action.
---@type fun(a: ProgressAction, key: string, env: Env): Step
local relocate = Match.total(RENDER_ACTIONS, {
  open = untag(open),
  reposition = untag(reposition),
  ---Close the float in the other tabpage, then reopen here in the same slot.
  ---An expected close failure aborts the reopen (no second window).
  reopen = function(_, key, env) return absorb(pipeline(close_live(key, env), open(key, env))) end,
})

---Relocate the float, then write the message.
---@param key string
---@param env Env
---@return Step
local function render(key, env)
  return at(
    key,
    function(w, s) return pipeline(relocate(action(s, env), key, env), write(key, env))(w) end
  )
end

---Schedule the stay-then-close: bump `gen` (invalidating any pending settle) and post a
---`settle` for this generation.
---@param key string
---@param env Env
---@return Step
local function arm(key, env)
  return at(key, function(w, s)
    local armed = with(s, { gen = s.gen + 1 })
    env.post_later(
      F.immutable({ kind = "settle", key = key, gen = armed.gen }),
      CONFIG.done_delay_ms
    )
    return Either.right(update_state(w, key, armed))
  end)
end

--- Effects: release -------------------------------------------------------------------------------

---Close the live window, then delete the buffer. Raw errors: the caller applies policy.
---Idempotent: a retry after a partial success skips what is already gone.
---@param s ProgressState
---@param env Env
---@return Either<ErrorEnv, true>
local function dispose(s, env)
  return Either.chain(
    Maybe.maybe(Either.right(true), function(p) return env.close_win(p.winid) end, live(s, env)),
    function()
      return Maybe.maybe(
        Either.right(true),
        env.delete_buf,
        Maybe.filter(env.buf_is_valid, bufnr_of(s.phase))
      )
    end
  )
end

---After `dispose`: free the slot (reflow + reposition later floats) and reset the state
---to `idle`, keeping `gen` monotonic.
---@param key string
---@param env Env
---@return Step
local function retire(key, env)
  return at(key, function(w, s)
    local reset = update_state(w, key, with(initial(s.client_id), { gen = s.gen }))
    return Maybe.maybe(Either.right(reset), function(p)
      return each(function(q)
        return Maybe.is_just_and(function(pos) return pos >= p.pos end, pos_of(q.phase))
      end, function(k) return reposition(k, env) end)(world_of(reflow(reset.states, p.pos)))
    end, showing_of(s.phase))
  end)
end

---Dispose and retire stream `msg.key`, then run `...`; expected failures retry `msg`.
---@param msg MsgSettle | MsgPurge
---@param env Env
---@param ... Step
---@return Step
local function release(msg, env, ...)
  return retrying(
    msg,
    env,
    pipeline(
      at(msg.key, function(w, s) return Either.map(F.const(w), dispose(s, env)) end),
      retire(msg.key, env),
      ...
    )
  )
end

--- Transitions ------------------------------------------------------------------------------------
--- (one per Msg kind: `(msg, env) -> Step`)

---ensure -> fold message -> render (salvaged) -> arm if done.
---@param msg MsgProgress
---@param env Env
---@return Step
local function on_progress(msg, env)
  local data = msg.data
  local key = key_of(data.client_id, data.params.token)
  local value = data.params.value --[[@as WorkDoneProgressValue]]
  return function(w)
    return Maybe.maybe(Either.right(w), function(client)
      return pipeline(
        ensure(key, data.client_id, env),
        modify(key, function(s) return message(s, client, value) end),
        salvage(env, render(key, env)),
        at(key, guard(is_done, arm(key, env)))
      )(w)
    end, env.get_client_by_id(data.client_id))
  end
end

---Close a finished stream, unless it was re-armed (stale `gen`) or resumed.
---@param msg MsgSettle
---@param env Env
---@return Step
local function on_settle(msg, env)
  return at_opt(
    msg.key,
    guard(F.all_of(is_done, function(s) return s.gen == msg.gen end), release(msg, env))
  )
end

---Release a stream and forget it.
---@param msg MsgPurge
---@param env Env
---@return Step
local function on_purge(msg, env)
  local forget = release(msg, env, function(w) return Either.right(remove_state(w, msg.key)) end)
  return at_opt(msg.key, function(w) return forget(w) end)
end

---Purge a client once it is gone or has no attached buffers.
---@param msg MsgDetach
---@param env Env
---@return Step
local function on_detach(msg, env)
  local detached = Maybe.is_nothing_or(
    function(c) return next(c.attached_buffers) == nil end,
    env.get_client_by_id(msg.client_id)
  )
  if not detached then return Either.right end
  return each(
    function(s) return s.client_id == msg.client_id end,
    function(k) return on_purge(F.immutable({ kind = "purge", key = k }), env) end
  )
end

---Reposition every live float (`reposition` skips the rest).
---@param _ MsgResize
---@param env Env
---@return Step
local function on_resize(_, env)
  return each(F.const(true), function(k) return reposition(k, env) end)
end

---Re-render every slotted stream in the entered tabpage.
---@param _ MsgTabEnter
---@param env Env
---@return Step
local function on_tab_enter(_, env)
  return each(slotted, function(k) return render(k, env) end)
end

---@type fun(kind: MsgKind, msg: MSG, env: Env): Step
local transition = Match.total(MSG_KINDS, {
  progress = untag(on_progress),
  detach = untag(on_detach),
  resize = untag(on_resize),
  tab_enter = untag(on_tab_enter),
  settle = untag(on_settle),
  purge = untag(on_purge),
})

---The transition function. Total over `Msg`; testable with a fake `Env`.
---@param world World
---@param msg MSG
---@param env Env
---@return Either<ErrorEnv, World>
local function update(world, msg, env) return transition(msg.kind, msg, env)(world) end

--- Edge -------------------------------------------------------------------------------------------
--- The one mutable cell, the Env, and the exports

---@type World
local W = world_of({})

-- `ENV` and `dispatch` are mutually recursive (ENV.post -> dispatch -> update(.., ENV)).
-- Lua has no `letrec`, so `ENV` is declared first and bound exactly once below.
---@type Env
local ENV

---W_{n+1} = update(W_n, msg_n). A throw anywhere in `update` becomes a `Left`; an expected
---`Left` is skipped silently, an unexpected one is reported; either way the previous
---snapshot is kept. Only ever invoked from the event loop (via `post`/`post_later`),
---hence serial by construction.
---@param msg MSG
local function dispatch(msg)
  W = Either.from_right(
    W,
    salvage(
      ENV,
      absorb(function(w) return Either.join(Either.try_with(classify, update, w, msg, ENV)) end)
    )(W)
  )
end

---Lift a unit API call to one returning `true` (every effect's `Right` is non-nil).
---@param f fun(...: any)
---@return fun(...: any): true
local function unit(f) return F.pipe(f, F.const(true)) end

ENV = F.immutable({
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
  lines = function() return vim.o.lines end,
  cmdheight = function() return vim.o.cmdheight end,
  columns = function() return vim.o.columns end,
  border = function()
    return Maybe.of_pred(function(s) return s ~= "" end, vim.o.winborder)
  end,
  post = function(msg)
    vim.schedule(function() dispatch(msg) end)
  end,
  post_later = function(msg, ms)
    vim.defer_fn(function() dispatch(msg) end, ms)
  end,
  report = function(err) notify("error", err.message) end,
})

---@class GRIM.progress
---@field on_progress fun(data: vim.event.lspprogress.data)
---@field on_lsp_detach fun(data: vim.event.lspdetach.data)
---@field on_resized fun()
---@field on_tab_enter fun()
return {
  ---@param data vim.event.lspprogress.data
  on_progress = function(data) ENV.post(F.immutable({ kind = "progress", data = data })) end,
  ---Posting defers past the event, so `attached_buffers` is already updated.
  ---@param data vim.event.lspdetach.data
  on_lsp_detach = function(data)
    ENV.post(F.immutable({ kind = "detach", client_id = data.client_id }))
  end,
  on_resized = function() ENV.post(MSG_RESIZE) end,
  on_tab_enter = function() ENV.post(MSG_TAB_ENTER) end,
}
