# `web/methods/` — typed RPC methods

A **method** is how a client changes data: a typed remote procedure call (Meteor's `Meteor.methods`).
It is the RPC transport, the peer of `web/handlers/` (which is HTTP). One method per file; the file's
name is the method (`add_task.mlx` → `Add_task.add_task`).

Like everything under `web/`, a method file is **dual-compiled**: the server keeps the real handler; the
client keeps only what it needs to *call* the method (and optionally predict it). You never wire any of
that — you write a function.

## A method is a typed function

```ocaml
(* web/methods/add_task.mlx *)
let add_task (title : string) : Task.t = Task.create { Task.id = ""; title; body = "" }
```

That is the whole method. The fur ppx reads the signature and does the rest:

- **The wire contract is derived from the types.** `string -> Task.t` becomes the argument and result
  codecs automatically (primitives map directly; a `[@@deriving model] t` uses its codec; `list`/`option`
  wrap). A wrongly-typed call is a *compile error*; a malformed argument is rejected before the handler
  runs. You write no `~args`/`~result`, no codecs, no name string.
- **The body is server-only, stripped from the client *categorically*.** It lives in a slot the client
  build simply doesn't include — so whatever it touches (workflows, secrets, C-backed libraries) can
  never reach the bundle. This isn't a per-line annotation you can forget; it's the whole function, and
  with it whatever else stands in the file and only the server uses: a key, a helper, a module. The
  browser gets the call and what the call needs (a codec, what an optimistic guess uses). (Dune's plain
  `dev` profile, as in `dune build` and `fennec dev --debug`, adds a source map to a bundle, and that has
  the text of all your sources; `fennec dev` and a release make none.)
- **No `inv` parameter.** The caller is ambient — `Pulse.user_id ()` (Meteor's `this.userId`) inside the
  body or a `let%authorize` guard, `Pulse.signed_in ()` where there must be one (an anonymous caller is
  refused "Sign in first"), `Pulse.forbidden ()` to deny, `Pulse.not_found ()` for what isn't there (or
  isn't there for this caller) — not a threaded argument. A method just
  declares its real params. (Everything lives on the one `Pulse` facade — same module as `Pulse.call`.)

A hand-written `Pulse.method_ …` is left as it is — the combinator stays available as an escape hatch,
with its handler in `~server`. Anything else under the file's name is a build error: nobody could tell
which part of it is the server's.

## Calling a method

From a component, with the same Meteor feel — and full type safety:

```ocaml
ignore (Pulse.call Add_task.add_task "Buy milk")   (* a wrong argument type is a compile error *)
```

## `let%optimistic` — instant UI (latency compensation)

By default a method is server-only: the new row appears once the server's write propagates over the
reactive subscription (one round-trip). Add an **optimistic slot** and the client predicts the result
*immediately*, against its local cache:

```ocaml
let add_task (title : string) : Task.t = Task.create { Task.id = ""; title; body = "" }
let%optimistic add_task title          = Task.create { Task.id = ""; title; body = "" }
```

- **It's a separate, client-only function** — so it can differ intelligently from the handler (predict
  only the visible row while the server also charges a card, sends mail, runs a workflow), and *no server
  code can leak into it* (the split is the safety boundary). It's plain OCaml in the verbs you already
  use — it can read stores/signals like any component snippet. No `ignore`, no `sim`.
- **The guess is just a guess; the server is authoritative.** Insert ids mint from the call seed on both
  sides, so a string-id collection's optimistic row converges with the real one when the server's write
  arrives — no duplicate-then-vanish. Omit the slot entirely and you simply lose the instant feedback.
- **A rejected method reverts itself.** If the server raises — a `let%authorize` deny, a failed
  validation, any error — the optimistic guess is undone automatically (the predicted row disappears) and
  the call surfaces the error. There is no rollback code: dropping the guess reveals server truth, which
  is Meteor's latency-compensation revert. One caveat: if a handler *wrote* before it raised, that write
  persists unless the body is transactional — wrap it in `Pulse.transaction` or make it a `[@workflow]`,
  and the server rolls back too (so "raise = nothing happened" holds on both sides).

## `let%authorize` — a server-side guard

A guard that runs *before* the handler, server-side (authorization is the server's call, never the
client's). It raises to deny:

```ocaml
let place_order (cart : Cart.t) : Order.t = Orders.place cart
let%authorize place_order _cart = Auth.require_role `Customer   (* raises if not allowed *)
```

It receives the same arguments as the method (authorize editing a specific resource), and can use any
server-only check. Omit it for a public method.

## Escalating to a workflow

A method is the thin web edge. When its body grows past a couple of writes — multiple collections that
must change **atomically**, after-effects, retries, scheduling — don't fatten the method: extract the
logic into a `[@workflow]` (in `workflows/`) and have the method call it:

```ocaml
let place_order (cart : Cart.t) : Order.t = Orders.place cart   (* Orders.place is a [@workflow] *)
```

Why this is the right move, not just tidy:

- **The refactor is trivial** — both are plain functions; cut the body into a `let[@workflow]` and call it.
- **You gain machinery for free** — a workflow runs in the transparent transaction (atomic rollback),
  composes other workflows, fires `@after` reactions, and can be `@cron`-scheduled. The clearest signal
  to escalate is *"these writes must be atomic"* — that need is the workflow boundary.
- **It stays leak-proof** — the method's handler (and the workflow it calls, and everything that touches)
  is stripped from the client wholesale.

So the layering reads: **collection methods** (`Task.create`) for direct CRUD → **methods** for the typed
RPC verb → **workflows** for the orchestrated process. Edge → process; transport → logic.

## Good to know

- **Offline-first.** A call made while disconnected is queued and replayed on reconnect; the optimistic
  guess (if any) shows immediately. No userland code.
- **Server truth wins.** The optimistic guess is reconciled to the server's data when its write arrives;
  validation and authorization are enforced server-side regardless of what the client predicted.
- **One method per file.** The filename-named function is the method. A helper beside it stays on the
  server, unless the optimistic guess uses it. In the browser it has the type `only_on_the_server`, so
  a component that names it is told: what both sides use belongs in `collections/` or a component. A
  plain `.ml` in this folder is a helper that several methods share, and the browser never gets it.
