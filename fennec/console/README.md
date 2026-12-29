# `fennec console` — a live REPL with the app + framework loaded

`fennec console` boots the whole app — the framework, your libraries, the data backend (the persistent
burrow in dev) — into an OCaml toplevel and drops you into a REPL, like `iex -S mix` or `rails console`.
You evaluate against the **live runtime**, with the app's own modules in scope:

```
fennec» Task.where Task.([%q title =~ "^Buy"])
fennec» Accounts.create_user (Accounts.current ()) ~username:"ada" ~email:"ada@example.com" ()
fennec» Paths.Main.contact ()
```

Four ways in, from any folder of the app:

- **`fennec console`** — a standalone REPL (no HTTP server), on the database of the `fennec dev` that
  runs, or else of the project's port (`--port N` for another; an explicit `MONGO_URL` wins).
- **`fennec console --eval 'Task.count []'`** — one phrase and exit (`rails runner` / `mix run -e`):
  prints the result, exits 1 on a type error or an exception. For scripts, deploy steps and system
  tests — hunt's `System.console sb phrase` runs it on a scenario's own sandbox database.
- **`fennec console < backfill.ml`**, or anything else in a pipe — each phrase up to its `;;`, one after the
  other as they come in. The first that fails ends it, with the line of the script and exit code 1.
- **`fennec dev --console`** — the dev loop *and* a REPL pinned to the bottom of the feed; HTTP, build
  results, and errors stream above while you evaluate below (the `iex -S mix phx.server` shape).

## The load-bearing trick

The REPL runs *inside* a server process that is linked with `-linkall`, so `Toploop.execute_phrase`
resolves the process's **own linked modules against their live runtime symbols** — no second process, no
reloaded copy. That's what makes `Pulse.find` hit the live burrow exactly like the app does.

**Typing a phrase against the RIGHT interfaces.** The toplevel needs the `.cmi` files of what is linked,
and only those: in a workspace of many apps two units share names (one app's `Pack` collection, another's
`Pack` workflow). dune knows them. The CLI asks it (`dune describe`) what the app's `console` needs, whether
that is built in the project or installed, and hands the folders over in `FENNEC_CONSOLE_INTERFACES`.

**What a phrase prints** goes to the console's own output, a file beside the socket. The driver reads it as it
grows, so a backfill's progress is on the screen while it runs, and all of it before the phrase's result.

**Ctrl-C** ends the phrase. The engine hears of it over the socket as soon as the phrase waits for something. One
that only counts never does: a moment later the driver sends SIGINT, which raises `Sys.Break` inside of it. What is
typed ahead waits in the driver, for one phrase may use what the one before it defined, and Ctrl-C drops it.

**One console per project AND database.** The socket is keyed by both (a `burrow://` authority is
ignored, so the dev server's URL and a bare one for the same files agree): `fennec console` attaches to
a running console on the same data, and never to one on other data (a test's sandbox, another port).

**It boots like the server.** The app's accounts setup is declared once (`Accounts.declare` in
`workflows/`, a library that links whole), so `Fennec.console_run ()` and `Fennec.serve` boot with the
same RBAC policy — a phrase is authorized exactly as a request is.

## The pieces (one socket protocol, swappable frontends)

```
  terminal driver  ◀── unix socket, Console_protocol ──▶  in-server engine (the toplevel)
  (cli/console)                                            (fennec/console/engine)
        │                                                          ▲
        └── future: a web / editor frontend = another sink over the SAME protocol
```

| Library | Path | Role |
|---|---|---|
| `fennec.console.protocol` | `fennec/console/protocol` | the wire seam — request/reply variant types + a length-prefixed Marshal codec. Stdlib-only; the types *are* the contract. |
| `fennec.console.engine` | `fennec/console/engine` | **dev-only, bytecode-only.** Hosts the toplevel in the server: evaluates in the live Eio context, streams output, completes from the typing env, cancels a hung eval. Registers via `Fennec.set_console_hook`, so fennec's core never names the compiler. |
| `fennec_console` | `cli/console` | the terminal frontend — raw-mode line editor (history, emacs keys, tab completion, Ctrl-C/D), a Unix-socket client, and a pluggable render `sink` (print-above-prompt). Drives both modes. |
| `fennec_tty` | `cli/tty` | terminal capability + escape helpers, shared by the driver and the dev UI. |

## Wiring

- `Fennec.serve` is factored into a shared `with_runtime` (boot the data layer once) used by both the
  HTTP server and `Fennec.console_run` (boot + REPL, no HTTP).
- The console runs a dedicated `console` byte target — `-linkall`, links the engine, `let () =
  Fennec.console_run ()`. It calls `console_run`, **not** `serve`, so server discovery ignores it and
  `server.bc` / `server.exe` are untouched. The example and `fennec new` scaffold both ship the target.
- **Prod stays byte-identical**: the engine (and the compiler it pulls) never reach the native
  `server.exe`; the prod-lean guard enforces it.

## Caveats / next

- The console is a **sibling process** sharing the backend on disk (rails-console parity). It does not
  share the running server's *in-memory* state — that would need the dev server itself to embed the
  engine, which `Discover`'s "exactly one `Fennec.serve`" invariant currently precludes.
- Under `dev --console`, the console keeps the code that it began with. The feed says so at the first change
  of it: Ctrl-D closes that console, and `fennec console` opens one with the new code.
- **Custom printers are wired.** A few framework types (`Paw.Conn`, `Bson`) carry a `pp` annotated
  `[@@ocaml.toplevel_printer]` (so `dune utop` users get them too); the engine installs them at boot so
  a connection or a BSON document reads at a glance instead of as `<abstr>`. Add a type by adding its
  `pp` path to `console_engine.ml`'s `printers` list (a missing path is ignored).
- **The app's data DSL works at the prompt.** Each phrase is expanded in-process (ppxlib) by the same
  rules the app's source went through — the query DSL (`[%q …]`, `[%fields …]`, `[%sort …]`, `[%set …]`,
  `[%index …]`) and the `[@@deriving model]` / `[@@deriving collection]` derivers — before it is typed, so
  `Deal.where Deal.([%q owner = me && stage = Offer])` reads exactly as in the app. JSX is the `.mlx`
  dialect's own syntax, not OCaml's, so it has no place at a prompt (render a component by calling it).
