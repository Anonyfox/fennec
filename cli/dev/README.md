# `cli/dev` — the `fennec dev` engine

This directory is the **development server**: the long-running process behind `fennec dev`. You edit a
file, and within milliseconds the right thing happens — the backend restarts, or the page hot-reloads,
or a compiler error is shown with a code frame, or the affected unit tests re-run. It serves **two
audiences at once**: a human watching a terminal, and a coding agent reading a machine journal.

If you are new here, read this file, then [`supervisor.ml`](supervisor.ml) (the heart), then follow
the data flow below into whichever module you care about.

## The big picture

One reactive loop. It waits for the next event from `dune build --watch`, decides what changed, acts
on it, and reports the outcome on both lanes. Every iteration is exception-wrapped, so nothing — a dead
child, a syscall failure, a parser surprise — can take the process down.

```
  you save a file
        │
        ▼
  dune build --watch ──▶ Dune_watch ───▶  Supervisor.handle  (the one decision point)
                        (typed events)         │
                                               ├─ backend artifact changed ──▶ Server_proc (restart the child)
                                               ├─ only web assets changed  ──▶ ping the server's reload socket
                                               ├─ build FAILED             ──▶ Diagnostics (parse) ─▶ problem panel
                                               └─ green settle             ──▶ Dev_tests (re-run affected tests)
                                               │
                                               ▼
                              ┌────────────────┴─────────────────┐
                              ▼                                   ▼
                         Ui  (humans)                       Journal  (agents)
                    quiet event log +                  events.jsonl  (edit→verdict)
                    one live problem panel             errors.jsonl  (runtime HTTP errors)

  meanwhile, the running child streams its output back:
  Server_proc.drain ─▶ classify each line ─▶ Http access ─▶ Ui.http  +  Journal.emit_error (on failures)
```

## The two output lanes

The same dev-loop facts are rendered twice, by design — humans and agents want different shapes, and
neither should have to parse the other's:

- **Humans → [`ui.ml`](ui.ml)** (over [`cli/tty`](../tty/tty.ml)): an append-only event log with one live,
  repainting "current problems" region. Build/reload/test lines, and live HTTP traffic (dim + status-
  coloured; failures promoted to a prominent red line). While something takes its time, one line under it says
  what and how long, and during a build how far (`· building · 12s · 164 of 612 steps`). It is there from the
  first moment on and leaves nothing behind; a pipe never sees it.
- **Agents → [`fastlane/journal.ml`](fastlane/journal.ml)**: a small append-only JSON journal an agent waits on.
  Two **separate** streams on purpose:
  - `events.jsonl` — the **edit→verdict** contract (`mark` / `wait` / `hook` key off its ids).
  - `errors.jsonl` — **runtime HTTP errors** (5xx / error-funnel). Kept apart so a flood of async
    failures can never disturb the edit-verdict id sequence. Listed by `fennec agent errors`.

## File map

**Orchestration**
| File | Role |
|------|------|
| [`supervisor.ml`](supervisor.ml) | **The heart.** The reactive loop: one `run` function that wires up the children and reacts to each watch event. Start here. |
| [`app.ml`](app.ml) | The app that a command is for, from any folder of it. |
| [`workspace.ml`](workspace.ml) | What `dune describe` says of the project, for whoever needs the libraries. |
| [`doctor.ml`](doctor.ml) | `fennec doctor` — what a stuck beginner (or agent) runs when the dev loop won't start. |
| [`new_app.ml`](new_app.ml) | `fennec new NAME` — scaffold a minimal working app. |
| [`skill_doc.ml`](skill_doc.ml) | The agent/human guidance `fennec skill` prints. |

**The build / watch loop**
| File | Role |
|------|------|
| [`dune_watch.ml`](dune_watch.ml) | `dune build --watch` as a typed, bullet-proof event stream (settles, errors, exit). |
| [`dune_progress.ml`](dune_progress.ml) | How many steps of the build are done, from that dune's own socket (over [`csexp.ml`](csexp.ml)). Never waits for an answer. |
| [`command.ml`](command.ml) | Every other program the dev loop needs an answer from: run without a shell, in the background or waited for, and a wait still looks after the terminal. |
| [`ending.ml`](ending.ml) | What is taken back at the end: each thing says so where it is started, so a Ctrl-C leaves nothing at any moment. |
| [`lifeline.ml`](lifeline.ml) | Holds that dune: it ends in order even when `fennec dev` is killed or its terminal closed, for a killed dune leaves files that the next one takes for current. |
| [`server_proc.ml`](server_proc.ml) | The server child: spawn, drain its merged stdout+stderr, **classify** each line, reap, graceful stop. |
| [`console_app.ml`](console_app.ml) | The app's console program, for `fennec console` and `--console`: start it, wait until it answers, leave nothing. |
| [`assets.ml`](assets.ml) | Detect served-asset changes (CSS-only hot-swap vs full reload). |
| [`crash_limiter.ml`](crash_limiter.ml) | Sliding-window restart limiter, so a boot-crash loop can't spin. |
| [`saves.ml`](saves.ml) | Saves that change nothing: dune tells nothing of them, and one starts a server that is down for a reason outside of the sources. |
| [`port.ml`](port.ml) | Who holds a TCP port, and whether the holder is *our own* leftover (safe to reclaim). |
| [`pidfile.ml`](pidfile.ml) | Cross-run orphan reaping — two `fennec dev`s can't fight for the port. |
| [`stublibs.ml`](stublibs.ml) | Put the project's C-stub dirs on `CAML_LD_LIBRARY_PATH` so a bytecode child can `dlopen` them. |
| [`dev_db.ml`](dev_db.ml) | Which database an app has while it is developed. |

**Tests in the loop** (run only what an edit affects, warm, and keep nothing waiting: a newer build ends a round that goes on)
| File | Role |
|------|------|
| [`dev_tests.ml`](dev_tests.ml) | Discover inline-test runners; after a green settle, re-run only the ones whose artifact changed. A test that does not end is told after 10 s (`HUNT_LIMIT_S`), whatever hunt cannot end after 300 s. |
| [`test_worker.ml`](test_worker.ml) | Supervisor-side client for the resident **warm test worker**: nobody waits for its start but the first run. |
| [`test_chain.ml`](test_chain.ml) | Derive a test's app-local Dynlink chain from `dune describe`. |
| [`worker/fennec_test_worker.ml`](worker/fennec_test_worker.ml) | The resident worker: forks + `Dynlink`s fresh objects per edit (~7 ms vs ~480 ms cold). |

**Output — humans**
| File | Role |
|------|------|
| [`ui.ml`](ui.ml) | The terminal UI: event log + live problem region + live HTTP lines. |
| [`tty.ml`](../tty/tty.ml) | Terminal capability detection + escape helpers. |
| [`diagnostics.ml`](diagnostics.ml) | Parse a failed build's text into a focused, framed diagnostic. |
| [`mistake.ml`](mistake.ml) | A mistake in a style or a script, told at the place in the file that was written. |

**Output — agents**
| File | Role |
|------|------|
| [`journal.ml`](fastlane/journal.ml) | The agent journal: `events.jsonl` + `errors.jsonl`, `mark`/`wait`/`hook`/`status`/`errors`. |
| [`attach.ml`](fastlane/attach.ml) | Install the guarded post-tool hook into a coding agent's settings. |
| [`verdict.ml`](verdict.ml) | The `Verdict.t` sum type (one dev-loop outcome) + its agent-event encoding. |
| [`untold.ml`](untold.ml) | Good builds that nobody has been told of yet, because their tests or their server took longer than the next build: they become one verdict with it. |

**Shared**
| File | Role |
|------|------|
| [`affected.ml`](affected.ml) | Infer the affected surface (backend / web / component / route, and the pages an edit **reaches**) from the changed files, wherever the app sits. |
| [`depgraph.ml`](depgraph.ml) | The module dependency graph dune recorded (`.d` files): what a file reads, what reads it. Feeds `reaches` and session ownership. |
| [`build_dir.ml`](build_dir.ml) | The one build-layout authority — which `_build/<profile>` dir the current command uses, and every path derived from it. |

## Build layout — one authority, cargo-style (`build_dir.ml`)

[`Build_dir`](build_dir.ml) is the single source of truth for *which build directory* a command works
in, so the same logic isn't scattered across the dev loop, the warm worker, and `fennec test`:

- **`dev` (default)** → the standard `_build/default`. `dune build`, `dune runtest`, **and `fennec
  test`** all use this. `Build_dir.profile ()` returns `"dev"` unless told otherwise.
- **`fastdev`** → an isolated `_build/fastdev.noindex` (an *absolute* `DUNE_BUILD_DIR` — dune rejects a
  relative build dir nested under `_build`). **Only `fennec dev`** opts in (it exports `FENNEC_DEV_PROFILE` via
  `Build_dir.dev_loop_profile`), so its byte build + warm worker never share — and never invalidate —
  the native `dev` build. Like cargo's `target/{debug,release}`.
- **`.noindex`**: fennec's own build roots carry the one suffix Spotlight honours as "never index"
  (a `.metadata_never_index` marker inside the dir is ignored — verified). Without it macOS re-indexed
  every file each rebuild rewrote: ~10 CPU-s of `mdworker` per 7 edits of the site example, on the
  same cores the build needs. A root an older fennec named `_build/fastdev` is renamed into place on
  the next `fennec dev` (no orphaned copy; that first build is a full one — dune and cargo key on
  absolute paths).

- **`_build/cargo.noindex`** belongs to all of them: each build directory makes the native archives of `buildkit` for
  itself, but Cargo compiles in this one place, so only the first of them waits minutes for it
  (`buildkit/native/build.sh`).

This is what lets **`fennec test` run while `fennec dev` is running**: disjoint build dirs ⇒ disjoint
dune locks. `fennec test`'s `dune shutdown` targets the default RPC and can't see the dev loop's
(separate) one. The supervisor exports `DUNE_BUILD_DIR` once; everything else just calls
`Build_dir.context_dir` / `Build_dir.describe`.

> Downstream note: in this monorepo the example rebuilds all of fennec from source (it's a *local*
> dep), which is why a cold `fennec dev` is slow once per profile. A real downstream app depends on the
> fennec *as opam installed it* — dune never recompiles those per profile, so its cold
> build is just its own code + jsoo.

## The agent fastlane (how an agent uses this)

The fastlane is its own self-contained library, [`fastlane/`](fastlane/) (`fennec_fastlane`) — a
harness-free journal core plus one declarative adapter per coding harness. `fennec dev --agent` writes
the journal AND auto-installs a hook into each harness **present on this machine** (so it never litters
configs for tools you don't use). After each edit the harness runs `fennec agent hook`, which:

- **resolves the right project's journal** from the edit's payload (the edited file's `dune-project`
  root, realpath-canonicalised) — so one global hook serves many projects in parallel with no cross-talk;
- returns **this edit's** settled verdict, pinned by a pre-edit `fennec agent mark` so a leftover/
  background build can't mask it;
- stays **silent** when no dev server is live for that project (the functional "detach" — a stopped or
  killed server leaves no stale 12s waits), and on non-edit tools.

Runtime HTTP errors that piled up since the last tool are appended to the same feedback; the full list
is `fennec agent errors`. The contract is the `events.jsonl` id sequence; keep it pure.

**Several agents, one server.** Verdicts carry line-free `Finding`s; the supervisor attributes them to
the sessions whose writes introduced them (`Ownership`), each hook answers its own session as a delta
(`Session`: new in full, already-heard as one line, `fixed`, others' as one `not yours` line), and
Claude's `Stop` hook (`fennec agent stop`) blocks a turn end once per verdict while the session's own
problems remain. See [AGENT-FASTLANE.md](../../docs/internal/AGENT-FASTLANE.md#several-agents-on-one-dev-server).

**Six harnesses, one value each.** Claude Code, Codex, Mistral Vibe, Gemini CLI, Cline, Cursor — each
is one `Harness.t` in [`fastlane/registry.ml`](fastlane/registry.ml) (its config location, edit
matcher, and injection-JSON shape). Adding a harness is a new value, never a change to the core.

## Invariants worth knowing before you change things

- **Totality.** The loop never crashes the process. Wrap new syscalls.
- **The classifier is pure.** `Server_proc.classify_line` is unit-tested in isolation; the *effect* of
  a line lives in the supervisor's `on_line`. Keep that split.
- **Two streams, never merged.** Runtime errors go to `errors.jsonl`, never `events.jsonl`.
- **Warm-worker profile match.** The worker's preloaded framework must be built in the *same* dune
  profile as the app `.cma`s the watch builds (`fastdev` by default), or `Dynlink` rejects on a CRC
  mismatch (→ safe cold fallback). See [`worker/fennec_test_worker.ml`](worker/fennec_test_worker.ml).
- **Tests are colocated.** Each module carries its own `let%test`; `dune runtest cli/dev` runs them.
