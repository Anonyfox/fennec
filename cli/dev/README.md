# `cli/dev` — the `fennec dev` engine

This directory is the **development server**: the long-running process behind `fennec dev`. You edit a
file, and within milliseconds the right thing happens — the backend restarts, or the page hot-reloads,
or a compiler error is shown with a code frame, or the affected unit tests re-run. It serves **two
audiences at once**: a human watching a terminal, and a coding agent reading a machine journal.

If you are new here, read this file, then [`supervisor.ml`](supervisor.ml), then the libraries that do the work: [`loop`](../loop/), [`parent`](../parent/) and
[`live`](../live/).

## From a save to an answer

What a save costs depends on what it touches, and not on how large the app is. So nothing is asked of the whole app while somebody waits: not dune, no linker, no server that loads everything.

```
  you save a file
        │
        ▼
  watch        the kernel names the file, within a tenth of a millisecond
        │
        ▼
  loop         the compiler, started with dune's own commands, for the module and for those that use what has changed in it: both sides at once
        │      wrong ───────────────────────────────────────────────────────────────────────────▶ told, after 40 ms
        ├─────────────────────────────┬──────────────────────────────┐
        ▼                             ▼                              ▼
  parent: the tests             loop: the script             parent: the next server
  a copy of a process that      the new module takes the     a copy of a process that has the framework
  has all packages loads the    place of the old one, and    and all modules that nobody works on:
  modules that the save         an open page runs it         it loads the others, and has the ports
  concerns, and runs them       where it is                  that the one before had
        └─────────────────────────────┴──────────────────────────────┘
                                      │
                                      ▼
                         one verdict, for people and for agents
        …
  two seconds later, when nobody waits: dune builds the same, and what it makes counts
```

**dune has the last word.** Each file that was made here is compared with dune's own. `test/scale/same.exe` does that for hundreds of random saves: the same errors, the same tests, the same pages, the same
scripts. And what the loop does not know, a new package, a changed `dune`, a page that has a script for the first time, is dune's to build at once: that takes as long as dune takes.

**With nothing built**, as after a clone, dune makes only what an app stands on (the alias `foundation` in its `.fennec/app.dune`), and everything of the app is compiled by the loop, as if all its files had just been
saved ([`first_start.ml`](first_start.ml)). The app is served then, and dune builds the same behind it.

**After an update** of Fennec, a package or the compiler dune would compile or link all of the app again, so it is begun in the same way ([`compiled_with.ml`](compiled_with.ml)). When the update comes while `fennec dev` runs, it
waits until opam is through and starts itself again ([`again.ml`](again.ml)): the program can be another one too. Its process stays the same one, and the ids of the journal go on, so an agent that waits is answered.

**What a save needs stands by.** The project's own compiler and js_of_ocaml, `fur` and the ppx wait as programs and answer from a copy of themselves ([`standing.ml`](../loop/standing.ml)). A page is put together here from the
scripts of its modules, and js_of_ocaml links it only when it needs something of a package that it did not have ([`units.ml`](../loop/units.ml)). If one of the programs gives no good answer, it is run in the ordinary way, so nothing depends on them but the time.

**One server at a time**, for a database on disk is for one. The next one runs all modules but the last while the one before still ends. The parent of all servers holds their ports, so a request between two of them waits for the next one. When a server does not stay up, the parent
answers itself, with what the server has said ([`down_page.ml`](down_page.ml)).

## The two output lanes

The same dev-loop facts are rendered twice, by design — humans and agents want different shapes, and
neither should have to parse the other's:

- **Humans → [`ui.ml`](ui.ml)** (over [`cli/tty`](../tty/tty.ml)): an append-only event log with one live,
  repainting "current problems" region. Build/reload/test lines, and live HTTP traffic (dim + status-
  coloured; failures promoted to a prominent red line). While something takes its time, one line under it says
  what and how long, and during a build how far (`· building · 12s · 164 of 612 steps`). It is there from the
  first moment on and leaves nothing behind; a pipe never sees it.
- **Agents → [`fastlane/desk.ml`](fastlane/desk.ml)**: what each session has yet to hear, asked by its hooks over a socket
  ([`fastlane/door.ml`](fastlane/door.ml)). Beside it [`fastlane/journal.ml`](fastlane/journal.ml), a small append-only JSON journal.
  Two **separate** streams on purpose:
  - `events.jsonl` — the **edit→verdict** contract (`mark` / `wait` key off its ids).
  - `errors.jsonl` — **runtime HTTP errors** (5xx / error-funnel). Kept apart so a flood of async
    failures can never disturb the edit-verdict id sequence. Listed by `fennec agent errors`.

## File map

**The loop**
| File | Role |
|------|------|
| [`supervisor.ml`](supervisor.ml) | Puts the parts together: what follows of a save, of dune's end and of what the server says, and who is told of it. Start here. |
| [`dune_build.ml`](dune_build.ml) | One build by dune in the background, and what it said. |
| [`dune_progress.ml`](dune_progress.ml) | How many steps of it are done, from that dune's own socket (over [`csexp.ml`](csexp.ml)). Never waits for an answer. |
| [`lifeline.ml`](lifeline.ml) | Holds that dune: it ends in order even when `fennec dev` is killed or its terminal closed, for a killed dune leaves files that the next one takes for current. |
| [`stale_copies.ml`](stale_copies.ml) | Files that a killed dune has left older than their sources, made anew at the start. |
| [`server_line.ml`](server_line.ml) | What a line of the server's output is: its addresses, a request, a port that is taken, or the app's own word. |
| [`crash_limiter.ml`](crash_limiter.ml) | How often a server that ends is started again. |
| [`down_page.ml`](down_page.ml) | What a browser gets while there is none. |
| [`port.ml`](port.ml) | Who holds a TCP port, and whether that is a leftover of our own, which may be ended. |
| [`pidfile.ml`](pidfile.ml) | One `fennec dev` for a project: the next one ends the one before. |
| [`command.ml`](command.ml) | Every other program that an answer is needed from: run without a shell, and a wait still looks after the terminal. |
| [`ending.ml`](ending.ml) | What is taken back at the end: each thing says so where it is started, so a Ctrl-C leaves nothing at any moment. |
| [`again.ml`](again.ml) | This very command from the beginning, with what is installed now. |
| [`compiled_with.ml`](compiled_with.ml) | Which program, compiler and packages dune has built the app with. |

**The app**
| File | Role |
|------|------|
| [`app.ml`](app.ml) | The app that a command is for, from any folder of it. |
| [`app_dune.ml`](app_dune.ml) | How an app is built: the text of its `.fennec/app.dune`. |
| [`workspace.ml`](workspace.ml) | What `dune describe` says of the project, for whoever needs the libraries. |
| [`dev_db.ml`](dev_db.ml) | Which database an app has while it is developed. |
| [`dot_env.ml`](dot_env.ml) | The settings in its `.env`. |
| [`console_app.ml`](console_app.ml), [`prompt.ml`](prompt.ml) | The app's console program, and its prompt as the last line of `fennec dev --console`. |
| [`stublibs.ml`](stublibs.ml) | Where the libraries in C are, for a program in bytecode that is started by its file. |
| [`doctor.ml`](doctor.ml) | `fennec doctor`: what is missing when the loop does not start. |
| [`new_app.ml`](new_app.ml) | `fennec new NAME`. |
| [`skill_doc.ml`](skill_doc.ml) | What `fennec skill` prints. |

**Output — humans**
| File | Role |
|------|------|
| [`ui.ml`](ui.ml) | The terminal UI: event log + live problem region + live HTTP lines. |
| [`tty.ml`](../tty/tty.ml) | Terminal capability detection + escape helpers. |
| [`diagnostics.ml`](diagnostics.ml) | Parse a failed build's text into a focused, framed diagnostic. |
| [`mistake.ml`](../plumbing/mistake.ml) | A mistake in a style or a script, told at the place in the file that was written. |

**Output — agents**
| File | Role |
|------|------|
| [`desk.ml`](fastlane/desk.ml), [`windows.ml`](fastlane/windows.ml) | What each session has yet to hear, and whose save it was. |
| [`door.ml`](fastlane/door.ml), [`hook.ml`](fastlane/hook.ml) | The socket, and what a harness runs around its tools. |
| [`journal.ml`](fastlane/journal.ml) | The journal: `events.jsonl` + `errors.jsonl`, for `wait`/`status`/`errors`. |
| [`attach.ml`](fastlane/attach.ml) | Install the guarded post-tool hook into a coding agent's settings. |
| [`verdict.ml`](verdict.ml) | The `Verdict.t` sum type (one dev-loop outcome) + its agent-event encoding. |
| [`untold.ml`](untold.ml) | What saves have come to that nobody has been told of yet: a verdict waits for the tests and the server, and two saves that follow each other quickly become one. |

**Shared**
| File | Role |
|------|------|
| [`affected.ml`](affected.ml) | Infer the affected surface (backend / web / component / route, and the pages an edit **reaches**) from the changed files, wherever the app sits. |
| [`build_dir.ml`](build_dir.ml) | The one build-layout authority — which `_build/<profile>` dir the current command uses, and every path derived from it. |

## Build layout — one authority, cargo-style (`build_dir.ml`)

[`Build_dir`](build_dir.ml) is the single source of truth for *which build directory* a command works
in, for the dev loop and for `fennec test`:

- **`dev` (default)** → the standard `_build/default`. `dune build`, `dune runtest`, **and `fennec
  test`** all use this. `Build_dir.profile ()` returns `"dev"` unless told otherwise.
- **`fastdev`** → an isolated `_build/fastdev.noindex` (an *absolute* `DUNE_BUILD_DIR` — dune rejects a
  relative build dir nested under `_build`). **Only `fennec dev`** opts in (it exports `FENNEC_DEV_PROFILE` via
  `Build_dir.dev_loop_profile`), so its byte build never invalidates
  the native `dev` build. Like cargo's `target/{debug,release}`.
- **`.noindex`**: fennec's own build roots carry the one suffix Spotlight honours as "never index"
  (a `.metadata_never_index` marker inside the dir is ignored — verified). Without it macOS re-indexed
  every file each rebuild rewrote: ~10 CPU-s of `mdworker` per 7 edits of the site example, on the
  same cores the build needs. A root an older fennec named `_build/fastdev` is renamed into place on
  the next `fennec dev` (no orphaned copy; that first build is a full one — dune and cargo key on
  absolute paths).

- **`_build/loop.noindex`** is the loop's own: its compiled modules, scripts and programs. dune never writes there.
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
harness-free core plus one declarative adapter per coding harness. Every `fennec dev` keeps
the journal and opens a socket for the hooks. `fennec agent attach` (or `fennec dev --agent`) installs the hook into each harness **present on this machine** (so it never litters
configs for tools you don't use). After each edit the harness runs `fennec agent hook`, which:

- **finds the right project's dev server** from the edit's payload (the edited file's `dune-project`
  root, realpath-canonicalised) — so one global hook serves many projects in parallel with no cross-talk;
- returns **this session's** verdict as soon as it is there, and nothing at once if nothing is built from what it saved: the
  server hears of a save from the kernel before the tool has ended, so it knows, and nobody waits to see whether something happens;
- stays **silent** when no dev server is live for that project (the functional "detach" — a stopped or
  killed server leaves no stale 12s waits), and on non-edit tools.

Runtime HTTP errors that piled up since the last tool are appended to the same feedback; the full list
is `fennec agent errors`. The contract is the `events.jsonl` id sequence; keep it pure.

**Several agents, one server.** Verdicts carry line-free `Finding`s; the `Desk` attributes them to
the sessions whose saves caused them (`Windows`), each hook answers its own session as a delta
(new in full, already-heard as one line, `fixed`, others' as one `not yours` line), and
the `Stop` hook (`fennec agent stop`) blocks a turn end once per verdict while the session's own
problems remain. See [AGENT-FASTLANE.md](../../docs/internal/AGENT-FASTLANE.md#several-agents-on-one-dev-server).

**Six harnesses, one value each.** Claude Code, Codex, Mistral Vibe, Gemini CLI, Cline, Cursor — each
is one `Harness.t` in [`fastlane/registry.ml`](fastlane/registry.ml) (its config location, edit
matcher, and injection-JSON shape). Adding a harness is a new value, never a change to the core.

## Invariants worth knowing before you change things

- **Totality.** The loop never crashes the process. Wrap new syscalls.
- **Nothing waits.** The loop sleeps until the kernel has something for it, and each part is asked by a `step` that never blocks.
- **dune's folder is only read.** What the loop makes lies in its own.
- **Two streams, never merged.** Runtime errors go to `errors.jsonl`, never `events.jsonl`.
- **Tests are colocated.** Each module carries its own `let%test`; `dune runtest cli/dev` runs them.
