# The program `fennec`

Everything around an app, in one file: the dev loop, the tests, the release, and a bundler for JS and CSS (esbuild and
Lightning CSS, linked in). `opam install fennec` brings it with the framework.
It sits *beside* dune (which owns the build graph); delete the CLI and plain `dune build --watch` +
`dune exec` still works — the decoupling is a contract ([`../docs/internal/CLI-INTEROP.md`](../docs/internal/CLI-INTEROP.md)).

Run `fennec` with no arguments to print the generated Markdown guide. It is terse enough for humans
and shaped so coding agents can learn the supported workflow directly from the installed binary.

## `fennec build`

Bundles JS (esbuild) and compiles/optimizes CSS + SCSS (Lightning CSS + grass) from one binary; the
engine is chosen per file extension. In a fennec project, dune rules call it; it's also a standalone
bundler.

## `fennec discover`

Answers task-shaped questions before code is written:

```sh
fennec discover "protect admin route with basic auth"
fennec discover "build an SSR page with a local counter"
fennec discover "upload a file from a multipart form"
fennec discover --browse Paw
```

The answer comes from the framework snapshot generated from public interfaces, docs, examples, and
tests. It is not symbol lookup; it is the pre-edit orientation path for humans and agents that do not
yet know which Fennec API to use.

## `fennec dev`

Runs `dune build --watch` and supervises the server: a native fs-watcher reacts to build *outputs* —
restart the backend on a change, hot-swap CSS without a refresh. A felt loop around **~0.1 s**.
Finds the app from any folder of it, binds the real port (dev ≈ prod,
no proxy), and reaps the whole process group on teardown (no orphans, port reclaim).
When `MONGO_URL` is unset, dev generates a zero-config `burrow://` URL — a durable embedded database
(data survives restarts) with a live mongosh-compatible endpoint, no external process. An explicit
`MONGO_URL` (`:memory:` / `burrow://` / `mongodb://`) always wins.

For coding agents working on an app, `fennec dev --agent --attach` installs one guarded user-level
post-tool hook for supported harnesses. After application edits, the devserver verdict is injected
into the next model step, so agents do not need to remember ad-hoc `dune build` / `dune runtest`
probes. Recovery is `fennec agent status`; low-level hook commands are not the normal workflow.
Framework and monorepo work uses focused Dune checks instead.

## `fennec test`

Runs and verifies the app in five cuts, orchestrating dune and running each suite isolated +
deterministic. Authoring is a bare block — no `main`, no wiring:

| cut | authored as | what it does |
|---|---|---|
| `unit` | `let%test` / `let%prop` + doctests | inline unit + type-driven property tests |
| `http` | `let%http` | typed HTTP assertions against a booted instance |
| `browser` | `let%browser` | real headless-Chrome e2e (CDP — no Selenium) |
| `system` | `let%system` | dev-loop checks (spawn / port / fs), deterministic, no orphans |
| `docs` | — | doc-coverage gate (`--strict` to fail; `--promote` moves `.ml` docs to `.mli`) |

`fennec test all` runs them fast-to-slow. The testing *library* underneath is
[`hunt`](https://github.com/fennec-ml/hunt), usable in any OCaml project.

## The rest

`fennec new NAME` starts an app that runs · `fennec console` opens a REPL with the whole app +
framework loaded (no HTTP) · `fennec release` builds, verifies, and stages a production deployable ·
`fennec image` converts/resizes images + builds favicons (no ImageMagick) · `fennec routes` lists every address and who may open it · `fennec texts de` keeps the translations of `texts/` up to date with the code · `fennec doctor` checks this machine and the app · `fennec clean` removes build artifacts (`--db` also resets the dev database) ·
`fennec skill` prints the same guide as bare `fennec`. Every command answers `--help` with a full man
page.

---

Internal commands (not run by hand): `__esbuild-worker` (the warm worker `dev` spawns),
`gen-doctests` and `app-files` (what dune's rules run). A `.mlx` is read by `fur`, the small command of
[`fur/`](../fur).
The dev-loop ↔ agent bridge is
[`../docs/internal/AGENT-FASTLANE.md`](../docs/internal/AGENT-FASTLANE.md).
