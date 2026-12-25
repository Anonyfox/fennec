# Fennec monorepo

The Fennec OCaml fullstack framework: `fennec/` (the framework proper), `cli/` (the `fennec` binary),
`fur/` (the components: a package that stands on none of the others here), `examples/site/` (the reference app). OCaml 5 + Eio + dune, one workspace. Three packages are repositories
of their own: `hunt`, the tests (https://github.com/fennec-ml/hunt); `burrow`, MongoDB in memory, on
disk or on a server (https://github.com/fennec-ml/burrow), which Fennec meets in `fennec/data/`; and `paw`,
the web server (https://github.com/fennec-ml/paw), which it meets in `fennec/host/`.

## Build & verify

```sh
dune build              # whole workspace
dune build @runtest     # the full test gate — green before every commit
```

The example app is driven by the `fennec` CLI (`./_build/default/cli/fennec.exe`); `fennec skill`
prints the agent guide for app-level work (dev server, agent fastlane, edit→verdict loop).

## The testing ladder — where a test goes

Testing runs on the `hunt` package at every caliber. The rule optimizes for colocated context —
the test lives as close to the code as its caliber allows:

1. **Inline `let%test` / `let%prop` in the source file — the DEFAULT.** Any localized logic
   (parsing, encoding, matching, pure transforms) is tested at the bottom of the file that
   implements it. One dune stanza wires a library: `(inline_tests)`
   + `(preprocess (pps hunt.ppx))` (or `fennec.fur.ppx` for `.mlx`). Do NOT create a
   separate test file for unit-caliber assertions — sprawl across files is the anti-pattern.

2. **A `test/` folder next to the lib — integration caliber.** Real IO, subprocesses, tmp dirs,
   differential suites, spec-vector conformance (e.g. `fennec/ddp/test/`): plain self-asserting executables under a `(tests …)` stanza, one concept
   per file, named `test_<concept>.ml`.

3. **App-level cuts `test/{http,browser,system}/` — hunt's Http / Browser / System.** Drop a
   `*_test.ml` with a `let%http` / `let%browser` / `let%system` block; `fennec test <cut>` runs
   each suite against its own isolated instance. Browser tests drive real Chromium over CDP. What only a
   Fennec app has (hydration, `fennec dev`, the console) is in `fennec.e2e`.

**The one exception (js physics):** inline registrations compile INTO the library, and some pure
libs ship to the browser via js_of_ocaml (`fennec/data/bson`, `fennec/ddp`,
sift). Inlining there would carry test closures into every app bundle — so js-shipping libs keep
their tests in a `test/` folder. `.mlx` components
are the exception to the exception: their client mirrors are compiled with `-hunt-drop`,
so components DO test inline.

## Conventions

- One concept per file; avoid file sprawl. Every public module carries its `.mli` (a file of raw
  externals is its own interface). Internal modules are hidden via `private_modules` / wrapping.
- No hot-path taxes: features must not slow the per-request/per-write path.
- Commit each verified unit separately; `dune build @runtest` green first.
