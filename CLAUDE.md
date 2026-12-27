# Fennec monorepo

The Fennec OCaml fullstack framework: `fennec/` (the framework), `cli/` (the `fennec` program), `buildkit/` (esbuild, Lightning
CSS and the pictures it links), `prebuilt/` (the small `fennec` of a release, which fetches the program), `examples/` (eight apps; `examples/site/` is the reference). OCaml 5 + Eio + dune, one workspace.

It stands on four packages with a repository each: [hunt](https://github.com/fennec-ml/hunt), the tests;
[burrow](https://github.com/fennec-ml/burrow), MongoDB in memory, on disk or on a server, met in `fennec/data/`;
[paw](https://github.com/fennec-ml/paw), the web server, met in `fennec/host/`; [fur](https://github.com/fennec-ml/fur), the
components, met in `fennec/fur/`. None of them knows Fennec: what only Fennec needs stays here, and what they lack is added
there as an option that is good for anybody.

## Build & verify

```sh
dune build              # whole workspace
dune build @gate        # all of it, with every test, once — green before every commit
sh test/suites.sh       # what the gate has not: the suites of the example apps, ten minutes. After a change to an app, the ppx or the program
sh test/installed.sh    # Fennec as opam installs it, and a new app; `prebuilt` with the program fetched. test/container.sh: for Linux
```

The example app is driven by the `fennec` CLI (`./_build/default/cli/fennec.exe`); `fennec skill`
prints the agent guide for app-level work (dev server, agent fastlane, edit→verdict loop).

## Where a test goes

1. **Beside what it tests, in the same file: `let%test`, `let%test_unit`, `let%prop`.** Everything that needs no more than its
   module, browser libraries included. It stands right behind the function, not at the end of the file and not in a file of its
   own. What only tests use is a `let%fixture` (or `module%fixture`), so a build without tests has none of it.
2. **`test/` beside the library** for what needs more: a running program, sockets, files that survive a crash, a real mongod, a
   browser. Plain executables under `(tests …)`, one concept per file, `test_<concept>.ml`.
3. **`test/{http,browser,system}/` of an app**, with `let%http`, `let%browser`, `let%system`; `fennec test <cut>` runs each suite
   against an instance of its own. What only a Fennec app has (hydration, `fennec dev`, the console) is in `fennec.e2e`.

**hunt is needed for tests only.** A library that Fennec installs has

```
(inline_tests (backend hunt.ppx))
(preprocess (pps untested))
(instrumentation (backend hunt.ppx))
```

and never hunt among its `libraries`. `untested/` takes the tests out where nobody instruments: in `release.workspace`, and for
whoever installs Fennec. An app lists `hunt.ppx` in its `(pps …)`; its release has no tests either.

## Conventions

- One concept per file; avoid file sprawl. Every public module carries its `.mli` (a file of raw
  externals is its own interface). Internal modules are hidden via `private_modules` / wrapping.
- No hot-path taxes: features must not slow the per-request/per-write path.
- Commit each verified unit separately; `dune build @gate` green first.
