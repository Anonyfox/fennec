# `fennec release` — the production build, verified

`fennec release` turns a Fennec project into a deployable artifact in one step and refuses to ship a
broken one. Plain `dune build --profile release` already produces the same binary — the embed and
web-root rules are dune rules, gated on the release profile — so this command is **not** a second build
engine. It is the ergonomics, the verification, and the deploy contract around that build: the parts
that are easy to get wrong and fail *silently*.

```
fennec release            # discover → build native (release) → verify → strip → stage ./dist → contract
fennec release --check    # build + verify only (CI gate); stage nothing, write nothing
fennec release --docker   # also write a runtime ./Dockerfile
```

## What it guards

A plain release build lets three things go wrong without a word:

1. **Test code in the server.** Not a symbol of hunt is in what ships, nor yojson, which only tests and this command use. `Lean`
   looks for the names of their modules in the built program and refuses to stage one that has them.
2. **An un-embedded web root.** Under `--profile release` an app's `assets.ml` should be the real embed
   (`fennec build --embed`); if the rule didn't run it silently falls back to the dev stub
   (`lookup _ = None`) and the binary 404s every asset. `Verify` reads the generated module and refuses
   the stub. An API/SSR-only server (no web root at all) is fine — there is simply nothing to embed.
3. **The app's sources in the browser.** A source map inside of a bundle has the text of every source file, the
   server's parts too, and whoever opens the page can read it. The release profile makes none; `Verify` refuses a
   web root where flags of the app's own have put one in.

4. **A program that is no server.** `Tryout` starts it once, `server check`: as in production, on an empty database in memory and with
   nothing of this machine's environment, it is asked for every page that needs nothing in its address, and ends. Two endpoints for one
   host, a migration that fails on nothing, a page that raises: that is told here, and not by the first visitor. What is for another
   platform is built and asked in its container.

And it says what the program reads from its environment, by asking the program. There is **no mode flag**: what `fennec release` made is in production
because it was linked as a release (`Paw.Setting.released`), wherever it lies. `FENNEC_ENV=development` tries it as if it were not.

## The data of the release before

A row that does not fit its type is left out wherever it is read. So a release that asks for more than the one before wrote loses rows without a
word, and while it comes up, the one before still runs and cannot read what it does not know. `Kept_data` compares both:

```
fennec release: note: the data is not the same as in the release before:
  Rows from before that this version leaves out wherever it reads, until a migration has changed them, or a default stands in:
    products.price has to be there
  Rows that this version writes and the one before leaves out, while both run and if you go back to it. …
    products.euros has to be there
```

What the collections hold is in `.fennec/collections.txt`, written by each release and committed with it: the comparison is with what git has, so building
twice does not hide anything. It is a note and stops nothing, for a migration may be there already. `./server collections` says the same text.

**Thousands of live connections in a container.** On Linux the server waits by `io_uring`, which costs the same however many
connections are open. The profile that Docker and Kubernetes run containers with by default does not allow that; the server then
waits by `poll`, and the kernel looks at every open connection each time anything happens. It works the same, and nobody notices with
some hundred of them. For thousands, give the container a seccomp profile that allows `io_uring_setup`, `io_uring_enter` and
`io_uring_register`.

## The pieces (a pure pipeline, no Eio, no compiler, no app code)

```
Target.resolve  →  Build.run  →  gate (Lean + Verify + Tryout)  →  Stage.run  →  Contract
```

| Module | Role |
|---|---|
| `Lean` | whether a program has test code in it: scans its bytes for the names of the modules. |
| `Target` | resolve the deployable via `Fennec_dev.Discover` (the one `Fennec.serve`), pointed at the native `.exe` + its `assets.ml`/`webroot` under `_build/release.noindex/default`. |
| `Build` | the one-shot `dune build --profile release <target>` (dune's output streams through; in its own root `_build/release.noindex`). |
| `Static_link` | on Linux links all of it in, the C library too; on macOS gmp, and the rest is the system's. |
| `Kept_data` | what of the data the release before and this one could not read of each other. |
| `Packages` | the packages of the app as opam reads them, for the container. |
| `Portable` | the gate's deployability check: the binary's non-system dylibs/.so (otool -L / ldd), warned about. |
| `Embed` | the files an app serves, as a module of its program. |
| `Verify` | classify the build's `assets.ml`: `Embedded n` / `Stub` / `No_webroot`; find the scripts that carry a source map. |
| `Tryout` | start the program once and ask for its pages. |
| `Stage` | copy the artifact out of `_build/`, chmod, and `strip` it into `./dist`. |
| `Contract` | the staged-artifact report, the run line, the env table, and the optional Dockerfile. |
| `Release` | the orchestrator the CLI subcommand calls (`Release.run : opts -> int`). |
| `Util` | the few filesystem primitives the phases share (`read_file` / `mkdir_p` / `count_files`). |
| `Cross` | `--target` cross-builds via Docker — platform parsing, the multi-stage build Dockerfile, the buildx command. |

## Wiring

- The CLI `release` subcommand (`cli/fennec.ml`) is a one-line call into `Release.run`.
- The build has its own root, `_build/release.noindex` (cargo's `target/release`): a build dir is bound to one
  profile, so sharing `_build/default` with `dev` cost a full rebuild after every release — see
  `Fennec_dev.Build_dir.release_build_dir`.
- The artifact is **one file** with nothing beside it: scripts, styles, pictures and `private/` are in it. On Linux it needs nothing but a kernel and runs in an empty
  image; on macOS it needs what every Mac has. `Portable` warns where that is not so.

## For another platform (`--target`)

```
fennec release --target linux/amd64                       # dist/linux-amd64/server
fennec release --target linux/amd64,linux/arm64           # both
fennec release --target linux/arm64 --image shop:1        # an image instead
```

OCaml has no cross-compiler that is kept up, so the app is built in a container that is the platform, by `fennec release` in there with all that it
checks. That reaches Linux; a Mac makes its own program without `--target`. `Cross` writes the Dockerfile to `.fennec/release/`.

The first build compiles the packages of the app and takes minutes. Docker keeps them until `dune-project` names others, so afterwards only the app is
built. For a CI that starts empty each time there is `--build-image`: an image that has them already.

**The image** is the program, the list of authorities that https asks for, `/data` and `/tmp`, and a user without rights. No shell and no package
is in it. A migration is run by hand with `docker run … shop:1 /app/server migrate`.
