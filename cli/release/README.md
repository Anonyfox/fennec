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
   host, a migration that fails on nothing, a page that raises: that is told here, and not by the first visitor. What was built for another
   platform is asked in its container.

And it surfaces the runtime **deploy contract**: the deploy-specific environment the binary needs (a
`MONGO_URL`, the port, the address if not every one of the machine shall be served). There is **no mode flag**: the binary is production by default. What is still being worked on is
told from what it is, not from an env var (`Paw.Setting.is_dev`): the dev loop runs the **bytecode**
`server.bc`, and a native `server.exe` is in development only as long as it lies in dune's `_build`. The
one in `./dist` just runs as production, wherever it is copied to. `FENNEC_ENV=development|production`
overrides that for either.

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
| `Static_link` | vendor `libgmp.a` + a dune workspace adding `-ccopt -L<dir>` to the release link, so the binary needs no GMP shared library. |
| `Portable` | the gate's deployability check: the binary's non-system dylibs/.so (otool -L / ldd), warned about. |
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
- The artifact is a **single self-contained binary**: for a web app the JS/CSS/static web root is
  embedded, and GMP is linked statically (`Static_link`), so nothing else needs to ship — it runs on a
  box with only the OS (`Portable` warns otherwise).

## Cross-compilation (`--target`)

`fennec release` with no target builds for the current host — on a Mac that's a macOS binary, which
won't run on a Linux server. `--target` cross-builds via Docker instead:

```
fennec release --target linux/amd64                       # -> ./dist/linux-amd64/<server>
fennec release --target linux/amd64,linux/arm64           # both arches
fennec release --target linux/arm64 --image myapp:1        # a deployable runtime image instead
fennec release --target linux/amd64 --build-image my/fennec-build:5.4   # a pre-baked toolchain image
```

**Why Docker, not a cross-compiler.** OCaml has no official native cross-compilation, and the C stubs
(burrow's LMDB, the mongo FFI) make a cross-toolchain impractical. So — like `cross-rs` for Rust — we
don't cross-compile; we build *natively inside a Docker image that is the target platform* (`buildx
--platform`) and extract the binary (`--output type=local`) or tag a runtime image. `Cross` generates a
multi-stage Dockerfile under `.fennec/release/`; the build runs in the container, the result lands on
the host.

**Reach.** Docker builds **Linux** targets (`amd64`, `arm64`). macOS and Windows have no buildable
containers, so build those on a native host (a Mac makes its own macOS binary with a plain `fennec
release`) or a CI matrix:

```yaml
# .github/workflows/release.yml — one job per OS, native runners
strategy:
  matrix:
    include:
      - { os: ubuntu-latest,  target: linux/amd64 }   # or `fennec release --target` from one host
      - { os: macos-latest }                           # host build → macOS arm64
      - { os: windows-latest }                         # host build → Windows
```

**Speed + the pre-baked image.** The first cross-build is slow: it installs the toolchain (OCaml + Go +
Rust) and compiles every dependency. buildx caches layers, so repeats are fast — but for CI or frequent
use, bake the toolchain once and pass it with `--build-image`:

```dockerfile
# fennec-build.Dockerfile — bake once (docker build -t my/fennec-build:5.4 -f fennec-build.Dockerfile .),
# publish, then: fennec release --target linux/amd64 --build-image my/fennec-build:5.4
FROM ocaml/opam:debian-12-ocaml-5.4
USER root
RUN apt-get update \
 && apt-get install -y --no-install-recommends pkg-config libssl-dev cmake ca-certificates curl xz-utils \
 && rm -rf /var/lib/apt/lists/*
ARG TARGETARCH
RUN curl -fsSL "https://go.dev/dl/go1.24.0.linux-${TARGETARCH}.tar.gz" | tar -C /usr/local -xz
USER opam
RUN curl --proto '=https' --tlsv1.2 -fsSL https://sh.rustup.rs | sh -s -- -y --default-toolchain stable --profile minimal
ENV PATH="/usr/local/go/bin:/home/opam/.cargo/bin:${PATH}"
# (optionally pre-`opam install` your app's deps here so the per-build step is just `dune build`)
```

> **Downstream apps:** the in-container build runs `opam install . --deps-only`, so `fennec` must be reachable by opam — `opam pin` it (or publish to your opam repo)
> before cross-building an app outside this monorepo.
