# Changelog

## Unreleased — 0.1.0 (first public release)

### `fennec` — the runtime
- The web server and its middleware are Paw, see below. An app depends on `fennec` alone and writes `open Paw`.
- Fur — isomorphic UI: signals, a vdom + reconciler, SSR, js_of_ocaml hydration, a typed file-tree
  router, a `<Head>` manager, data resources with fast-render seeds.
- HTTPS without a proxy: with your own certificate (`~tls`), or with those of Let's Encrypt (`~acme`), which
  are ordered and renewed while the server runs, for wildcards and for the domains of customers too, and kept
  in a folder or a store of your own.
- **Pulse** — reactive data, end to end: DDP publish/subscribe over WebSocket, change-stream-backed
  live queries (each change a *Beat*), SSR-with-live-data. The daily API stays Meteor-compatible.

### `paw` (its own repository: https://github.com/fennec-ml/paw)
- HTTP/1.1, HTTP/2 and WebSocket on Eio, routes for several apps by host, sessions, uploads, static files,
  metrics, limits, automatic HTTPS, and a client.
- For an app that was written against the Paw inside of Fennec: `Https_client` is `Client`, and `Paw.Dev_proto`
  is no more (`Fennec.is_dev` says whether this is development). Nobody is signed out: cookies, tokens and the
  `FENNEC_…` variables are what they were. Stricter than before: a session needs `Paw.Session.make` before
  something is written to it, a flash message too; a WebSocket is only for pages of the same host unless
  `~origins` names others; `Cors` lets no cookies through for all sites at once; `Rate_limit` believes
  `X-Forwarded-For` only behind `Trusted_proxy`; files with a dot in front are not served; and a route that can
  never be reached because an earlier one has the same shape is refused at the start.

### `burrow` (its own repository: https://github.com/fennec-ml/burrow)
- MongoDB in OCaml: in memory (native and in the browser), embedded on disk, or a real server,
  all behind one address.
- Typed documents are burrow's as well: `Sift`, `Filter`, `Update` and the others keep their names in an app, and are read and
  checked two to five times as fast. `[%q paid]` asks for a field that is true. Gone, since nothing used them: `Json_schema` (see
  `Def.validator`), `Sift.obj1` to `obj8` (`Sift.record`), `pp`, `show`, `hash`, `patch` and `diff`. `fennec.pulse.sift` has
  what `fennec.pulse.sift.mongo` had.

### `fur` (its own repository: https://github.com/fennec-ml/fur)
- The components, their router and what reads an `.mlx`. An app says `(merlin_reader fur)` and `(run %{bin:fur} mlx %{input-file})` in its
  `(dialect …)`; `fennec new` writes it so.

### `hunt` (its own repository: https://github.com/fennec-ml/hunt)
- Pure-OCaml app testing: inline unit (`let%test`) + type-driven property (`let%prop`) tests, typed
  HTTP assertions, a real headless-Chrome driver (CDP), and system/dev-loop checks. No Node/Selenium.

  An app names `hunt` among its own dependencies and `hunt.ppx` in the `(pps …)` of what has tests. Its release has none of them.

### The `fennec` program (in the same package, and as a binary with each release)
- `fennec build` (esbuild + Lightning CSS / grass), `fennec dev` (~0.1 s livereload loop),
  `fennec test` (unit / http / browser / system / docs), `fennec docs` (coverage + doctests).
- `fennec release` makes one file: static on Linux, and with `--target linux/arm64` or `--image` from any machine that has Docker. It starts the server before it hands it
  out, and says when the rows of the last release would not fit the types of this one.
- opam fetches this program ready-made for macOS and Linux and checks it, so an install compiles no Go and no Rust. Whoever pins the repository compiles it.
