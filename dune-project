(lang dune 3.17)

(generate_opam_files true)

(source
 (github Anonyfox/fennec))

(authors "Anonyfox <Fox56@gmx.de>")

(maintainers "Anonyfox <Fox56@gmx.de>")

(license MIT)

; Directory targets: the assembled web root (bundles + public/) is a single
; (dir ...) rule target served as one tree.
(using directory-targets 0.1)

; What a .mlx is, in all of this workspace: `fur` reads it in a build, and ocamlmerlin-fur in an editor.
(dialect
 (name mlx)
 (implementation
  (extension mlx)
  (merlin_reader fur)
  (preprocess
   (run %{bin:fur} mlx %{input-file}))))

; The runtime of an app: the server, Fur with the models of an app, and the reactive data.
(package
 (name fennec)
 (synopsis "A lean isomorphic web framework for OCaml — Eio server, Fur UI, Pulse reactive data")
 (description
  "Fennec is the runtime of the fennec fullstack framework: a portable HTTP core\n(Plug-style middleware, a shared route table), a compact Eio HTTP + WebSocket\nserver with built-in dev livereload, Fennec.Fur — an isomorphic UI runtime\n(signals + SSR + js_of_ocaml hydration; no Melange, no React), and Fennec.Pulse —\na Meteor-style reactive data layer (publish/subscribe over DDP, live queries,\nSSR-with-live-data). No cohttp, no Lwt — Eio only. Pairs with the `fennec` CLI\nfor the dev/build lifecycle, but a project stays a plain dune project.")
 (tags
  ("web" "framework" "eio" "isomorphic" "ssr" "websocket"))
 (depends
  (ocaml
   (>= 5.4))
  (dune
   (>= 3.16))
  (eio
   (>= 1.0))
  eio_main
  (tls
   (and
    (>= 2.1.5)
    :with-test))
  (tls-eio
   (and
    (>= 2.1.5)
    :with-test))
  (x509
   (>= 1.2.0))
  ca-certs
  domain-name
  zarith
  ptime
  (mirage-crypto
   (>= 2.4.1))
  (mirage-crypto-ec
   (>= 2.4.1))
  (mirage-crypto-pk
   (>= 2.4.1))
  (mirage-crypto-rng
   (>= 2.4.1))
  digestif
  base64
  zlib
  bigstringaf
  burrow
  burrow-ppx
  paw
  fur
  hunt
  (ppxlib
   (>= 0.28))
  js_of_ocaml
  js_of_ocaml-ppx))

; The CLI is the distributable: a self-contained `fennec` binary that statically
; links the native bundlers (esbuild, Lightning CSS, grass). It is released as a
; prebuilt binary per platform via GitHub Releases, so end users never compile
; Go/Rust. fennec_buildkit is an internal, unpublished library (the CLI's engine).

(package
 (name fennec-cli)
 (synopsis "Native JavaScript and CSS build tooling in a single self-contained binary")
 (description
  "The `fennec` command-line tool bundles JavaScript (esbuild) and compiles and\noptimizes CSS and SCSS (Lightning CSS + grass) from one statically-linked binary.\nNo Node, no separate toolchain: download the binary and build. `fennec build`\ndrives both engines in a single pass, routing each input to the right tool by its\nfile extension. With it comes `fur`, which reads\nthe `.mlx` of an app in a build and in an editor.\nDistributed as a prebuilt per-platform binary (GitHub Releases, and Homebrew\nlater) — its build links Go + Rust archives, so it is not an opam-install-from-source\npackage; the .opam exists only so dune knows the package locally.")
 (tags
  ("build" "javascript" "css" "esbuild" "bundler" "cli"))
 (depends
  (ocaml
   (>= 5.2))
  (dune
   (>= 3.16))
  (cmdliner
   (>= 1.1.0))
  (yojson
   (>= 2.0))
  fennec
  burrow
  burrow-mongoc
  hunt
  fur
  (eio
   (>= 1.0))
  eio_main
  (ppxlib
   (>= 0.28))))

; Non-published: the userland examples. This package exists only to declare the
; example's extra build deps so CI can build them, WITHOUT those leaking into the
; published `fennec` framework. It is never released to opam.
(package
 (name fennec-examples)
 (allow_empty) ; examples are built, not installed — no stanzas attach here
 (synopsis "Fennec example applications (not published)")
 (description
  "The userland examples that exercise the fennec framework end to end — the\nliving DX benchmark. Not published to opam.")
 (depends
  (ocaml
   (>= 5.2))
  (dune
   (>= 3.16))
  fennec
  fennec-cli
  ; the site example's test suites (examples/site/test/{http,system,browser}) use the standalone
  ; hunt driver; it brings yojson/base64 transitively. No npm, no Lwt, no chromedriver.
  hunt))
