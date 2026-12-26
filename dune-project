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

; The framework and its program: whoever has one has the other in the same version. The program links esbuild (Go) and Lightning CSS
; (Rust); how opam builds them stands in fennec.opam.template.
(package
 (name fennec)
 (synopsis "The fullstack framework that is one language, from the database to the browser")
 (description
  "Fennec is for web apps that are written once, in OCaml: the server renders a page in microseconds, the browser takes over what is there, and what changes in the database shows on every screen that has it. Collections, methods, publications, accounts, forms, mail and scheduled work come with it, in the way of Meteor. The program `fennec` starts a new app, shows an edit in the browser in a fraction of a second, runs its tests in a real browser, and builds a single file to deploy. No Node, no bundler to configure, no database to install.")
 (tags
  ("org:fennec-ml" web framework fullstack isomorphic ssr realtime live-queries accounts cli eio js_of_ocaml))
 (depends
  (ocaml
   (>= 5.4))
  (base64
   (>= 3.5.0))
  (bigstringaf
   (>= 0.9.0))
  burrow
  (ca-certs
   (>= 1.0.1))
  (cmdliner
   (>= 1.1.0))
  (conf-rust-2021 :build)
  (digestif
   (>= 1.3.0))
  (domain-name
   (>= 0.4.1))
  (eio
   (>= 1.2))
  (eio_main
   (>= 1.2))
  fur
  (js_of_ocaml
   (>= 6.3.2))
  (js_of_ocaml-ppx
   (>= 6.3.2))
  (mirage-crypto
   (>= 2.4.1))
  (mirage-crypto-ec
   (>= 2.4.1))
  (mirage-crypto-pk
   (>= 2.4.1))
  (mirage-crypto-rng
   (>= 2.4.1))
  paw
  (ppxlib
   (>= 0.36.0))
  (ptime
   (>= 1.2.0))
  (x509
   (>= 1.2.0))
  (yojson
   (>= 2.1.0))
  (zarith
   (>= 1.13))
  (zlib
   (>= 0.8))
  (hunt
   (and
    (>= 0.1.4)
    :with-test))
  (tls
   (and
    (>= 2.1.5)
    :with-test))
  (tls-eio
   (and
    (>= 2.1.5)
    :with-test))))
