# `_client/` — generated build plumbing. Do not edit.

This exists so the build can compile the *same* `web/` twice — once for the OCaml server (SSR) and once
for the browser (js_of_ocaml) — and stage the bundles into the served web root. That dual compilation is
what makes a Fennec app isomorphic.

Everything here is driven by globs over `web/`, so adding (or nesting) a page, component, or app needs
zero changes in here. You only ever touch `web/`. The leading underscore is the signal: generated,
transient, not source (like `_build/`, `.fennec/`, `dist/`).
