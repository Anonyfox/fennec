(* [fennec new NAME] — scaffold a full, working, ISOMORPHIC Fennec web app. See new_app.mli.

   The emitted project is the complete default layout: file-routed SSR pages, a shared components library
   with ONE client island (the Counter — proving hydration), a document shell, and the generated _client
   dual-compile plumbing that mirrors web/ for the browser bundle. It builds, serves real SSR HTML, and
   hydrates the island — the thing you'd otherwise hand-wire (as Sandpaw was), now zero-touch.

   The framework build tools are invoked through the ONE binary a user has: `%{bin:fennec} route-gen` /
   `style-extract` / `stage` (a standalone project has no in-repo tool exes). Files are produced as pure
   (path, contents) pairs so the whole shape is unit-tested with no disk IO; [run] writes them.

   Lib names are FIXED (main_app / main_app_client / app_components / app_documents / app_styles): a
   standalone project is one project, so there is nothing to collide with, and constant names keep the
   templates simple. Only the dune-project package name + the README title carry the project name. *)

(* lowercase, collapse non-alphanumerics to '_', prefix a leading digit with '_' → a valid package name *)
let lib_name_of (raw : string) : string =
  let b = Buffer.create (String.length raw) in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Buffer.add_char b c
      else Buffer.add_char b '_')
    raw;
  let s = Buffer.contents b in
  let s =
    let parts = String.split_on_char '_' s |> List.filter (fun p -> p <> "") in
    String.concat "_" parts
  in
  let s = if s = "" then "app" else s in
  if s.[0] >= '0' && s.[0] <= '9' then "_" ^ s else s

(* ── the file templates (constant unless they carry the project name) ─────────────────────────────── *)

let console_ml = "let () = Fennec.console_run ()\n"

let gitignore = "_build/\n.fennec/\ndist/\n*.install\n.merlin\nwebroot/\n"

let server_ml =
  {tmpl|(* Sandpaw-style server: ONE endpoint — a shared paw pipeline (logging + security headers + the
   assembled static web root) and the SSR-rendered app (Fur_ssr.handler), which the browser hydrates for
   the client islands. `fennec dev` discovers THIS file because it calls Fennec.serve. Paw is the HTTP
   toolkit, re-exported by fennec — used directly. *)

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

let main =
  Paw.endpoint ~name:"main" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.app (Fur_ssr.handler ~styles:App_styles.css ~mounts:[ Main_app.Routes.mount ])

let () = Fennec.serve [ main ]
|tmpl}

let root_dune =
  {tmpl|; The web root + the executables. dune ignores _-prefixed dirs; re-include the generated dual-compile
; plumbing under _client.
(dirs :standard _client)

; assemble the served web root: the shared public/ tree (favicons, images) + the app's staged bundle.
(rule
 (targets (dir webroot))
 (deps
  (source_tree public)
  (glob_files_rec _client/apps/run/served/*))
 (action
  (run %{bin:fennec} build -o webroot --public public --public _client/apps/run/served)))

; prod embed (release bakes the web root into assets.ml; dev = an empty stub read from disk instead)
(rule
 (target assets.ml)
 (enabled_if (= %{profile} release))
 (deps webroot)
 (action (run %{bin:fennec} build -o webroot --embed assets.ml)))
(rule
 (target assets.ml)
 (enabled_if (<> %{profile} release))
 (action (with-stdout-to assets.ml (echo "let lookup (_ : string) : string option = None\n"))))

(alias (name all) (deps webroot))
(alias (name default) (deps webroot))
(alias (name dev) (deps server.bc webroot))

(executable
 (name server)
 (modes byte exe)
 (modules server assets)
 (preprocess (pps fennec.fur.ppx))
 (libraries fennec fennec.fur fennec.fur.server main_app app_components app_documents app_styles))

(executable
 (name console)
 (modes byte)
 (modules console)
 (link_flags (-linkall))
 (libraries fennec fennec.console.engine fennec.fur fennec.fur.server main_app app_components app_documents app_styles))

; `fennec dev` builds under a custom `fastdev` profile (= dev minus -g) for fast relinks.
(env
 (fastdev
  (ocamlc_flags (:standard \ -g))
  (js_of_ocaml
   (compilation_mode separate)
   (flags (:standard \ --source-map-inline --source-map --sourcemap)))))
|tmpl}

(* ── web/apps/main ─────────────────────────────────────────────────────────────────────────────── *)

let app_dune =
  {tmpl|; The app as a real Dune library — its .mlx (pages, main config) are REAL modules, so Merlin/LSP works
; and editing a page recompiles only that module. route_gen --glue emits the wiring (routes.ml: the
; router + mount; paths.ml: typed in-app paths) that REFERENCES these modules — regenerated on add/rename.
(include_subdirs qualified)
(library
 (name main_app)
 (libraries fennec.fur fennec.fur.html app_components app_documents)
 (preprocess (pps fennec.fur.ppx))
 (flags (:standard -open Fur)))
(rule
 (deps
  (glob_files_rec *.mlx)
  %{bin:fennec})
 (targets routes.ml paths.ml)
 (action (run %{bin:fennec} route-gen -- --glue . .)))
|tmpl}

let app_main_mlx =
  {tmpl|(* Per-app config: where the app mounts ("" = the whole host) and which document shell wraps its pages.
   route_gen reads this to generate the app's router + typed paths. *)
let base = ""
let template = Default.make
|tmpl}

let app_layout_mlx =
  {tmpl|(* The app SHELL — wraps every routed page. [outlet ()] is where the matched page renders; put any
   chrome you want on every page (a nav, a footer) around it here. route_gen mounts the router with
   [root = Layout.make], so this file is required. *)
let view =
  <div id="app-root">
    {outlet ()}
  </div>
|tmpl}

let app_index_mlx =
  {tmpl|(* The homepage — "/". Head.* set the per-page SEO metadata; they PRECEDE view, so the ppx folds them
   into the render (per request). The page shows a static component and the one client island. *)
let () = Head.title "Welcome to Fennec"
let () = Head.description "A new Fennec app — server-rendered, then hydrated for the client island."
let () = Head.meta ~property:"og:title" "Welcome to Fennec"

let view =
  <main class="page">
    <Welcome name="world" />
    <Counter />
  </main>
|tmpl}

let app_rest_mlx =
  {tmpl|(* The catch-all — filename rest__.mlx mounts as the not_found route (the framework serves it with a
   real 404 status). The unmatched tail binds to `rest`. *)
let () = Head.title "Not found"

let view =
  <main class="page notfound">
    <h1>Not found</h1>
    <p>There's no page at <code>/{rest}</code>.</p>
    <a href="/">← back home</a>
  </main>
|tmpl}

let app_main_css =
  {tmpl|/* The app stylesheet is an ordering MANIFEST. @layer declares the cascade; @import drops the theme
   into its layer; @layer app holds page-level structure (component look lives in each .mlx [%%style]).
   Lightning CSS bundles this flat. Component styles are unlayered, so: theme < app < component. */
@layer theme, app;

@import url("styles/theme.css") layer(theme);

@layer app {
  .page {
    max-width: 48rem;
    margin: 0 auto;
    padding: 2.5rem 1.25rem;
  }
  .notfound {
    text-align: center;
  }
  .notfound h1 {
    font-family: var(--font-display);
    color: var(--brand);
  }
}
|tmpl}

let app_theme_css =
  {tmpl|/* The theme — every color + font the app draws from, as CSS custom properties. This is the ONE file a
   re-skin replaces (main.css imports it into the `theme` layer, below app + component styles). */
:root {
  --brand: #c25b34;
  --ink: #2a1c14;
  --paper: #fbf6ec;

  --font-body: system-ui, -apple-system, "Segoe UI", Roboto, sans-serif;
  --font-display: Georgia, "Times New Roman", serif;
}

*,
*::before,
*::after {
  box-sizing: border-box;
}

body {
  margin: 0;
  font-family: var(--font-body);
  color: var(--ink);
  background: var(--paper);
  line-height: 1.6;
}
a {
  color: var(--brand);
}
|tmpl}

(* ── web/components ────────────────────────────────────────────────────────────────────────────── *)

let components_dune =
  {tmpl|; Shared single-file components. Each .mlx colocates its [%%style] block + inline let%test; group them
; into subfolders freely — (include_subdirs unqualified) folds the tree into ONE library with a FLAT
; module namespace. style_extract (../../_client/styles) scans them; the client mirror is generated into
; _client/components (route_gen --mirror). fennec-hunt.unit is a TEST-ONLY dep (Fur.to_html_of + asserts).
(include_subdirs unqualified)
(library
 (name app_components)
 (wrapped false)
 (libraries fennec.fur fennec.fur.html fennec-hunt.unit)
 (inline_tests (backend fennec-hunt.runner))
 (preprocess (pps fennec.fur.ppx))
 (flags (:standard -open Fur)))
|tmpl}

let welcome_mlx =
  {tmpl|(* A static component — pure SSR, no signals, no client cost. Its [%%style] is colocated and auto-scoped
   to this component (the ppx stamps a data-fur hash), so its rules can't leak. *)
[%%style {scss|
.welcome { text-align: center; padding: 2rem 0 1rem; }
.welcome-title { font-family: var(--font-display); font-size: clamp(2rem, 6vw, 3.2rem); color: var(--brand); margin: 0; }
.welcome-sub { color: var(--ink); font-size: 1.15rem; margin-top: 0.5rem; }
|scss}]

let make ~name () =
  <section class="welcome">
    <h1 class="welcome-title">Hello, {name} 🦊</h1>
    <p class="welcome-sub">Your Fennec app is server-rendered — edit web/components/welcome.mlx and reload.</p>
  </section>

let%test "welcome greets by name" =
  Fennec_hunt_unit.str_contains (Fur.to_html_of (make ~name:"world")) "Hello, world"
|tmpl}

let counter_mlx =
  {tmpl|(* The one client ISLAND — proves hydration. It holds a signal and reacts to clicks. It works because
   the page hydrates: the SSR renders the initial state, then the app bundle brings it to life. Signals
   read/write with the OCaml-native !/:= ([!count], [count := …]). *)
[%%style {scss|
.counter { display: flex; align-items: center; justify-content: center; gap: 1rem; padding: 1.5rem; }
.counter-btn { width: 2.4rem; height: 2.4rem; border-radius: 50%; border: 1px solid var(--brand); background: transparent; color: var(--brand); font-size: 1.3rem; line-height: 1; cursor: pointer; }
.counter-btn:hover { background: var(--brand); color: #fff; }
.counter-value { font-size: 1.4rem; font-variant-numeric: tabular-nums; min-width: 3rem; text-align: center; }
|scss}]

let make () =
  let count = signal 0 in
  <section class="counter">
    <button class="counter-btn" onClick={count := !count - 1}>−</button>
    <span class="counter-value">{string_of_int !count}</span>
    <button class="counter-btn" onClick={count := !count + 1}>+</button>
  </section>
|tmpl}

(* ── web/documents ────────────────────────────────────────────────────────────────────────────── *)

let documents_dune =
  {tmpl|; Server-only document shells. (include_subdirs unqualified) folds the tree into one lib, flat namespace.
; The -data-client client mirror is generated into _client/documents; you only ever touch THIS tree.
(include_subdirs unqualified)
(library
 (name app_documents)
 (wrapped false)
 (libraries fennec.fur fennec.fur.html)
 (preprocess (pps fennec.fur.ppx))
 (flags (:standard -open Fur)))
|tmpl}

let default_document_mlx =
  {tmpl|(* Server-only document shell. The SSR driver fills the framework slots: (Doc.head) the resolved head
   metadata, (Doc.styles) the inlined scoped component [%%style], (Doc.outlet) the server-rendered body,
   (Doc.data) the hydration seed the app bundle reads on boot. One external sheet carries theme + app CSS;
   component styles ride inline. *)
let make ctx =
  <html lang="en">
    <head>
      <meta charset="utf-8" />
      <meta name="viewport" content="width=device-width, initial-scale=1" />
      <meta name="theme-color" content="#c25b34" />
      <link rel="icon" type="image/svg+xml" href="/favicon.svg" />
      {Doc.head ctx}
      <link rel="stylesheet" href="/_apps/main/main.css" />
      <style>{Doc.styles ctx}</style>
    </head>
    <body>
      <div id="app">{Doc.outlet ctx}</div>
      {Doc.data ctx}
      <script src="/_apps/main/main.js" defer=true></script>
    </body>
  </html>
|tmpl}

(* ── _client (generated dual-compile plumbing; glob-driven, you never touch it) ───────────────────── *)

let client_readme =
  {tmpl|# `_client/` — generated build plumbing. Do not edit.

This exists so the build can compile the *same* `web/` twice — once for the OCaml server (SSR) and once
for the browser (js_of_ocaml) — and stage the bundles into the served web root. That dual compilation is
what makes a Fennec app isomorphic.

Everything here is driven by globs over `web/`, so adding (or nesting) a page, component, or app needs
zero changes in here. You only ever touch `web/`. The leading underscore is the signal: generated,
transient, not source (like `_build/`, `.fennec/`, `dist/`).
|tmpl}

let client_apps_gen_dune =
  {tmpl|; GENERATOR: route_gen reads the EXTERNAL web/apps/* and emits dune.inc — per app, the boot rule + a
; private jsoo (executable) + the CSS rule. (Generated plumbing — do not edit.)
(rule
 (deps
  (source_tree %{project_root}/web/apps)
  %{bin:fennec})
 (target dune.inc)
 (action
  (run %{bin:fennec} route-gen -- --app-bundles %{project_root}/web/apps . web)))
|tmpl}

let client_apps_run_dune =
  {tmpl|; CONSUMER: evaluate the generated per-app bundle stanzas in-pass, then `fennec build --stage` lays
; each app out as served/_apps/<app>/{main.js,main.css} for the webroot to --public. (Generated — do not edit.)
(dynamic_include ../gen/dune.inc)
(rule
 (deps
  (glob_files_rec *.bc.js)
  (glob_files_rec *.css)
  (glob_files_rec *.vendor.js))
 (targets (dir served))
 (action (run %{bin:fennec} build --stage _apps -o served)))
|tmpl}

let client_apps_main_dune =
  {tmpl|; The app's CLIENT mirror — the SAME page/main .mlx tree (copied in by copy_files#), compiled with
; -data-client so the whole client closure strips every server-only Data fetcher. The jsoo bundle links
; THIS lib (Main_app_client.Routes.mount) instead of the server's main_app; route_gen --glue regenerates
; the router + mount. Depends on the -data-client leaves. You never touch this.
(include_subdirs qualified)

(copy_files#
 (files %{project_root}/web/apps/main/*.mlx))

(library
 (name main_app_client)
 (libraries fennec.fur fennec.fur.html app_components_client app_documents_client)
 (preprocess (pps fennec.fur.ppx -data-client))
 (flags (:standard -w -a -open Fur)))

(rule
 (deps
  (glob_files_rec *.mlx)
  %{bin:fennec})
 (targets routes.ml paths.ml)
 (action (run %{bin:fennec} route-gen -- --glue . .)))
|tmpl}

let client_components_gen_dune =
  {tmpl|; GENERATOR: route_gen --mirror reads the EXTERNAL web/components/ tree and emits dune.inc — one
; copy_files# per authored subdir, flattening the tree into the client mirror in ../run. (Generated.)
(rule
 (deps
  (source_tree %{project_root}/web/components)
  %{bin:fennec})
 (target dune.inc)
 (action
  (run %{bin:fennec} route-gen -- --mirror %{project_root}/web/components . web/components)))
|tmpl}

let client_components_run_dune =
  {tmpl|; GENERATED client mirror of app_components — the SAME .mlx tree, compiled with -data-client (strips any
; server-only Data fetcher body) + -fennec-drop-tests (inline let%test never reach the jsoo bundle). The
; app bundle links THIS; the server links app_components. You never touch this.
(library
 (name app_components_client)
 (wrapped false)
 (libraries fennec.fur fennec.fur.html)
 (preprocess (pps fennec.fur.ppx -data-client -fennec-drop-tests))
 (flags (:standard -w -a -open Fur)))
(dynamic_include ../gen/dune.inc)
|tmpl}

let client_documents_gen_dune =
  {tmpl|; GENERATOR: route_gen --mirror reads the EXTERNAL web/documents/ tree and emits dune.inc. (Generated.)
(rule
 (deps
  (source_tree %{project_root}/web/documents)
  %{bin:fennec})
 (target dune.inc)
 (action
  (run %{bin:fennec} route-gen -- --mirror %{project_root}/web/documents . web/documents)))
|tmpl}

let client_documents_run_dune =
  {tmpl|; GENERATED client mirror of app_documents (-data-client). Document shells carry no Data.local, but the
; client libs link a -data-client closure end to end, so this stripped twin keeps it pure. (Generated.)
(library
 (name app_documents_client)
 (wrapped false)
 (libraries fennec.fur fennec.fur.html)
 (preprocess (pps fennec.fur.ppx -data-client))
 (flags (:standard -w -a -open Fur)))
(dynamic_include ../gen/dune.inc)
|tmpl}

let client_styles_dune =
  {tmpl|; Inlined component styles. style_extract scans the components' [%%style] blocks + the app theme tokens
; and emits App_styles.css (every block scoped to the data-fur hash the ppx stamps) — the server inlines
; it into the document <style>. Pure data; regenerates when a component style or the theme changes.
(library
 (name app_styles)
 (modules app_styles))
(rule
 (target app_styles.ml)
 (deps
  (glob_files_rec %{project_root}/web/components/*.mlx)
  %{project_root}/web/apps/main/styles/theme.css
  %{bin:fennec})
 (action
  (run %{bin:fennec} style-extract -- app_styles.ml
   --tokens %{project_root}/web/apps/main/styles/theme.css
   %{project_root}/web/components)))
|tmpl}

(* ── public/ ──────────────────────────────────────────────────────────────────────────────────── *)

let favicon_svg =
  {tmpl|<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 64 64" role="img" aria-label="Fennec">
  <rect width="64" height="64" rx="14" fill="#c25b34"/>
  <path d="M20 44 L32 18 L44 44 Z" fill="#fbf6ec"/>
</svg>
|tmpl}

let robots_txt = "User-agent: *\nAllow: /\n"

(* ── the parameterized two (project name) — plain placeholder substitution, NOT Printf: the README's
   [%%style] / let%test would be misread as format directives. *)

let subst ~find ~repl s =
  let flen = String.length find and slen = String.length s in
  let b = Buffer.create slen in
  let i = ref 0 in
  while !i < slen do
    if !i + flen <= slen && String.sub s !i flen = find then (Buffer.add_string b repl; i := !i + flen)
    else (Buffer.add_char b s.[!i]; incr i)
  done;
  Buffer.contents b

let dune_project ~name =
  {tmpl|(lang dune 3.16)

; the webroot + per-app served bundles are DIRECTORY targets (a rule producing a whole dir), which dune
; gates behind this extension.
(using directory-targets 0.1)

; The .mlx dialect: this stanza is what makes `.mlx` files compile (via `fennec mlx-pp`) and light up in
; the editor (via the ocamlmerlin-fennec-mlx reader). Do not remove it. If `.mlx` IntelliSense ever dies
; or the build can't find `fennec`, run `fennec doctor`.
__STANZA__

(package
 (name __NAME__)
 (depends
  (ocaml (>= 5.2))
  (dune (>= 3.16))
  ; the runtime framework (Fennec.serve, Fur, Paw) — one package, all the fennec.* libs
  fennec
  ; the CLI + the .mlx dialect toolchain: the `fennec` binary IS `fennec mlx-pp` / `route-gen` /
  ; `style-extract` / `stage` (the codegen the dune rules call) + the ocamlmerlin-fennec-mlx reader.
  fennec-cli))
|tmpl}
  |> subst ~find:"__STANZA__" ~repl:Doctor.stanza
  |> subst ~find:"__NAME__" ~repl:(lib_name_of name)

let readme ~name =
  subst ~find:"__NAME__" ~repl:name
    {tmpl|# __NAME__

An isomorphic Fennec web app: server-rendered pages + a hydrated client island.

## Run

```sh
dune build      # compile (the .mlx is preprocessed by `fennec mlx-pp`; the _client bundle is built too)
fennec dev      # run with livereload — it prints the local URL to open
```

## Deploy

```sh
fennec release  # build native, verify, strip, stage ./dist/server (a single self-contained binary)
```

## Layout

- `server.ml` — the server: one endpoint, SSR via `Fur_ssr.handler`, hydrated by the app bundle.
- `web/apps/main/` — file-routed pages (`index.mlx` = `/`, `rest__.mlx` = the 404), the app config
  (`main.mlx`), and the app stylesheet (`main.css` @layer manifest + `styles/theme.css` tokens).
- `web/components/` — single-file `.mlx` components (colocated `[%%style]` + inline `let%test`).
  `counter.mlx` is a client island; `welcome.mlx` is static SSR.
- `web/documents/default.mlx` — the document shell.
- `_client/` — GENERATED dual-compile plumbing (you never touch it; it's glob-driven over `web/`).

## Adding a form (input + validation)

Add two folders alongside the others:
- `web/store/<form>.ml` — `type t = { … } [@@deriving model]` (the shared Sift codec).
- `web/handlers/<name>.mlx` — a server-rendered form (`type t`/`codec`/`view`/`submit`), mounted in
  `server.ml` with `Paw.form "/path" Handlers.<Name>.serve` behind Session + Csrf paws.

## Data and business logic

When you need a database, add top-level `collections/` (your data, `[@@deriving model]`) and `workflows/`
(business logic in atomic transactions). No `db` is threaded anywhere — data just exists.

## Editor not lighting up on `.mlx`?

Run `fennec doctor` — it checks the whole `.mlx` toolchain and prints the exact fix for anything missing.
|tmpl}

(* ── assemble the file set ────────────────────────────────────────────────────────────────────── *)

let files ~(name : string) : (string * string) list =
  [ ("dune-project", dune_project ~name);
    ("dune", root_dune);
    ("server.ml", server_ml);
    ("console.ml", console_ml);
    (".gitignore", gitignore);
    ("README.md", readme ~name);
    ("web/apps/main/dune", app_dune);
    ("web/apps/main/main.mlx", app_main_mlx);
    ("web/apps/main/layout.mlx", app_layout_mlx);
    ("web/apps/main/index.mlx", app_index_mlx);
    ("web/apps/main/rest__.mlx", app_rest_mlx);
    ("web/apps/main/main.css", app_main_css);
    ("web/apps/main/styles/theme.css", app_theme_css);
    ("web/components/dune", components_dune);
    ("web/components/welcome.mlx", welcome_mlx);
    ("web/components/counter.mlx", counter_mlx);
    ("web/documents/dune", documents_dune);
    ("web/documents/default.mlx", default_document_mlx);
    ("_client/README.md", client_readme);
    ("_client/apps/gen/dune", client_apps_gen_dune);
    ("_client/apps/run/dune", client_apps_run_dune);
    ("_client/apps/main_client/dune", client_apps_main_dune);
    ("_client/components/gen/dune", client_components_gen_dune);
    ("_client/components/run/dune", client_components_run_dune);
    ("_client/documents/gen/dune", client_documents_gen_dune);
    ("_client/documents/run/dune", client_documents_run_dune);
    ("_client/styles/dune", client_styles_dune);
    ("public/favicon.svg", favicon_svg);
    ("public/robots.txt", robots_txt) ]

(* ── IO ──────────────────────────────────────────────────────────────────────────────────────── *)

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  end

let write_file path contents =
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc contents)

(* a project name must be a sane directory name: no slashes / leading dot / control chars *)
let valid_project_name (s : string) : bool =
  s <> "" && s.[0] <> '.'
  && String.for_all (fun c -> c <> '/' && c <> '\\' && c <> '\000') s
  && not (String.contains s ' ')

let dir_is_empty dir =
  match Sys.readdir dir with [||] -> true | _ -> false | exception _ -> true

let run ?(in_dir = Sys.getcwd ()) (name : string) : int =
  if not (valid_project_name name) then begin
    Printf.eprintf
      "fennec new: invalid project name %S — use a directory-safe name (letters, digits, - or _)\n"
      name;
    1
  end
  else begin
    let target = Filename.concat in_dir name in
    if Sys.file_exists target && not (dir_is_empty target) then begin
      Printf.eprintf "fennec new: %s already exists and is not empty — pick another name or remove it\n" target;
      1
    end
    else begin
      let fs = files ~name in
      List.iter (fun (rel, contents) -> write_file (Filename.concat target rel) contents) fs;
      Printf.printf "Created %s/ — a full isomorphic Fennec app (SSR + a hydrated island):\n" name;
      List.iter (fun (rel, _) -> Printf.printf "  %s/%s\n" name rel) fs;
      Printf.printf
        "\nNext:\n\
        \  cd %s\n\
        \  dune build              # compile everything (server + the _client bundle)\n\
        \  fennec dev              # run with livereload; the counter island hydrates in the browser\n\
        \  fennec discover \"TASK\"   # find the Fennec API for whatever you build next\n\n\
         Stuck on the editor or build? Run `fennec doctor`.\n"
        name;
      flush stdout;
      0
    end
  end

(* ── tests (pure name sanitizer + file-set shape) ─────────────────────────────────────────────── *)

let%test "lib_name_of: dashes → underscores" = lib_name_of "my-cool-app" = "my_cool_app"
let%test "lib_name_of: uppercase → lowercase" = lib_name_of "MyApp" = "myapp"
let%test "lib_name_of: leading digit gets prefixed" = lib_name_of "3d" = "_3d"
let%test "lib_name_of: dots and spaces collapse" = lib_name_of "foo.bar baz" = "foo_bar_baz"
let%test "lib_name_of: empty → app" = lib_name_of "" = "app"
let%test "lib_name_of: collapses repeated separators" = lib_name_of "a--b__c" = "a_b_c"

let find_file name rel = List.assoc rel (files ~name)

let contains hay needle =
  let n = String.length needle and m = String.length hay in
  let rec go i = i + n <= m && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let%test "dune-project carries the dialect stanza + fennec-cli, no external mlx dep" =
  let dp = find_file "demo" "dune-project" in
  contains dp "(merlin_reader fennec-mlx)" && contains dp "fennec-cli" && not (contains dp "(mlx ")

let%test "dune-project dialect runs `fennec mlx-pp`" =
  contains (find_file "demo" "dune-project") "(run %{bin:fennec} mlx-pp %{input-file})"

let%test "dune-project package name = the sanitized project name" =
  contains (find_file "my-app" "dune-project") "(name my_app)"

let%test "server.ml serves via Fur_ssr.handler + Fennec.serve + the static webroot" =
  let s = find_file "demo" "server.ml" in
  contains s "Fennec.serve" && contains s "Fur_ssr.handler" && contains s "Fennec.static"

let%test "the app has file-routed pages: index + a rest__ 404" =
  contains (find_file "demo" "web/apps/main/index.mlx") "<Counter />"
  && contains (find_file "demo" "web/apps/main/rest__.mlx") "Not found"

(* route_gen --glue mounts the router with [root = Layout.make], so a layout.mlx with an outlet is required *)
let%test "the app has a layout shell with the routed outlet" =
  contains (find_file "demo" "web/apps/main/layout.mlx") "outlet ()"

let%test "the island writes with the native := signal sugar" =
  contains (find_file "demo" "web/components/counter.mlx") "count := !count + 1"

let%test "components use literal HTML attribute names (class, not className)" =
  let w = find_file "demo" "web/components/welcome.mlx" in
  contains w "class=" && not (contains w "className")

(* the codegen tools are reached through the ONE binary a standalone project has — never an in-repo exe *)
let%test "the build rules invoke the tools via %{bin:fennec}, not %{project_root}/fennec/... exes" =
  let all = String.concat "\n" (List.map snd (files ~name:"demo")) in
  contains all "%{bin:fennec} route-gen -- --glue"
  && contains all "%{bin:fennec} route-gen -- --app-bundles"
  && contains all "%{bin:fennec} route-gen -- --mirror"
  && contains all "%{bin:fennec} style-extract"
  && contains all "%{bin:fennec} build --stage _apps"
  && not (contains all "fennec/fur/tools/")

let%test "the _client mirror lib names match route_gen's derivation (main_app_client, *_client leaves)" =
  contains (find_file "demo" "_client/apps/main_client/dune") "(name main_app_client)"
  && contains (find_file "demo" "_client/components/run/dune") "(name app_components_client)"

let%test "no -w -a on the AUTHORED web libs (real warnings on); only the generated _client mirrors silence" =
  let authored = String.concat "\n" (List.map (find_file "demo") [ "web/apps/main/dune"; "web/components/dune"; "web/documents/dune" ]) in
  let mirrors = String.concat "\n" (List.map (find_file "demo") [ "_client/apps/main_client/dune"; "_client/components/run/dune" ]) in
  (not (contains authored "-w -a")) && contains mirrors "-w -a"
