(* [fennec new NAME] — scaffold a full, working, ISOMORPHIC Fennec web app. See new_app.mli.

   The emitted project is the complete default layout: file-routed SSR pages, a shared components library
   with ONE client island (the Counter — proving hydration), a document shell, and the dual-compile
   plumbing that mirrors web/ for the browser bundle — folded into the root dune as a PHANTOM `_client`
   subdir block (no _client/ source files; the mirrors + bundle materialise under _build/). It builds,
   serves real SSR HTML, and hydrates the island — the thing you'd otherwise hand-wire, now zero-touch.

   The framework build tools are invoked through the ONE binary a user has: `%{bin:fennec} route-gen` /
   `style-extract` for codegen, `build --stage` for bundle layout (a standalone project has no in-repo tool
   exes). Files are produced as pure (path, contents) pairs so the whole shape is unit-tested with no disk
   IO; [run] writes them.

   Lib names are FIXED (main_app / main_app_client / app_components / app_documents / app_styles): a
   standalone project is one project, so there is nothing to collide with, and constant names keep the
   templates simple. Only the dune-project package name + the README title carry the project name. *)

(* name sanitization + template substitution + file writing are shared with `fennec add app` — see
   Scaffold. Re-exported here so this module's public {!lib_name_of} (new_app.mli) stays stable. *)
let lib_name_of = Scaffold.lib_name_of

(* ── the file templates (constant unless they carry the project name) ─────────────────────────────── *)

let gitignore = "_build/\n.fennec/\ndist/\n*.install\n.merlin\nwebroot/\n"

let server_ml =
  {tmpl|(* The server: ONE endpoint — a shared paw pipeline (logging + security headers + the
   assembled static web root) and the SSR-rendered app (Fur_ssr.handler), which the browser hydrates for
   the client islands. `fennec dev` discovers THIS file because it calls Fennec.serve. Paw is the HTTP
   toolkit, re-exported by fennec — used directly. *)

let common =
  [ Paw.Logger.make ();
    Paw.Security_headers.make ();
    Fennec.static ~name:"webroot" ~assets:Assets.lookup ]

(* the data layer, server side: the live socket, publications, the collections' verbs *)
module Pulse = Fennec.Pulse

let main =
  Paw.endpoint ~name:"main" ~hosts:[ "*" ] ()
  |> Paw.pipe common
  |> Paw.use (Pulse.serve_ddp ())   (* the live socket: publications + methods *)
  |> Paw.app (Fur_ssr.handler ~styles:App_styles.css ~mounts:[ Main_app.Routes.mount ])

(* runs once at boot, inside the runtime (every workflow, reaction and method is already registered):
   publish what clients may subscribe to, seed an empty database. With a collections/note.ml:
     Pulse.publish Note.collection;
     if Fennec.is_dev && Pulse.all Note.collection = [] then Pulse.seed Note.collection [ … ] *)
let setup () = ()

let () = Fennec.serve ~on_start:setup [ main ]
|tmpl}

let root_dune =
  {tmpl|; The server, and — below the line — the generated build plumbing you never edit. This line un-ignores
; the _-prefixed output dir the plumbing builds into (nothing lives under _client in your source).
(dirs :standard _client)

; your app: every library the server links, listed ONCE — `fennec console` links this same set. Methods
; register by being linked, workflows link whole (every [@cron]/[@after] is live at boot), handlers are
; one `Paw.form` line away in server.ml. All start empty — dead weight until you use them. A library
; you add (or `fennec add app`) goes here.
(library
 (name app_server)
 (modules)
 (libraries fennec fennec.fur fennec.fur.server fennec.pulse.app main_app app_components app_documents app_styles
   app_methods app_handlers app_collections app_workflows))

(executable
 (name server)
 (modes byte exe)
 (modules server assets)
 (preprocess (pps fennec.fur.ppx))
 (libraries app_server))

; ══════════════════════════════════════════════════════════════════════════════════════════════════
; GENERATED — do not edit. The served web root, the prod asset embed, the console, the fast dev profile,
; and the dual-compile plumbing that compiles the SAME web/ tree a SECOND time for the browser.
; ══════════════════════════════════════════════════════════════════════════════════════════════════

; the served web root: public/ + the staged app and handler bundles (merged; a standalone handler page's
; bundle appears with no edit). The served trees are DIRECTORY targets — depend on each WHOLE, never on a
; glob inside one: under `dune --watch` such a glob goes stale and the previous bundle kept being served.
(rule
 (targets (dir webroot))
 (deps
  (source_tree public)
  _client/apps/run/served
  _client/handlers/run/served)
 (action
  (run %{bin:fennec} build -o webroot --public public
   --public _client/apps/run/served --public _client/handlers/run/served)))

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

; `fennec console`: the server's libraries + the REPL engine, booted like the server (no HTTP)
(rule (target console.ml) (action (with-stdout-to console.ml (echo "let () = Fennec.console_run ()\n"))))
(executable
 (name console)
 (modes byte)
 (modules console)
 (link_flags (-linkall))
 (libraries app_server fennec.console.engine))

; `fennec dev` builds under a custom `fastdev` profile (= dev minus -g) for fast relinks; without -g a
; source map would map to nothing, so none is made — not at the link, nor per compiled module (dune
; asks for one there itself; the last flag wins).
(env
 (fastdev
  (ocamlc_flags (:standard \ -g))
  (js_of_ocaml
   (compilation_mode separate)
   (sourcemap no)
   (flags (:standard --no-source-map)))))

; the dual-compile plumbing: each web/ lib is mirrored for the browser (js_of_ocaml) with -data-client
; (every server-only Data fetcher stripped), and each app's bundle is staged into the served web root.
; PHANTOM subdirs of `_client` — no source files in your tree, outputs materialise under _build/…/_client/.
; Every rule globs web/, so adding a page/component/app needs no edit here.
(subdir _client

 (subdir components
  (subdir gen
   (rule
    (deps (source_tree %{project_root}/web/components))
    (target dune.inc)
    (action (run %{bin:fennec} route-gen mirror %{project_root}/web/components . web/components))))
  (subdir run
   ; components gain the client capabilities they commonly reach for — call a method, drive a form — so
   ; those are zero-touch too (drop a method, call it from a component, no wiring)
   (library (name app_components_client) (wrapped false)
    (libraries fennec.fur fennec.fur.html fennec.fur.form app_methods_client fennec.pulse.live.client app_collections
     fennec.accounts.client)
    (preprocess (pps fennec.fur.ppx -data-client -hunt-drop)) (flags (:standard -w -a -open Fur)))
   (dynamic_include ../gen/dune.inc)))

 (subdir documents
  (subdir gen
   (rule
    (deps (source_tree %{project_root}/web/documents))
    (target dune.inc)
    (action (run %{bin:fennec} route-gen mirror %{project_root}/web/documents . web/documents))))
  (subdir run
   (library (name app_documents_client) (wrapped false) (libraries fennec.fur fennec.fur.html)
    (preprocess (pps fennec.fur.ppx -data-client)) (flags (:standard -w -a -open Fur)))
   (dynamic_include ../gen/dune.inc)))

 (subdir apps
  (subdir gen
   (rule
    (deps (source_tree %{project_root}/web/apps) (source_tree %{project_root}/web/components))
    (target dune.inc)
    (action (run %{bin:fennec} route-gen app-bundles %{project_root}/web/apps . web))))
  (subdir main_client
   (include_subdirs qualified)
   (copy_files# (files %{project_root}/web/apps/main/*.mlx))
   (library (name main_app_client)
    (libraries fennec.fur fennec.fur.html app_components_client app_documents_client fennec.pulse.live.client app_collections)
    (preprocess (pps fennec.fur.ppx -data-client)) (flags (:standard -w -a -open Fur)))
   (rule (deps (glob_files_rec *.mlx)) (targets routes.ml paths.ml) (action (run %{bin:fennec} route-gen glue . .))))
  (subdir run
   (dynamic_include ../gen/dune.inc)
   (rule
    (deps (glob_files_rec *.bc.js) (glob_files_rec *.css) (glob_files_rec *.vendor.js))
    (targets (dir served))
    (action (run %{bin:fennec} build --stage _apps -o served)))))

 ; the -method -data-client mirror of web/methods (empty until you drop one; components link this)
 (subdir methods
  (subdir gen
   (rule
    (deps (source_tree %{project_root}/web/methods))
    (target dune.inc)
    (action (run %{bin:fennec} route-gen mirror %{project_root}/web/methods . web/methods))))
  (subdir run
   (library (name app_methods_client) (wrapped false)
    (libraries fennec.fur fennec.pulse.method fennec.pulse.sift fennec.pulse.live.client app_collections)
    (preprocess (pps fennec.fur.ppx -method -data-client)) (flags (:standard -w -a -open Fur)))
   (dynamic_include ../gen/dune.inc)))

 ; per-handler jsoo bundle (staged to /_handlers/<name>/main.js) + the -conn-client mirror lib. Empty
 ; until you drop a handler .mlx; a form handler ships no bundle, an SPA handler gets its single-page one.
 (subdir handlers
  (subdir gen
   (rule
    (deps (glob_files_rec %{project_root}/web/handlers/*.mlx))
    (target dune.inc)
    (action (run %{bin:fennec} route-gen handler-bundles %{project_root}/web/handlers . app_handlers_client))))
  (subdir run
   (dynamic_include ../gen/dune.inc)
   (rule (deps (glob_files_rec *.bc.js)) (targets (dir served))
    (action (run %{bin:fennec} build --stage _handlers -o served))))
  (subdir mirror
   (subdir gen
    (rule
     (deps (source_tree %{project_root}/web/handlers))
     (target dune.inc)
     (action (run %{bin:fennec} route-gen mirror %{project_root}/web/handlers . web/handlers))))
   (subdir run
    (library (name app_handlers_client)
     (libraries fennec.fur fennec.fur.html fennec.fur.handler fennec.fur.client fennec.pulse.sift app_components_client)
     (preprocess (pps fennec.fur.ppx -handler -conn-client -hunt-drop)) (flags (:standard -w -a -open Fur)))
    (dynamic_include ../gen/dune.inc))))

 (subdir styles
  (library (name app_styles) (modules app_styles))
  (rule
   (target app_styles.ml)
   (deps
    (glob_files_rec %{project_root}/web/components/*.mlx)
    %{project_root}/web/apps/main/styles/theme.css)
   (action (run %{bin:fennec} style-extract app_styles.ml
     --tokens %{project_root}/web/apps/main/styles/theme.css
     %{project_root}/web/components)))))
|tmpl}

(* ── web/apps/main ─────────────────────────────────────────────────────────────────────────────── *)

let app_dune =
  {tmpl|; The app as a real Dune library — its .mlx (pages, main config) are REAL modules, so Merlin/LSP works
; and editing a page recompiles only that module. route-gen glue emits the wiring (routes.ml: the
; router + mount; paths.ml: typed in-app paths) that REFERENCES these modules — regenerated on add/rename.
(include_subdirs qualified)
(library
 (name main_app)
 (libraries fennec.fur fennec.fur.html app_components app_documents fennec.pulse.live.client app_collections)
 (preprocess (pps fennec.fur.ppx))
 (flags (:standard -open Fur)))
(rule
 (deps
  (glob_files_rec *.mlx))
 (targets routes.ml paths.ml)
 (action (run %{bin:fennec} route-gen glue . .)))
|tmpl}

let app_main_mlx =
  {tmpl|(* Per-app config: where the app mounts ("" = the whole host) and which document shell wraps its pages.
   route-gen reads this to generate the app's router + typed paths. *)
let base = ""
let template = Default.make
|tmpl}

let app_layout_mlx =
  {tmpl|(* The app SHELL — wraps every routed page. [outlet ()] is where the matched page renders; put any
   chrome you want on every page (a nav, a footer) around it here. route-gen mounts the router with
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
; module namespace. style-extract (../../_client/styles) scans them; the client mirror is generated into
; _client/components (route-gen mirror). hunt.unit is a TEST-ONLY dep (Fur.to_html_of + asserts).
(include_subdirs unqualified)
(library
 (name app_components)
 (wrapped false)
 ; fur.form + app_methods let a component drive a form or call a method with no extra wiring; hunt.unit
 ; is a TEST-ONLY dep (Fur.to_html_of + asserts). The -data-client mirror is in the root dune's _client block.
 (libraries fennec.fur fennec.fur.html fennec.fur.form app_methods fennec.pulse.live.client app_collections
  fennec.accounts.client hunt.unit)
 (inline_tests)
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
  Hunt_unit.contains (Fur.to_html_of (make ~name:"world")) "Hello, world"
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

(* ── collections/ (starts EMPTY — drop a `[@@deriving collection]` record and it's a live model) ── *)

let collections_dune =
  {tmpl|; collections/ — the app's data, one collection per file. Isomorphic: the SAME lib links into the server
; AND the browser bundle, so a method writes it and a component reads it live. Starts empty; drop a file
; (see README.md) and every part of the app can use it — no dune edits. Nested folders fold into this one
; flat-namespace lib.
(include_subdirs unqualified)
(library
 (name app_collections)
 (wrapped false)
 (libraries fennec.fur fennec.pulse.sift fennec.pulse.sift.mongo fennec.pulse.live.client fennec-mongo.bson)
 (preprocess (pps fennec.fur.ppx)))
|tmpl}

let collections_readme =
  {tmpl|# collections/

One collection per file — Meteor's `new Mongo.Collection`, typed. A plain record IS the model:

```ocaml
(* collections/note.ml *)
type t = {
  id : string;
  text : string;  [@trim] [@non_empty] [@max_len 500]
  at : float;
}
[@@deriving collection ~name:"notes"]
```

That derives the codec, typed field handles and the collection (with its validator).

**Write** in a method:

```ocaml
(* web/methods/add_note.mlx *)
let add_note (text : string) : Note.t =
  Note.create { Note.id = ""; text; at = Unix.gettimeofday () }
```

**Publish** in `server.ml`'s `setup`: `Pulse.publish Note.collection` (add `~where:(fun ~user_id -> …)` to filter
per user, `~fields:Note.([%fields text])` to send only a part of each document, which a component reads with
`project`; a publication that takes params is a shared `Publication.define` value, published with
`Pulse.publish_with` and subscribed with `Pulse.subscribe_with`).

**Read live** in a component. The page's socket opens on its own, and `!notes` changes as the server pushes:

```ocaml
(* web/components/notes.mlx *)
let make () =
  let draft = signal "" in
  let _ready = Pulse.subscribe ~name:"notes" () in
  let notes = Note.(find ~sort:[%sort at desc] ()) in
  <section>
    <input placeholder="A note" value=(!draft) onInput=(draft := target_value ()) />
    <button onClick={ignore (Pulse.call Add_note.add_note !draft); draft := ""}>Add</button>
    <ul>{List.map (fun (n : Note.t) -> <li key=(n.id)>{n.text}</li>) !notes}</ul>
  </section>
```

`fennec discover "TASK"` finds the rest (queries `[%q …]`, indexes `[%index …]`, projections).
|tmpl}

(* ── workflows/ (starts EMPTY — a `let[@workflow] f arg` is a transaction; reactions + schedules hang off it) ── *)

let workflows_dune =
  {tmpl|; workflows/ — the app's business logic over the collections: each `let[@workflow] f arg` runs in ONE
; transaction (commit on return, roll back on raise); `[@after f]` reactions and `[@cron "…"]` /
; `[@every n]` schedules hang off them. Server-only (it never ships to the browser), so its pure rules
; test inline with `let%test`. Starts empty; drop a file (see README.md) — no dune edits.
(include_subdirs unqualified)

(library
 (name app_workflows)
 ; linked WHOLE, so a [@cron] or an [@after] nothing calls still registers at boot
 (library_flags (-linkall))
 (wrapped false)
 (libraries fennec fennec.mail fennec.pulse.app fennec.pulse.workflow fennec.pulse.sift.mongo fennec-mongo.bson
   app_collections hunt.unit)
 (inline_tests)
 (preprocess (pps fennec.pulse.sift.ppx fennec.pulse.workflow.ppx hunt.ppx)))
|tmpl}

let workflows_readme =
  {tmpl|# workflows/

Business logic, as plain functions. A `[@workflow]` runs in ONE transaction — every write in it commits
together on return, or none does if it raises. One file per concept:

```ocaml
(* workflows/orders.ml *)
exception Sold_out of string

let[@workflow] place_order (email : string) (slug : string) =
  match Product.(find_one [%q slug = slug]) with
  | Some p when p.stock > 0 ->
    ignore (Product.save { p with stock = p.stock - 1 });
    Order.create { Order.id = ""; email; slug; status = Placed }
  | _ -> raise (Sold_out slug)                      (* nothing above is written *)

(* a reaction: runs after place_order COMMITS; a mail sent here is delivered exactly once *)
let[@after place_order] confirm (o : Order.t) =
  ignore (Fennec.Mail.send (Mails.confirmation o))

(* a schedule: every Monday at 07:00 *)
let[@cron "0 7 * * 1"] weekly_digest () = …

let%test "the pure rules test right here" = …
```

- A workflow is a plain function — parameters curried, ~labelled or a tuple, whatever reads best —
  called like any function, `Orders.place_order email slug`, from a handler, a method or another
  workflow (nested ones join the outer transaction). A `let[@before place_order] guard email slug`
  takes the same parameters and vetoes by raising.
- Concurrent callers are serialized: two buyers racing for the last item get one order and one
  `Sold_out`, never two.
- `[@after]` reactions and `[@cron]` / `[@every]` schedules register at boot on their own: this library
  links whole (`(library_flags (-linkall))` in its dune), so nothing has to reference them.
- In development every mail a workflow delivers lands in the dev mailbox, `/_fennec/mailbox`.

`fennec discover "TASK"` finds the rest.
|tmpl}

(* ── web/methods (starts EMPTY — drop a typed `let f (x : a) : b = …` and it's a live RPC, auto-registered) ─── *)

let methods_dune =
  {tmpl|; Server RPC methods — add.mlx with `let add (x : int) : int = …` is a method the client calls; the fur ppx
; (-method) derives the wire contract from the types and registers it at boot (linked = live, no server.ml
; wiring). Starts empty; drop a .mlx here and it just works. A plain .ml beside it is a helper that stays on
; the server. The -method -data-client client mirror is in the root dune's _client block.
(include_subdirs unqualified)
(library
 (name app_methods)
 (wrapped false)
 (libraries fennec.fur fennec.pulse.method fennec.pulse.sift fennec.pulse.live fennec.pulse.live.client app_collections
  app_workflows fennec.accounts)
 (preprocess (pps fennec.fur.ppx -method))
 (flags (:standard -open Fur)))
|tmpl}

(* ── web/handlers (starts EMPTY — a standalone page/form; mount it in server.ml, one line) ────────── *)

let handlers_dune =
  {tmpl|; Standalone handlers — one .mlx = one page: a form (`type t`/`codec`/`view`/`submit`) or an SPA
; endpoint (`load`/`view`, its own bundle). Mounted by hand in server.ml (`Paw.form "/p" H.serve`) — the
; central-router DX. Starts empty; drop a .mlx here + one mount line. The -handler -conn-client mirror + the
; per-handler bundle are in the root dune's _client block, so you never touch the plumbing.
(include_subdirs unqualified)
(library
 (name app_handlers)
 (libraries fennec fennec.fur fennec.fur.html fennec.fur.handler fennec.pulse.sift app_components app_documents
   app_styles app_collections app_workflows)
 ; the chrome every form handler renders in — the app's document shell + scoped styles, declared once (a
 ; handler may still declare its own [let template] / [let styles])
 (preprocess (pps fennec.fur.ppx -- -handler -handler-template Default.make -handler-styles App_styles.css))
 (flags (:standard -open Fur)))
|tmpl}

let default_document_mlx =
  {tmpl|(* Server-only document shell. The SSR driver fills the framework slots: (Doc.head) the resolved head
   metadata, (Doc.styles) the inlined scoped component [%%style], (Doc.outlet) the server-rendered body,
   (Doc.scripts) the page's JS — the seed + the app's bundle (a form handler's page and a static app's
   get none), (Doc.lang) the language a page declares with Head.lang ("en" when none does). One
   external sheet carries theme + app CSS; component styles ride inline. *)
let make ctx =
  <html lang={Doc.lang ctx}>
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
      {Doc.scripts ctx}
    </body>
  </html>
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
   [%%style] / let%test would be misread as format directives. Substitution lives in Scaffold. *)

let subst = Scaffold.subst

let dune_project ~name =
  {tmpl|(lang dune 3.17)

; the webroot + per-app served bundles are DIRECTORY targets (a rule producing a whole dir), which dune
; gates behind this extension.
(using directory-targets 0.1)

; The .mlx dialect: this stanza is what makes `.mlx` files compile (via `fennec mlx-pp`) and light up in
; the editor (via the ocamlmerlin-fennec-mlx reader). Do not remove it. If `.mlx` IntelliSense ever dies
; or the build can't find `fennec`, run `fennec doctor`.
__STANZA__

(package
 (name __NAME__)
 ; an app installs nothing: `fennec release` builds what you ship
 (allow_empty)
 (depends
  (ocaml (>= 5.2))
  (dune (>= 3.17))
  ; the runtime framework (Fennec.serve, Fur, Paw) — one package, all the fennec.* libs
  fennec
  ; the CLI + the .mlx dialect toolchain: the `fennec` binary IS `fennec mlx-pp` / `route-gen` /
  ; `style-extract` / `build` (the codegen + bundling the dune rules call) + the ocamlmerlin-fennec-mlx reader.
  fennec-cli
  ; the tests: inline [let%test], http, browser and system suites; a release build carries none of them.
  hunt))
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

## The `web/` convention — fixed folder names, zero wiring

Everything the browser touches lives under `web/`, in folders with **fixed names**. The build (the
plumbing block in `dune`) and `fennec`'s codegen key off exactly these names, so you never wire anything —
drop a file in the right folder and it's live:

| folder | what it holds |
| --- | --- |
| `web/apps/<name>/` | a **page app**: file-routed `.mlx` pages (`index.mlx` = `/`, `rest__.mlx` = the 404) + `layout.mlx` (the persistent shell) + `main.mlx` (its base path + document) + its stylesheet. Each app is its own hydrated browser bundle — for a *second* app run `fennec add app <name>` (it needs its own bundle mirror, not just a folder). |
| `web/components/` | shared single-file `.mlx` **components** (colocated `[%%style]` + inline `let%test`) — an island like `counter.mlx`, or static SSR like `welcome.mlx`. |
| `web/documents/` | the `<html>` **document shell(s)**; an app picks one in its `main.mlx` (`let template = Default.make`). |
| `web/handlers/` | standalone `.mlx` **handlers** mounted by hand in `server.ml` — a form (`view` + `submit` over a Sift codec) or an SPA endpoint (`load` + `view`). |
| `web/methods/` | typed server **methods** the client calls (RPC) — `add.mlx` with a plain `let add (x : int) : int = …`; the types are the wire contract, the body stays on the server with all that only it uses. |
| `collections/` | the app's **data**: one `[@@deriving collection]` record per file, isomorphic (server + browser). Publish it in `server.ml`'s `setup`, write it in a method, read it live in a component — see `collections/README.md`. |
| `workflows/` | the **business logic**: `let[@workflow] f arg` runs in one transaction; `[@after]` reactions and `[@cron]` schedules hang off it. Server-only, tested inline — see `workflows/README.md`. |

**Every folder above already exists** (handlers, methods, collections and workflows start empty) and the `_client` plumbing block at
the bottom of `dune` is complete — so you **never open it**. Just drop a file and it's live:

- a **page** (in an app) or a **component** → appears (the plumbing globs `web/`);
- a **method** → registers itself at boot, instantly callable from any component (`Pulse.call`);
- a **handler-page** → gets its own browser bundle; add one `Paw.form`/`Paw.get` line in `server.ml` to
  mount it (the central-router DX — you decide the URL).

Adding a whole new **app** is the one structural step — run `fennec add app <name>`. A page-app needs its
own browser-bundle mirror library, which dune can't generate at build time, so it isn't pure drop-a-file:
the command writes the app + that mirror + its own document shell (create-only — it never edits this `dune`
or `server.ml`), then prints the two edits that mount it (link the app in the `app_server` library's `(libraries …)`,
add its `Routes.mount` in `server.ml`). `server.ml` stays the one hand-written wiring point. (The "dead
weight" of the always-on handler/method plumbing when unused is a few empty archives, tree-shaken out of the
shipped JS — the price of never touching the plumbing.)

## Adding a form

`web/handlers/<name>.mlx` is a form when it defines its model `type t`, `view` and `submit`. The model checks what
is sent and gives the browser's own checks their attributes; what is wrong is shown again, with the input kept:

```ocaml
(* web/handlers/contact.mlx *)
type t = {
  email : string; [@trim] [@non_empty] [@email]
  text : string; [@trim] [@non_empty] [@max_len 2000]
}
[@@deriving model]

let view (f : Form.ctx) =
  <form method="post" action="/contact">
    {Form.flash f}
    {Form.csrf f}
    <input name="email" attrs=(Form.input_attrs Fields.email) value=(Form.value f "email") />
    {Form.error f "email"}
    <textarea name="text" attrs=(Form.input_attrs Fields.text)>{Form.value f "text"}</textarea>
    {Form.error f "text"}
    <button>Send</button>
  </form>

let submit _conn (sent : t) =
  redirect "/contact" ~flash:("Thank you, " ^ sent.email)
```

`server.ml` mounts it, in front of `Paw.app`:

```ocaml
  |> Paw.use (Paw.under [ "/contact" ] (Paw.seq [ Paw.Session.make (); Paw.Csrf.make () ]))
  |> Paw.form "/contact" App_handlers.Contact.serve
```

## Data and business logic

`collections/` holds the data and `workflows/` the logic that changes it — both already exist and are
linked. No `db` is threaded anywhere: data just exists (an embedded database under `fennec dev`, any
MongoDB via `MONGO_URL` in production).

## Mail

One `MAIL_URL` knob in production. In development every mail the app delivers lands in the dev mailbox at
`/_fennec/mailbox`, nothing to set up:

```ocaml
Fennec.Mail.(send (make ~from:(Address.v "shop@example.com") ~to_:[ Address.v email ] ~subject:"Hello" ~text:"…" ()))
```

## Editor not lighting up on `.mlx`?

Run `fennec doctor` — it checks the whole `.mlx` toolchain and prints the exact fix for anything missing.
|tmpl}

(* ── assemble the file set ────────────────────────────────────────────────────────────────────── *)

let files ~(name : string) : (string * string) list =
  [ ("dune-project", dune_project ~name);
    ("dune", root_dune);
    ("server.ml", server_ml);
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
    (* methods + handlers start EMPTY (just the lib dune → the dir exists) — drop a file and it's live;
       the client plumbing for both is always-on in the root dune's _client block, so you never wire it. *)
    ("web/methods/dune", methods_dune);
    ("collections/dune", collections_dune);
    ("collections/README.md", collections_readme);
    ("workflows/dune", workflows_dune);
    ("workflows/README.md", workflows_readme);
    ("web/handlers/dune", handlers_dune);
    (* the dual-compile plumbing is a phantom-subdir block IN the root dune (see [root_dune]) — no
       _client/ source files; dune materialises the mirrors + bundles under _build/…/_client/ *)
    ("public/favicon.svg", favicon_svg);
    ("public/robots.txt", robots_txt) ]

(* ── IO ──────────────────────────────────────────────────────────────────────────────────────── *)

let write_file = Scaffold.write_file

(* a project name must be a sane directory name: no slashes / leading dot / control chars. And the package gets it: opam wants
   a letter in there *)
let valid_project_name (s : string) : bool =
  s <> "" && s.[0] <> '.' && s.[0] <> '-'
  && String.exists (fun c -> c >= 'a' && c <= 'z') (Scaffold.lib_name_of s)
  && String.for_all (fun c -> c <> '/' && c <> '\\' && c <> '\000') s
  && not (String.contains s ' ')

let dir_is_empty dir =
  match Sys.readdir dir with [||] -> true | _ -> false | exception _ -> true

let run ?(in_dir = Sys.getcwd ()) (name : string) : int =
  if not (valid_project_name name) then begin
    Printf.eprintf
      "fennec new: invalid project name %S — use a directory-safe name (letters, digits, - or _, at least one letter)\n"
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
      (* a stale CLI scaffolds code the installed libraries reject — say so BEFORE writing anything *)
      Option.iter (fun m -> Printf.eprintf "fennec new: warning: %s\n%!" m) (Version_skew.check ~root:in_dir ());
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

(* lib_name_of / subst are tested in Scaffold; here we test the file SET this module emits. *)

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

(* route-gen glue mounts the router with [root = Layout.make], so a layout.mlx with an outlet is required *)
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
  contains all "%{bin:fennec} route-gen glue"
  && contains all "%{bin:fennec} route-gen app-bundles"
  && contains all "%{bin:fennec} route-gen mirror"
  && contains all "%{bin:fennec} route-gen handler-bundles"
  && contains all "%{bin:fennec} style-extract"
  && contains all "%{bin:fennec} build --stage _apps"
  && contains all "%{bin:fennec} build --stage _handlers"
  && not (contains all "fennec/fur/tools/")

(* every canonical part ships always-on so the _client block is never edited: drop a method/handler and
   it's live. methods + handlers start as EMPTY folders (just the lib dune → the dir exists). *)
let%test "methods + handlers are always-on: empty folders scaffolded, mirrors + server links present" =
  let root = find_file "demo" "dune" in
  contains root "(name app_methods_client)" && contains root "(name app_handlers_client)"
  && contains root "app_styles\n   app_methods app_handlers"  (* the server library links them *)
  && List.mem_assoc "web/methods/dune" (files ~name:"demo")
  && List.mem_assoc "web/handlers/dune" (files ~name:"demo")
  && contains (find_file "demo" "web/methods/dune") "(name app_methods)"
  && contains (find_file "demo" "web/handlers/dune") "(name app_handlers)"

(* a browser mirror links browser mirrors only: the server components lib compiled to JS would put a
   jsoo compile of server code on every edit's path and carry it into the handler bundles *)
let%test "the _client block links no server-side part (handlers mirror uses the components mirror)" =
  let root = find_file "demo" "dune" in
  let client =
    let k = "(subdir _client" in
    let rec find i = if i + String.length k > String.length root then None else if String.sub root i (String.length k) = k then Some i else find (i + 1) in
    match find 0 with Some i -> String.sub root i (String.length root - i) | None -> ""
  in
  client <> ""
  && contains client "fennec.pulse.sift app_components_client)"
  && not (List.exists (fun lib -> contains client (" " ^ lib ^ ")") || contains client (" " ^ lib ^ " ")) [ "app_components"; "app_methods"; "app_handlers"; "app_documents" ])

let%test "collections/ is always-on: scaffolded empty, linked by every part that reads data, DDP served" =
  let root = find_file "demo" "dune" and server = find_file "demo" "server.ml" in
  contains (find_file "demo" "collections/dune") "(name app_collections)"
  && List.for_all (fun rel -> contains (find_file "demo" rel) "app_collections")
       [ "web/methods/dune"; "web/components/dune"; "web/apps/main/dune" ]
  (* the app's one library list (server + console link it), and the components / app / methods mirrors *)
  && List.length (String.split_on_char '\n' root |> List.filter (fun l -> contains l "app_collections")) >= 4
  && contains server "Pulse.serve_ddp" && contains server "~on_start"

(* the dual-compile plumbing is a PHANTOM subdir block in the root dune — no _client/ source files *)
let%test "the library list is written ONCE: the server and the generated console both link app_server" =
  let root = find_file "demo" "dune" in
  contains root "(name app_server)" && contains root "(libraries app_server))"
  && contains root "(libraries app_server fennec.console.engine))"
  && contains root "Fennec.console_run ()" && not (List.mem_assoc "console.ml" (files ~name:"demo"))

let%test "the _client plumbing is phantom: no _client/ source file is emitted" =
  not (List.exists (fun (p, _) -> String.length p >= 8 && String.sub p 0 8 = "_client/") (files ~name:"demo"))

let%test "the client mirror lib names live in the root dune's plumbing block (main_app_client, *_client leaves)" =
  let root = find_file "demo" "dune" in
  contains root "(name main_app_client)"
  && contains root "(name app_components_client)"
  && contains root "(name app_documents_client)"
  && contains root "(subdir _client"

let%test "no -w -a on the AUTHORED web libs (real warnings on); only the generated _client mirrors silence" =
  let authored = String.concat "\n" (List.map (find_file "demo") [ "web/apps/main/dune"; "web/components/dune"; "web/documents/dune"; "web/methods/dune"; "web/handlers/dune" ]) in
  let root = find_file "demo" "dune" in   (* the _client mirror libs (with -w -a) live here now *)
  (not (contains authored "-w -a")) && contains root "-w -a"

let%test "workflows/ is always-on: scaffolded empty, linked whole by server + console" =
  let root = find_file "demo" "dune" and wf = find_file "demo" "workflows/dune" in
  contains wf "(name app_workflows)" && contains wf "(library_flags (-linkall))"
  && List.length (String.split_on_char '\n' root |> List.filter (fun l -> contains l "app_workflows" && not (contains l ";"))) = 1
  && contains (find_file "demo" "server.ml") "~on_start:setup"
  && contains (find_file "demo" "workflows/README.md") "let[@workflow]"
