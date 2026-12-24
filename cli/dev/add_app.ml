(* [fennec add app NAME] — add a second (or third…) page-app to an existing Fennec project.

   Adding an app is the ONE structural thing that is NOT drop-a-file: a page-app compiles a SECOND time
   for the browser (its own hydrated bundle), and that per-app client mirror needs its own dune library —
   which dune cannot generate at build time (it forbids `(subdir …)` inside a `dynamic_include`). So a
   real mirror dune file is required. This command is deliberately CREATE-ONLY: it writes new files and
   NEVER edits your `dune` or `server.ml`, so it can never corrupt your project. The one decision it can't
   make for you — WHERE the app mounts (a subpath, or its own host) — it prints for you to paste.

   What it creates:
     web/apps/<name>/{dune,main,layout,index,rest__,main.css,styles/theme.css}   — a minimal working app
     web/documents/<name>_shell.mlx                                              — its document (own bundle)
     _client/apps/<name>_client/dune                                             — its browser-bundle mirror

   The per-app DOCUMENT is the subtle bit: a document shell hardcodes the app's bundle path
   (/_apps/<name>/main.{css,js}), so a second app that reused the first's shell would load the FIRST app's
   JS/CSS. Each app therefore gets its own <name>_shell.mlx (the established pattern — see examples/site's
   admin_shell.mlx). The bundle staging, served path, and webroot merge are already always-on in the root
   dune's `_client` block (glob-driven), so the mirror is the only new plumbing. See new_app.mli. *)

let write_file = Scaffold.write_file

(* the app-folder name, sanitized to a valid dune library component (see {!Scaffold.lib_name_of}) *)
let sanitize = Scaffold.lib_name_of

(* ── the file templates (parameterized by the app name via the __APP__ placeholder) ───────────────── *)

let subst = Scaffold.subst

let app_dune =
  {tmpl|; The __APP__ app — a real Dune library (__APP___app), so Merlin/LSP works and editing a page recompiles
; only that module. route-gen glue emits routes.ml (router + mount) + paths.ml (typed paths). Add a page =
; drop a .mlx here; it just appears.
(include_subdirs qualified)
(library
 (name __APP___app)
 (libraries fennec.fur fennec.fur.html app_components app_documents)
 (preprocess (pps fennec.fur.ppx))
 (flags (:standard -open Fur)))
(rule
 (deps (glob_files_rec *.mlx))
 (targets routes.ml paths.ml)
 (action (run %{bin:fennec} route-gen glue . .)))
|tmpl}

let main_mlx =
  {tmpl|(* Per-app config. This app mounts at "/__APP__" (a subpath on whatever endpoint serves it — the default a
   second app is built for). Change to "" to serve it on a whole host (its own subdomain). [template] is this
   app's OWN document shell (__SHELL__) — it references /_apps/__APP__/, this app's own bundle, so a second app
   never loads the first app's JS/CSS. route-gen reads both. *)
let base = "/__APP__"
let template = __SHELL__.make
|tmpl}

(* the app's OWN document shell — the ONE thing that must differ per app: it points at THIS app's bundle
   (/_apps/<app>/main.{css,js}). Dropped into the shared web/documents/ lib; named <App>_shell so it never
   collides with the generated <App> app module. Mirrors examples/site's admin_shell.mlx. *)
let shell_mlx =
  {tmpl|(* The __APP__ app's document shell — server-only. Distinct from other apps' shells because it references
   THIS app's own sheet at /_apps/__APP__/main.css (each app ships its own bundle). The SSR driver fills the
   framework slots: [Doc.head] resolved head metadata, [Doc.styles] the inlined scoped component
   [%%style], [Doc.outlet] the server-rendered body, [Doc.scripts] the seed + the app's bundle (nothing
   for a static app). Named __SHELL__
   (not the generated app module) so the two never collide. *)
let make ctx =
  <html lang="en">
    <head>
      <meta charset="utf-8" />
      <meta name="viewport" content="width=device-width, initial-scale=1" />
      <link rel="icon" type="image/svg+xml" href="/favicon.svg" />
      {Doc.head ctx}
      <link rel="stylesheet" href="/_apps/__APP__/main.css" />
      <style>{Doc.styles ctx}</style>
    </head>
    <body>
      <div id="app">{Doc.outlet ctx}</div>
      {Doc.scripts ctx}
    </body>
  </html>
|tmpl}

let layout_mlx =
  {tmpl|(* The __APP__ shell — wraps every routed page; [outlet ()] is where the matched page renders. Put chrome
   (a nav, a footer) around it here. route-gen mounts the router with [root = Layout.make]. *)
let view =
  <div id="app-root">
    {outlet ()}
  </div>
|tmpl}

let index_mlx =
  {tmpl|(* The __APP__ homepage — "/__APP__". Head.* set the per-page SEO; they PRECEDE view so the ppx folds them
   into the render. *)
let () = Head.title "__APP__"

let view =
  <main class="page">
    <h1>__APP__</h1>
    <p>A fresh Fennec app. Edit <code>web/apps/__APP__/index.mlx</code>, drop components
       in <code>web/components/</code>, and it hydrates.</p>
  </main>
|tmpl}

let rest_mlx =
  {tmpl|(* The __APP__ catch-all — filename rest__.mlx mounts as the not_found route (served with a real 404). *)
let () = Head.title "Not found"

let view =
  <main class="page notfound">
    <h1>Not found</h1>
    <a href="/__APP__">← back to __APP__</a>
  </main>
|tmpl}

let main_css =
  {tmpl|/* The __APP__ app stylesheet — an ordering MANIFEST. @layer declares the cascade; @import drops the theme
   into its layer; @layer app holds page-level structure (component look lives in each component's [%%style]). */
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

let theme_css =
  {tmpl|/* The __APP__ theme — its colors + fonts as CSS custom properties. This is the ONE file a re-skin
   replaces. (Apps can share a theme; this one is self-contained so __APP__ is independent.) */
:root {
  --brand: #2b6cb0;
  --ink: #1a202c;
  --paper: #ffffff;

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
|tmpl}

(* the per-app client MIRROR — a REAL dune file (not the phantom block), because dune forbids generating a
   `(subdir …)` at build time. It coexists with the root dune's phantom _client stanzas. Never hand-edited. *)
let mirror_dune =
  {tmpl|; GENERATED client mirror of the __APP__ app (`fennec add app` wrote this). The SAME page tree, copied in
; and compiled with -data-client so every server-only Data fetcher is stripped from the browser bundle. The
; app bundle links THIS (__APP___app_client.Routes.mount), not the server's __APP___app. This is a REAL file,
; not part of the root dune's phantom _client block, because a per-app mirror needs its own library and dune
; forbids generating one at build time. You never edit it; deleting the __APP__ app? Remove this dir too.
(include_subdirs qualified)

(copy_files#
 (files %{project_root}/web/apps/__APP__/*.mlx))

(library
 (name __APP___app_client)
 (libraries fennec.fur fennec.fur.html app_components_client app_documents_client)
 (preprocess (pps fennec.fur.ppx -data-client))
 (flags (:standard -w -a -open Fur)))

(rule
 (deps (glob_files_rec *.mlx))
 (targets routes.ml paths.ml)
 (action (run %{bin:fennec} route-gen glue . .)))
|tmpl}

(* ── the file set (relative paths + contents), pure so it is unit-tested with no disk IO ──────────── *)

let files ~(app : string) : (string * string) list =
  let shell = String.capitalize_ascii (app ^ "_shell") in  (* the document module: "blog" → "Blog_shell" *)
  let t s = subst ~find:"__APP__" ~repl:app (subst ~find:"__SHELL__" ~repl:shell s) in
  [ (Printf.sprintf "web/apps/%s/dune" app, t app_dune);
    (Printf.sprintf "web/apps/%s/main.mlx" app, t main_mlx);
    (Printf.sprintf "web/apps/%s/layout.mlx" app, t layout_mlx);
    (Printf.sprintf "web/apps/%s/index.mlx" app, t index_mlx);
    (Printf.sprintf "web/apps/%s/rest__.mlx" app, t rest_mlx);
    (Printf.sprintf "web/apps/%s/main.css" app, t main_css);
    (Printf.sprintf "web/apps/%s/styles/theme.css" app, t theme_css);
    (* the per-app document goes in the SHARED web/documents/ lib (auto-detected — no dune edit); creating
       a new file there is fine (create-only forbids EDITING existing files, not adding new ones). *)
    (Printf.sprintf "web/documents/%s_shell.mlx" app, t shell_mlx);
    (Printf.sprintf "_client/apps/%s_client/dune" app, t mirror_dune) ]

(* ── validation ───────────────────────────────────────────────────────────────────────────────────

   Every failure is a clear, actionable message; nothing is written until ALL checks pass (create-only +
   all-or-nothing). *)

(* looks like a Fennec project root: a dune-project AND a web/apps/ tree to add to *)
let is_project_root dir =
  Sys.file_exists (Filename.concat dir "dune-project")
  && Sys.file_exists (Filename.concat dir "web")
  && Sys.file_exists (Filename.concat dir "web/apps")

let ef = Printf.eprintf

(* at least one alphanumeric — else [sanitize] would fall back to the generic "app" and we'd silently
   invent a name from garbage the user typed ("!!!" → "app") *)
let has_alnum name =
  String.exists (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')) name

let run ?(in_dir = Sys.getcwd ()) (name : string) : int =
  let app = sanitize name in
  if not (is_project_root in_dir) then begin
    ef
      "fennec add app: run this from a Fennec project root — no `web/apps/` here.\n\
      \  Start a project first:  fennec new <project>\n";
    1
  end
  else if not (has_alnum name) then begin
    ef "fennec add app: %S is not a usable app name — use letters, digits, - or _.\n" name;
    1
  end
  else begin
    let app_dir = Filename.concat in_dir (Printf.sprintf "web/apps/%s" app) in
    let mirror_dir = Filename.concat in_dir (Printf.sprintf "_client/apps/%s_client" app) in
    let occupied p = Sys.file_exists p && (try Sys.readdir p <> [||] with _ -> true) in
    if occupied app_dir then begin
      ef "fennec add app: `web/apps/%s` already exists — pick another name, or remove it first.\n" app;
      1
    end
    else if occupied mirror_dir then begin
      ef
        "fennec add app: `_client/apps/%s_client` already exists (a leftover mirror?) — remove it first.\n"
        app;
      1
    end
    else begin
      let fs = files ~app in
      List.iter (fun (rel, contents) -> write_file (Filename.concat in_dir rel) contents) fs;
      let lib = app ^ "_app" in
      let cap = String.capitalize_ascii lib in
      (* annotate the two non-obvious files so the created set reads at a glance *)
      let note rel =
        if Filename.check_suffix rel "_shell.mlx" then
          Printf.sprintf "   \xe2\x80\x94 its document (points at /_apps/%s/)" app
        else if Filename.check_suffix rel "_client/dune" then "   \xe2\x80\x94 bundle mirror (generated; don't edit)"
        else ""
      in
      Printf.printf "\xe2\x9c\x93 Added the `%s` app:\n" app;
      List.iter (fun (rel, _) -> Printf.printf "    %s%s\n" rel (note rel)) fs;
      Printf.printf
        "\n\
         It compiles now (`dune build`). Two edits serve it \xe2\x80\x94 fennec never rewrites your files:\n\
        \  1. dune       add `%s` to the app's server library `(libraries \xe2\x80\xa6)`\n\
        \  2. server.ml  add %s.Routes.mount to the app endpoint's `~mounts:[ \xe2\x80\xa6 ]`\n\n\
         Then `fennec dev` \xe2\x86\x92 /%s.  Its own subdomain instead? See `fennec add app --help`.\n\
         `fennec doctor` reminds you until it's mounted.\n"
        lib cap app;
      flush stdout;
      0
    end
  end

(* ── tests (pure file-set shape) ──────────────────────────────────────────────────────────────────── *)

let contains hay needle =
  let n = String.length needle and m = String.length hay in
  let rec go i = i + n <= m && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let find rel app = List.assoc rel (files ~app)

let%test "the app folder name is sanitized into every path + lib name" =
  let fs = files ~app:(sanitize "My-Admin") in
  List.mem_assoc "web/apps/my_admin/dune" fs
  && List.mem_assoc "_client/apps/my_admin_client/dune" fs

let%test "the server lib is <app>_app; the mirror lib is <app>_app_client" =
  contains (find "web/apps/shop/dune" "shop") "(name shop_app)"
  && contains (find "_client/apps/shop_client/dune" "shop") "(name shop_app_client)"

let%test "the mirror links the shared component + document client mirrors + strips with -data-client" =
  let m = find "_client/apps/blog_client/dune" "blog" in
  contains m "app_components_client" && contains m "app_documents_client" && contains m "-data-client"

let%test "the app defaults to a /<app> subpath (a second app can't also own the whole host)" =
  contains (find "web/apps/docs/main.mlx" "docs") {|let base = "/docs"|}

let%test "no line of the home page's text ends in front of an element, where the blank would be lost" =
  let lines = List.map String.trim (String.split_on_char '\n' (find "web/apps/blog/index.mlx" "blog")) in
  let glued line next = line <> "" && (not (List.mem line.[String.length line - 1] [ '>'; ')'; '='; '"' ])) && String.starts_with ~prefix:"<" next in
  not (List.exists2 glued (List.filteri (fun i _ -> i < List.length lines - 1) lines) (List.tl lines))

let%test "route-gen glue wires BOTH the server lib and the client mirror" =
  contains (find "web/apps/api/dune" "api") "route-gen glue"
  && contains (find "_client/apps/api_client/dune" "api") "route-gen glue"

(* the crux: the app gets its OWN document, pointing at its OWN sheet — never the first app's; its bundle
   is the mount's to name ([Doc.scripts]), so no shell can point at the wrong one. *)
let%test "a per-app document shell is generated in web/documents/, pointing at /_apps/<app>/" =
  let s = find "web/documents/blog_shell.mlx" "blog" in
  contains s "/_apps/blog/main.css" && contains s "{Doc.scripts ctx}" && not (contains s "main.js")

let%test "the app's main.mlx binds its own shell (Blog_shell), not the shared Default" =
  let m = find "web/apps/blog/main.mlx" "blog" in
  contains m "let template = Blog_shell.make" && not (contains m "Default.make")

let%test "has_alnum rejects all-garbage names (so add app won't silently invent 'app')" =
  (not (has_alnum "!!!")) && (not (has_alnum "")) && (not (has_alnum " -_ ")) && has_alnum "blog" && has_alnum "3d"
