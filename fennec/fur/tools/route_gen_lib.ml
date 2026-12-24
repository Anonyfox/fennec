(* File-tree routing codegen, multi-app. Scans web/apps/<name>/ — each app is a
   folder with main.mlx (config: base + template), layout.mlx (the shell), and route
   files (index.mlx / [id].mlx / [...rest].mlx, nesting freely). Emits ONE module:

     module Shop = struct
       <main.mlx inlined: base, template>
       module Layout = struct <layout.mlx> end          (* ppx: view -> make *)
       module Paths  = struct ...typed builders... end
       module Page_* = struct <route file> end          (* ppx: view -> make *)
       let router = Router.make ~base ?not_found () |> Router.page ...
     end
     ...
     let apps : Fur.mount list = [ { base = Shop.base; root = Shop.Layout.make;
                                     router = Shop.router; document = Shop.template;
                                     app = "shop"; static = false }; ... ]

   so the client/server entries are fully generic. usage: route_gen <apps_dir> <out> *)

let read f = let ic = open_in_bin f in let s = really_input_string ic (in_channel_length ic) in close_in ic; s
let write f s = let oc = open_out_bin f in output_string oc s; close_out oc
let starts p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p
let find_substring s sub =
  let n = String.length s and k = String.length sub in
  let rec go i = if i + k > n then None else if String.sub s i k = sub then Some i else go (i + 1) in
  go 0
let is_alnum c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

type seg = Catch of string | Param of string | Lit of string
(* A route segment (file or folder name, minus extension) classifies to:
     literal   "about"           -> /about
     param     "id_"   (trailing _)  -> /:id        (valid OCaml module Id_, so LSP works)
     catch-all "rest__" (trailing __) -> /*rest      (valid module Rest__)
   The bracket forms ([id], [...rest]) are still accepted for back-compat (used by the
   inlining mode), but the underscore forms are the real-module convention. *)
let classify s =
  let n = String.length s in
  if n >= 5 && starts "[..." s && s.[n-1] = ']' then Catch (String.sub s 4 (n - 5))
  else if n >= 2 && s.[0] = '[' && s.[n-1] = ']' then Param (String.sub s 1 (n - 2))
  else if n >= 3 && s.[n-1] = '_' && s.[n-2] = '_' then Catch (String.sub s 0 (n - 2))
  else if n >= 2 && s.[n-1] = '_' then Param (String.sub s 0 (n - 1))
  else Lit s
let clean s = match classify s with Catch n | Param n | Lit n -> n
let mangle s = String.map (fun c -> if is_alnum c then c else '_') s

(* a generated path-builder is a lowercase FUNCTION name (paths.ml: `let <pname> …`), so a route segment
   that is an OCaml keyword (/new, /type, /end, /open …) or starts with a digit would be a syntax error.
   Make it a valid identifier: keyword → suffix `_`, leading digit → prefix `_`. *)
let ocaml_keywords =
  [ "and"; "as"; "assert"; "asr"; "begin"; "class"; "constraint"; "do"; "done"; "downto"; "else"; "end";
    "exception"; "external"; "false"; "for"; "fun"; "function"; "functor"; "if"; "in"; "include"; "inherit";
    "initializer"; "land"; "lazy"; "let"; "lor"; "lsl"; "lsr"; "lxor"; "match"; "method"; "mod"; "module";
    "mutable"; "new"; "nonrec"; "object"; "of"; "open"; "or"; "private"; "rec"; "sig"; "struct"; "then";
    "to"; "true"; "try"; "type"; "val"; "virtual"; "when"; "while"; "with" ]

let safe_ident (s : string) : string =
  if List.mem s ocaml_keywords then s ^ "_"
  else if s <> "" && s.[0] >= '0' && s.[0] <= '9' then "_" ^ s
  else s

(* route files of one app dir (excludes the special main.mlx / layout.mlx) *)
(* a directory entry can VANISH between readdir and stat: the glue rule runs in the build dir, where
   the mlx preprocessor's transient [x.mlx.ml] files come and go — a vanished entry is no directory *)
let is_dir f = try Sys.is_directory f with Sys_error _ -> false

let rec walk dir prefix acc =
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.fold_left (fun acc name ->
       let full = Filename.concat dir name in
       if is_dir full then walk full (prefix @ [ name ]) acc
       else if Filename.check_suffix name ".mlx" && name <> "main.mlx" && name <> "layout.mlx" then
         (prefix, Filename.chop_suffix name ".mlx", full) :: acc
       else acc)
       acc

(* ──── the route table ──── ONE planner for both emitters. From an app's route files it decides:
   - routes, in match order (the router is first-match): every specific route in file order, THEN the
     nested catch-alls deepest-first, so /docs/intro and /docs/api/* both win over /docs/*;
   - the not_found page: a catch-all at the app ROOT ([rest__.mlx]) — rendered with a 404 for any
     unmatched path. A NESTED catch-all — [docs/rest__.mlx] is route /docs/*, [lang_/rest__.mlx] is
     /:lang/* — is a real route (200): a data-driven page space — a catalog, a CMS, localized docs — whose page
     looks the tail up and calls [Fur.not_found ()] on a miss;
   - the typed path builders: [let docs_rest ~rest = …] for a catch-all (the tail is its argument).
   A catch-all that is not the last segment, or two catch-alls at the root, is an error — never a
   silent pick. *)
type planned = {
  routes : (string * string) list;  (* (pattern, page ref), in match order *)
  not_found : string option;        (* the root catch-all's page ref *)
  paths : (string * string * string * string) list;  (* (fn name, ~args signature, pattern, the values of its holes) *)
}

let plan ~(page_ref : string list -> string -> string) (pages : (string list * string * string) list) : planned =
  let specific = ref [] and nested = ref [] and root_catch = ref [] and paths = ref [] in
  List.iter (fun (prefix, basename, _full) ->
    let url_segs = prefix @ (if basename = "index" then [] else [ basename ]) in
    let segs = List.map classify url_segs in
    let r = page_ref prefix basename in
    let rec catch_last = function [] -> None | [ Catch c ] -> Some c | Catch c :: _ -> failwith (Printf.sprintf "route-gen: the catch-all %S must be the LAST segment of its route (%s)" c (String.concat "/" url_segs)) | _ :: tl -> catch_last tl in
    let catch = catch_last segs in
    let pattern = "/" ^ String.concat "/" (List.map (function Lit s -> s | Param p -> ":" ^ p | Catch _ -> "*") segs) in
    (match catch, segs with
     | Some _, [ _ ] -> root_catch := r :: !root_catch
     | Some _, _ -> nested := (List.length segs, pattern, r) :: !nested
     | None, _ -> specific := (pattern, r) :: !specific);
    if not (catch <> None && List.length segs = 1) then begin
      let named = List.filter_map (function Lit s -> Some (mangle s) | Param p -> Some (mangle p) | Catch c -> Some (mangle c)) segs in
      let pname = safe_ident (match named with [] -> "root" | l -> String.concat "_" l) in
      let args = List.filter_map (function Param p -> Some (p, p) | Catch c -> Some ("*", c) | Lit _ -> None) segs in
      let args_sig = if args = [] then "()" else String.concat " " (List.map (fun (_, a) -> "~" ^ a) args) in
      let values = String.concat "; " (List.map (fun (hole, a) -> Printf.sprintf "(%S, %s)" hole a) args) in
      paths := (pname, args_sig, pattern, "[" ^ values ^ "]") :: !paths
    end)
    pages;
  let not_found =
    match !root_catch with
    | [] -> None
    | [ r ] -> Some r
    | rs -> failwith ("route-gen: two catch-all pages at the app root (" ^ String.concat ", " (List.rev rs) ^ ") — keep one not-found page")
  in
  (* deepest catch-all first; ties keep file order *)
  let nested = List.stable_sort (fun (a, _, _) (b, _, _) -> compare b a) (List.rev !nested) in
  { routes = List.rev !specific @ List.map (fun (_, p, r) -> (p, r)) nested; not_found; paths = List.rev !paths }

let%test "plan: a nested catch-all is a real route after its siblings, deepest first; the root one is not_found" =
  let pages = [ ([], "index", ""); ([], "rest__", ""); ([ "docs" ], "rest__", ""); ([ "docs" ], "intro", ""); ([ "docs"; "api" ], "rest__", ""); ([ "lang_" ], "rest__", "") ] in
  let p = plan ~page_ref:(fun pre b -> String.concat "." (pre @ [ b ])) pages in
  p.routes = [ ("/", "index"); ("/docs/intro", "docs.intro"); ("/docs/api/*", "docs.api.rest__"); ("/docs/*", "docs.rest__"); ("/:lang/*", "lang_.rest__") ]
  && p.not_found = Some "rest__"
  && List.mem ("docs_rest", "~rest", "/docs/*", {|[("*", rest)]|}) p.paths
  && List.mem ("lang_rest", "~lang ~rest", "/:lang/*", {|[("lang", lang); ("*", rest)]|}) p.paths
  && not (List.exists (fun (n, _, _, _) -> n = "rest") p.paths)

let%test "plan: a catch-all mid-route, or two at the root, is an error — never a silent pick" =
  let fails pages = match plan ~page_ref:(fun _ b -> b) pages with _ -> false | exception Failure _ -> true in
  fails [ ([ "rest__" ], "x", "") ] && fails [ ([], "rest__", ""); ([], "[...all]", "") ]

(* A STATIC app — [let static = true] in its main.mlx (column 0) — is server-rendered pages whose
   only JS is the islands bundle: its app bundle is never emitted, so it is never built (no jsoo link,
   no client-mirror compile on any edit). Its CSS / vendor.js are emitted as for any app. *)
let static_app main_src = List.exists (fun l -> starts "let static = true" l) (String.split_on_char '\n' main_src)

(* the app's name — its folder's — even when the generator runs inside it ([dir] = ".", as dune does) *)
let app_name dir =
  let dir = if String.length dir > 1 && Filename.check_suffix dir "/" then Filename.chop_suffix dir "/" else dir in
  match Filename.basename dir with "." | "" -> Filename.basename (Sys.getcwd ()) | n -> n

let%test "app_name: the folder's name, with or without a slash, and from inside it" =
  app_name "web/apps/press" = "press" && app_name "web/apps/press/" = "press"
  && app_name "." = Filename.basename (Sys.getcwd ())

(* is the app in [dir] static? (read off its main.mlx) *)
let is_static dir = let main = Filename.concat dir "main.mlx" in Sys.file_exists main && static_app (read main)

let%test "static_app: only a top-level [let static = true]" =
  static_app "let base = \"\"\nlet static = true\nlet template = Default.make"
  && not (static_app "let base = \"\"\nlet template = Default.make")
  && not (static_app "let f () =\n  let static = true in ()")

let gen_app dir name =
  let appmod = String.capitalize_ascii (mangle name) in
  let pages = List.rev (walk dir [] []) in
  let modname prefix basename = "Page_" ^ (match List.map (fun s -> mangle (clean s)) (prefix @ [ basename ]) with [] -> "root" | l -> String.concat "_" l) in
  let page_mods = List.map (fun (prefix, basename, full) -> Printf.sprintf "  module %s = struct\n%s\n  end" (modname prefix basename) (read full)) pages in
  let pl = plan ~page_ref:modname pages in
  let route_lines = List.map (fun (pattern, m) -> Printf.sprintf "    |> Router.page %S %s.make" pattern m) pl.routes in
  let path_lines = List.map (fun (n, sig_, pattern, values) -> Printf.sprintf "    let %s %s = Router.at base %S %s" n sig_ pattern values) pl.paths in
  let not_found = match pl.not_found with Some m -> Printf.sprintf " ~not_found:%s.make" m | None -> "" in
  let b = Buffer.create 4096 in
  (* The app is emitted as its OWN top-level module (file <app>_routes.mlx), NOT a
     submodule of a shared file. That separation is what lets a per-app client bundle
     link ONLY this app (jsoo/DCE never pulls a sibling app's code) — strictly isolated
     bundles, dev and prod, with no per-app libraries. *)
  ignore appmod;
  Buffer.add_string b (Printf.sprintf "%s\n" (read (Filename.concat dir "main.mlx")));   (* base, template *)
  Buffer.add_string b (Printf.sprintf "module Layout = struct\n%s\n  end\n" (read (Filename.concat dir "layout.mlx")));
  Buffer.add_string b (Printf.sprintf "module Paths = struct\n%s\n  end\n" (String.concat "\n" path_lines));
  Buffer.add_string b (String.concat "\n\n" page_mods);
  Buffer.add_string b (Printf.sprintf "\nlet router =\n    Router.make ~base%s ()\n%s\n"
                         not_found (String.concat "\n" route_lines));
  Buffer.add_string b
    (Printf.sprintf "let mount : Fur.mount = { Fur.base; root = Layout.make; router; document = template; app = %S; static = %b }\n"
       name (is_static dir));
  Buffer.contents b

let app_dirs apps_dir =
  Sys.readdir apps_dir |> Array.to_list |> List.sort compare
  |> List.filter (fun n -> is_dir (Filename.concat apps_dir n))

(* the top-level module name for an app's routes file: <app>_routes.mlx -> <App>_routes *)
let route_mod n = String.capitalize_ascii (mangle n ^ "_routes")

(* the wrapped per-app library's module name: app "main" -> lib main_app -> module Main_app *)

(* GLUE mode (real-module apps): the app's page/layout/main .mlx are REAL dune modules
   in a per-app library with (include_subdirs qualified), so Merlin/LSP works and editing
   a page recompiles only that module. route_gen emits only the wiring that REFERENCES
   those modules — routes.ml (router + mount) and paths.ml (typed paths) — never inlining
   source. Handles params (id_), catch-all (rest__) and nested folders (products/id_.mlx
   -> module Products.Id_, route /products/:id). *)
let emit_glue app_dir out_dir =
  let pages = List.rev (walk app_dir [] []) in
  (* qualified module reference: prefix folders + the file, each capitalized as dune names them under
     (include_subdirs qualified): products/id_.mlx -> Products.Id_ *)
  let modref prefix basename = String.concat "." (List.map String.capitalize_ascii (prefix @ [ basename ])) in
  let pl = plan ~page_ref:modref pages in
  let route_lines = List.map (fun (pattern, m) -> Printf.sprintf "  |> Router.page %S %s.make" pattern m) pl.routes in
  let path_lines = List.map (fun (n, sig_, pattern, values) -> Printf.sprintf "let %s %s = Router.at Main.base %S %s" n sig_ pattern values) pl.paths in
  let not_found = match pl.not_found with Some m -> Printf.sprintf " ~not_found:%s.make" m | None -> "" in
  write (Filename.concat out_dir "routes.ml")
    (Printf.sprintf
       "(* GENERATED glue — do not edit. Wires the app's REAL page modules (Index, ...)\n   into a router + mount; the pages themselves are authored .mlx in this library. *)\nlet base = Main.base\nlet template = Main.template\nlet router =\n  Router.make ~base%s ()\n%s\nlet mount : Fur.mount = { Fur.base; root = Layout.make; router; document = template; app = %S; static = %b }\n"
       not_found (String.concat "\n" route_lines)
       (app_name app_dir) (is_static app_dir));
  write (Filename.concat out_dir "paths.ml")
    (Printf.sprintf "(* GENERATED typed paths — do not edit. *)\n%s\n" (String.concat "\n" path_lines))

(* routes mode: emit ONE FILE PER APP — <app>_routes.mlx — each its OWN top-level
   module. The per-file separation (not shared submodules of one Routes_gen) is what
   isolates per-app client bundles: a boot referencing only <App>_routes never links a
   sibling app's code, in dev and prod alike. *)
let emit_routes apps_dir out_dir =
  let names = app_dirs apps_dir in
  names |> List.iter (fun n ->
    let body = gen_app (Filename.concat apps_dir n) n in
    write (Filename.concat out_dir (mangle n ^ "_routes.mlx"))
      (Printf.sprintf "(* GENERATED from web/apps/%s/ — do not edit. *)\n%s" n body));
  (* routes_index: the combined mount list, for the server / a single all-apps bundle.
     Per-app client bundles do NOT reference this (they boot <App>_routes directly), so
     it never pulls a sibling app's code into an isolated bundle. *)
  write (Filename.concat out_dir "routes_index.ml")
    (Printf.sprintf "(* GENERATED — combined mount list. *)\nlet apps : Fur.mount list = [ %s ]\n"
       (String.concat "; " (List.map (fun n -> route_mod n ^ ".mount") names)))

(* app-bundles mode: emit a dune.inc (consumed via dynamic_include) with, per web/apps/<app>/,
   its WHOLE bundle wiring — the boot rule (entry referencing only that app's lib, so bundles stay
   isolated), the private jsoo (executable), AND the CSS rule (compiles main.scss). No hand-written
   client/dune stanza per app; adding an app = drop a folder. [rel_src] is the project-relative
   path to the web/ dir, for the %{project_root}-anchored scss inputs the CSS rule needs. *)
(* ──── islands ──── a component declares itself an island with a top-level
   [let island = Island.v __FILE__ …] / [Island.plain …] (see Fur.Island). The components lib is
   (include_subdirs unqualified) + wrapped false, so a file's module is its capitalized basename. *)
let island_bundle = "fennec_islands"

let islands_of_sources (sources : (string * string) list) : string list =
  let declares src =
    String.split_on_char '\n' src
    |> List.exists (fun l ->
           (* column 0: a top-level binding, never a local [let island] inside a function *)
           starts "let island" l && (find_substring l "Island.v " <> None || find_substring l "Island.plain " <> None))
  in
  sources
  |> List.filter_map (fun (file, src) ->
         if Filename.check_suffix file ".mlx" && declares src then Some (String.capitalize_ascii (Filename.chop_suffix (Filename.basename file) ".mlx")) else None)
  |> List.sort_uniq compare

let rec mlx_files dir =
  if not (Sys.file_exists dir && Sys.is_directory dir) then []
  else
    Sys.readdir dir |> Array.to_list |> List.sort compare
    |> List.concat_map (fun n ->
           let f = Filename.concat dir n in
           if is_dir f then mlx_files f else if Filename.check_suffix n ".mlx" then [ f ] else [])

let%test "islands_of_sources: a top-level island declaration, by module name; nothing else" =
  islands_of_sources
    [ ("web/components/oracle.mlx", "type t = {deck : string list} [@@deriving model]\nlet island = Island.v __FILE__ codec make\n");
      ("web/components/sub/blend_builder.mlx", "let make () = <p/>\nlet island = Fur.Island.plain __FILE__ make");
      ("web/components/local.mlx", "let make () =\n  let island = Island.plain __FILE__ inner in\n  <p/>");
      ("web/components/card.mlx", "(* mentions Island.v in a comment only *)\nlet make () = <p/>");
      ("web/components/notes.ml", "let island = Island.v __FILE__ c m") ]
  = [ "Blend_builder"; "Oracle" ]

(* the islands bundle stanza: a boot hydrating every island, linking ONLY the components' client
   mirror (no app, no router) — the bundle a static page loads when it has an island *)
let islands_stanza ~components_lib mods =
  Printf.sprintf
    "(rule\n (target %s.ml)\n (action (with-stdout-to %s.ml (echo \"let () = Fur_islands.start [ %s ]\"))))\n(executable\n (name %s)\n (modules %s)\n (modes js)\n (libraries %s fennec.fur.client)\n (preprocess (pps js_of_ocaml-ppx))\n (flags (:standard -w -a)))\n"
    island_bundle island_bundle
    (String.concat "; " (List.map (fun m -> "Fur.Island.pack " ^ m ^ ".island") mods))
    island_bundle island_bundle components_lib

let emit_app_bundles ?(components_lib = "app_components_client") apps_dir out_dir rel_src =
  let b = Buffer.create 2048 in
  Buffer.add_string b "; GENERATED — do not edit. One isolated jsoo bundle (+ css) per web/apps/<app>/.\n";
  if List.mem island_bundle (app_dirs apps_dir) then
    failwith (Printf.sprintf "route-gen: an app may not be named %S (the islands bundle's name)" island_bundle);
  (match islands_of_sources (List.map (fun f -> (f, read f)) (mlx_files (Filename.concat (Filename.dirname apps_dir) "components"))) with
   | [] -> ()
   | mods -> Buffer.add_string b (islands_stanza ~components_lib mods));
  app_dirs apps_dir
  |> List.iter (fun n ->
         (* the bundle links the app's CLIENT MIRROR (<app>_app_client) — the SAME .mlx tree compiled
            with the fur ppx's -data-client, so every inline [Data.local]/[model_local] server fetcher
            body is STRIPPED from the jsoo bundle (the component analog of a handler's -conn-client mirror).
            The mirror is a fixed convention next to the bundle wiring (client/apps/<app>_client/); the
            server links the un-stripped <app>_app. *)
         let lib = mangle n ^ "_app_client" in
         let lib_mod = String.capitalize_ascii (mangle n) ^ "_app_client" in
         if not (is_static (Filename.concat apps_dir n)) then
           Buffer.add_string b
             (Printf.sprintf
                "(rule\n (target %s.ml)\n (action (with-stdout-to %s.ml (echo \"let () = Fur_csr.start [ %s.Routes.mount ]\"))))\n(executable\n (name %s)\n (modules %s)\n (modes js)\n (libraries %s fennec.fur.client fennec.pulse.live.client.browser)\n (preprocess (pps js_of_ocaml-ppx))\n (flags (:standard -w -a)))\n"
                n n lib_mod n n lib);
         (* The app's CSS entry is an ORDERING MANIFEST: main.css (pure CSS — @layer + @import a dropped
            theme, bundled by Lightning CSS) OR main.scss (the @use alternative — grass). Whichever the
            app ships. The dep glob covers BOTH .scss and .css recursively, so a dropped theme/override
            under apps/<app>/styles/ rebuilds the sheet. Component [%%style] stay inlined + UNLAYERED, so
            they cascade ON TOP of the manifest's @layers — theme < app < components, by construction. *)
         let app = Filename.concat apps_dir n in
         let entry =
           if Sys.file_exists (Filename.concat app "main.css") then Some "main.css"
           else if Sys.file_exists (Filename.concat app "main.scss") then Some "main.scss"
           else None
         in
         (match entry with
          | None -> ()
          | Some e ->
            Buffer.add_string b
              (Printf.sprintf
                 "(rule\n (target %s.css)\n (deps (glob_files_rec %%{project_root}/%s/*.scss) (glob_files_rec %%{project_root}/%s/*.css))\n (action (run %%{bin:fennec} build --out-name %s.css -o . %%{project_root}/%s/apps/%s/%s)))\n"
                 n rel_src rel_src n rel_src n e));
         (* The JS escape hatch: a scripts/main.{ts,js} entry (ES-imports your vendor libs in order) →
            esbuild → <app>.vendor.js (IIFE, so globals are FFI-reachable), staged to /_apps/<app>/vendor.js.
            Load it with ONE Head.script line in your layout — it lands in <head>, the jsoo app bundle in
            <body>, so vendor globals exist when hydration runs. (Optional: only built if scripts/ exists.) *)
         let js_entry =
           if Sys.file_exists (Filename.concat app "scripts/main.ts") then Some "scripts/main.ts"
           else if Sys.file_exists (Filename.concat app "scripts/main.js") then Some "scripts/main.js"
           else None
         in
         (match js_entry with
          | None -> ()
          | Some e ->
            Buffer.add_string b
              (Printf.sprintf
                 "(rule\n (target %s.vendor.js)\n (deps (glob_files_rec %%{project_root}/%s/apps/%s/scripts/*))\n (action (run %%{bin:fennec} build --format iife --out-name %s.vendor.js -o . %%{project_root}/%s/apps/%s/%s)))\n"
                 n rel_src n n rel_src n e)));
  write (Filename.concat out_dir "dune.inc") (Buffer.contents b)

(* ---- HANDLERS (web/handlers/**.mlx) — one .mlx = one handler = one bundle ----
   Recurses subfolders: a handler's module is its FLAT basename wherever it sits (the server lib +
   the client mirror both use (include_subdirs unqualified)), so you can group handlers by feature. *)
let rec handler_files dir =
  if Sys.file_exists dir && Sys.is_directory dir then
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun f ->
           let full = Filename.concat dir f in
           if (try Sys.is_directory full with _ -> false) then handler_files full
           else if Filename.check_suffix f ".mlx" then [ (Filename.chop_suffix f ".mlx", full) ]
           else [])
  else []

(* the CLIENT bundles: a dune.inc evaluated via (dynamic_include) — per handler, a rule that writes the
   boot .ml + a private jsoo (executable). [client_lib] is the stripped client-mirror lib (its module is
   the capitalized name). This is how N isolated bundles come from ZERO hand-written dune. *)
(* An SPA handler defines a top-level `let load` (server load -> seed + SSR + its own jsoo bundle); a
   FORM handler defines `let submit` and is server-only (no client). Only SPA handlers get a bundle.
   Line-anchored so a `payload`/`download`/`reload` identifier in a view/submit body never matches. *)
let has_top_let name src =
  let pat = "let " ^ name in
  let n = String.length src and pn = String.length pat in
  let rec go i =
    if i + pn > n then false
    else if String.sub src i pn = pat && (i = 0 || src.[i - 1] = '\n') then true
    else go (i + 1)
  in
  go 0

let is_spa_handler full = has_top_let "load" (read full)

let emit_handler_bundles dir out_dir client_lib =
  let client_mod = String.capitalize_ascii client_lib in
  let b = Buffer.create 1024 in
  Buffer.add_string b "; GENERATED — do not edit. One jsoo bundle per SPA web/handlers/**.mlx (boot rule + executable). Form handlers (server-only, `let submit`) are skipped — no client bundle.\n";
  handler_files dir
  |> List.filter (fun (_, full) -> is_spa_handler full)
  |> List.iter (fun (n, _) ->
         let m = String.capitalize_ascii (mangle n) in
         Buffer.add_string b
           (Printf.sprintf
              "(rule\n (target %s.ml)\n (action (with-stdout-to %s.ml (echo \"let () = %s.%s.boot ()\"))))\n(executable\n (name %s)\n (modules %s)\n (modes js)\n (libraries %s fennec.fur.client fennec.pulse.live.client.browser)\n (preprocess (pps js_of_ocaml-ppx))\n (flags (:standard -w -a)))\n"
              n n client_mod m n n client_lib));
  write (Filename.concat out_dir "dune.inc") (Buffer.contents b)

(* ---- MIRROR (the dual-compile client mirror of an authored category) -------------------------------
   The server library of web/<cat>/ uses (include_subdirs unqualified): nested subfolders are
   authored freely, no dune anywhere under them, FLAT module namespace. Its client twin must compile the
   SAME nested tree with a different ppx flag (-data-client / -conn-client), but dune can't compile one
   source dir into two libraries — so the twin lives in _client/<cat>/run/ and copies the sources in.

   This mode emits the dune.inc that run/ (dynamic_include)s: one [copy_files#] per authored subdir that
   holds a .mlx, every one FLATTENING into run/ — exactly mirroring how (include_subdirs unqualified)
   flattens the server lib, so a nested file lands under the same module name on both sides. We can't use
   (subdir …) here (forbidden inside dynamic_include), hence the flatten. The naming convention this
   implies — no two .mlx share a basename across subfolders — is the same one (include_subdirs unqualified)
   enforces on the server lib, so dune reports a single, consistent error either way.

   [src_dir] is the authored category dir (absolute, via %{project_root}); [rel_src] its project-relative
   path (for the %{project_root}-anchored copy globs); [out_dir] where dune.inc is written. *)
let emit_mirror src_dir out_dir rel_src =
  (* every directory at/under src_dir (the root included) that DIRECTLY contains a .mlx, as a path
     relative to src_dir ([] = the root). Sorted for a stable, deterministic dune.inc. *)
  let rec scan dir rel acc =
    let entries = try Sys.readdir dir |> Array.to_list |> List.sort compare with _ -> [] in
    let acc = if List.exists (fun n -> Filename.check_suffix n ".mlx") entries then rel :: acc else acc in
    List.fold_left
      (fun acc n ->
        let full = Filename.concat dir n in
        if is_dir full then scan full (rel @ [ n ]) acc else acc)
      acc entries
  in
  let rels = List.rev (scan src_dir [] []) in
  let b = Buffer.create 1024 in
  Buffer.add_string b
    (Printf.sprintf
       "; GENERATED — do not edit. One copy_files# per authored subdir under %s/, each FLATTENING the\n; nested tree into this client mirror (matches the server lib's (include_subdirs unqualified)).\n"
       rel_src);
  List.iter
    (fun rel ->
      let path = match rel with [] -> rel_src | _ -> rel_src ^ "/" ^ String.concat "/" rel in
      Buffer.add_string b (Printf.sprintf "(copy_files# (files %%{project_root}/%s/*.mlx))\n" path))
    rels;
  write (Filename.concat out_dir "dune.inc") (Buffer.contents b)

(* The five modes above (emit_glue / emit_mirror / emit_app_bundles / emit_handler_bundles / emit_routes)
   are the tool's whole surface — each is a `fennec route-gen <mode>` sub-subcommand (see cli/fennec.ml),
   invoked by dune rules with typed positionals. No argv dispatcher here: cmdliner owns the parsing. *)
