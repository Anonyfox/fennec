(* Derive a dev-loop test's Dynlink chain — the ordered list of bytecode objects the warm test worker
   loads per edit: every library in the test's closure that the worker does NOT already carry, in
   dependency order, then the test module's own [.cmo].

   The graph comes from [dune describe workspace]: every library entry carries [name]/[uid]/[local]/
   [requires]/[source_dir] (+ [include_dirs], whose [.<name>.objs] dir names the archive). Public-named
   libs appear under their PUBLIC name (e.g. [fennec.fur]), exactly as a dune [(libraries …)] field names
   them — so the test stanza's deps map straight onto describe entries.

   [(test)] stanzas are NOT emitted by describe, so the test's OWN direct lib deps are read from its
   [dune] file (parsed by the caller and passed in). From there it is a pure graph walk:
     1. PROVIDED = the closure of the worker's preloaded libraries in this same graph — exactly what the
        worker links (-linkall) when it shares the app's framework version;
     2. the closure of the test's direct deps, minus PROVIDED, is LOADED in dependency order: project
        libraries as [<source_dir>/<internal name>.cma] (dune builds them), installed libraries from
        their install dir. So whatever the app depends on stays on the warm path — no preload list to
        keep in sync, no silent cold run for a dependency the worker happens to lack;
     3. append the test's own [.cmo].
   The worker treats "already loaded" as satisfied, the safety net for an image that carries more than
   PROVIDED says.

   Pure given the describe text + inputs (installed-archive lookup aside), so it is unit-tested on a
   synthetic describe fixture below. *)

(* ── a tiny S-expression reader (the describe output is large but structurally trivial) ───────── *)

type sexp = Atom of string | List of sexp list

let parse_sexp s =
  let n = String.length s in
  let pos = ref 0 in
  let is_ws c = c = ' ' || c = '\n' || c = '\t' || c = '\r' in
  let skip () = while !pos < n && is_ws s.[!pos] do incr pos done in
  let read_atom () =
    let b = Buffer.create 32 in
    while !pos < n && (not (is_ws s.[!pos])) && s.[!pos] <> '(' && s.[!pos] <> ')' do
      Buffer.add_char b s.[!pos];
      incr pos
    done;
    Atom (Buffer.contents b)
  in
  let rec read () =
    skip ();
    if !pos >= n then Atom ""
    else if s.[!pos] = '(' then begin
      incr pos;
      let items = ref [] in
      skip ();
      while !pos < n && s.[!pos] <> ')' do
        items := read () :: !items;
        skip ()
      done;
      if !pos < n then incr pos;
      List (List.rev !items)
    end
    else read_atom ()
  in
  read ()

(* ── library facts pulled from describe ───────────────────────────────────────────────────────── *)

type lib = {
  name : string;           (* the PUBLIC name when it has one (fennec-mongo.bson) *)
  uid : string;
  local : bool;
  requires : string list;  (* dep uids *)
  source_dir : string;     (* e.g. _build/default/examples/site/web/store, or an install dir *)
  objs_name : string option;
      (* dune's INTERNAL library name — what its archive is called (bson.cma for fennec-mongo.bson) —
         read off its [.<name>.objs] include dir; None for an installed lib *)
}

let field name = function
  | List items ->
    List.find_map (function List (Atom k :: rest) when k = name -> Some rest | _ -> None) items
  | _ -> None

let atom1 = function Some [ Atom a ] -> a | _ -> ""

(* a (requires (a b c)) field, or a flat (requires a b c) — accept both shapes *)
let atoms = function
  | Some [ List l ] -> List.filter_map (function Atom a -> Some a | _ -> None) l
  | Some l -> List.filter_map (function Atom a -> Some a | _ -> None) l
  | None -> []

(* [.../.bson.objs/byte] → Some "bson": dune keeps a library's objects in [.<internal name>.objs] *)
let objs_name_of dir =
  let parent = Filename.basename (Filename.dirname dir) in
  let n = String.length parent in
  if n > 6 && parent.[0] = '.' && String.sub parent (n - 5) 5 = ".objs" then Some (String.sub parent 1 (n - 6)) else None

(* parse the whole describe doc into its [library] entries (executables/dirs ignored) *)
let libs_of_describe text =
  match parse_sexp text with
  | List items ->
    List.filter_map
      (function
        | List [ Atom "library"; body ] ->
          Some
            { name = atom1 (field "name" body);
              uid = atom1 (field "uid" body);
              local = atom1 (field "local" body) = "true";
              requires = atoms (field "requires" body);
              source_dir = atom1 (field "source_dir" body);
              objs_name = List.find_map objs_name_of (atoms (field "include_dirs" body)) }
        | _ -> None)
      items
  | _ -> []

(* ── classification ───────────────────────────────────────────────────────────────────────────── *)

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

(* the default build-context prefix (the [dev] profile / a synthetic describe in the unit tests). The
   real dev loop passes the per-profile prefix from {!Build_dir.describe_prefix} (absolute under an
   isolated [fastdev] build dir), so [derive] takes [?build_prefix]. *)
let default_build_prefix = "_build/default/"

(* ── the derivation ───────────────────────────────────────────────────────────────────────────── *)

type t = {
  cmas : string list;
      (* the archives the worker must load, dependency order (deps first): local ones workspace-
         relative (dune builds them), installed ones absolute *)
  cmo : string;  (* the test module's own object, workspace-relative *)
}
(** A derived warm-path chain: [cmas] (loaded first, in order) then [cmo]. *)

type error =
  | Unknown_lib of string  (* a declared test dep isn't in the describe graph *)
  | No_archive of string   (* an installed lib the worker lacks, whose bytecode archive is ambiguous *)
  | No_describe            (* describe yielded no libraries (build not ready / parse miss) *)

let error_to_string = function
  | Unknown_lib l -> Printf.sprintf "library %S is not in the dune graph" l
  | No_archive l -> Printf.sprintf "installed library %S has no single bytecode archive to load" l
  | No_describe -> "dune describe produced no libraries"

(* workspace-relative .cma for a local lib: strip the _build/default/ prefix off source_dir, append
   <name>.cma. (The worker resolves paths against the build root, so relative is enough + portable.) *)
let cma_of ~build_prefix (l : lib) =
  let dir =
    if starts_with ~prefix:build_prefix l.source_dir then
      String.sub l.source_dir (String.length build_prefix)
        (String.length l.source_dir - String.length build_prefix)
    else l.source_dir
  in
  Filename.concat dir (Option.value l.objs_name ~default:l.name ^ ".cma")

(* An installed library's bytecode archive, from its install dir: the single [.cma] there, or the one
   named after the library's last path segment when the dir holds several. A dir with none has no code
   to load (a meta/umbrella package) — nothing to do. *)
let installed_archive (l : lib) =
  match Sys.readdir l.source_dir with
  | exception Sys_error _ -> `Nothing
  | entries -> (
    let cmas = List.filter (fun f -> Filename.check_suffix f ".cma") (Array.to_list entries) in
    let leaf = match String.rindex_opt l.name '.' with Some i -> String.sub l.name (i + 1) (String.length l.name - i - 1) | None -> l.name in
    match cmas with
    | [] -> `Nothing
    | [ one ] -> `Archive (Filename.concat l.source_dir one)
    | several -> (
      match List.find_opt (fun f -> f = leaf ^ ".cma") several with
      | Some f -> `Archive (Filename.concat l.source_dir f)
      | None -> `Ambiguous))

(* the test module's own .cmo, from the workspace-relative exe target (e.g.
   examples/site/widget_test/widget_test.exe →
   examples/site/widget_test/.widget_test.eobjs/byte/dune__exe__Widget_test.cmo).
   The dune__exe__ prefix + Capitalized module is dune's executable-module mangling. *)
let cmo_of_target target =
  let dir = Filename.dirname target in
  let base = Filename.remove_extension (Filename.basename target) in
  let modname = String.capitalize_ascii base in
  Filename.concat
    (Filename.concat dir (Printf.sprintf ".%s.eobjs" base))
    (Filename.concat "byte" (Printf.sprintf "dune__exe__%s.cmo" modname))

(* The byte .cmo of an INLINE-test runner. dune generates the runner from the [(inline_tests (backend
   …))] backend's [generate_runner] (a one-liner [let () = exit (Fennec_hunt_unit.run …)]) into a fixed
   pseudo-exe named [t]: <dir>/.<lib>.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo. Loading the test
   lib's [.cma] (above it in the chain) REGISTERS its inline tests; loading THIS object runs them. The
   path is dune-internal but stable for a given dune; a miss simply yields a cold fallback. *)
let inline_runner_cmo ~runner_target =
  Filename.concat (Filename.dirname runner_target) ".t.eobjs/byte/dune__exe__Main.cmo"

(* [derive ~describe ~preloaded ~test_libs ~target]:
   - [describe]    : the [dune describe workspace] text
   - [preloaded]   : the library names the worker linked (-linkall); their closure is not reloaded
   - [test_libs]   : the test stanza's direct [(libraries …)] names
   - [target]      : the test exe's workspace-relative target (…/<name>.exe) *)
let derive ?(build_prefix = default_build_prefix) ~describe ~preloaded ~test_libs ~target () =
  let libs = libs_of_describe describe in
  if libs = [] then Error No_describe
  else begin
    let by_uid = Hashtbl.create 256 in
    let by_name = Hashtbl.create 256 in
    List.iter
      (fun l ->
        Hashtbl.replace by_uid l.uid l;
        Hashtbl.replace by_name l.name l)
      libs;
    (* what the worker already HAS: its preloaded libraries and everything they pull in (it links them
       -linkall). Computed from the app's own graph, so it is exactly the worker's image whenever the
       worker and the app share a framework version. *)
    let provided = Hashtbl.create 256 in
    let rec provide (l : lib) =
      if not (Hashtbl.mem provided l.uid) then begin
        Hashtbl.replace provided l.uid ();
        List.iter (fun u -> Option.iter provide (Hashtbl.find_opt by_uid u)) l.requires
      end
    in
    List.iter (fun n -> Option.iter provide (Hashtbl.find_opt by_name n)) preloaded;
    (* seeds: the test's direct lib deps, mapped to graph entries *)
    let seeds = List.map (fun n -> (n, Hashtbl.find_opt by_name n)) test_libs in
    match List.find_opt (fun (_, o) -> o = None) seeds with
    | Some (n, _) -> Error (Unknown_lib n)
    | None ->
      let seed_libs = List.map (fun (_, o) -> Option.get o) seeds in
      (* everything else in the test's closure is LOADED, in dependency order (post-order DFS: a lib after
         the libs it needs) — the app's own libraries from the build dir, any other project library the
         worker doesn't carry, and any installed (opam) library it doesn't carry, from its install dir.
         So any dependency the app adds stays on the warm path. *)
      let visiting = Hashtbl.create 256 in
      let done_ = Hashtbl.create 256 in
      let ordered = ref [] in  (* reverse post-order accumulator of archives to load *)
      let err = ref None in
      let rec visit (l : lib) =
        if !err = None && not (Hashtbl.mem done_ l.uid) && not (Hashtbl.mem visiting l.uid) then begin
          Hashtbl.replace visiting l.uid ();
          (* descend into deps first *)
          List.iter
            (fun dep_uid ->
              match Hashtbl.find_opt by_uid dep_uid with
              | Some dl -> visit dl
              | None -> () (* a dep with no describe entry (e.g. a pp-only/opam edge) — not loadable, skip *))
            l.requires;
          Hashtbl.remove visiting l.uid;
          Hashtbl.replace done_ l.uid ();
          if not (Hashtbl.mem provided l.uid) then
            if l.local then ordered := cma_of ~build_prefix l :: !ordered
            else
              match installed_archive l with
              | `Archive a -> ordered := a :: !ordered
              | `Nothing -> ()
              | `Ambiguous -> if !err = None then err := Some (No_archive l.name)
        end
      in
      List.iter visit seed_libs;
      (match !err with
       | Some e -> Error e
       | None ->
         Ok { cmas = List.rev !ordered; cmo = cmo_of_target target })
  end

(* the full ordered object list the worker loads: cmas (deps first) then the test cmo *)
let objects t = t.cmas @ [ t.cmo ]

(* [derive_inline …]: the chain for an INLINE-test runner of library [lib] (an [(inline_tests …)]
   stanza, no conventional [(test)] file). It is the same closure walk as {!derive} seeded by [lib]
   ITSELF — so [lib]'s own [.cma] (which carries the registrations) lands in the chain alongside its
   app-local deps — capped with the dune-generated runner [.cmo] ({!inline_runner_cmo}) instead of an
   authored test module's. [runner_target] is the workspace-relative inline-test-runner.exe path. *)
let derive_inline ?build_prefix ~describe ~preloaded ~lib ~runner_target () =
  match derive ?build_prefix ~describe ~preloaded ~test_libs:[ lib ] ~target:runner_target () with
  | Error _ as e -> e
  | Ok t -> Ok { t with cmo = inline_runner_cmo ~runner_target }

(* ═══════════════════════════════════════════════════════════════════════════ *)
(*  Tests — pure derivation over a synthetic describe fixture                 *)
(* ═══════════════════════════════════════════════════════════════════════════ *)

(* a miniature describe doc mirroring the example: 4 local app libs under examples/site (styles is a
   leaf, store is a leaf, components needs store, handlers needs components + a framework lib), two
   project-local framework libs (fennec.fur, fennec), and one external opam lib (fmt, pulled in by
   fennec.fur). uids are human-readable here. *)
let fixture =
  {|((root /x)
 (build_context _build/default)
 (library
  ((name site_styles) (uid u_styles) (local true) (requires ())
   (source_dir _build/default/examples/site/_client/styles)))
 (library
  ((name site_store) (uid u_store) (local true) (requires (u_fur))
   (source_dir _build/default/examples/site/web/store)))
 (library
  ((name site_components) (uid u_comp) (local true) (requires (u_store u_fur))
   (source_dir _build/default/examples/site/web/components)))
 (library
  ((name site_handlers) (uid u_hand) (local true) (requires (u_comp u_fennec))
   (source_dir _build/default/examples/site/web/handlers)))
 (library
  ((name fennec.fur) (uid u_fur) (local true) (requires (u_fmt))
   (source_dir _build/default/fennec/fur)))
 (library
  ((name fennec) (uid u_fennec) (local true) (requires (u_fur))
   (source_dir _build/default/fennec)))
 (library
  ((name fmt) (uid u_fmt) (local false) (requires ())
   (source_dir /opam/lib/fmt)))
 (executables ((names (other_exe)) (requires (u_fur)) (modules ()))))|}

let test_target = "examples/site/widget_test/widget_test.exe"
let preloaded = [ "fennec.fur"; "fennec" ]

let%test "chain: app libs in dep order, the worker's own libs skipped, test cmo last" =
  match
    derive ~describe:fixture ~preloaded
      ~test_libs:[ "fennec.fur"; "site_components"; "site_store"; "site_styles"; "site_handlers" ]
      ~target:test_target ()
  with
  | Error _ -> false
  | Ok t ->
    (* store before components before handlers; styles present; the test cmo last; no framework cma *)
    let cmas = t.cmas in
    let idx name = List.find_index (fun p -> Fennec_hunt_unit.str_contains p name) cmas in
    let i_store = idx "site_store" and i_comp = idx "site_components" and i_hand = idx "site_handlers" in
    let ordered =
      match (i_store, i_comp, i_hand) with
      | Some a, Some b, Some c -> a < b && b < c
      | _ -> false
    in
    ordered
    && idx "site_styles" <> None
    && not (List.exists (fun p -> Fennec_hunt_unit.str_contains p "fennec/fur") cmas)
    && t.cmo = "examples/site/widget_test/.widget_test.eobjs/byte/dune__exe__Widget_test.cmo"

let%test "chain: .cma path is <rel source_dir>/<name>.cma" =
  match derive ~describe:fixture ~preloaded ~test_libs:[ "site_store" ] ~target:test_target () with
  | Ok t -> t.cmas = [ "examples/site/web/store/site_store.cma" ]
  | Error _ -> false

let%test "a project library the worker does NOT carry is loaded, before its dependents (no refusal)" =
  (* drop "fennec" from the preload set — handlers needs it: it joins the chain from the build dir *)
  match derive ~describe:fixture ~preloaded:[ "fennec.fur" ] ~test_libs:[ "site_handlers" ] ~target:test_target () with
  | Error _ -> false
  | Ok t ->
    let idx p = List.find_index (( = ) p) t.cmas in
    (match (idx "fennec/fennec.cma", idx "examples/site/web/handlers/site_handlers.cma") with
     | Some a, Some b -> a < b
     | _ -> false)
    && not (List.mem "fennec/fur/fennec.fur.cma" t.cmas)

let%test "a public library's archive is named after dune's INTERNAL name (bson.cma, not the public one)" =
  let describe =
    {|((root /x) (build_context _build/default)
 (library ((name fennec-mongo.bson) (uid u_bson) (local true) (requires ())
   (source_dir _build/default/mongo/bson) (include_dirs (_build/default/mongo/bson/.bson.objs/byte))))
 (library ((name app_store) (uid u_app) (local true) (requires (u_bson))
   (source_dir _build/default/app/store) (include_dirs (_build/default/app/store/.app_store.objs/byte)))))|}
  in
  match derive ~describe ~preloaded:[] ~test_libs:[ "app_store" ] ~target:test_target () with
  | Ok t -> t.cmas = [ "mongo/bson/bson.cma"; "app/store/app_store.cma" ]
  | Error _ -> false

(* an install tree on disk: [installed_archive] only looks at file names *)
let with_install_tree (layout : (string * string list) list) (f : string -> bool) =
  let root = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-chain-%d-%d" (Unix.getpid ()) (Random.bits ())) in
  Unix.mkdir root 0o755;
  List.iter
    (fun (dir, files) ->
      let d = Filename.concat root dir in
      Unix.mkdir d 0o755;
      List.iter (fun file -> Out_channel.with_open_bin (Filename.concat d file) (fun _ -> ())) files)
    layout;
  (* removed in-process: spawning a shell for [rm -rf] was most of these tests' time *)
  let rec remove p =
    if Sys.is_directory p then (Array.iter (fun e -> remove (Filename.concat p e)) (Sys.readdir p); Sys.rmdir p) else Sys.remove p
  in
  Fun.protect ~finally:(fun () -> remove root) (fun () -> f root)

let%test "an installed lib the worker lacks is loaded from its install dir; one it carries is skipped" =
  with_install_tree [ ("fmt", [ "fmt.cma" ]); ("ext", [ "other.cma"; "sub.cma" ]) ] (fun root ->
      let describe =
        Printf.sprintf
          {|((root /x) (build_context _build/default)
 (library ((name fennec.fur) (uid u_fur) (local true) (requires (u_fmt)) (source_dir _build/default/fennec/fur)))
 (library ((name fmt) (uid u_fmt) (local false) (requires ()) (source_dir %s/fmt)))
 (library ((name ext.sub) (uid u_ext) (local false) (requires (u_fmt)) (source_dir %s/ext)))
 (library ((name site_store) (uid u_store) (local true) (requires (u_ext u_fur))
   (source_dir _build/default/examples/site/web/store))))|}
          root root
      in
      (* fmt rides in with the preloaded fennec.fur; ext.sub is new — and its dir holds two archives,
         so the one named after the library's last segment is chosen *)
      match derive ~describe ~preloaded:[ "fennec.fur" ] ~test_libs:[ "site_store" ] ~target:test_target () with
      | Ok t -> t.cmas = [ Filename.concat root "ext/sub.cma"; "examples/site/web/store/site_store.cma" ]
      | Error _ -> false)

let%test "an installed lib whose dir holds several archives, none named after it, is reported" =
  with_install_tree [ ("amb", [ "a.cma"; "b.cma" ]) ] (fun root ->
      let describe =
        Printf.sprintf
          {|((root /x) (build_context _build/default)
 (library ((name amb) (uid u_amb) (local false) (requires ()) (source_dir %s/amb)))
 (library ((name app) (uid u_app) (local true) (requires (u_amb)) (source_dir _build/default/app))))|}
          root
      in
      match derive ~describe ~preloaded:[] ~test_libs:[ "app" ] ~target:test_target () with
      | Error (No_archive "amb") -> true
      | _ -> false)

let%test "an installed lib with no archive at all (a meta package) has nothing to load" =
  (* fixture's fmt points at a dir that does not exist: nothing loadable, not an error *)
  match derive ~describe:fixture ~preloaded:[] ~test_libs:[ "site_store" ] ~target:test_target () with
  | Ok t -> not (List.exists (fun p -> Fennec_hunt_unit.str_contains p "fmt") t.cmas)
  | Error _ -> false

let%test "fallback: an undeclared test lib is reported" =
  match derive ~describe:fixture ~preloaded ~test_libs:[ "nope_lib" ] ~target:test_target () with
  | Error (Unknown_lib "nope_lib") -> true
  | _ -> false

let%test "fallback: empty describe yields No_describe" =
  match derive ~describe:"()" ~preloaded ~test_libs:[ "site_store" ] ~target:test_target () with
  | Error No_describe -> true
  | _ -> false

let%test "objects appends the cmo after the cmas" =
  match derive ~describe:fixture ~preloaded ~test_libs:[ "site_store" ] ~target:test_target () with
  | Ok t -> objects t = [ "examples/site/web/store/site_store.cma"; t.cmo ]
  | Error _ -> false

let%test "cmo_of_target mangles dune__exe__ + capitalizes" =
  cmo_of_target "a/b/foo_test.exe" = "a/b/.foo_test.eobjs/byte/dune__exe__Foo_test.cmo"

let%test "a test of the worker's own libs only yields an empty cma list + just the cmo" =
  match derive ~describe:fixture ~preloaded ~test_libs:[ "fennec.fur" ] ~target:test_target () with
  | Ok t -> t.cmas = [] && objects t = [ t.cmo ]
  | Error _ -> false

let%test "inline_runner_cmo points at dune's generated .t.eobjs/byte/dune__exe__Main.cmo" =
  inline_runner_cmo ~runner_target:"a/b/.mylib.inline-tests/inline-test-runner.exe"
  = "a/b/.mylib.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo"

let%test "derive_inline: the lib's OWN .cma is in the chain (after its deps), capped by the runner .cmo" =
  let runner = "examples/site/web/components/.site_components.inline-tests/inline-test-runner.exe" in
  match derive_inline ~describe:fixture ~preloaded ~lib:"site_components" ~runner_target:runner () with
  | Error _ -> false
  | Ok t ->
    let idx name = List.find_index (fun p -> Fennec_hunt_unit.str_contains p name) t.cmas in
    (match (idx "site_store", idx "site_components") with Some a, Some b -> a < b | _ -> false)
    && t.cmo = "examples/site/web/components/.site_components.inline-tests/.t.eobjs/byte/dune__exe__Main.cmo"
    && (match List.rev (objects t) with last :: _ -> last = t.cmo | [] -> false)

let%test "derive_inline: an unknown lib is reported (⇒ cold fallback)" =
  match derive_inline ~describe:fixture ~preloaded ~lib:"nope_lib"
          ~runner_target:"x/.nope_lib.inline-tests/inline-test-runner.exe" () with
  | Error (Unknown_lib "nope_lib") -> true
  | _ -> false
