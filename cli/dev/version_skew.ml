(* CLI ↔ library version skew. The `fennec` on PATH and the fennec libraries an app links are installed
   separately (an opam reinstall of one, a stale binary elsewhere on PATH), and a mismatch fails far from
   its cause: cosmolytic's rewrite was scaffolded by a stale CLI whose generated code the newer libraries
   rejected. So `fennec dev` / `fennec new` compare the CLI's build identity ({!Fennec_build_version})
   with the installed `fennec` library's (its dune-package [(version …)], stamped by dune at install) and
   say so — one line, never fatal.

   Stands down when it can't know: inside a fennec SOURCE workspace (the app builds the libraries from
   source, so they ARE the CLI's), an unknown CLI identity (a tarball build), or no installed library —
   and `fennec dev --exe` runs a project that does not use fennec just as well, which has no question to ask. *)

let cli = Fennec_build_version.describe

(* compare identities modulo dune's "-dirty" install suffix and a leading "v" *)
let normalize v =
  let v = String.trim v in
  let v = if String.ends_with ~suffix:"-dirty" v then String.sub v 0 (String.length v - 6) else v in
  if String.length v > 1 && v.[0] = 'v' then String.sub v 1 (String.length v - 1) else v

(* Git writes as many letters of a commit as it needs in the clone where it is asked, so one commit can have more here than there *)
let is_same a b =
  let a = normalize a and b = normalize b in
  let short, long = if String.length a <= String.length b then (a, b) else (b, a) in
  let is_commit v = match String.rindex_opt v '-' with Some at -> at + 1 < String.length v && v.[at + 1] = 'g' && String.length v - at > 8 | None -> false in
  short = long || (is_commit short && String.starts_with ~prefix:short long)

(* the [(version X)] of a dune-package file's text *)
let version_of_dune_package text =
  String.split_on_char '\n' text
  |> List.find_map (fun l ->
         let l = String.trim l in
         let p = "(version " in
         if String.starts_with ~prefix:p l && String.ends_with ~suffix:")" l then
           Some (String.sub l (String.length p) (String.length l - String.length p - 1))
         else None)

let%test "version_of_dune_package reads the (version …) stanza" =
  version_of_dune_package "(lang dune 3.23)\n(name fennec)\n(version v0.0.1-839-g422d121-dirty)\n(sections"
  = Some "v0.0.1-839-g422d121-dirty"
  && version_of_dune_package "(lang dune 3.23)\n(name fennec)" = None

let read file = try Some (In_channel.with_open_bin file In_channel.input_all) with Sys_error _ -> None

(* the version of the fennec library that dune takes: the first in OCAMLPATH, else that of the opam switch (no subprocess —
   OPAM_SWITCH_PREFIX is in every opam env) *)
let installed_version ?(env = Sys.getenv_opt) ?(read = read) () =
  let places =
    (match env "OCAMLPATH" with Some p -> String.split_on_char ':' p | None -> [])
    @ (match env "OPAM_SWITCH_PREFIX" with Some p -> [ Filename.concat p "lib" ] | None -> [])
  in
  let dune_package lib = read (Filename.concat (Filename.concat lib "fennec") "dune-package") in
  Option.bind (List.find_map dune_package places) version_of_dune_package

let%test "the library that dune takes is asked: the first in OCAMLPATH, also one without a version, then the switch's" =
  let read = function
    | "switch/lib/fennec/dune-package" -> Some "(name fennec)\n(version v1)"
    | "near/fennec/dune-package" -> Some "(name fennec)\n(version v2)"
    | "nearest/fennec/dune-package" -> Some "(name fennec)"
    | _ -> None
  in
  let version path = installed_version ~read ~env:(function "OPAM_SWITCH_PREFIX" -> Some "switch" | "OCAMLPATH" -> path | _ -> None) () in
  List.map version [ None; Some "empty:near"; Some "nearest:near" ] = [ Some "v1"; Some "v2"; None ]

(* is [dir] (or an ancestor) the fennec source workspace — where the libraries build from source? *)
let rec in_fennec_source dir =
  Sys.file_exists (Filename.concat dir "fennec.opam")
  || (let up = Filename.dirname dir in up <> dir && in_fennec_source up)

let message ~cli ~lib =
  Printf.sprintf
    "fennec %s (this CLI) but the installed fennec libraries are %s — generated code may not match \
     them. Reinstall both from one source (opam reinstall fennec), or run the CLI built \
     with the libraries."
    cli lib

(* pure core: the warning to print, if any *)
let skew ~cli ~lib ~in_source =
  match lib with
  | _ when in_source || cli = "unknown" -> None
  | None -> None
  | Some lib when is_same lib cli -> None
  | Some lib -> Some (message ~cli ~lib)

let%test "skew: equal identities (modulo -dirty and a leading v) are no skew" =
  skew ~cli:"v0.1.0-3-gabc" ~lib:(Some "v0.1.0-3-gabc-dirty") ~in_source:false = None
  && skew ~cli:"0.2.0" ~lib:(Some "v0.2.0") ~in_source:false = None

let%test "skew: one commit that git has written shorter elsewhere is none, a longer number is" =
  let skew cli lib = skew ~cli ~lib:(Some lib) ~in_source:false in
  skew "v0.0.1-1389-g5cb56aa6" "v0.0.1-1389-g5cb56aa" = None && skew "v0.0.1-1389-g5cb56aa" "v0.0.1-1389-g5cb56aa6-dirty" = None && skew "v0.1.1" "v0.1.10" <> None && skew "v0.1.0" "v0.1.0-3-g5cb56aa" <> None

let%test "skew: a different library version warns, naming both" =
  match skew ~cli:"v0.1.0-9-gdef" ~lib:(Some "v0.1.0-3-gabc") ~in_source:false with
  | Some m -> Hunt_unit.contains m "v0.1.0-9-gdef" && Hunt_unit.contains m "v0.1.0-3-gabc"
  | None -> false

let%test "skew: stands down in a source workspace, for an unknown CLI, or with no library" =
  skew ~cli:"a" ~lib:(Some "b") ~in_source:true = None
  && skew ~cli:"unknown" ~lib:(Some "b") ~in_source:false = None
  && skew ~cli:"a" ~lib:None ~in_source:false = None

(* a project uses fennec when its [dune-project] (the .mlx dialect) or a [dune] file (a library) names it *)
let concerns ?(read = read) ~root ~dirs () =
  let names file = match read file with Some text -> Diagnostics.find_sub text "fennec" <> None | None -> false in
  names (Filename.concat root "dune-project") || List.exists (fun dir -> names (Filename.concat (Filename.concat root dir) "dune")) ("." :: dirs)

let%test "a project that names fennec nowhere has no question to ask" =
  let concerned files = concerns ~read:(fun file -> List.assoc_opt file files) ~root:"/app" ~dirs:[ "web" ] () in
  let project = ("/app/dune-project", "(lang dune 3.17)") and server = ("/app/./dune", "(executable (name server))") in
  (not (concerned [ project; server ]))
  && concerned [ project; server; ("/app/web/dune", "(library (name pages) (libraries fennec.fur))") ]
  && concerned [ ("/app/dune-project", "(dialect (name mlx) (implementation (preprocess (run fennec my-pp))))") ]

let check ~root () = skew ~cli ~lib:(installed_version ()) ~in_source:(in_fennec_source root)
