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

(* the [(version X)] of a dune-package file's text *)
let version_of_dune_package text =
  String.split_on_char '\n' text
  |> List.find_map (fun l ->
         let l = String.trim l in
         let p = "(version " in
         if String.starts_with ~prefix:p l && String.ends_with ~suffix:")" l then
           Some (String.sub l (String.length p) (String.length l - String.length p - 1))
         else None)

(* the installed fennec library's dune-package: the opam switch first (no subprocess — OPAM_SWITCH_PREFIX
   is in every opam env), then OCAMLPATH entries *)
let installed_version () =
  let candidates =
    (match Sys.getenv_opt "OPAM_SWITCH_PREFIX" with Some p -> [ Filename.concat p "lib" ] | None -> [])
    @ (match Sys.getenv_opt "OCAMLPATH" with Some p -> String.split_on_char ':' p | None -> [])
  in
  List.find_map
    (fun lib ->
      let f = Filename.concat (Filename.concat lib "fennec") "dune-package" in
      match In_channel.with_open_bin f In_channel.input_all with
      | text -> version_of_dune_package text
      | exception Sys_error _ -> None)
    candidates

(* is [dir] (or an ancestor) the fennec source workspace — where the libraries build from source? *)
let rec in_fennec_source dir =
  Sys.file_exists (Filename.concat dir "fennec.opam")
  || (let up = Filename.dirname dir in up <> dir && in_fennec_source up)

let message ~cli ~lib =
  Printf.sprintf
    "fennec %s (this CLI) but the installed fennec libraries are %s — generated code may not match \
     them. Reinstall both from one source (opam install fennec fennec-cli), or run the CLI built \
     with the libraries."
    cli lib

(* pure core: the warning to print, if any *)
let skew ~cli ~lib ~in_source =
  match lib with
  | _ when in_source || cli = "unknown" -> None
  | None -> None
  | Some lib when normalize lib = normalize cli -> None
  | Some lib -> Some (message ~cli ~lib)

(* a project uses fennec when its [dune-project] (the .mlx dialect) or a [dune] file (a library) names it *)
let concerns ~root ~dirs =
  let names file = match In_channel.with_open_bin file In_channel.input_all with text -> Dune_watch.find_sub text "fennec" <> None | exception Sys_error _ -> false in
  names (Filename.concat root "dune-project") || List.exists (fun dir -> names (Filename.concat (Filename.concat root dir) "dune")) ("." :: dirs)

let check ~root () = skew ~cli ~lib:(installed_version ()) ~in_source:(in_fennec_source root)

let%test "a project that names fennec nowhere has no question to ask" =
  let root = Filename.temp_dir "fennec-skew" "" in
  let write name text = Out_channel.with_open_bin (Filename.concat root name) (fun oc -> output_string oc text) in
  write "dune-project" "(lang dune 3.17)";
  write "dune" "(executable (name server))";
  let without = concerns ~root ~dirs:[] in
  write "dune" "(executable (name server) (libraries fennec))";
  let with_it = concerns ~root ~dirs:[] in
  List.iter (fun name -> Sys.remove (Filename.concat root name)) [ "dune-project"; "dune" ];
  Unix.rmdir root;
  with_it && not without

let%test "skew: equal identities (modulo -dirty and a leading v) are no skew" =
  skew ~cli:"v0.1.0-3-gabc" ~lib:(Some "v0.1.0-3-gabc-dirty") ~in_source:false = None
  && skew ~cli:"0.2.0" ~lib:(Some "v0.2.0") ~in_source:false = None

let%test "skew: a different library version warns, naming both" =
  match skew ~cli:"v0.1.0-9-gdef" ~lib:(Some "v0.1.0-3-gabc") ~in_source:false with
  | Some m -> Hunt_unit.contains m "v0.1.0-9-gdef" && Hunt_unit.contains m "v0.1.0-3-gabc"
  | None -> false

let%test "skew: stands down in a source workspace, for an unknown CLI, or with no library" =
  skew ~cli:"a" ~lib:(Some "b") ~in_source:true = None
  && skew ~cli:"unknown" ~lib:(Some "b") ~in_source:false = None
  && skew ~cli:"a" ~lib:None ~in_source:false = None

let%test "version_of_dune_package reads the (version …) stanza" =
  version_of_dune_package "(lang dune 3.23)\n(name fennec)\n(version v0.0.1-839-g422d121-dirty)\n(sections"
  = Some "v0.0.1-839-g422d121-dirty"
  && version_of_dune_package "(lang dune 3.23)\n(name fennec)" = None
