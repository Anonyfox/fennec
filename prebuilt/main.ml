(* The `fennec` that opam installs with a release. It is there at once, and the program itself, which takes Go, Rust and minutes to compile, is fetched when it is
   needed for the first time. From then on this is one look at a file and an exec: it is started with every edit, several times.

   The program finds in its argv.(0) by which path it was called. That one stays when the next version comes, and so the hooks of the agents name it. *)

open Fennec_prebuilt

let own_path = if Filename.is_relative Sys.executable_name then Filename.concat (Sys.getcwd ()) Sys.executable_name else Sys.executable_name

let fail why =
  prerr_endline ("fennec: " ^ why);
  exit 1

let from_source = "Fennec can be compiled here instead, with Go and Rust: opam pin add fennec git+https://github.com/Anonyfox/fennec.git#v" ^ Releases.version

let () =
  let checksum =
    match List.assoc_opt System.name Releases.programs with
    | Some checksum -> checksum
    | None -> fail (Printf.sprintf "version %s has no program for %s. %s" Releases.version System.name from_source)
  in
  let home = match Fetch.home ~getenv:Sys.getenv_opt with Some home -> home | None -> fail "neither HOME nor XDG_CACHE_HOME says where the program can be kept" in
  let place = Fetch.place ~home ~version:Releases.version ~checksum in
  let start () = Unix.execv place (Array.append [| own_path |] (Array.sub Sys.argv 1 (Array.length Sys.argv - 1))) in
  try start ()
  with Unix.Unix_error (Unix.ENOENT, _, _) -> (
    let from = Printf.sprintf "%s/fennec-%s.gz" Releases.address System.name in
    Printf.eprintf "fennec: the program of version %s is fetched, once\n%!" Releases.version;
    match Fetch.get ~from ~checksum place with
    | Ok () -> start ()
    | Error why -> fail (Printf.sprintf "%s. Without a network, unpack %s into %s, and make it executable" why from place))
