(* An installed Fennec, for projects of their own: what this workspace installs, and what an opam switch does for the libraries in it. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System

let ( / ) = Filename.concat

type t = { fennec : string; env : (string * string) list }

let here sb =
  ignore (S.succeed sb ~cwd:(E2e.root ()) ~timeout:600. [ "dune"; "build"; "@install" ]);
  let installed = E2e.root () / "_build/install/default" in
  let env = [ ("OCAMLPATH", installed / "lib"); ("CAML_LD_LIBRARY_PATH", installed / "lib/stublibs"); ("PATH", (installed / "bin") ^ ":" ^ Sys.getenv "PATH") ] in
  { fennec = installed / "bin/fennec"; env }
