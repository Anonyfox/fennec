(* See again.mli. *)

(* before anybody changes them *)
let environment = Unix.environment ()
let folder = Sys.getcwd ()

let start () =
  flush_all ();
  Unix.chdir folder;
  (* The path by which it was called, for the program behind it can be one of a version (see Harness.called_as). *)
  try Unix.execvpe Sys.argv.(0) Sys.argv environment
  with Unix.Unix_error (why, _, _) ->
    Printf.eprintf "fennec: %s cannot be started again: %s\n%!" Sys.argv.(0) (Unix.error_message why);
    Unix._exit 1
