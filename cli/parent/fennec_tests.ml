(* The last file that a run of tests loads: it runs those that hunt was told of by the ones before it. [fennec] carries this text, and compiles it with
   the project's compiler against the project's hunt. *)

let () =
  let lines name = List.filter (( <> ) "") (String.split_on_char '\n' (Option.value (Sys.getenv_opt name) ~default:"")) in
  (* this process is somebody else's program, and what stands in its arguments is not for hunt *)
  Hunt_unit.Cli.instead := Some [];
  let options = { Hunt_unit.Cli.default with only_files = lines "FENNEC_TESTS_IN" } in
  let run failed line =
    let space = String.index line ' ' in
    Sys.chdir (String.sub line (space + 1) (String.length line - space - 1));
    let code = Hunt_unit.run ~library:(String.sub line 0 space) ~options () in
    (* a file that names hunt need not have a test *)
    failed || not (code = 0 || code = 3)
  in
  exit (if List.fold_left run false (lines "FENNEC_TESTS_OF") then 1 else 0)
