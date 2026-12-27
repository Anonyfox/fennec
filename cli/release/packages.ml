(* See packages.mli. *)

let opam_files folder = match Sys.readdir folder with names -> List.filter (String.ends_with ~suffix:".opam") (Array.to_list names) | exception Sys_error _ -> []

let write ~root ~into =
  Util.mkdir_p into;
  List.iter (fun old -> Sys.remove (Filename.concat into old)) (opam_files into);
  let put name text = Out_channel.with_open_bin (Filename.concat into name) (fun file -> output_string file text) in
  match opam_files root with
  | _ :: _ as files -> List.iter (fun name -> put name (Util.read_file (Filename.concat root name))) files; Ok ()
  | [] -> (
    match Util.read_file (Filename.concat root "dune-project") with
    | exception Sys_error why -> Error why
    | project ->
      put "dune-project" (project ^ "\n(generate_opam_files true)\n");
      let ended = Fennec_dev.Command.run ~env:[ ("DUNE_BUILD_DIR", "_build") ] [ "dune"; "build"; "--root"; into ] in
      if opam_files into <> [] then Ok ()
      else Error ("the dune-project names no package, so nobody can tell what the app needs. It wants (package (name …) (depends …)).\n" ^ ended.err))

let%test "what dune-project alone says is written for opam, and what is there already is taken [budget 5s: runs dune]" =
  let written files = Hunt_unit.with_files files (fun root -> let into = Filename.concat root "x/y" in Result.map (fun () -> List.map (fun name -> (name, Util.read_file (Filename.concat into name))) (opam_files into)) (write ~root ~into)) in
  (match written [ ("dune-project", "(lang dune 3.17)\n(package (name den) (allow_empty) (depends fennec))\n") ] with Ok [ ("den.opam", text) ] -> Hunt_unit.contains text {|"fennec"|} | _ -> false)
  && written [ ("dune-project", ""); ("a.opam", "mine") ] = Ok [ ("a.opam", "mine") ]
  && Result.is_error (written [ ("dune-project", "(lang dune 3.17)\n") ])
