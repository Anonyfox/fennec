(* See build.mli. The one-shot release build.

   We shell out (rather than fork dune via the API) so dune's coloured progress + error frames stream
   straight to the user's terminal, and so a `cd <root>` makes the workspace-relative target resolve no
   matter the cwd — the same shape `fennec console` uses to build its target. DUNE_BUILD_DIR is set
   explicitly to the release root (`_build/release.noindex`, overriding any inherited fastdev one) so
   `--profile release` never flips the dev build dir, and lands where {!Target} looks. [workspace] is
   {!Static_link}'s dune workspace (the static-GMP link flags). *)

let run ?workspace ~root ~target () : (unit, string) result =
  Fennec_dev.Build_dir.prepare_release ~root;
  let build_dir = Fennec_dev.Build_dir.release_build_dir ~root in
  let flags = (match workspace with Some w -> [ "--workspace"; w ] | None -> []) @ [ "--profile"; Fennec_dev.Build_dir.release_profile ] in
  (* what ships is what the sources say *)
  (match Fennec_dev.Stale_copies.heal ~env:[ ("DUNE_BUILD_DIR", build_dir) ] ~flags ~root ~context:(Fennec_dev.Build_dir.release_context_dir ~root) [ "." ] with
   | [] -> ()
   | healed -> Printf.printf "fennec release: %s\n%!" (Fennec_dev.Stale_copies.notice healed));
  let build target =
    let cmd =
      Printf.sprintf "cd %s && DUNE_BUILD_DIR=%s dune build %s" (Filename.quote root) (Filename.quote build_dir)
        (String.concat " " (List.map Filename.quote (flags @ [ target ])))
    in
    if Sys.command cmd = 0 then Ok ()
    else Error (Printf.sprintf "`dune build --profile %s %s` failed (see the output above)" Fennec_dev.Build_dir.release_profile target)
  in
  (* The pages first: the program has them in it, and in a build folder of its own dune takes them for files of somebody else. *)
  let folder = Filename.dirname target in
  let pages_first = if Sys.file_exists (Filename.concat root (Filename.concat folder ".fennec/app.dune")) then build ("@" ^ Filename.concat folder "pages") else Ok () in
  Result.bind pages_first (fun () -> build target)
