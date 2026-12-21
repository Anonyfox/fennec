(* See build.mli. The one-shot release build.

   We shell out (rather than fork dune via the API) so dune's coloured progress + error frames stream
   straight to the user's terminal, and so a `cd <root>` makes the workspace-relative target resolve no
   matter the cwd — the same shape `fennec console` uses to build its target. DUNE_BUILD_DIR is set
   explicitly to the release root (`_build/release.noindex`, overriding any inherited fastdev one) so
   `--profile release` never flips the dev build dir, and lands where {!Target} looks. [workspace] is
   {!Static_link}'s dune workspace (the static-GMP link flags). *)

let run ?workspace ~root ~target () : (unit, string) result =
  Fennec_dev.Build_dir.prepare_release ~root;
  let cmd =
    Printf.sprintf "cd %s && DUNE_BUILD_DIR=%s dune build%s --profile %s %s" (Filename.quote root)
      (Filename.quote (Fennec_dev.Build_dir.release_build_dir ~root))
      (match workspace with Some w -> " --workspace " ^ Filename.quote w | None -> "")
      Fennec_dev.Build_dir.release_profile (Filename.quote target)
  in
  if Sys.command cmd = 0 then Ok ()
  else Error (Printf.sprintf "`dune build --profile %s %s` failed (see the output above)" Fennec_dev.Build_dir.release_profile target)
