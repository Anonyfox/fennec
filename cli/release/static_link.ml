(* See static_link.mli. A release binary must run on a box that has only the OS: every non-system
   shared library it links is a deploy-time "dyld: Library not loaded" waiting to happen. The one such
   dependency of the fennec stack is GMP (zarith, under x509 / TLS / accounts), which links the build
   machine's shared libgmp (/opt/homebrew/opt/gmp/lib/libgmp.10.dylib on a Mac).

   The fix, owned here so no app carries a per-project hack: copy the static archive (libgmp.a) into a
   private dir under the release build root and hand dune a workspace file whose `env` adds
   `-ccopt -L<dir>` to the release link. That dir holds ONLY the archive, so the linker resolves -lgmp
   to it first. It is a workspace `env` stanza — dune hashes link_flags — so the change relinks
   correctly (an OCAMLPARAM is invisible to dune and silently changes nothing). *)

type outcome =
  | Workspace of string  (** pass [--workspace <file>] to the release build *)
  | Skipped of string  (** why static linking stood down (the binary links what dune decides) *)

(* the non-system archives to vendor: (pkg-config name, archive) *)
let archives = [ ("gmp", "libgmp.a") ]

(* where an archive may live: pkg-config's libdir first, then the usual prefixes *)
let candidate_dirs pkg =
  let pkg_config =
    match Unix.open_process_in (Printf.sprintf "pkg-config --variable=libdir %s 2>/dev/null" pkg) with
    | ic ->
      let line = try Some (String.trim (input_line ic)) with End_of_file -> None in
      ignore (Unix.close_process_in ic);
      Option.to_list (Option.bind line (fun l -> if l = "" then None else Some l))
    | exception _ -> []
  in
  pkg_config
  @ [ Printf.sprintf "/opt/homebrew/opt/%s/lib" pkg; Printf.sprintf "/usr/local/opt/%s/lib" pkg; "/opt/homebrew/lib";
      "/usr/local/lib"; "/usr/lib/x86_64-linux-gnu"; "/usr/lib/aarch64-linux-gnu"; "/usr/lib64"; "/usr/lib" ]

let find_archive (pkg, archive) =
  List.find_map
    (fun d -> let f = Filename.concat d archive in if Sys.file_exists f then Some f else None)
    (candidate_dirs pkg)

(* the workspace file's text — pure, so the exact stanza is tested. Two read the folder's name: dune, and
   the shell that the compiler links with *)
let workspace_text ~lib_dir =
  Printf.sprintf "(lang dune 3.0)\n(env (release (link_flags (:standard -ccopt %S))))\n" ("-L" ^ Filename.quote lib_dir)

let copy src dst =
  let data = In_channel.with_open_bin src In_channel.input_all in
  Out_channel.with_open_bin dst (fun oc -> Out_channel.output_string oc data)

let prepare ~root =
  if Sys.file_exists (Filename.concat root "dune-workspace") then
    Skipped "the project has its own dune-workspace (add `-ccopt -L<dir of libgmp.a>` to its release env)"
  else
    let found = List.filter_map (fun a -> Option.map (fun f -> (snd a, f)) (find_archive a)) archives in
    if found = [] then Skipped "no static libgmp.a found (macOS: brew install gmp; Debian: apt install libgmp-dev)"
    else begin
      let dir = Filename.concat (Fennec_dev.Build_dir.release_build_dir ~root) ".fennec-static" in
      Util.mkdir_p dir;
      List.iter (fun (archive, src) -> copy src (Filename.concat dir archive)) found;
      let ws = Filename.concat dir "dune-workspace" in
      Out_channel.with_open_bin ws (fun oc -> Out_channel.output_string oc (workspace_text ~lib_dir:dir));
      Workspace ws
    end

let%test "the workspace adds the static dir to the RELEASE link only" =
  workspace_text ~lib_dir:"/my foxes/_build/release.noindex/.fennec-static"
  = {|(lang dune 3.0)
(env (release (link_flags (:standard -ccopt "-L'/my foxes/_build/release.noindex/.fennec-static'"))))
|}
