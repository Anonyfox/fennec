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

(* What the project's own workspace says stays, and an [env] is added, if it has none. Two read the folder's name: dune, and the shell that
   the compiler links with *)
let workspace_text ?(own = "(lang dune 3.0)\n") ~lib_dir () =
  let code = String.concat "\n" (List.map (fun line -> List.hd (String.split_on_char ';' line)) (String.split_on_char '\n' own)) in
  let has_env = List.exists (fun part -> String.starts_with ~prefix:"env" (String.trim part)) (String.split_on_char '(' code) in
  if has_env then None else Some (Printf.sprintf "%s(env (release (link_flags (:standard -ccopt %S))))\n" own ("-L" ^ Filename.quote lib_dir))

let%test "the workspace adds the static dir to the RELEASE link only" =
  workspace_text ~lib_dir:"/my foxes/_build/release.noindex/.fennec-static" ()
  = Some {|(lang dune 3.0)
(env (release (link_flags (:standard -ccopt "-L'/my foxes/_build/release.noindex/.fennec-static'"))))
|}

let%test "and keeps the contexts of the project" =
  let own = "(lang dune 3.17)\n; no (env) here\n(context (default (name browser)))\n" in
  (match workspace_text ~own ~lib_dir:"/x" () with Some text -> String.starts_with ~prefix:own text | None -> false)
  && workspace_text ~own:"(lang dune 3.17)\n(env\n (_ (flags :standard)))\n" ~lib_dir:"/x" () = None

let copy src dst =
  let data = In_channel.with_open_bin src In_channel.input_all in
  Out_channel.with_open_bin dst (fun oc -> Out_channel.output_string oc data)

let prepare ~root =
  let own = match In_channel.with_open_bin (Filename.concat root "dune-workspace") In_channel.input_all with text -> Some text | exception Sys_error _ -> None in
  let dir = Filename.concat (Fennec_dev.Build_dir.release_build_dir ~root) ".fennec-static" in
  match (workspace_text ?own ~lib_dir:dir (), List.filter_map (fun a -> Option.map (fun f -> (snd a, f)) (find_archive a)) archives) with
  | None, _ -> Skipped "the dune-workspace of the project has an (env …) of its own (add `-ccopt -L<dir of libgmp.a>` to the link_flags of its release)"
  | _, [] -> Skipped "no static libgmp.a found (macOS: brew install gmp; Debian: apt install libgmp-dev)"
  | Some text, found ->
    Util.mkdir_p dir;
    List.iter (fun (archive, src) -> copy src (Filename.concat dir archive)) found;
    let workspace = Filename.concat dir "dune-workspace" in
    Out_channel.with_open_bin workspace (fun file -> output_string file text);
    Workspace workspace
