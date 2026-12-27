(* See static_link.mli.

   On Linux everything is linked in, the C library too, so the file runs wherever there is a kernel, in an empty image as well. macOS allows that for nothing of its own,
   and there only gmp (zarith's, under x509) would come from somebody else, and zstd in a program that has OCaml's compiler libraries: their archives are copied into a folder
   that holds nothing else, so that the linker takes them for -lgmp and -lzstd.

   Both are said in a workspace, because dune looks at link_flags to know what has to be linked again; an OCAMLPARAM it does not see. *)

type outcome =
  | Workspace of string  (** pass [--workspace <file>] to the release build *)
  | Skipped of string  (** why static linking stood down (the binary links what dune decides) *)

let said_by command =
  match Fennec_dev.Command.run command with
  | ended when Fennec_dev.Command.succeeded ended -> List.filter (( <> ) "") (String.split_on_char ' ' (String.map (fun c -> if c = '\n' then ' ' else c) ended.out))
  | _ -> []

(* pkg-config knows the folder, unless it is a usual one *)
let find_archive library =
  let usual =
    [ "/opt/homebrew/opt/" ^ library ^ "/lib"; "/usr/local/opt/" ^ library ^ "/lib"; "/opt/homebrew/lib"; "/usr/local/lib"; "/usr/lib/x86_64-linux-gnu"; "/usr/lib/aarch64-linux-gnu"; "/usr/lib64"; "/usr/lib" ]
  in
  List.find_opt Sys.file_exists (List.map (fun folder -> Printf.sprintf "%s/lib%s.a" folder library) (said_by [ "pkg-config"; "--variable=libdir"; library ] @ usual))

(* What OpenSSL's archive needs in its turn, which nobody says to a linker that finds the shared one. These two are in the C library. *)
let needed_by_openssl flags =
  let library flag = if String.starts_with ~prefix:"-l" flag then Some (String.sub flag 2 (String.length flag - 2)) else None in
  List.filter (fun name -> not (List.mem name [ "crypto"; "dl"; "pthread" ])) (List.sort_uniq compare (List.filter_map library flags))

let%test "OpenSSL of Debian 13, and one that needs nothing" =
  needed_by_openssl [ "-lcrypto"; "-lz"; "-lzstd"; "-ldl"; "-pthread" ] = [ "z"; "zstd" ] && needed_by_openssl [ "-lcrypto"; "-ldl" ] = []

let to_the_archives folder = "-L" ^ Filename.quote folder

(* What the project's own workspace says stays, and an [env] is added, if it has none. Two read a folder's name: dune, and the shell that
   the compiler links with *)
let workspace_text ?(own = "(lang dune 3.0)\n") option =
  let code = String.concat "\n" (List.map (fun line -> List.hd (String.split_on_char ';' line)) (String.split_on_char '\n' own)) in
  let has_env = List.exists (fun part -> String.starts_with ~prefix:"env" (String.trim part)) (String.split_on_char '(' code) in
  if has_env then None else Some (Printf.sprintf "%s(env (release (link_flags (:standard -ccopt %S))))\n" own option)

let%test "the workspace says it for the RELEASE link only" =
  workspace_text (to_the_archives "/my foxes/_build/release.noindex/.fennec-static")
  = Some {|(lang dune 3.0)
(env (release (link_flags (:standard -ccopt "-L'/my foxes/_build/release.noindex/.fennec-static'"))))
|}

let%test "and keeps the contexts of the project" =
  let own = "(lang dune 3.17)\n; no (env) here\n(context (default (name browser)))\n" in
  (match workspace_text ~own "-static" with Some text -> String.starts_with ~prefix:own text | None -> false)
  && workspace_text ~own:"(lang dune 3.17)\n(env\n (_ (flags :standard)))\n" "-static" = None

let copy src dst =
  let data = In_channel.with_open_bin src In_channel.input_all in
  Out_channel.with_open_bin dst (fun oc -> Out_channel.output_string oc data)

let is_linux = Sys.file_exists "/proc/version"

(* The folder is the first in which the linker looks. On Linux it has a libcrypto.a that is a script of the linker's, as glibc's own libm.a is: it names the archive and what
   that one needs, so they come in the right order. *)
let fill folder =
  let archive name = match find_archive name with Some path -> Ok path | None -> Error (Printf.sprintf "there is no lib%s.a" name) in
  let ( let* ) = Result.bind in
  if not is_linux then
    let* gmp = archive "gmp" in
    let others = List.filter_map find_archive [ "zstd" ] in
    Ok (List.iter (fun path -> copy path (Filename.concat folder (Filename.basename path))) (gmp :: others))
  else
    let* _ = archive "gmp" in
    match find_archive "crypto" with
    | None -> Error "there is no libcrypto.a"
    | Some crypto ->
      let* needed = List.fold_right (fun name all -> let* all = all in let* path = archive name in Ok (path :: all)) (needed_by_openssl (said_by [ "pkg-config"; "--static"; "--libs"; "libcrypto" ])) (Ok []) in
      Ok (Out_channel.with_open_bin (Filename.concat folder "libcrypto.a") (fun file -> Printf.fprintf file "GROUP ( %s )\n" (String.concat " " (crypto :: needed))))

let prepare ?(workspace = "dune-workspace") ~root () =
  let own = match In_channel.with_open_bin (Filename.concat root workspace) In_channel.input_all with text -> Some text | exception Sys_error _ -> None in
  let folder = Filename.concat (Fennec_dev.Build_dir.release_build_dir ~root) ".fennec-static" in
  (* The linker warns that the lookup of names may want more of glibc than is in there. It does for services of a company's network; files and DNS are in it *)
  let is_quiet = if is_linux && List.mem "--no-warnings" (said_by [ "ld"; "--help" ]) then "-Wl,--no-warnings " else "" in
  (* Not only for a macOS as new as this one: the oldest for Apple's own processors, and for Go. That the packages were compiled for this one is no news *)
  let option = (if is_linux then "-static " ^ is_quiet else "-mmacosx-version-min=11.0 -Wl,-w ") ^ to_the_archives folder in
  match workspace_text ?own option with
  | None -> Skipped (Printf.sprintf "the dune-workspace of the project has an (env …) of its own. Its release needs -ccopt %S in the link_flags" option)
  | Some text -> (
    Util.mkdir_p folder;
    match fill folder with
    | Error why -> Skipped (why ^ ": " ^ if is_linux then "apt install libgmp-dev libssl-dev libzstd-dev" else "brew install gmp")
    | Ok () ->
      let workspace = Filename.concat folder "dune-workspace" in
      Out_channel.with_open_bin workspace (fun file -> output_string file text);
      Workspace workspace)
