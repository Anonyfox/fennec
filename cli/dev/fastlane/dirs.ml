(* See dirs.mli. The ONE place the fastlane reads where "home" and "state" are — every hook config
   (~/.claude, ~/.codex, …), the stable hook binary, and the verdict journal resolve through here.

   [with_home] is the test seam: an install test points the whole fastlane at a temp tree by binding a
   process-local override, instead of [putenv "HOME"] — which mutates the real environment (visible to
   every concurrently running test and every child process) and, if the test dies mid-way, leaves it
   pointed at a deleted dir. The override also stands in for XDG_STATE_HOME, so nothing under test can
   reach the user's real state dir. *)

let override : string option Atomic.t = Atomic.make None

let getenv name = match Sys.getenv_opt name with Some "" | None -> None | Some v -> Some v

let home () =
  match Atomic.get override with Some h -> h | None -> ( match getenv "HOME" with Some h -> h | None -> ".")

let state () =
  match Atomic.get override with
  | Some h -> Filename.concat h ".local/state"
  | None -> ( match getenv "XDG_STATE_HOME" with Some d -> d | None -> Filename.concat (home ()) ".local/state")

let with_home dir f =
  let prev = Atomic.exchange override (Some dir) in
  Fun.protect ~finally:(fun () -> Atomic.set override prev) f

let%test "with_home scopes home AND state, then restores" =
  let real_home = home () and real_state = state () in
  let inside = with_home "/tmp/x" (fun () -> (home (), state ())) in
  inside = ("/tmp/x", "/tmp/x/.local/state") && home () = real_home && state () = real_state

let%test "with_home restores even when the body raises" =
  let real = home () in
  (try with_home "/tmp/y" (fun () -> failwith "boom") with Failure _ -> ());
  home () = real

(* delete a directory tree in-process (no `rm -rf` subprocess: a shell spawn costs ~10 ms, which is
   most of a fast test); symlinks are removed, never followed; a missing path is fine *)
let rec remove_tree path =
  match Unix.lstat path with
  | exception Unix.Unix_error _ -> ()
  | { Unix.st_kind = Unix.S_DIR; _ } ->
    (try Array.iter (fun n -> remove_tree (Filename.concat path n)) (Sys.readdir path) with Sys_error _ -> ());
    (try Unix.rmdir path with Unix.Unix_error _ -> ())
  | _ -> ( try Unix.unlink path with Unix.Unix_error _ -> ())

let%test "remove_tree deletes nested files, and a missing path is fine" =
  let root = Filename.concat (Filename.get_temp_dir_name ()) ("fennec-dirs-" ^ string_of_int (Unix.getpid ())) in
  Unix.mkdir root 0o755;
  Unix.mkdir (Filename.concat root "a") 0o755;
  Out_channel.with_open_bin (Filename.concat root "a/f") (fun oc -> output_string oc "x");
  Unix.symlink "/" (Filename.concat root "link-to-root");
  remove_tree root;
  remove_tree root;
  (not (Sys.file_exists root)) && Sys.file_exists "/"

let rec workspace_root dir =
  let parent = Filename.dirname dir in
  let above = if parent = dir then None else workspace_root parent in
  let marked = List.exists (fun f -> Sys.file_exists (Filename.concat dir f)) [ "dune-project"; "dune-workspace" ] in
  if above = None && marked then Some dir else above

let%test "a project within another one is a part of it, as for dune" =
  Hunt_unit.with_files [ ("dune-project", ""); ("lib/dune-project", "") ] (fun root -> workspace_root (Filename.concat root "lib") = Some root)
