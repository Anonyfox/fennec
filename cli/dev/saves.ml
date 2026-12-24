(* See saves.mli. *)

let now () = Unix.gettimeofday ()

let is_source name = name <> "node_modules" && name.[0] <> '.' && name.[0] <> '_'

let rec newest path =
  match Unix.lstat path with
  | { st_kind = S_REG; st_mtime; _ } -> st_mtime
  | { st_kind = S_DIR; _ } ->
    Array.fold_left (fun at name -> if is_source name then Float.max at (newest (Filename.concat path name)) else at) 0. (Sys.readdir path)
  | _ | (exception (Unix.Unix_error _ | Sys_error _)) -> 0.

let last folders = List.fold_left (fun at folder -> Float.max at (newest folder)) 0. folders

type t = { folders : string list; before : float; mutable looked : float }

let since_now folders = { folders; before = last folders; looked = now () }

let again t =
  now () -. t.looked >= 1.
  && begin
    t.looked <- now ();
    let last = last t.folders in
    last > t.before && now () -. last >= 1.
  end

(* ──── tests ──── *)

let%test "a save that changes nothing, in a folder of the sources and in no other [budget 250ms: writes some files]" =
  let root = Filename.temp_dir "fennec-saves" "" in
  let path = Filename.concat root in
  let folders = List.map path [ "web"; "web/pages"; ".fennec" ] in
  let page = path "web/pages/index.mlx" and other = path ".fennec/log" in
  List.iter (fun folder -> Unix.mkdir folder 0o755) folders;
  List.iter (fun file -> Out_channel.with_open_bin file ignore; Unix.utimes file 1. 1.) [ page; other ];
  let heard file ago =
    let saves = { (since_now [ root ]) with looked = 0. } and at = now () -. ago in
    Unix.utimes file at at;
    again saves
  in
  let of_log = heard other 5. and of_page = heard page 5. and at_once = heard page 0. in
  List.iter Sys.remove [ page; other ];
  List.iter Unix.rmdir (List.rev (root :: folders));
  of_page && (not of_log) && not at_once
